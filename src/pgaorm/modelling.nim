## Models built from pragmas on object types
## 
## # Responsibilities
## * Convert objects with {.model.} pragma into database models using pragmas and nim data
## * Build schema from models
## * Validate fields, models and schemas relations
## * Topologically sort DAG formed between models and relations for insert ordering
## 
{.experimental: "codeReordering".}
import std/[macros, tables, strutils, sequtils, strformat, hashes, sets, sugar, genasts]
import fusion/matching
#import src/fusion/[matching, astdsl]

import pgaorm/[typeconversion, pragmas, exceptions]
import pgaorm/util/[macrohelp,util]
export pragmas
import graphalg
import datastructures
import std/[lists, deques, algorithm]

var finalizedSchemas {.compiletime.}: Table[string, Schema]
  # schema name to schema
  ## schema -> Schema
var modelRegistryAst {.compiletime.}: Table[string, Table[string, NimNode]]
  ## schema -> type -> ast
var modelRegistry {.compiletime.}: Table[string, Table[string, Model]]
  ## schema -> model type name -> Model

# Given a nim field and carrier type check that a converter exists
# This is populatied by field validators, and consumed by `macro checkCarrierConverters`
var carrierConverters {.compiletime.}:
  seq[tuple[schema, model, field, nimTy, carrierTy: string]]

# Pragmas: dbname, pk, fk{held,referenced}, carrierType, dbBaseType, ndim, unique

type
  ForeignKeyLocator = enum
    fklHeld
    fklReferenced

  # Is field needed at runtime? Or compiletime?
  # ct: validate, construct model, construct schema, construct procs
  Field = object
    # compiletime
    ## Metadata associated with a field in an entity
    nname: string # nim field name
    ntype: string # string rep nim type
    schema: string
    model: Model
    pragmas: NimNode

  Pragmatic = concept x
    x.pragmas is NimNode
    x.pragmas.expectKind(nnkPragma)

# pass throughs for convenience, we"ll use these alot
proc hasPragma(x: Pragmatic, prag: string): bool =
  x.pragmas.hasPragma prag

proc pragma(x: Pragmatic, prag: string): (bool, Option[NimNode]) =
  x.pragmas.pragma prag

proc pragmaVal[T: int | string | float | bool = string](x: Pragmatic, prag: string): T =
  pragmaVal[T] x.pragmas, prag

proc pk*(f: Field): bool =
  f.hasPragma "pk"

proc fkreferenced*(f: Field): bool =
  f.hasPragma "fkreferenced"

proc nullable*(f: Field): bool =
  f.ntype.startsWith "Option"

proc unique*(f: Field): bool =
  f.hasPragma "unique"

proc isRelation*(f: Field): bool =
  ## Field is another model reference
  ##
  ## For a field to be declared as a type that is a model, that type would need to
  ## have been defined. That means it will be in the registry.
  if not f.ntype.isDatabaseCompatible:
    if f.model.schema in modelRegistryAst:
      # the type implementation had the {.model.} pragma if its in here
      if f.ntype in modelRegistryAst[f.model.schema]:
        return true
  return false

proc fkheld*(f: Field): bool =
  (isRelation(f) and f.ntype.startswith "seq[") or f.hasPragma "fkheld"

proc fk*(f: Field): bool =
  f.fkheld or f.fkreferenced

proc foreignEntity*(f: Field): Model =
  ## Given a relation field, find the model its related to
  assert f.isRelation, "This field is not a foreign key"
  for (_, m) in modelRegistry[f.schema].pairs():
    # matching model and field type
    if m.ntype == f.ntype:
      return m
  raise ValueError.newException &"No model exists for type {f.ntype}. Is it loaded yet?"

proc foreignTwins*(f: Field): seq[Field] =
  ## Given a relational field, find all twinnable foreign entity fields
  ##
  ## Requirements to twin are that the foreign field nim type is the nim type of
  ## this fields model (it follows that it is an fk), and that it is reciprocal
  ## to this field (fkheld<->fkreferenced).
  ##
  ## If this field is nullable (Option[T]) and {.fkheld.} then the referenced
  ## field (aka reciprocal) is {.fkreferenced.} and must also be Option[T] since
  ## it may not exist
  ##
  ## For an Option[T] (nullable) that is {.fkreferenced.} the opposite is true
  assert f.isRelation
  let predicate = proc(foreignIt: Field): bool =
    foreignIt.ntype == f.model.ntype and foreignIt.isRelation and
      foreignIt.fkheld == f.fkreferenced and foreignIt.nullable == f.nullable
      # both 1 or both 0
  return (f.foreignEntity.fields.filter(predicate))

proc foreignField*(f: Field): Field =
  ## Return the field in the related model that corresponds to this relational
  ## field.
  ##
  ## This requires all the models to be loaded, otherwise you will have the
  ## chicken and egg problem.
  let twins = f.foreignTwins
  if twins.len == 1:
    return twins[0] # unambiguous

  # we will need to resolve this with a string argument to fkreferenced that
  # names the field in the related model {.fkreferenced: "otherField".}
  let twinNimField = pragmaVal[string](f, "fkNimField")

  # this will be picked up in validation, but we have to check it also here
  # since validation is delayed until all models are loaded and this could be
  # invoked prior to this point. (TODO revisit)
  assert twinNimField != ""
  for fx in twins:
    if fx.nname == twinNimField:
      return fx
  raise ValueError.newException &"Foreign entity field name {twinNimField} is not a suitable reciprocal field. Options are {twins.mapit(it.nname)}. It must be fkheld:fkreferenced or vice versa, and the model types must be consistent"

proc ndim*(f: Field): int =
  ## PgArray will have as many dimensions as specified by the ndim pragma
  ## Where the nim type is PgArray and the ndim pragma is not given ndim assumed as 2
  ## All array types that are not PgArray are 1d
  if f.ntype.isPgNdArray:
    if f.hasPragma "ndim":
      pragmaVal[int](f, "ndim")
    else:
      2 # default 2d
  elif f.ntype.isPg1dArray:
    1
  else:
    raise ValueError.newexception "This is not a PgArray or 1d array (seq) field"

proc dbname*(f: Field): string {.inline.} =
  ## The column name for this field in the database
  if f.hasPragma "dbname":
    pragmaVal[string] f, "dbname"
  else:
    f.nname.snakeCase.toLowerAscii

proc dbtype*(f: Field): string =
  ## Return the dbtype for the field
  ##
  ## For example
  ## | Nim | Database |
  ## | --- | --- |
  ## | string | varchar |
  ## | seq[string] | string[] |
  ## | PgTime | time |
  ##
  ## Based on the fields nim type, or the carrierType if one is specified
  let ctype = f.carriertype
  if ctype.isDbTypeAmbiguous:
    # override path
    result =
      if f.hasPragma "dbBaseType":
        ctype.dbtype(pragmaVal[string](f, "dbBaseType"))
      else:
        ctype.dbtype # this will return the default type
  else:
    result = ctype.dbtype # return string rep of database type

  # PgArray (ND Array) types are by default 2d, unless ndim given, update the dimensionality to match
  if ctype.isPgNdArray:
    if f.hasPragma "ndim":
      let nd: range[3 .. 6] = pragmaVal[int](f, "ndim")
      result = result.strip(false, true, {'[', ']'}) & "[]".repeat(nd)

proc baseDbType*(f: Field): string {.inline.} =
  f.dbtype.strip(false, true, {'[', ']'})

proc isUuid*(f: Field): bool =
  f.dbtype == "uuid"

proc carrierType*(f: Field): string =
  # return the type that async_postgres can use, which may be fields nim type
  if not f.hasPragma "carrierType":
    f.ntype
  else:
    pragmaVal[string](f, "carrierType")

proc ctype*(f: Field): string =
  f.carrierType

## # Delayed Field, Model and Schema Validation
## In order to validate a field that references another model the other model
## must be loaded. On declaration a (single) model is loaded along with its fields but no
## validation occurs at that time, a validation callback can be queued, and once the model
## is finalized, as a final step all fields and models will be validated.

proc humanRepr(x: Field): string =
  &"{x.model.ntype}({x.nname} {x.pragmas.repr}:{x.ntype})"

proc validate(this: Field) {.compiletime.} =
  ## Check field is valid at creation, finalize later when all models loaded
  ##
  ## # Field Validation
  ## ## Immediate
  ## Validations that occur as field is processed by compiler
  ## * the nim type is database compatible or has a carrier
  ## * if has a carrier, converters are defined
  ## * carriertype argument not given if the nim type is database compatible
  ## * if fk, fk is one of held or referenced
  ## * if fk, type is a model (check the pragma)
  ## * if pk, its base type is UUID
  ##
  ## ## Delayed
  ## Validations that occur once all models of the schema are loaded
  ## * any fkreferenced relation has a reciprocal fkheld in the foreign entity
  ## * where multiple reciprocal fields exist in referenced entity for an fkreferenced field then the field must resolve that with {.fkNimName:<field name>.}
  ##
  ## # Carrier Type Converter Existence
  ## The check for existence of a converter is delayed. Queued in `var carrierConverters` and emitted by `macro finalizeSchema`.
  ## AST generation to `proc checkCarrierConverters`. We have to use `compiles` or
  ## `bindSym` to determine existence of a symbol, and these require static string
  ## identifiers for the symbol name. The symbol names are generated in the VM,
  ## and they are runtime values from the perspective of the VM, so we cannot
  ## use bindsym or compiles in the VM. However, AST could be generated that does,
  ## and then emitted for a later execution.
  ##
  ## Options to do this are
  ## 1) Have Field.validate return AST that does the validation, and eventually,
  ##    have that AST emitted and executed. The emitted AST should be a static
  ##    block. The compiler will then run this. Mechanically this is a little complex
  ## 2) Populate a carrierConverters compiletime module var when validating
  ##    the field and then consume this later in a macro that generates AST to
  ##    do the check. The compiler will then run the AST.
  ##
  ## We are going with the second option as it is simpler.
  ##
  ## TODO split out into immediate and postponed validation
  if this.fkheld and this.fkreferenced:
    raise OrmPragmaDefect.newException &"{this.humanRepr} fk{{held,referenced}} are mutually exclusive"

  # the field type must convert to the carrier for sending to/reading from db
  # if its not db compatible or not a model
  if not this.isRelation and not this.carrierType.isDatabaseCompatible:
    raise OrmIncompatibleDefect.newException(
      &"{this.humanRepr} Database incompatible type {this.ctype}, give a compatible {{.carriertype: <databaseCompatibleType>.}}, or change the type"
    )

  if (this.isRelation or not this.carrierType.isDbTypeAmbiguous) and
      (this.hasPragma "dbBaseType"):
    raise OrmPragmaDefect.newException(
      &"{this.humanRepr}, dbBaseType pragma only suited for fields of type that map ambiguously to database type"
    )

  # Add a check for the required converter
  if this.hasPragma "carrierType":
    let ct = pragmaVal[string](this, "carrierType")
    # This is a {.compiletime.} var and will be processed in finalizeSchema into AST
    # that will contain static block to do ct check for converters.
    carrierConverters.add (this.schema, this.model.ntype, this.nname, this.ntype, ct)
    # assert convertible(this.ntype, ct) and convertible(ct, this.ntype),
    #   &"Define a `converter to{ct}(x: {this.ntype})` and `converter from{this.ntype}(x: {ct})`"

  if this.isRelation: # references another model
    if not (this.fkheld or this.fkreferenced):
      raise OrmFkDefect.newException &"{this.humanRepr} Foreign keys must be located with either {{.fkheld.}} or {{.fkreferenced.}}"

    let otherModel = modelRegistry[this.model.schema][this.ntype]
    let otherModelReferencingFields = this.foreignTwins

    # when its declared a model references this one, its required that the foreign model actually has a field that does
    if otherModelReferencingFields.len == 0:
      raise OrmFkDefect.newException(
        &"Model {this.model} field {this.nname} references model {otherModel.ntype}, but {othermodel.ntype} does not have a reciprocal field"
      )

    # need to have a {.fkNimName:"name".} pragma or it will not be known
    # which column in foreign entity references this entity
    if otherModelReferencingFields.len > 1:
      assert (this.hasPragma "fkNimName") and
        (pragmaVal[string](this, "fkNimName") != ""),
        &"Model {this.model} field {this.nname} references model {otherModel.ntype}. {othermodel.ntype} which has multiple reciprocal fields referencing {this.model.ntype}, it is necessary to specify which with the pragma {{.fkNimName:<value>.}}. Valid fields are;\n\t{otherModelReferencingFields.mapit(it.nname)}"

  if this.pk:
    # we must generate UUID (tzo avoid the N+1 round trips problem, where relations exist)
    if not this.isUuid:
      raise OrmPkDefect.newException(
        &"{this.humanRepr} Primary keys must be UUIDs so that we can randomly generate them"
      )

proc initFields(x: NimNode, schema: string, model: Model): seq[Field] {.compiletime.} =
  ## Initialize fields
  ##
  ## # Field Validation
  ## The nim type of the field maps to a valid dbtype
  x.expectKind nnkRecList
  for idefs in x:
    idefs.assertMatch IdentDefs[0 .. (idefs.len - 3) @idents, @rtype, _]
    for ident in idents:
      var this: Field = Field()
      ident.assertMatch(PragmaExpr[@iname, @ipragmas] | (@iname is Ident()))
      this.nname = $iname
      this.ntype = rtype.repr
      this.model = model
      if ipragmas.issome:
        this.pragmas = ipragmas.get()
      result.add this

type
  ## nim object field and its corresponding database attributes
  Model = object
    ntype: string ## nim type name (of object)
    pragmas: NimNode
    fields: seq[Field] ## fields of nim object (and corresponding table columns)

    toposort: seq[Model]
      ## Graph with directed edge from key holder sort order for insert ordering

  Relation = enum
    rOneToOne
    rOneToMany
    rManyToMany
    rManyToOne

  # TODO Update the schema graph to use ModelRelation edge data to indicate which fields participate in a relation
  # Additionally, its necessary to recover the field to test if it is nullable
  ModelRelation = tuple[outbound, inbound: Field, relation: Relation]

  # Schema cycle detection, insert order
  Schema = Graph[Model, ModelRelation]

proc hash(x: Model): Hash =
  ## Model is recursive (toposort: seq[Model]) and holds a NimNode (pragmas), so
  ## the compiler-lifted `==`/`hash` are not side-effect free and cannot be used
  ## as graph/hash keys. Model identity is its nim type name.
  hash(x.ntype)

proc `==`(a, b: Model): bool =
  a.ntype == b.ntype

proc flip(x: Relation): Relation =
  case x
  of rOneToMany: rManyToOne
  of rManyToOne: rOneToMany
  else: x

proc relationKind(x: Field): Relation =
  ## Find the relation kind of a relational field.
  ##
  ## The field passed as argument is the "from" side and the related entity is
  ## the "to" side
  ##
  ## fkheld is "to one" and either of "from many" or "from one". Where the field
  ## is marked unique with {.unique.} it shall be "from one" else from many.
  ##
  ## fkreferenced is the reverse of the fkheld sides relation kind
  ##
  ## many to many relations are not first class and are constructed with a
  ## relational entity and a one to many, many to one transit via that entity
  assert x.isRelation, &"Field {x.nname} is not relational"
  if x.fkheld:
    return if x.unique: rOneToOne else: rManyToOne
  assert x.fkreferenced
  return if x.foreignField.unique: rOneToOne else: rOneToMany

proc typePragmas(x: NimNode): (string, NimNode) =
  x.assertMatch:
    TypeDef:
      PragmaExpr: # must be a pragma as it has {.model.} at least
        (@ntype | Postfix[Ident(strVal: "*"), @ntype is Ident()]) # atype*
        @pragmas
      _
      (ObjectTy() | RefTy[ObjectTy()])
  return ($ntype, pragmas)

proc schema*(x: Model): string =
  let (_, modelnn) = pragma(x, "model")
  result =
    if modelnn.issome(): # schema arg {.model: <schemaname>.}
      pragmaVal[string](x, "model")
    else:
      "" # no schema arg {.model.}, default schema

proc dbname*(x: Model): string =
  if x.hasPragma "dbname":
    pragmaVal[string](x, "dbname")
  else:
    x.ntype.snakeCase.tolowerascii

proc nimRepr(x: Field): string =
  &"{x.nname}: {x.ntype} {x.pragmas.astGenRepr}"

proc dbRepr(x: Field): string =
  var output: seq[string] = @[x.dbname(), x.dbtype().toUpper]
  if not x.nullable:
    output.add "NOT NULL"
  if x.unique:
    output.add "UNIQUE"
  if x.pk:
    output.add "PRIMARY KEY"
  if x.fk:
    output.add "REFERENCES {x.foreignField.model.dbname}({x.foreignField.dbname})"
  output.join(" ")

proc `$`*(x: Field): string =
  x.dbRepr

proc `$`*(x: Model): string =
  var output: seq[string]
  output.add &"{x.dbname} ("
  for f in x.fields:
    output.add &"\t{$f}"
  output.add ")"
  output.join("\n")

proc initModel(typeDeclaration: NimNode): Model {.compiletime.} =
  ## Initialize model
  let (ntype, pragmas) = typeDeclaration.typePragmas

  result.ntype = ntype
  result.pragmas = pragmas

  typeDeclaration.assertMatch:
    TypeDef[_, _, RefTy[@obj is ObjectTy()] | (@obj is ObjectTy())]
  obj.assertMatch(ObjectTy[_, _, @recs])

  result.fields = recs.initFields(result.schema, result)

proc initSchema(models: Table[string, Model]): Schema {.compileTime.} =
  ## Build graph from entities
  ##
  ## Edges are the relations between entities, they are modelled as directed, with
  ## entities that holds a foreign key originating the edge and the entity that
  ## recieves the edge the entity pointed at by the relation
  ## 
  ## The vertex labels are the nim names for the model (type that the model was declared with)
  var vertices: seq[Vertex[Model, ModelRelation]] = collect:
    for m in models.values:
      initVertex[Model, ModelRelation](m.ntype, m)
  result = vertices.initGraph

  # Wire up
  for v in result:
    let model = v.data
    for field in model.fields:
      # A relation
      if field.fk:
        var toVertex = result.lookup(field.ntype) # find vertex wrapping other model
        if field.fkheld:
          # v is the model originating, toVertex is the model recieving
          # field is field of v that originates the edge
          # foreignField is field of toVertexs model that recieves the edge
          # The edge data must contain the originating and recieving fields
          toVertex.connectFrom(v, (field, field.foreignField, field.relationKind))
        else: # fkreferenced
          # toVertex is the edge originating model
          # v is the edge recieving model
          # field is the recieving field
          # field.foreignField is the originating field
          toVertex.connectTo(
            v, (field.foreignField, field, field.foreignField.relationKind)
          )

proc validate*(x: Model) {.compiletime.} =
  ## Nim model type declaration validator raises exception for invalidity
  ##
  ## - Primary key is UUIDv7 and marked or implicit
  ## - Foreign keys located in table (held or referenced) (delegated to field validation)
  ## - Field types are convertible to postgres (delegated to field validation)
  let pks = x.fields.filterIt(it.pk())
  if pks.len == 0: # no field is marked as a PK, implicitly locate one
    let uuidFields = x.fields.filterit(not it.fk and it.isuuid)
    if uuidFields.len != 1:
      raise ValueError.newException &"There are none or multiple uuid fields in {x.ntype} we can use as a PK, and none marked as primary"
  elif pks.len > 1: # too many fields located as PK
    raise ValueError.newException &"The type {x.ntype} has multiple PKs declared {pks.mapit(it.nname)}"

iterator models(x: Schema): Model =
  for m in x:
    yield m.data

iterator fields(x: Model): Field =
  for f in x.fields:
    yield f

proc `[]`*(x: Model, fieldName: string): Field =
  for f in x.fields:
    if f.nname == fieldName:
      return f
  raise ValueError.newException "Field unknown"

proc validate(x: Schema) {.compiletime.} =
  ## Check acyclic or cycles breakable with nullable foreign keys
  ##
  ## Trigger delayed validation of all models and fields within
  if not x.acyclic:
    let fas = x.fas
    for backedge in fas: # there may be other FAS, we are checking just the one
      let fromField = backedge.meta.outbound
      let toField = backedge.meta.inbound
      if not fromField.nullable:
        let feedbackObjectField = fas
          .mapit(it.meta.outbound)
          .mapit(&"{it.model.ntype}\n\t{it.nname}:{it.ntype}")
          .join("\n")
        let feedbackObjectFieldNulled = fas
          .mapit(it.meta.outbound)
          .mapit(&"{it.model.ntype}\n\t{it.nname}:Option[{it.ntype}]")
          .join("\n")
        raise ValueError.newException &"Schema cyclic, feedback relations are {feedbackObjectField}. All of these edges should be nullable, wrap them in Option[T] to do this. {feedbackObjectFieldNulled}"

  # Validation of models/fields now can occur as all models are available for relations to reference/cross check
  for model in x.models:
    for field in model.fields:
      field.validate
    model.validate

proc toposortModels(x: Schema) =
  ## For all models in schema, determine all other models reachable by this model
  ## through relations. Relations are modelled as edges pointing from the key holding
  ## entity to the foreign entity.
  for model in x.models:
    let sorted = x.lookup(model.ntype).toposort().toSeq.mapit(it.data)

#macro model*(schema: static string,typeDeclaration: untyped): untyped =
proc modelImpl*(typeDeclaration: NimNode, schema: string = ""): NimNode =
  ## Annotate a type with {.model:"schemax".} or just {.model.} and add it
  ## will be added to the specified schema.
  ##
  ## Validate model and record type declaration for the specified the schema
  # defer:
  #   return typeDeclaration

  if finalizedSchemas.hasKey(schema):
    raise ValueError.newException(&"Schema {schema} is already finalized")
  typeDeclaration.assertMatch TypeDef[_, _, ObjectTy() | RefTy[ObjectTy()]]
  let this: Model = typeDeclaration.initModel
  modelRegistry.mgetOrPut(schema)[this.ntype] = this
  #echo &"Added registry {schema} {this.ntype}"
  modelRegistryAst.mgetOrPut(schema)[this.ntype] = typeDeclaration
  return typeDeclaration

macro model*(schema: untyped, typeDecl: untyped): untyped =
  modelImpl(typeDecl, schema.strVal)

macro model*(typeDecl: untyped): untyped =
  return modelImpl(typeDecl)

type CarrierConverters =
  Table[tuple[nty, cty: string], seq[tuple[schema, model, field: string]]]

type CC = CarrierConverters

macro checkCarrierConverters(): untyped =
  ## Produce AST to iterate saved converter checks, and save the failures into
  ## a list
  ##
  ## carrierConverters should be populated (by `validate(Field)`) before this is
  ## called.
  ##
  ## This has to be a macro, as the check for a symbols existence with compiles
  ## and bindSym does not make its result available to the nimvm
  ##
  ## This AST is an expression that perform checks and evaluates to the list
  ## of failures
  result = newStmtList()
  let
    failures = genSym(nskVar, "failures")
    schemai = ident"schema"
    modeli = ident"model"
    fieldi = ident"field"
    ntyi = ident"nty"
    ctyi = ident"cty"

  result.add quote do:
    var `failures`: seq[tuple[`schemai`, `modeli`, `fieldi`, `ntyi`, `ctyi`: string]]

  for (schema, model, field, nty, cty) in carrierConverters:
    let
      s = newLit(schema)
      m = newLit(model)
      f = newLit(field)
      n = newLit(nty)
      c = newLit(cty)
      fwd: NimNode = converterExists(nty, cty)
      bwd: NimNode = converterExists(cty, nty)
    result.add quote do:
      if not `fwd` or not `bwd`:
        `failures`.add (`s`, `m`, `f`, `n`, `c`)
  result.add quote do:
    `failures`

proc wipeSchema*(names: seq[string] = @[]) {.compiletime.} =
  if names.len == 0:
    modelRegistry.clear()
    modelRegistryAst.clear()
    finalizedSchemas.clear()
    carrierConverters = @[]
  else:
    for n in names:
      modelRegistry.del(n)
      modelRegistryAst.del(n)
      finalizedSchemas.del(n)
      carrierConverters = carrierConverters.filterit(it.schema != n)

proc wipeSchema*(name: string) {.compiletime.} =
  wipeSchema(@[name])

macro finalizeSchema*(schemaName: static string = ""): untyped =
  ## Trigger validation of schema (models, fields) and produce procedures for database manipulation.
  ##
  ## Analyze schema for cycles and resolve.
  ## Find entity insert order and record it.
  ## Generate data manipulation procedures use this result.
  if schemaName in finalizedSchemas:
    raise ValueError.newException &"Schema {schemaName} is already finalized"
  if schemaName notin modelRegistry:
    raise ValueError.newException &"Schema \"{schemaName}\" is empty. Known schema are {modelRegistry.keys.toseq()}"
  var schema = initSchema(modelRegistry[schemaName])
  schema.validate # this populates carrierConverters

  # Macro to be expanded at call time of macro, not at compiletime of this macro body
  let
    astDoingChecks = getAst(checkCarrierConverters())
    schemai = ident"schema"
    modeli = ident"model"
    fieldi = ident"field"
    ntyi = ident"nty"
    ctyi = ident"cty"

  # Checks for converters to be spliced into the callsite
  result = quote:
    var failures: seq[tuple[`schemai`, `modeli`, `fieldi`, `ntyi`, `ctyi`: string]] =
      `astDoingChecks`
    var msgs: seq[string]
    if failures.len > 0:
      for x in failures:
        let msg =
          "$1 <=> $2 || Schema($3):Model($4):Field({$5})" %
          [x[3], x[4], x[0], x[1], x[2]]
        msgs.add msg

      raise ValueError.newException "The following fields use a carrier type but have no converter, invalid converters, or one way only converters\n" &
        msgs.join("\n")

  schema.toposortModels # giving an insert order
  finalizedSchemas[schemaName] = schema

proc lookupModel*(model: string, schema: string = ""): Model {.compiletime.} =
  ## Lookup a model by nim type name within a schema (default schema is "").
  ##
  ## The state seen is whatever `modelRegistry` holds at the moment this executes in
  ## the VM. Unlike `reportModels` (a macro, which reads the registry at macro
  ## expansion/analysis time), this proc runs when its enclosing context is evaluated.
  ## A call evaluated after a `wipeSchema` (every `stest` wipes at its start) will see
  ## an empty or missing schema key.
  if schema notin modelRegistry:
    raise ValueError.newException &"Unknown schema \"{schema}\". Known schemas: {modelRegistry.keys.toseq()}"
  if model notin modelRegistry[schema]:
    raise ValueError.newException &"Unknown model \"{model}\" in schema \"{schema}\". Known models: {modelRegistry[schema].keys.toseq()}"
  modelRegistry[schema][model]

macro reportModels*() =
  for s, sdat in modelRegistry:
    echo &"Schema: {s}"
    for m, mdat in sdat:
      echo &"\tModel: {m}"
      echo &"\t\t{mdat}"
    echo ""
