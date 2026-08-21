## # Overview
## Purpose
##   * List the base nim types (T) that can be used with postgres
##   * Generate the complex types seq[T], Option[T], seq[Option[T]],
##     Option[seq[Option[T]]], Option[seq[T]], PgArray[T]
##   * Add the products of the above two points to a list of supported types
##   * Expose (compiletime) API to
##     * check a nim type is postgres compatible (valid for a model field)
##     * Give symbol for row cell getter proc pertaining to a given nim type
##
## Given a string representation of a nim type, return its async postgres driver
## column getter. This is for use reading retrieved postgres Row data into nim
## object fields.
##
## When reading data to nim, a row column is converted to a nim type. This assumes
## that the underlying postgres type of the column is compatible with the
## conversion.
##
## Where nim types have multiple postgres types associated, one of them shall be
## assumed, and the programmer can specify otherwise with
## {.dbBaseType:"timestamptz".} etc. The pgtype of a field is not required in the
## nim runtime, as it can hand off its type to async_postgres for conversion to a
## PgParam{,Inline} for sending to postgres. Similarly, when data is being loaded
## to the nim runtime, async_postgres will handle the conversion of the postgres
## type in the recieved format to the nim type requested without exposing the
## underlying type. The associated postgres type is not required to be explicit
## for marshalling but for schema verification and generation.
##
## # Type Support
##
## * Nim: `string` is the base
##   ** `seq[string]`, `Option[string]`, `Option[seq[string]]` are complex
## * Postgres: `text` is the base
##   ** `text[]` is the complex (and the option is covered with NOT NULL)
##
## ============================ ============================= ==================
## Nim type                     Accessor                     Implemented for
## ============================ ============================= ==================
## ``T``                        ``get<T>``                   all
## ``Option[T]``                ``get<T>Opt``                all
## ``seq[T]``                   ``get<T>Array``              all
## ``seq[Option[T]]``           ``get<T>ArrayElemOpt``       primitives only*
## ``Option[seq[T]]``           ``get<T>ArrayOpt``           all
## ``Option[seq[Option[T]]]``   ``get<T>ArrayElemOptOpt``    primitives only*
## ``PgArray[T]``               ``getArrayND[T]``            most (binary only)
## ``Option[PgArray[T]]``       ``getArrayNDOpt[T]``         most (binary only)
## ============================ ============================= ==================
##
## \* primitives = ``int16``, ``int32``, ``int64``, ``float32``, ``float64``,
## ``bool``, ``string``.
##
## ## Valid base types see `const scalars`
##
## ## Arrays
## Postgres treats all arrays as the same type - int[], int[][][][][] are
## equivalent. The brackets, indication array dimensionality, are for
## documentation. Values contain dimensionality. In postgres a int[] column could
## have a record with an 1d array of int, and another with a 5d matrix of int.
##
## async_postgres 1d accessors are the get<Type>Array or get(row: Row, col: int,
## type: seq[Type]) enforce all values are 1d. The ND accessor getArrayND does
## not. Underlying in postgres, the column is an T[].
##
## pgaorm supports PgArray[T] as a postgres compatible nim type. Fields of this
## type support a {.ndim: k.} pragma where k is >=2, and when this pragma is not
## included the dimensionality is assumed as two.
##
## # Glossary
## *Marshalling*: Nim to/from postgres
## *Serialization*: Runtime to/from wire protocol
## *Base type*: Underlying pg type
##
## .. ::importdoc async_postgres/pg_types/accessors
##

import std/[strformat, tables, sugar, strutils, macros, sets, strscans]
import std/[sequtils, algorithm]
import std/[times, options, json]

import pgaorm/[macrohelp,exceptions]

import async_postgres/pg_types
from async_postgres/pg_protocol import Row

import fusion/matching

{.experimental: "dynamicBindSym".}

const baseTypes*: seq[tuple[ntype, dbtype: string]] = @[
  ## Nim base types compatible with postgres will have a corresponding postgres base type
  ## Mark the default pg base type for a nim base type with a *. Override this with a {.dbBaseType:"...".}
  # nimBaseType     pg base type
  ("string", "text*"), # default for `string` params
  ("string", "varchar"), # no distinct Nim type; assignment cast on write
  ("bool", "bool"),
  ("int16", "int2"),
  ("int32", "int4"),
  ("int64", "int8"), # int is not accepted, specify the number of bytes
  ("float32", "float4"),
  ("float64", "float8"), # float is ambiguous and not accepted
  ("PgNumeric", "numeric"), # arbitrary-precision decimal (base-10000)
  ("PgMoney", "money"), # carries client-side `scale` (binary format omits it)
  ("seq[byte]", "bytea"),
  ("PgBit", "bit*"),
  ("PgBit", "varbit"), # same Nim type, both OIDs map to `PgBit`
  ("DateTime", "date"), # date only
  ("DateTime", "timestamp"), # date, time
  ("DateTime", "timestamptz*"), # date, time, tz. Default for `toPgParam(DateTime)`
  ("PgTime", "time"), # time
  ("PgTimeTz", "timetz"), # time, tz
  ("PgInterval", "interval"), # months/days/microseconds
  ("PgUuid", "uuid"), # `distinct string`
  ("JsonNode", "json"), # accepts both on read
  ("JsonNode", "jsonb*"), # default for `JsonNode` params (writes jsonb binary)
  ("PgXml", "xml"), # `distinct string`
  ("PgInet", "inet"),
  ("PgCidr", "cidr"),
  ("PgMacAddr", "macaddr"), # `distinct string`, "aa:bb:cc:dd:ee:ff"
  ("PgMacAddr8", "macaddr8"), # EUI-64
  ("PgTsVector", "tsvector"), # `distinct string`; N-D path refused (structured binary)
  ("PgTsQuery", "tsquery"), # `distinct string`; N-D path refused
  ("PgPoint", "point"),
  ("PgLine", "line"), # `Ax + By + C = 0`
  ("PgLseg", "lseg"),
  ("PgBox", "box"),
  ("PgPath", "path"),
  ("PgPolygon", "polygon"),
  ("PgCircle", "circle"),
  ("PgHstore", "hstore"),
  # OID via `lookupTypeOids(conn, @["hstore"])`; `Table[string, Option[string]]`
  ("PgRange[int32]", "int4range"),
  ("PgRange[int64]", "int8range"),
  ("PgRange[PgNumeric]", "numrange"),
  ("PgRange[DateTime]", "tsrange"), # date, time
  ("PgRange[DateTime]", "tstzrange*"), # date, time, tz. Default
  ("PgRange[DateTime]", "daterange"), # date only
  ("PgMultirange[int32]", "int4multirange"),
  ("PgMultirange[int64]", "int8multirange"),
  ("PgMultirange[PgNumeric]", "nummultirange"),
  ("PgMultirange[DateTime]", "tsmultirange"), # date, time
  ("PgMultirange[DateTime]", "tstzmultirange*"), # date, time, tz. Default
  ("PgMultirange[DateTime]", "datemultirange"), # date only
]

const primitiveBaseNimTypes = [
  ## Nim base types for which the ``get<T>ArrayElemOpt`` / ``get<T>ArrayElemOptOpt`` 
  ## accessors are generated by async_postgres.
  ## 
  ## Everything else (``Pg*``, ``DateTime``, ``JsonNode``, ``seq[byte]``, ``PgRange[T]``, 
  ## ``PgMultirange[T]``, and so on) lacks the element-NULL-safe 1-D array variant — 
  ## see the accessor matrix above.
  ## 
  ## arrays with null elements supported for these
  "int16", "int32", "int64", "float32", "float64", "bool", "string",
]

## Expand the base types to associated complex types
## The first element for a value is the default postgres type
## maps nimtype to postgres type
##
## ND arrays (PgArray[T] / Option[PgArray[T]]) are only generated when
## async_postgres provides a getArrayND[T] / getArrayNDOpt[T] accessor. It
## deliberately has none for the element types below:
##   * DateTime & Pg{,Multi}Range[DateTime] — ambiguous: date / timestamp /
##     timestamptz have distinct OIDs; use the dedicated 1-D DateTime accessors
##   * PgRange[T] / PgMultirange[T] — not in the decodePgArrayElement registry
##   * PgMoney — getArrayND would silently hardcode scale=2; use getMoneyArrayND
##   * PgTsVector / PgTsQuery — structured binary wire format; no ND equivalent
##   * PgHstore — not in the decodePgArrayElement registry
##   * seq[byte] — bytea is a blob, not an array; use getByteaArray
const ndArrayUnsupportedNimTypes = [
  "DateTime", "PgRange[int32]", "PgRange[int64]", "PgRange[PgNumeric]",
  "PgRange[DateTime]", "PgMultirange[int32]", "PgMultirange[int64]",
  "PgMultirange[PgNumeric]", "PgMultirange[DateTime]", "PgMoney", "PgTsVector",
  "PgTsQuery", "PgHstore", "seq[byte]",
]

const databaseCompatibleTypes: Table[string, seq[string]] = block:
  var res: Table[string, seq[string]]
  for (n, pstar) in baseTypes:
    let p = pstar.strip(false, true, {'*'})
    let isDefault = pstar.endsWith "*"
    
    # the default db base type goes first
    if isDefault:
      res.mgetOrPut(n).insert p, 0
      res.mgetOrPut(&"Option[{n}]").insert p, 0
      res.mgetOrPut(&"seq[{n}]").insert &"{p}[]", 0
      res.mgetOrPut(&"Option[seq[{n}]]").insert &"{p}[]", 0
      
      if n notin ndArrayUnsupportedNimTypes:
        res.mgetOrPut(&"PgArray[{n}]").insert &"{p}[][]", 0
        res.mgetOrPut(&"Option[PgArray[{n}]]").insert &"{p}[][]", 0
      
    else: # non defaults (or only option) append
      res.mgetOrPut(n).add p
      res.mgetOrPut(&"Option[{n}]").add p
      res.mgetOrPut(&"seq[{n}]").add &"{p}[]"
      res.mgetOrPut(&"Option[seq[{n}]]").add &"{p}[]"
      
      if n notin ndArrayUnsupportedNimTypes:
        res.mgetOrPut(&"PgArray[{n}]").add &"{p}[][]"
        res.mgetOrPut(&"Option[PgArray[{n}]]").add &"{p}[][]"
        
    # Optional elements, available only on primitives
    if n in primitiveBaseNimTypes:
      if isDefault:
        res.mgetOrPut(&"seq[Option[{n}]]").insert &"{p}[]", 0
        res.mgetOrPut(&"Option[seq[Option[{n}]]]").insert &"{p}[]", 0
      else:
        res.mgetOrPut(&"seq[Option[{n}]]").add &"{p}[]"
        res.mgetOrPut(&"Option[seq[Option[{n}]]]").add &"{p}[]"
        
  res

# detect if the field type works with database
proc isDatabaseCompatible*(t: typedesc|string): bool {.compiletime.} = $t in databaseCompatibleTypes
proc isDbCompatible*(t:typedesc|string):bool {.compiletime.} = isDatabaseCompatible(t)
  
proc isDbTypeAmbiguous*(nimty: typedesc | string): bool {.compiletime.} =
  ## detect if the dbBaseType pragma is needed/valid
  if $nimty notin databaseCompatibleTypes:
    raise OrmIncompatibleDefect.newException &"Field type \"{$nimty}\" is not database compatible"
    
  databaseCompatibleTypes[$nimty].len > 1

proc extractBracket(x: string): string =
  ## return what is inside one layer of [ ] brackets, or return as is
  if not x.contains '[':
    return x
    x.split("[")[1 ..^ 1].join("[")[0 ..^ 2]

proc isPgNdArray*(nimty: typedesc | string): bool {.compiletime.} = "PgArray[" in $nimty

proc isPg1dArray*(nimty: typedesc | string): bool {.compiletime.} =
  ## mutually exclusive with `isPgNdArray` and `isPgArrayElemOpt`
  if $nimty == "seq[byte]" or $nimty == "Option[seq[byte]]":
    return false
  if startsWith($nimty, "seq["):
    return true
  elif startsWith($nimty, "Option[seq["):
    return true
  else:
    return false

proc isPgNullable*(t: typedesc | string): bool {.compiletime.} = startsWith $t, "Option["

proc isPgArrayElemOpt*(t: typedesc | string): bool = "seq[Option[" in $t

proc isMultirange*(ntype: string): bool = "multirange" in ntype.toLowerAscii

proc isRange*(ntype: string): bool = "pgrange" in ntype.toLowerAscii

proc converterExists*(origin, dst: string): NimNode =
  ## Build AST that when evaluated will return a bool indicating if a converter exists.
  ##
  ## Note dst, origin may contain brackets (for ex "seq[string]")
  let
    getter = &"to{dst}"
    getterLit: NimNode = newLit(getter)
    getterFound: NimNode = newCall("compiles",ident(getter))

   # As per fusion/matching dsl
     # Quote do will alter the AST if type inside its block so construct manually
     # nnkConverterDef  (8 children) example
           #   [0] nnkSym        "toPgUuid"         name
                #   [1] nnkEmpty                          pattern
                #   [2] nnkEmpty                          genericParams
                #   [3] nnkFormalParams                   (x: string): string
                #         nnkSym      "string"            return type  (dst)
                #         nnkIdentDefs (x, string, empty) parameters
                #   [4] nnkEmpty                          pragma
                #   [5] nnkEmpty                          exceptions
                #   [6] nnkAsgn       result = x          body
                #   [7] nnkSym        result              implicit result
                # We dont want case sensitive matching
                #Sym(strVal: _.eqIdent("{origin}")), _] # arg type
                let converterMatcher = parseExpr(&"""
                  ConverterDef[
                  _(it.repr.toLowerAscii=="{getter.toLowerAscii}"), _, _, # procname
                  FormalParams[
                  _(it.repr.toLowerAscii=="{dst.toLowerAscii}"), # return type
                  IdentDefs[
                  _, _(it.repr.toLowerAscii=="{origin.toLowerAscii}"), _ # arg type
                  ]
                  ], .._
                  ]
                  """)
                #debugecho converterMatcher.repr
                result = quote do:
                  (
                    proc (): bool =
                      when not `getterFound`:
                        return false
                      else:
                        for sym in bindSym(`getterLit`,brForceOpen).children:
                          #let hit: bool = matches(sym.getImpl, ConverterDef())
                          let hit: bool = matches(sym.getImpl(), `converterMatcher`)
                          # debugecho "Match Pattern and Sym Impl"
                          # debugecho "Sym impl"
                          # debugecho sym.getImpl().treerepr
                          # debugecho "HIT?", hit

                          if hit: return true

                            return false
                  )()

                  proc dbtypes*(nimty: typedesc|string): seq[string] =
                    assert nimty.isDatabaseCompatible, &"Unknown type {nimty}"
                    databaseCompatibleTypes[$nimty]

                    proc dbtype*(t: typedesc | string): string =
                      ## return the dbtype given a compatible nim type (with the default base)
                      databaseCompatibleTypes[$t][0]

                      proc base(dbType: string): string =
                        ## Return base database type, or base nim type
                        ##
                        ## seq[PgMultirange[DateTime]] -> PgMultirange[DateTime]
                        ## Option[seq[int32]] -> seq[int32]
                        ## int2[][][] -> int2
                        ## string[] -> string
                        if dbtype.endsWith "[]":
                          dbType.strip(false, true, {'[', ']'})
                        else:
                          proc terminal(ntype: string): bool =
                                    ntype.tolowerascii.startsWith("pgrange") or
                                    ntype.toLowerascii.startsWith("pgmultirange") or not ntype.contains "["

                                    var baser = dbType
                                    while not baser.terminal:
                                      baser = baser.extractBracket
                                      return baser

                                      proc dbtype*(nimty: typedesc | string, dbBaseType: string): string =
                                        ## Find the database type for a typedesc with the given base database type
                                        ## Postgres types are a database base type with 0..6 [] pairs on the end
                                        for dtype in nimty.dbtypes:
                                          if dtype.base == dbBaseType:
                                            assert result == "", &"Ambiguous database types {nimty.dbtypes} for {$nimty}"
                                            result = dtype
                                            assert result != "",
                                            &"{$nimty} is not supported with database base type \"{dbBaseType}\". Known types are {nimty.dbtypes}"

                                            proc dbBaseType*(t: typedesc | string): string =
                                              ## return the db base type for nim type, using the default if ambiguous
                                              t.dbtype.strip(false, true, {'[', ']'})

                                              type AccessorKind = enum
                                                # getBase getBaseOpt getBaseArray getBaseArrayOpt getBaseArrayElemOpt getBaseArrayElemOptOpt
                                                akBase = ""
                                                akBaseOpt = "Opt"
                                                akArray = "Array"
                                                arArrayOpt = "ArrayOpt"
                                                akArrayElemOpt = "ArrayElemOpt"
                                                akArrayElemOptOpt = "ArrayElemOptOpt"

                                                proc accessorKind(procname: string): AccessorKind =
                                                  if not procName.startsWith "get":
                                                    raise ValueError.newException "Not an accessor procname"
                                                    for ix in countdown(AccessorKind.high, AccessorKind.low):
                                                      if procName.endsWith $ix:
                                                        return ix

                                                        proc accessorStem(nimType: string, dbBaseType: string): string =
                                                          ## Return the stem used in accessor proc names for a base nim type.
                                                          ## The library names accessors after its own conventions, not the Nim
                                                          ## type name: getStr, getInt, getFloat, getJson, getTsTzRange, ...
                                                          let b = nimType.base
                                                          case b
                                                          of "string":
                                                            return "Str"
                                                          of "int32":
                                                            return "Int"
                                                          of "float64":
                                                            return "Float"
                                                          of "JsonNode":
                                                            return "Json"
                                                          of "seq[byte]", "byte":
                                                            return "Bytes"
                                                          of "DateTime":
                                                            case dbBaseType.toLowerAscii
                                                            of "date":
                                                              return "Date"
                                                            of "timestamp":
                                                              return "Timestamp"
                                                            of "timestamptz":
                                                              return "TimestampTz"
                                                            else:
                                                              raise
                                                              newException(ValueError, &"No accessor stem for DateTime db type {dbBaseType}")
                                                            else:
                                                              # ranges / multiranges: prefix from inner type + Range|Multirange
                                                              if b.toLowerAscii.startsWith("pgrange") or b.toLowerAscii.startsWith("pgmultirange"):
                                                                let inner = b.extractBracket
                                                                let suffix =
                                                                  if b.toLowerAscii.startsWith("pgmultirange"): "Multirange" else: "Range"
                                                                    case inner
                                                                    of "int32":
                                                                      return "Int4" & suffix
                                                                    of "int64":
                                                                      return "Int8" & suffix
                                                                    of "PgNumeric":
                                                                      return "Num" & suffix
                                                                    of "DateTime":
                                                                      case dbBaseType.toLowerAscii
                                                                      of "tsrange", "tsmultirange", "timestamp":
                                                                        return "Ts" & suffix
                                                                      of "tstzrange", "tstzmultirange", "timestamptz":
                                                                        return "TsTz" & suffix
                                                                      of "daterange", "datemultirange", "date":
                                                                        return "Date" & suffix
                                                                      else:
                                                                        raise
                                                                        newException(ValueError, &"No accessor stem for {b} db type {dbBaseType}")
                                                                      else:
                                                                        raise newException(ValueError, &"No accessor stem for range inner type {inner}")
                                                                      else:
                                                                        # generic Pg* scalar: strip the Pg prefix (PgNumeric -> Numeric, ...)
                                                                        if b.startsWith "Pg":
                                                                          return b[2 ..^ 1]
                                                                        else:
                                                                          return b

                                                                          proc cellAccessorProcName(nimType: string, dbBaseType: string = ""): string =
                                                                            ## Give the default cell accessor for a nim type
                                                                            ## get<type>{,Array,ArrayElemOpt}{,Opt} # 6 variants, getArrayNd[T] for ND
                                                                            let dBaseTy = if dbBaseType != "": dbBaseType else: nimType.dbBaseType

                                                                            # multidimensional arrays: getArrayND[T] / getArrayNDOpt[T]
                                                                            if nimType.isPgNdArray:
                                                                              let opt = if nimType.isPgNullable: "Opt" else: ""
                                                                              return &"getArrayNd{opt}[{nimType.base}]"

                                                                              # ranges / multiranges
                                                                              if nimType.isRange or nimType.isMultirange:
                                                                                var suffixes: seq[string] = @[]
                                                                                if nimType.isPg1dArray:
                                                                                  suffixes.add "Array"
                                                                                  if nimType.isPgNullable:
                                                                                    suffixes.add "Opt"
                                                                                    return "get" & accessorStem(nimType, dBaseTy) & suffixes.join()

                                                                                    # arrays
                                                                                    if nimType.isPgArrayElemOpt or nimType.isPg1dArray:
                                                                                      var suffixes: seq[string] = @["Array"]
                                                                                      if nimType.isPgArrayElemOpt:
                                                                                        suffixes.add "ElemOpt"
                                                                                        if nimType.isPgNullable:
                                                                                          suffixes.add "Opt"
                                                                                          return "get" & accessorStem(nimType, dBaseTy) & suffixes.join()

                                                                                          # scalars
                                                                                          let suffixes =
                                                                                            if nimType.isPgNullable:
                                                                                              @["Opt"]
                                                                                            else:
                                                                                              @[]
                                                                                              return "get" & accessorStem(nimType, dBaseTy) & suffixes.join()

## # Check cell accessor exists for every compatible type
## A cell is a value in a column of a row (record)
## Getters call out fields with int, come from the accessors and ranges modules
##
## Getters are of form
##    * get[T:Type](r: Row, c: int, T: typedesc[PgNumeric]): PgNumeric
##    * get<type>{,Array,ArrayElemOpt}{,Opt} # 6 variants
##
## DateTime type uses the second form
##
## Pg{,Multi}Range are covered in the ranges module
## DateTime is covered with get{Date,Timestamp,TimestampTz}{,Array,ArrayElemOpt}{,Opt}
##
## option getters are generated from plain getters with optAccessor template
##
## Arrays, are seq[T] for 1d and PgArray[T] for ND
##  * get(_,_,seq[T]) # accessor for 1D arrays
##  * getArrayND[T](r:Row,col:int): PgArray[T] # accessor for ND arrays
##
## No generic accessor for datetime, as this is ambiguous. Datetime contains
## a date, time and timezone. Postgres types date, timestamp, timestamptz all
## map to datetime.
##
## To check accessors exist we;
##  * Find a getter of the first form that returns the compatible type
##  * Generate the set of available DateTime getters

macro checkDatabaseCompatible(): seq[tuple[a, b, c: string]] =
  ## Iterate the declared `const databaseCompatibleTypes` and check that they have
  ## cell accessors in async_postgres/ and are therefore valid. The rules for
  ## finding a accessor proc name, when the db driver is used by a programmer,
  ## are found by them reading the documentation. These are encoded so that
  ## we can generate code using them in `cellAccessorProcName`
  ##
  ## Bindsyn is not useful here as it throws an exception once a sym is requested that does not exist. We would like to not stop at the first nonextant and instead check all at compiletime. compiles() suits.
  ##
  ## Return a list of strings of the incompatible types
  var resultBlock: NimNode = newStmtList()
  let osym = genSym(nskVar, "output")
  resultBlock.add quote do:
    var `osym`: seq[tuple[a, b, c: string]]
    for nty, dtys in databaseCompatibleTypes:
      for dty in dtys: # dty disambiguates in some cases
        let
        pname = cellAccessorProcName(nty, dty.base)
        pident = parseExpr(pname)
        rtype = parseExpr(nty)

        resultBlock.add(
        quote do:
          # Attempt generic getter
          when not compiles((var x: `rtype` = get(Row(), 0, `rtype`))):
            # Attempt named getter
            when not compiles((var x: `rtype` = `pident`(Row(), 0))):
              `osym`.add((`nty`, `dty`, `pname`))
              )
              resultBlock.add osym # emit

              ## This block is a compiletime check cell accessors are available
              static:
                let incompatibles = checkDatabaseCompatible()
                if incompatibles.len > 0:
                  let typesMissing: string = incompatibles
                  .mapit(&"{it.a}:{it.b}, missing async_postgres accessor proc {it.c}")
                  .join("\n\t")
                  raise ValueError.newException &"The following database compatible listed types were found to not have cell accessors in the async_postgres package that returned their type\n\t{typesMissing}\n\nTotal missing types: {incompatibles.len()}/{databaseCompatibleTypes.len()}"
                  echo &"Database compatible types found: {databaseCompatibleTypes.len()}"

                  ## # Reading records retrieved from postgres
                  ## The process follows these steps
                  ## 1) Issue SQL to postgres with an query():QueryResult call (not exec)
                  ## 2) Iterate on QueryResult.items(): Row
                  ## 3) Iterate on nim object fields
                  ## 4) Use the nim type of the object field, and the db base type if required to lookup the cell accessor
                  ## 5) call the accessor accessor[T](row: Row, col: int): T, where T is the nim type
                  ## 6) Populate all fields
                  ## 7) Move to next row
                  ##
                  ## The cell accessor can be looked up for the given nim type, db base type. The
                  ## availability of the accessor is confirmed at compiletime for all database
                  ## compitible types. The cell accessors named get(...) have different signatures
                  ## than the get<Type>(...) ones. Consistency is required. The type being
                  ## returned for an accessor is known at compiletime since the type of an object
                  ## field is static, and the db base type is also. The accessor template is used
                  ## to return a proc pointer to the relevant accessor for a given nim type and
                  ## database base type.
                  ##

                  # ## # Adding your own types
                  # ## Use the mechanisms laid out in async_postgres
                  # ## get<Type>{,Array}{,Opt}
                  # ## toPgParam(x: Option[seq[T]])
                  # ## toPgParam(x: seq[T])
                  # ## toPgParam(x: T)
                  # ## toPgParam(x: Option[T])
                  # ##
                  # ## Implement as needed, and register
                  # ## registerMyType(strRep: string)
                  # ##
                  # ## These procedures and registration needs to occur before a model using the offending type is used.
                  # ##
                  # ##
