## Generation of SQL
## 
## * Dump schema at compiletime, runtime
## * Verify schema matches that of connected database
## * Apply a schema to a database
## * Generate CRUD statements
## 

# proc columnsSql(typedef: NimNode): string =
#   ## Comma separated list of column names for use in SQL
#   let fcv = typedef.fieldColumnValue
#   let tpl = "#" & ", #".repeat(len(fcv)-1)
#   return tpl % [collect: for (_,c,_) in fcv: c]

# proc tableColumSql(typedef: NimNode): string  =
#   ## Table name and columnsSql
#   "$# ( $# )" % [typedef.tablename, columnsSql(typedef)]

# proc valuesSql(typedef: NimNode): string =
#   ## List of nim variables in field order, as per the accessor of fieldColumnValue()
#   ##
#   ## To embed in sql strings produced such as
#   ## sql"INSERT INTO t1 (c1,c2,...) VALUES ({nimvar1}, {nimvar2},...)"
#   ##
#   ## Note that this is meant to be expanded at the sql() callsite, and the
#   ## identifiers should bind to the symbols in that scope.
#   let fcv = typedef.fieldColumnValue # object handle with self
#   let tpl = "{#}" & ", {#}".repeat(len(fcv)-1)
#   return tpl % [collect: for (_,_,v) in fcv: v]

#   macro generateInsert(typedef: typed): untyped =
#     ## Generate insert procedure for this type.
#     ##
#     ## Insert statements should
#   # List fields, their values, and database column names. Non model types only.
#   # For model types, produce an additional insert statement for these records.
#   var fcv = typedef.fieldColumnValue
#   assert len(fcv)>0, "Model has no fields"

#   ## The sql string will be used inside the assert proc, as a parameter to the
#   ## sql() call. sql() is a macro, that will be expanded at the callsite, thus
#   ## the values expressions in it will be binding to symbols in the scope of the
#   ## insert proc. The first argument to which shall be "self", which provides
#   ## access to the object we called insert upon.
#   var sqls = "INSERT INTO $# ( $# ) VALUES ( $# )" % [typedef.tablename, typedef.columnsSql, typedef.valuesSql]
#   let (theType, theTable) = typedef.typeTable

#   # proc insert(self: MyType): Future[CommandResult] {.async.} =
#   #   db.exec(sql(query))
#   return newProc("insert",[
#     nnkBracketExpr.newTree(ident"Future", ident"CommandResult"),
#     newIdentDefs(ident(SELF_IDENT), ident(theType))],
#     newStmtList(
#       newCall(
#         newDotExpr( ident"db", ident"exec"),
#         newCall(ident"sql", sqls.newLit())
#       )
#     ).
#     nnkProcDef,
#     nnkPragm.newTree(ident"inline", ident"async")
#   )

# macro generateUpdate

# macro generateDelete

# macro generateSelect

# macro generateSelection

# macro generateOrmProcedures(def: NimNode) =
#   assert def.kind == nnkTypeDef
#   generateInsert(def)
#   generateUpdate def
#   generateDelete def
#   generateSelect def
#   generateSelection def

# proc analyzeAndValidateORM() {.compiletime.} =
#   ## Once all types have been declared with {.model.}, the ORM schema is declared.
#   ## The orm schema includes all sql tables and colums, and their mapping back to
#   ## nim objects and their fields.
#   ##
#   ## The ORM must validate as one that may be made acyclic with nullable foreign
#   ## keys. Where this is not possible a compile time error is raised to alert the
#   ## user. They are expected to update their model to an acyclic one or annotate
#   ## foreign keys as nullable (breaking the backedges that create cycles)
#   ##
#   ## 1) Check for cycles with fknullable edges pruned
#   ## 2) Check for redundant fknullable edges and find a minimal set
#   ## 3) Topologically sort to derive insert order, with minimal set of edges
#   ## 4) For every object in the ORM save an insert order

# template model(def: untyped) =
#   generateOrmProcedures(def)

# runnableExamples:
# type
#   House {.model, dbName: "houze".} = ref object
#     owner {.fkreferenced.}: User
#   Bike {.model.} = ref object
#     owner {.fkheld.}: User
#     previousOwner {.fkheld.}: User
#   User {.model.}= ref object
#     id {.pk.}: UUID
#     firstname: string
#     secondname: string
#     username_roundabout {.ormname:"uname", dbBaseType: "varchar(32)".}: string

#     passwordHash: string
#     passwordLevel: int

#     email {.carrierType: string.}: seq[UserEmail]

#     bike {.fkreferenced, fkNimName: "owner".}: User
#     oldBike {.fkreferenced, fkNimName: "previousOwner".}: User
#     house {.fkheld.}: House

#     ignored {.ormignore.}: int

# INSERT INTO user(id.firstname,secondname) VALUES (self.id,self.firstname,self.secondname)
# SELECT * FROM user WHERE ...
# DELETE FROM user WHERE ...
# UPDATE user SET firstname = "abc" WHERE ...
