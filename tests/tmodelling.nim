import std/[tables, options, times, json, macros,strutils]

# unittest2 suports compiletime testing
import async_postgres, unittest2

import fusion/matching
import system/nimscript

switch "unittest2compat", "false" # all tests at compiletime
switch "unittest2previewisolate", "true" #
switch "nimUnittestColor", "on"
#switch "output-level", "compact"
#switch "output-level", "verbose"

import ../src/pgaorm/modelling
import ../src/pgaorm/exceptions
import util

{.hint[XDeclaredButNotUsed]: off.}

{.experimental: "codeReordering".}

type
  Coord = object
    x,y,z: int16
  CoordBack = distinct(Coord)
  CoordFwd = distinct(Coord)
  CoordBoth = distinct(Coord)
converter toCoordBack*(x: seq[int32]): CoordBack = CoordBack(Coord(x:x[0].int16, y:x[1].int16, z:x[2].int16))
converter `toSeq[int32]`*(x: CoordFwd): seq[int32] =
  let self = Coord(x)
  @[self.x.int32, self.y.int32, self.z.int32]

converter toCoord*(x: seq[int32]): Coord = Coord(x: 0, y: 0, z: 0)
converter `toSeq[int32]`*(x: Coord): seq[int32] = @[]

converter toPgUuid*(x: string): PgUuid = PgUuid(x)
converter toString*(x: PgUuid): string = string(x)
template runIfCompiles(body: untyped) =
  ## Source is lexed, parsed to AST, then semantic analysis interleaved with compiletime evaluation occurs.
  ##
  ## Exceptions thrown during compiletime evaluation (static) are compilation failures and compiler errors. They may be caught and handled in the compiletime evaluation. Where they are not compilation fails. These can only be detected or caught with `compiles`.
  ##
  ## The purpose of this template is to catch these compilation failures. Usually, they are uncaught, as they are supposed to indicate code is uncompilable. However, in a unittesting context, we intentionally want to cause such failures, and the mechanism for detecting these is expect, so runIfCompiles is used here to turn such compilation failures into exceptions.
  ##
  ## This can be used for unittesting like;
  ## expect NotCompilable, runIfCompiles:
  ##   block
  {.warning[UnreachableCode]: off.}
  when compiles(body):
    body
  else:
    raise NotCompilable.newException("Compilation failed, likely because an exception was raised during macro expansion")
  {.warning[UnreachableCode]: on.}

suite "Primary Key":
  stest "Model no UUID":
    type
      B {.model.} = object
        id: int16
    check(not compiles(finalizeSchema()))

  stest "Model PK inference one UUID":
    type
      BPrime {.model.} = object
        id: PgUuid
    #finalizeSchema()
    check(compiles(finalizeSchema()))

  stest "Model PK inference ambiguous UUID failure":
    type
      C {.model: "main".} = object
        idA: PgUuid
        idB: PgUuid
    check(not compiles(finalizeSchema("main")))

  stest "Model PK inference via carrier type":
    type
      D {.model.} = object
        # Converters must exist
        idA {.carrierType: PgUuid.}: string
    check(compiles(finalizeSchema()))

  stest "Model PK inference multiple UUID carriers":
    type
      E {.model.} = object
        idA {.carrierType: PgUuid.}, idB {.carrierType: PgUuid.}: string
    # User needs to mark one
    check(not compiles(finalizeSchema()))

  stest "Model PK explicit UUID":
    type
      CPrime {.model: "main".} = object
        idA: PgUuid
        idB {.pk.}: PgUuid
    check(compiles(finalizeSchema("main")))

  stest "Model PK inference multiple UUID carriers explicit":
    type
      EM {.model.} = object
        idA {.carrierType: PgUuid.}, idB {.carrierType: PgUuid, pk.}: string
    check(compiles(finalizeSchema()))

suite "Database Types":
  stest "Unsupported type is an exception":
    type
      Unsupported = object
        a,b,c: int
      A {.model.} = ref object
        id: PgUuid
        a: Unsupported
    check not(compiles(finalizeSchema()))

  stest "Basic nim/postgres types":
    type
      A {.model:"main".} = ref object
        id: PgUuid
        a: int16
        b: string
        c: int16
        d: int32
        e: int64
        f: float32
        h: float64
    check compiles(finalizeSchema("main"))

  stest "All acceptable postgres types":
    type
      AllTypes {.model: "main".} = object
        id: PgUuid
        aBool: bool
        aString: string
        anInt16: int16
        anInt32: int32
        anInt64: int64
        aFloat32: float32
        aFloat64: float64
        someBytes: seq[byte]
        aNumeric: PgNumeric
        aMoney: PgMoney
        aBit: PgBit
        aDate: DateTime
        aTime: PgTime
        aTimeTz: PgTimeTz
        anInterval: PgInterval
        aJson: JsonNode
        anXml: PgXml
        anInet: PgInet
        aCidr: PgCidr
        aMacAddr: PgMacAddr
        aMacAddr8: PgMacAddr8
        aTsVector: PgTsVector
        aTsQuery: PgTsQuery
        aPoint: PgPoint
        aLine: PgLine
        anLseg: PgLseg
        aBox: PgBox
        aPath: PgPath
        aPolygon: PgPolygon
        aCircle: PgCircle
        anHstore: PgHstore
        anInt4Range: PgRange[int32]
        anInt8Range: PgRange[int64]
        aNumRange: PgRange[PgNumeric]
        aDateRange: PgRange[DateTime]
        anInt4Multirange: PgMultirange[int32]
        anInt8Multirange: PgMultirange[int64]
        aNumMultirange: PgMultirange[PgNumeric]
        aDateMultirange: PgMultirange[DateTime]
    check(compiles(finalizeSchema("main")))

suite "Carrier types":
  ## the carrier type pragma and converter works to allow non db compatible nim type
  stest "Carrier type pragma allows non db compatible nim type":
    ## Carrier type will be used
    type
      D {.model: "main".} = object
        id: PgUuid
        x, y, z: int16
        point {.carrierType: seq[int32].}: Coord # converters exist
    check compiles(finalizeSchema("main")) # No exceptions

  stest "Carrier type pragma must be compatible type":
    ## A carrier type must be a type async_postgres can marshal to/from.
    type
      Coord = object
        x,y,z: int16
      E {.model: "main".} = object
        id: PgUuid
        point {.carrierType: Coord.}: string

    check(not(compiles(finalizeSchema "main")))

  stest "Forwards converter missing":
    ## An exception is thrown
    type
      E {.model: "main".} = object
        id: PgUuid
        point {.carrierType: seq[int32].}: CoordBack

    # exceptions raised in macro execution are compilation failures
    # exceptions raised in nimvm are not
    # check for converter is AST returned of finalizeSchema
    # AST execution raises exception then if a required converter missing
    expect ValueError: # exception for missing converter
      finalizeSchema("main")

  stest "Backwards converter missing":
    ## An exception is thrown
    type
      E {.model: "main".} = object
        id: PgUuid
        point {.carrierType: seq[int32].}: CoordFwd

    expect(ValueError):
      finalizeSchema("main")


suite "Pragmas controlling db names and types":
  suite "Nim names to database ones":
    stest "Model in default schema":
      type
        A {.model.} = object
         id: PgUuid
      check lookupModel("A").schema == ""

    stest "Model in named schema":
      type
        B {.model, dbname: "a_delta_table".} = object
          id: PgUuid
      check(lookupModel("B").dbname() == "a_delta_table")

    stest "Default derived table dbname":
      type
        AnyName {.model: "main".} = object
          id: PgUuid
          x,y,z,i: int16
          j,k,l: Option[int16]
      check(lookupModel("AnyName", "main").dbname() == "any_name")

    stest "Default derived column dbname":
      type
        AnyCol {.model.} = ref object
          derivedName:  int32
      check(lookupModel("AnyCol")["derivedName"].dbname == "derived_name")

    stest "Dbname table name override":
      type
        AnyCol {.model, dbNaMe: "aNaMe_for_ac".} = object
          id: PgUuid
          x,y {.dbname: "aNaMe_for_y".},z,i: int16
      check(lookupModel("AnyCol").dbname == "aNaMe_for_ac")

    stest "dbname column name override":
      type
        AnyCol {.model, dbName: "aNaMe_for_ac".} = object
          id: PgUuid
          x,y {.dbname: "aNaMe_for_y".},z,i: int16
      check(lookupModel("AnyCol")["y"].dbname == "aNaMe_for_y")

  stest "Unique":
    type
      AnyCol {.model, dbName: "aNaMe_for_ac".} = object
        id: PgUuid
        x,y {.dbname: "aNaMe_for_y".},z,i {.unique.}: int16
    check("UNIQUE" in $lookupModel("AnyCol")["i"])


  suite "Database type overrides for ambiguous nim types":
    stest "String to varchar or text":
      type
        AbCd {.model.} = ref object
          id: PgUuid
          x {.dbBaseType: "text".}: string
          y {.dbBaseType: "varchar".}: string
      check "TEXT" in $lookupModel("AbCd")["x"]
      check "VARCHAR" in $lookupModel("AbCd")["y"]

    stest "Only valid db base types":
      type
        AbCd {.model.} = ref object
          id: PgUuid
          x {.dbBaseType: "enahsn".}: string

      # Todo: If immediate+delayed validation for Field implemented, the exception will be sourced differently
      expect(AssertionDefect):
        discard $lookupModel("AbCd")["x"]

    stest "DateTime to postgres Date, Timestamp, TimestampTz, fail on invalid dbBaseType":
      ## Defalt to Date, override to Timestamp{,Tz}
      type
        AbCd {.model.} = ref object
          id: PgUuid
          x {.dbBaseType: "enahsn".}: DateTime

      expect(AssertionDefect):
        discard $lookupModel("AbCd")["x"]

    stest "DateTime to postgres Date, Timestamp, TimestampTz":
      ## Defalt to Date, override to Timestamp{,Tz}
      type
        AbCd {.model.} = ref object
          id: PgUuid
          x {.dbBaseType: "date".}: DateTime
          y {.dbBaseType: "timestamp".}: DateTime
          z {.dbBaseType: "timestamptz".}: DateTime

      check:
        "DATE" in $lookupModel("AbCd")["x"]
        "TIMESTAMP" in $lookupModel("AbCd")["y"]
        "TIMESTAMPTZ" in $lookupModel("AbCd")["z"]

suite "Foreign keys":
  stest "Foreign key no fkheld locator":
    ## exception thrown due to missing fkheld locator
    type
      M1 {.model.} = ref object
        id: PgUuid
        other: M2
      M2 {.model.} = ref object
        id: PgUuid
        other: M1
    expect NotCompilable: # fk not located
      runIfCompiles:
        finalizeSchema()

  stest "Foreign key fkheld locator":
    ## Other side implicit, other side explicit
    type
      M1 {.model.} = ref object
        id: PgUuid
        other {.fkheld.}: M2
      M2 {.model.} = ref object
        id: PgUuid
        other: M1 # implicit foreign key referenced
    check(compiles(finalizeSchema))

  stest "Foreign key no Model type":
    ## exception thrown non model type field cant be fk
    ## carrier type behaviour undefined
    type
      M1 {.model.} = ref object
        id: PgUuid
        other {.fkheld.}: string
    expect NotCompilable: # fk not located
      runIfCompiles:
        finalizeSchema()

  stest "Foreign key seq is one:many, many side cant be {.fkheld.}":
    ## seq[Model] works, fails with {.fkheld.}
    type
      M1 {.model.} = ref object
        id: PgUuid
        other {.fkheld.}: seq[M2]
      M2 {.model.} = ref object
        id: PgUuid
        other: M1 # implicit foreign key referenced
    expect NotCompilable: # fk not located
      runIfCompiles:
        finalizeSchema()
