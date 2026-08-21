## Generic utilities for macros
import fusion/[matching]
import std/[pegs, macros, strformat, strutils]

proc pragma*(x: NimNode, name: string): (bool, Option[NimNode]) =
  ## indicate pragma presence and its (singular) value if it has one, where the
  ## value will be an Option[NimNode] and the NimNode will be a literal or identifier
  block:
    var val: Option[NimNode] = none[NimNode]()
    if x.len == 0:
      return (false, val) # any will match an empty seq
    let isMatch = x.matches:
      # value is seq[NimNode]
      Pragma[any ExprColonExpr[Ident(strVal: _.eqIdent(name)), @value]] |
        Pragma[any Ident(strVal: _.eqIdent(name))]

    #echo &"NME {name}, NDE {x.treerepr}, ISM {isMatch}"
    var found: bool = false
    if isMatch:
      found = true
    if value.len > 0:
      val = some[NimNode](value[0])
    return (found, val)

proc pragmaVal*[T: string | int | float | bool = string](x: NimNode, name: string): T =
  ## Get (singular) argument to pragma
  let (found, value) = x.pragma name
  if found and value.issome():
    return (
      # literals will be enclosed in quotes, so we remove them to get a plain string
      when T is string: value.get().repr.strip(chars = {'"'})
      elif T is int: value.get().intval
      elif T is bool: value.get().boolval
      elif T is float: value.get().floatval
    )
  raise ValueError.newException &"{name} pragma not found"

proc hasPragma*(x: NimNode, name: string): bool =
  (result, _) = x.pragma name
