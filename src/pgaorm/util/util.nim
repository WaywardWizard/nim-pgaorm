import std/[pegs, strutils]

proc snakeCase*(camel: string): string =
  ## Camel to snake
  assert(not camel.contains " ", "Invalid camel case argument")
  let switch = peg"{[a-z]}{[A-Z]}"
  camel.replacef(switch, "$1_$2")
