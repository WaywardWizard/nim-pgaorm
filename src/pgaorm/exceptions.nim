# Exceptions
type
  OrmDefect* = object of Defect
  OrmIncompatibleDefect* = object of OrmDefect
  OrmFkDefect* = object of OrmDefect
  OrmPkDefect* = object of OrmDefect
  OrmPragmaDefect* = object of OrmDefect
