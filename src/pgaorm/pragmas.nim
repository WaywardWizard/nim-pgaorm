## ORM Pragmas
# model, on type, declared with `macro model`
# dbname
template pk*() {.pragma.}
template fkheld*() {.pragma.}
template unique*() {.pragma.}
template dbname*(n: string) {.pragma.} # field, model
template fkreferenced*(foreignFieldName: string = "") {.pragma.} # field is referenced
template carrierType*(ty: typedesc) {.pragma.} # nim type that is db compatible
template dbBaseType*(ty: string) {.pragma.} # resolve ambiguities
template ndim*(n: range[2 .. 6]) {.pragma.}
