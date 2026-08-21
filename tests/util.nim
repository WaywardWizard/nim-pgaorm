template stest*(name: string, body: untyped): untyped =
  staticTest name:
    # {.model.}, finalizeSchema, expand at the semantic pass
    # This is a static block, and is evaluated *after* the semantic pass, putting
    # wipeSchema before body will have bodys macros run. Then the static evaluation will
    # begin and wipeSchema will clear the registered models, so it comes after as
    # cleanup
    body
    wipeSchema()
    type NotCompilable* = object of CatchableError
