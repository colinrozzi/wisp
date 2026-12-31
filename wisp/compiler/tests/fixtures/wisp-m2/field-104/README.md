field's eventmodel.wisp and its parser corpus (tests/eventmodel-corpus: the cases, their texts,
and `expected`, recorded from the interpreter), copied from colinrozzi/field PR 104 at
fee4059 (event-parse answers `(ok event)`, `event` a record, or `(err "error: why")`;
scope-covers? answers a bool), unchanged. summary.wisp is field's tests/test-eventmodel
summary as a module. tests/wisp_compiler.rs compiles them with wisp-compiler (compiled Wisp M2)
and checks that every case gives the line `expected` holds: the compiled module answers as
the interpreter does. tests/interpreter_engine.rs runs both on mutated texts and compares.
