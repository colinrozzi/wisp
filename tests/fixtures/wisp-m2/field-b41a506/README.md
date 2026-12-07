field's eventmodel.wisp and its parser corpus (tests/eventmodel-corpus: the cases, their texts,
and `expected`, recorded from the interpreter), copied from colinrozzi/field release-0.1 at
b41a506f7a31ca2fd961d89c98d3fe90a326b1d7, unchanged. tests/wisp_compiler.rs compiles
eventmodel.wisp with wisp_emit (compiled Wisp M2) and checks that every case gives the line
`expected` holds: the compiled module answers as the interpreter does.
