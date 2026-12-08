; Float literals the tokenizer reads as an infinity or a NaN (tests/wisp_compiler.rs):
; compiled, each must be the value the Wisp reader gives, as interpreted.
(module nonfinite
  (provide big inf nan small)
  (define big (lambda () 1.0e999))
  (define inf (lambda () -infinityf64))
  (define nan (lambda () nanf64))
  (define small (lambda () 1.0e999f32)))
