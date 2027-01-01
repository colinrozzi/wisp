; One frontend instance per build. A provider's complete transformer table
; stays here so its public templates can call private transformers.
(record transformer-table (name string) (definitions (list binding)))
(global $tables (list transformer-table) mut 0)
(global $providers (list (list string)) mut 0)
(global $provider-index s32 mut 0)
(global $compiler-imports (list imported) mut 0)

(fn module-macros ((name string)) (list binding)
  (if (string=? name (global.get $current-module)) (global.get $session-macros)
    (provider-macros name (global.get $tables) 0)))
(fn provider-macros ((name string) (tables (list transformer-table)) (i s32)) (list binding)
  (if (i32.ge_s i (list-len tables)) (list-new binding)
    (let (t (list-get tables i))
      (if (string=? name (transformer-table.name t)) (transformer-table.definitions t)
        (provider-macros name tables (i32.add i 1))))))

(fn macro-import ((name string)) s32
  (let (xs (global.get $compiler-imports))
    (let (i (import-index xs (i32.sub (list-len xs) 1) name))
      (if (i32.lt_s i 0) -1 (if (imported.macro? (list-get xs i)) i -1)))))
(fn forget-macro-import ((name string)) s32
  (let (at (macro-import name))
    (if (i32.lt_s at 0) 0
      (begin
        (global.set $compiler-imports (drop-at (global.get $compiler-imports) at 0 (list-new imported))) 1))))

; Provider rows arrive in require order. The first element identifies the
; provider. Remaining elements are its public interface, including macros.
(fn link-require ((spec value)) value
  (let (i (global.get $provider-index))
    (if (i32.ge_s i (list-len (global.get $providers))) (failure "require must be a source directive")
      (let (row (list-get (global.get $providers) i))
        (if (i32.eq (list-len row) 0) (failure "missing provider interface")
          (let (name (list-get row 0))
            (let (expected (symbol-name (import-set-module spec)))
              (if (i32.eq (string=? expected name) 0)
                (failure (string-append "required source did not define module " expected))
                (resolve-provider spec i row name)))))))))

(fn resolve-provider ((spec value) (i s32) (row (list string)) (name string)) value
  (let (set (import-set-of spec name (drop-at row 0 0 (list-new string)) (module-macros name)))
    (if (string-len (import-set.missing set)) (missing-import name (import-set.missing set))
      (begin
        (global.set $provider-index (i32.add i 1))
        (let (pairs (link-names (import-set.names set) 0 (list-new value)))
          (if (failed? pairs) pairs (sequence (ir-prefix (symbol "require") pairs))))))))

(fn link-names ((names (list imported)) (i s32) (out (list value))) value
  (if (i32.ge_s i (list-len names)) (sequence out)
    (let (entry (list-get names i))
      (let (imports (global.get $compiler-imports))
        (let (problem (import-problem imports entry))
          (if (failed? problem) problem
            (if (i32.ge_s (import-index imports (i32.sub (list-len imports) 1) (imported.name entry)) 0)
              (link-names names (i32.add i 1) out)
              (begin
                (global.set $compiler-imports (list-push imports entry))
                (if (imported.macro? entry)
                  (begin
                    (global.set $session-macros (upsert-binding (global.get $session-macros) (imported.name entry)
                      (macro-named (imported.export entry) (module-macros (imported.source entry)))))
                    1) 0)
                (link-names names (i32.add i 1)
                  (list-push out (sequence (ir-prefix (symbol (imported.name entry)) (symbol (imported.export entry))))))))))))))

; Send names to the host so it can distinguish runtime exports from macros.
(fn transformer-names ((defs (list binding)) (i s32) (out (list value))) value
  (if (i32.ge_s i (list-len defs)) (sequence out)
    (let (b (list-get defs i))
      (transformer-names defs (i32.add i 1)
        (list-push out (sequence (ir-prefix (symbol (binding.name b)) (boolean (defmacro? (binding.item b))))))))))

(fn finish-linked-module ((body value)) value
  (if (failed? body) body
    (let (defs (global.get $session-macros))
      (begin
        (global.set $tables (list-push (global.get $tables) (transformer-table (global.get $current-module) defs)))
        (sequence (list-push (items-of body)
          (transformer-names defs 0 (list-push (list-new value) (symbol " transformer-names")))))))))
