; Scoped editing of a loaded, interpreted module. Work from the reader's
; offsets, never the printed expansion (which loses comments and hygiene).
(fn edit-pending? ((name string)) s32
  (let (i (find-module (global.get $modules) (i32.sub (list-len (global.get $modules)) 1) name))
    (if (i32.lt_s i 0) 0 (list-len (document.changes (module.doc (list-get (global.get $modules) i)))))))

; INPUT is present only on direct session forms, before macro expansion.
; Includes can change form numbering and never carry editable source.
(fn eval-program-form ((form value) (depth s32) (input string) (index s32)) value
  (if (if (string-len input) (string=? (form-head form) "in-module") 0)
    (eval-in-module (items-of form) depth input index)
    (let (expanded (lower-form form))
      (if (failed? expanded) expanded
        (let (result (eval expanded (list-new binding) depth 1))
          (if (if (failed? result) 0 (if (string-len input) (string=? (form-head form) "module") 0))
            (remember-module-input (symbol-name (list-get (items-of form) 1)) input index result)
            result))))))

; Keep the exact literal module, even when require follows in the same input.
; A session document has no path and therefore cannot overwrite a file.
(fn remember-module-input ((name string) (input string) (index s32) (result value)) value
  (let (i (find-module (global.get $modules) (i32.sub (list-len (global.get $modules)) 1) name))
    (if (i32.lt_s i 0) result
      (if (string-len (module.source (list-get (global.get $modules) i))) result
        (let (start (edit-skip input 0 index))
          (if (i32.lt_s start 0) result
            (begin
              (set-module-source name "" (substring input start (read-result.next (read-one input start 0))))
              result)))))))

(fn eval-in-module ((items (list value)) (depth s32) (input string) (index s32)) value
  (if (i32.ne (list-len items) 3) (failure "in-module expects a module and one edit command")
    (let (name (symbol-name (list-get items 1)))
      (if (i32.eq (module-loaded? name) 0) (failure (string-append "expected a loaded module: " name))
        (if (list-len (compiled-module-exports name)) (failure "cannot edit a compiled module")
          (edit-module name (list-get items 2) depth input index))))))

; A successful binding change returns its key. Refresh only that export,
; after switching back, including prefixed copies in suspended importers.
(fn edit-module ((name string) (form value) (depth s32) (input string) (index s32)) value
  (begin
    (switch-module name)
    (let (result (edit-command form depth input index))
      (begin
        (switch-module "main")
        (if (symbol? result) (refresh-edit name (symbol-name result))
          (if (string=? (form-head form) "discard")
            (if (failed? result) result (refresh-edits name (items-of result) 0))
            result))))))

(fn refresh-edit ((name string) (key string)) value
  (let (i (find-module (global.get $modules) (i32.sub (list-len (global.get $modules)) 1) name))
    (rebind-importers name (list-get (global.get $modules) i) key)))

(fn refresh-edits ((name string) (keys (list value)) (i s32)) value
  (if (i32.ge_s i (list-len keys)) (nil)
    (begin
      (refresh-edit name (symbol-name (list-get keys i)))
      (refresh-edits name keys (i32.add i 1)))))

(fn edit-command ((form value) (depth s32) (input string) (index s32)) value
  (let (op (form-head form))
    (let (args (items-of form))
      (let (doc (global.get $document))
        (if (string=? op "define") (edit-definition form depth input index)
          (if (i32.eq (list-len args) 1)
            (if (string=? op "save") (save-document doc)
              (if (string=? op "diff") (edit-summary doc 0 1 (list-new value))
                (if (string=? op "changes") (edit-summary doc 0 0 (list-new value))
                  (if (string=? op "discard") (checked-discard doc "" 0)
                    (if (string=? op "reset") (failure "reset expects a definition name") (failure "unknown edit command"))))))
            (if (if (i32.eq (list-len args) 2) (symbol? (list-get args 1)) 0)
              (let (key (symbol-name (list-get args 1)))
                (if (string=? op "source") (definition-source doc key)
                  (if (string=? op "reset") (discard-one doc key)
                    (if (string=? op "discard") (checked-discard doc key 0) (failure "unknown edit command")))))
              (failure "expected define, source, changes, diff, discard, reset or save"))))))))

; Skip complete forms with the existing reader. An include can change the
; number of evaluated forms, so refuse ambiguous input rather than guessing.
(fn edit-skip ((src string) (pos s32) (n s32)) s32
  (if (i32.lt_s pos 0) -1
    (if (i32.eq n 0) (skip-space src pos)
      (let (r (read-one src pos 0))
        (if (i32.or (failed? (read-result.item r)) (string=? (form-head (read-result.item r)) "include")) -1
          (edit-skip src (read-result.next r) (i32.sub n 1)))))))

(fn submitted-define ((src string) (index s32)) string
  (let (at (edit-skip src 0 index))
    (if (i32.lt_s at 0) ""
      (let (start (edit-skip src (i32.add at 1) 2))
        (if (i32.lt_s start 0) ""
          (let (r (read-one src start 0))
            (if (string=? (form-head (read-result.item r)) "define")
              (substring src start (read-result.next r)) "")))))))

(fn edit-key ((form value)) string
  (let (args (items-of form))
    (if (i32.lt_s (list-len args) 3) ""
      (let (head (list-get args 1))
        (if (sequence? head) (form-head head) (binding-key head))))))

; Find exactly one literal define in a file containing one module.
; Returned ranges always address the baseline, even after earlier edits.
(record edit-range (start s32) (end s32))
(fn definition-range ((src string) (key string)) edit-range
  (let (at (skip-space src 0))
    (let (none (edit-range -1 -1))
      (if (i32.ge_s at (string-len src)) none
        (let (r (read-one src at 0))
          (let (form (read-result.item r))
            (if (if (string=? (form-head form) "module")
                  (if (i32.ge_s (list-len (items-of form)) 2)
                    (i32.and (string=? (symbol-name (list-get (items-of form) 1)) (global.get $current-module))
                      (i32.eq (skip-space src (read-result.next r)) (string-len src))) 0) 0)
              (scan-defines src (edit-skip src (i32.add at 1) 2) key none) none)))))))

(fn scan-defines ((src string) (pos s32) (key string) (found edit-range)) edit-range
  (if (i32.or (i32.lt_s pos 0) (i32.ge_s pos (string-len src))) (edit-range -1 -1)
    (if (i32.eq (string-ref src pos) 41) found
      (let (r (read-one src pos 0))
        (let (form (read-result.item r))
          (if (failed? form) (edit-range -1 -1)
            (let (next (read-result.next r))
              (let (hit (if (string=? (form-head form) "define") (string=? key (edit-key form)) 0))
                (if (i32.and hit (i32.ge_s (edit-range.start found) 0)) (edit-range -1 -1)
                  (scan-defines src (skip-space src next) key
                    (if hit (edit-range pos next) found)))))))))))

(fn change-at ((xs (list change)) (key string) (i s32)) s32
  (if (i32.ge_s i (list-len xs)) -1
    (if (string=? key (change.key (list-get xs i))) i (change-at xs key (i32.add i 1)))))

(fn definition-source ((doc document) (key string)) value
  (let (xs (document.changes doc))
    (let (i (change-at xs key 0))
      (if (i32.ge_s i 0) (text (change.replacement (list-get xs i)))
        (let (r (definition-range (document.baseline doc) key))
          (if (i32.lt_s (edit-range.start r) 0) (failure "no unique source definition")
            (text (substring (document.baseline doc) (edit-range.start r) (edit-range.end r)))))))))

; Keep one change per binding, ordered by source position.
(fn put-change ((xs (list change)) (i s32) (c change) (add s32) (out (list change))) (list change)
  (if (i32.ge_s i (list-len xs)) (if add (list-push out c) out)
    (let (x (list-get xs i))
      (let (insert (i32.and add (i32.le_s (change.start c) (change.start x))))
        (let (acc (if insert (list-push out c) out))
          (put-change xs (i32.add i 1) c (if insert 0 add)
            (if (string=? (change.key x) (change.key c)) acc (list-push acc x))))))))

(fn edit-definition ((form value) (depth s32) (input string) (index s32)) value
  (let (key (edit-key form))
    (if (i32.eq (string-len key) 0) (failure "expected a named define")
      (if (i32.ge_s (current-import key) 0) (failure "edit the definition in its exporting module")
        (let (old (lookup-local key (global.get $bindings) (i32.sub (list-len (global.get $bindings)) 1)))
          (if (failed? old) (failure (string-append "no local definition: " key))
            (prepare-edit key form depth (submitted-define input index) old (global.get $document))))))))

; Closures carry diagnostic place entries even when they capture no locals.
; Treat every other capture as potentially stateful, including nested containers.
(fn captures-state? ((env (list binding)) (i s32)) s32
  (if (i32.ge_s i (list-len env)) 0
    (if (string=? (binding.name (list-get env i)) (place-key))
      (captures-state? env (i32.add i 1)) 1)))

(fn needs-reset? ((v value)) s32
  (value-case v
    ((closure params body env home) (captures-state? env 0))
    ((integer n) 0) ((wide-integer n) 0) ((single n) 0) ((double n) 0)
    ((byte-value n) 0) ((u16-value n) 0) ((u32-value n) 0) ((u64-value n) 0)
    ((boolean b) 0) ((sequence xs) (list-len xs))
    (else 1)))

; A literal text is data, while text returned by a call may be a handle.
; Match both syntax and value recursively so a computed list containing
; mutable state cannot pass as a literal, even if a constructor was shadowed.
(fn literal-items? ((vs (list value)) (xs (list value)) (i s32)) s32
  (if (i32.ne (list-len xs) (i32.add 1 (list-len vs))) 0
    (if (i32.ge_s i (list-len vs)) 1
      (if (literal-data? (list-get vs i) (list-get xs (i32.add 1 i)))
        (literal-items? vs xs (i32.add i 1)) 0))))

(fn literal-data? ((v value) (rhs value)) s32
  (let (head (form-head rhs))
    (if (string=? head "quote")
      (if (i32.eq (list-len (items-of rhs)) 2)
        (i32.eq (values-equal v (quote-value (list-get (items-of rhs) 1)) 0) 1) 0)
      (value-case v
        ((text s) (value-case rhs ((text t) (string=? s t)) (else 0)))
        ((sequence vs) (if (string=? head "list") (literal-items? vs (items-of rhs) 0) 0))
        ((compound ty tag vs)
          (if (i32.and (string=? head tag) (i32.or (string=? tag "some") (string=? tag "none")))
            (literal-items? vs (items-of rhs) 0) 0))
        (else (i32.eq (needs-reset? v) 0))))))

(fn replacement-risk? ((old value) (src string)) s32
  (if (needs-reset? old)
    (let (xs (items-of (read-result.item (read-one src (skip-space src 0) 0))))
      (if (i32.ne (list-len xs) 3) 1
        (i32.eq (literal-data? old (list-get xs 2)) 0)))
    0))

; Preflight all selected bindings before restoring even one of them.
(fn checked-discard ((doc document) (key string) (i s32)) value
  (let (xs (document.changes doc))
    (if (i32.ge_s i (list-len xs))
      (if (string-len key) (discard-one doc key) (discard-all xs 0 (list-new value)))
      (let (c (list-get xs i))
        (if (if (string-len key) (string=? key (change.key c)) 1)
          (let (old (lookup-local (change.key c) (global.get $bindings) (i32.sub (list-len (global.get $bindings)) 1)))
            (if (replacement-risk? old (change.replacement c))
              (failure (string-append "discard needs an explicit reset: (reset " (string-append (change.key c) ")")))
              (checked-discard doc key (i32.add i 1))))
          (checked-discard doc key (i32.add i 1)))))))

(fn prepare-edit ((key string) (form value) (depth s32) (src string) (old value) (doc document)) value
  (let (xs (document.changes doc))
    (let (i (change-at xs key 0))
      (let (r (definition-range (document.baseline doc) key))
        (if (i32.eq (string-len src) 0) (failure "submit the edit separately from includes")
          (if (i32.lt_s (edit-range.start r) 0)
            (failure "expected one literal define in the module")
            (let (original (substring (document.baseline doc) (edit-range.start r) (edit-range.end r)))
              (let (current (if (i32.lt_s i 0) original (change.replacement (list-get xs i))))
                (if (string=? src current) (nil)
                  (if (replacement-risk? old current)
                    (failure "replacing potentially stateful bindings needs an explicit reset")
                    (if (string=? src original) (discard-one doc key)
                      (install-edit form depth
                        (change key (edit-range.start r) (edit-range.end r) src
                          (if (i32.lt_s i 0) old (change.original (list-get xs i)))) doc))))))))))))

(fn install-edit ((form value) (depth s32) (c change) (doc document)) value
  (let (expanded (lower-form form))
    (if (failed? expanded) expanded
      (if (i32.eq (i32.and (string=? (form-head expanded) "define")
                        (string=? (edit-key expanded) (change.key c))) 0) (failure "expansion changed the definition name")
        (let (v (eval-define (items-of expanded) (list-new binding) depth 1))
          (if (failed? v) v
            (begin
              (global.set $document (document (document.baseline doc)
                (put-change (document.changes doc) 0 c 1 (list-new change))))
              (symbol (change.key c)))))))))

(fn discard-one ((doc document) (key string)) value
  (let (i (change-at (document.changes doc) key 0))
    (if (i32.lt_s i 0) (failure "no pending edit for that definition")
      (let (c (list-get (document.changes doc) i))
        (begin
          (publish key (change.original c))
          (global.set $document (document (document.baseline doc)
            (put-change (document.changes doc) 0 c 0 (list-new change))))
          (symbol key))))))

(fn discard-all ((xs (list change)) (i s32) (out (list value))) value
  (if (i32.ge_s i (list-len xs)) (sequence out)
    (let (key (change.key (list-get xs i)))
      (begin
        (discard-one (global.get $document) key)
        (discard-all xs (i32.add i 1) (list-push out (symbol key)))))))

(fn edit-summary ((doc document) (i s32) (diff s32) (out (list value))) value
  (let (xs (document.changes doc))
    (if (i32.ge_s i (list-len xs)) (sequence out)
      (let (c (list-get xs i))
        (let (before (if (i32.lt_s (change.start c) 0) (nil)
                        (text (substring (document.baseline doc) (change.start c) (change.end c)))))
          (edit-summary doc (i32.add i 1) diff
            (list-push out (if diff
              (sequence (list-push (list-push (list-push (list-new value) (symbol (change.key c))) before)
                (text (change.replacement c))))
              (symbol (change.key c))))))))))

; Splice from the original offsets in ascending order. Never run a user's
; initializer just to render or save the source.
(fn render-document ((doc document) (i s32) (pos s32) (out string)) string
  (let (src (document.baseline doc))
    (if (i32.ge_s i (list-len (document.changes doc)))
      (string-append out (substring src pos (string-len src)))
      (let (c (list-get (document.changes doc) i))
        (render-document doc (i32.add i 1) (change.end c)
          (string-append out (string-append (substring src pos (change.start c)) (change.replacement c))))))))

; The filesystem handler stages a sibling, syncs, renames and syncs the
; directory. Checking for intervening edits is optimistic, not a file lock.
(fn save-document ((doc document)) value
  (let (path (global.get $current-source))
    (if (i32.or (embedded?) (i32.or (i32.eq (string-len path) 0) (url-source? path)))
      (failure "save needs a local module file")
      (if (i32.eq (list-len (document.changes doc)) 0) (nil)
        (let (src (render-document doc 0 0 ""))
          (let (disk (read-source-from-path path))
            (if (failed? disk) disk
              (if (i32.eq (string=? (document.baseline doc) (text-of disk)) 0)
                (failure (string-append "file changed since load or save: " path))
                (write-document path src)))))))))

(fn write-document ((path string) (src string)) value
  (let (r (apply-fs-write-durable (list-push (list-push (list-new value) (text path)) (text src))))
    (if (value-case r ((compound ty tag fields) (string=? tag "ok")) (else 0))
      (begin (global.set $document (clean-document src)) (nil))
      (failure (string-append "could not save module: " path)))))
