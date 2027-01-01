; Modules give Wisp encapsulation and an explicit public interface. The top-level
; namespace is one flat global `$bindings`, written through `publish` and read
; through `lookup`; neither changes. Instead `$bindings` always holds the CURRENT
; module's env, and a registry holds every suspended module. Entering a module
; saves the current env and points `$bindings` at the target's env; leaving
; restores. Module context is thus a dynamically-scoped global, save/restored at
; module boundaries, matching the interpreter's existing session-global style.
;
; `exports` names made public via provide. `imports` holds each name brought in by
; require, with the module it came from and the name that module provides it under
; (they differ under prefix-in), so requiring the same thing again is idempotent and
; only a DIFFERENT provide under the same name is a conflict, and so (reload NAME) can
; find every copy. `macro?` tells which of the module's two tables holds it.
; `macros` are the module's own and the ones it required (macros.wisp). They are the
; current module's in $session-macros, as `env` is in $bindings, so a macro applies only in
; the module that declares or requires it.
; `source` is the explicit path/URL the module was loaded from, or "" for a module
; defined in-session; reload re-reads it.
(record imported (name string) (source string) (export string) (macro? s32))
(record module (name string) (env (list binding)) (exports (list string)) (imports (list imported)) (source string) (macros (list binding)))
(global $modules (list module) mut 0)
(global $current-module string mut 0)
(global $current-exports (list string) mut 0)
(global $current-imports (list imported) mut 0)
(global $current-source string mut 0)
; Cycle guard listing modules whose source is being evaluated right now.
(global $loading (list string) mut 0)
; The sources being evaluated right now, innermost last: a relative require ("./x" or
; "../x") inside one resolves against its directory (resolve-source).
(global $source-stack (list string) mut 0)

; The registry holds only SUSPENDED modules; the current one lives in $bindings /
; $current-exports / $current-imports / $current-module. Dropping the current name
; before re-adding it keeps that invariant and makes a save an upsert, not a dup.
(fn drop-module ((modules (list module)) (index s32) (name string) (out (list module))) (list module)
  (if (i32.ge_s index (list-len modules)) out
    (drop-module modules (i32.add index 1) name
      (if (string=? name (module.name (list-get modules index))) out
        (list-push out (list-get modules index))))))

(fn find-module ((modules (list module)) (index s32) (name string)) s32
  (if (i32.lt_s index 0) -1
    (if (string=? name (module.name (list-get modules index))) index
      (find-module modules (i32.sub index 1) name))))

(fn module-loaded? ((name string)) s32
  (i32.ge_s (find-module (global.get $modules) (i32.sub (list-len (global.get $modules)) 1) name) 0))

(fn name-member? ((names (list string)) (index s32) (name string)) s32
  (if (i32.ge_s index (list-len names)) 0
    (if (string=? name (list-get names index)) 1
      (name-member? names (i32.add index 1) name))))

(fn drop-name ((names (list string)) (index s32) (name string) (out (list string))) (list string)
  (if (i32.ge_s index (list-len names)) out
    (drop-name names (i32.add index 1) name
      (if (string=? name (list-get names index)) out
        (list-push out (list-get names index))))))

; Suspend the current module into the registry and make `name` current, loading
; its saved state if it was entered before or a fresh empty module otherwise.
(fn switch-module ((name string)) value
  (begin
    (global.set $modules
      (list-push (drop-module (global.get $modules) 0 (global.get $current-module) (list-new module))
        (module (global.get $current-module) (global.get $bindings) (global.get $current-exports) (global.get $current-imports) (global.get $current-source) (global.get $session-macros))))
    (let (index (find-module (global.get $modules) (i32.sub (list-len (global.get $modules)) 1) name))
      (if (i32.lt_s index 0)
        (begin
          (global.set $bindings (list-new binding))
          (global.set $current-exports (list-new string))
          (global.set $current-imports (list-new imported))
          (global.set $current-source "")
          (global.set $session-macros (list-new binding))
          (global.set $current-module name)
          (nil))
        (let (target (list-get (global.get $modules) index))
          (begin
            (global.set $bindings (module.env target))
            (global.set $current-exports (module.exports target))
            (global.set $current-imports (module.imports target))
            (global.set $current-source (module.source target))
            (global.set $session-macros (module.macros target))
            (global.set $current-module name)
            (global.set $modules (drop-module (global.get $modules) 0 name (list-new module)))
            (nil)))))))

; Module NAME's top-level bindings and its macros, or none if it isn't loaded.
(fn module-bindings ((name string)) (list binding)
  (if (string=? name (global.get $current-module)) (global.get $bindings)
    (let (index (find-module (global.get $modules) (i32.sub (list-len (global.get $modules)) 1) name))
      (if (i32.lt_s index 0) (list-new binding) (module.env (list-get (global.get $modules) index))))))
(fn module-macros ((name string)) (list binding)
  (if (string=? name (global.get $current-module)) (global.get $session-macros)
    (let (index (find-module (global.get $modules) (i32.sub (list-len (global.get $modules)) 1) name))
      (if (i32.lt_s index 0) (list-new binding) (module.macros (list-get (global.get $modules) index))))))

; (module NAME body...) evaluates its body in NAME's own fresh env, so its
; defines never leak into the requiring module. The body runs at top level.
(fn eval-module ((items (list value)) (depth s32) (top s32)) value
  (if (i32.eq top 0) (failure "module is only supported at top level")
    (if (i32.lt_s (list-len items) 2) (failure "module expects a name")
      (if (symbol? (list-get items 1))
        (let (previous (global.get $current-module))
          (begin
            (switch-module (symbol-name (list-get items 1)))
            (forget-contracts (symbol-name (list-get items 1)))
            (let (body (eval-program (declaration-tail items) (i32.add depth 1) 1))
              (let (result (if (failed? body) body
                             (begin (provide-accessors (global.get $current-exports) 0) (module-problem (symbol-name (list-get items 1))))))
                (begin
                  (switch-module previous)
                  (if (failed? result) result (nil)))))))
        (failure "module expects a symbol name")))))

; Evaluate the top-level forms of an input, a file or a module body in order, giving the
; last one's value. Their macro declarations are collected first, so a form can use a macro
; declared after it, and a bad one is refused before anything runs. Then each form is
; expanded just before it is evaluated, so a require brings its macros to the forms after
; it. In a module (NAMED 1) a failure names the form it came from.
(fn eval-program ((forms (list value)) (depth s32) (named s32)) value
  (let (declared (declare-macros forms named))
    (if (failed? declared) declared (eval-forms forms 0 depth named (nil)))))
(fn eval-forms ((forms (list value)) (index s32) (depth s32) (named s32) (last value)) value
  (if (i32.ge_s index (list-len forms)) last
    (let (form (list-get forms index))
      (if (macro-declaration? (form-head form))
        (begin (redeclare-macro form) (eval-forms forms (i32.add index 1) depth named last))
        (let (expanded (expand-top-form form))
          (let (v (if (failed? expanded) expanded (eval expanded (list-new binding) depth 1)))
            (if (failed? v) (begin (global.set $failure-form index) (if named (failure-in form v) v))
              (eval-forms forms (i32.add index 1) depth named v))))))))
(fn failure-in ((form value) (v value)) value
  (failure (string-append "in " (string-append (form-summary form) (string-append ": " (failure-message v))))))

; Why the module just evaluated can't stand, or nil.
(fn module-problem ((name string)) value
  (let (problem (module-macros-problem name (global.get $session-macros) 0))
    (if (failed? problem) problem (module-contracts-problem name))))
(fn module-macros-problem ((module-name string) (macros (list binding)) (index s32)) value
  (if (i32.ge_s index (list-len macros)) (nil)
    (let (name (binding.name (list-get macros index)))
      (if (i32.eq (unbound-in? name (global.get $bindings)) 0)
        (failure (string-append "module " (string-append module-name (string-append " has " (string-append name " as both a macro and a define")))))
        (if (i32.ge_s (find-contract module-name name) 0) (macro-contract-problem name)
          (if (if (name-member? (global.get $current-exports) 0 name) (defmacro? (binding.item (list-get macros index))) 0)
            (provide-defmacro-problem name)
            (module-macros-problem module-name macros (i32.add index 1))))))))
(fn macro-contract-problem ((name string)) value
  (failure (string-append "contract-out: " (string-append name " is a macro, which can't have a contract; provide it by name"))))
; A defmacro's template is only names, so in another module they would be the importer's.
(fn provide-defmacro-problem ((name string)) value
  (failure (string-append "can't provide " (string-append name ": a defmacro's names are looked up where it is used, so write it with define-syntax and syntax-rules"))))

; A short picture of a source form for an error: the head and the atoms after it,
; up to three items, then "..." for the rest: (define web-connection ...). A
; (define (name param ...) ...) shows its name too: (define (web-connection ...) ...).
(fn form-summary ((form value)) string
  (value-case form
    ((sequence items)
      (let (header (if (i32.ge_s (list-len items) 2) (items-of (list-get items 1)) (list-new value)))
        (if (i32.and (string=? (symbol-name (list-get items 0)) "define") (i32.gt_s (list-len header) 0))
          (string-append "(define " (string-append (summary-items header 0 "(") " ...)"))
          (summary-items items 0 "("))))
    (else (show-syntax form))))
(fn summary-items ((items (list value)) (index s32) (out string)) string
  (if (i32.ge_s index (list-len items)) (string-append out ")")
    (let (sep (if (i32.eq index 0) "" " "))
      (if (i32.or (i32.ge_s index 3) (sequence? (list-get items index)))
        (string-append out (string-append sep "...)"))
        (summary-items items (i32.add index 1) (string-append out (string-append sep (show-syntax (list-get items index)))))))))
(fn show-syntax ((v value)) string
  (value-case v
    ((integer-literal n) (let (q (quote-value v)) (if (failed? q) (show-wide n) (show q))))
    (else (show v))))

; (provide name...) records names on the current module's export set.
(fn add-exports ((items (list value)) (index s32)) value
  (if (i32.ge_s index (list-len items)) (nil)
    (if (contract-out? (list-get items index))
      (let (r (add-contracts (items-of (list-get items index)) 1))
        (if (failed? r) r (add-exports items (i32.add index 1))))
    (if (symbol? (list-get items index))
      (let (name (symbol-name (list-get items index)))
        (if (defmacro? (macro-named name (global.get $session-macros))) (provide-defmacro-problem name)
          (begin
            (global.set $current-exports
              (if (name-member? (global.get $current-exports) 0 name) (global.get $current-exports)
                (list-push (global.get $current-exports) name)))
            (add-exports items (i32.add index 1)))))
      (failure "provide expects symbols or (contract-out ...)")))))

; Providing a record provides its accessors: NAME bound to a record's constructor brings the
; NAME.field names the module has, declared or required with it. Done at the module's end,
; as a provide usually comes before the record.
(fn provide-accessors ((exports (list string)) (index s32)) s32
  (if (i32.ge_s index (list-len exports)) 0
    (let (name (list-get exports index))
      (begin
        (value-case (lookup-local name (global.get $bindings) (i32.sub (list-len (global.get $bindings)) 1))
          ((constructor type-name id case-name types)
            (let (t (list-get (global.get $types) id))
              (if (named-type.variant? t) 0 (provide-fields name (named-type.schema t) 0))))
          (else 0))
        (provide-accessors exports (i32.add index 1))))))
(fn provide-fields ((name string) (fields (list value)) (index s32)) s32
  (if (i32.ge_s index (list-len fields)) 0
    (let (accessor (string-append name (string-append "." (field-name (list-get fields index)))))
      (begin
        (if (i32.or (unbound-in? accessor (global.get $bindings)) (name-member? (global.get $current-exports) 0 accessor)) 0
          (begin (global.set $current-exports (list-push (global.get $current-exports) accessor)) 0))
        (provide-fields name fields (i32.add index 1))))))

(fn eval-provide ((items (list value)) (top s32)) value
  (if (i32.eq top 0) (failure "provide is only supported at top level")
    (add-exports items 1)))

; Read source text from an explicit path through the actor's FILESYSTEM capability
; (theater:simple/filesystem read-file). Loading thus inherits the actor's sandbox:
; deny the capability and this read fails, so the actor cannot load new code from
; disk — the same boundary as any other file access. Returns a (text …) value or a
; failure. read-file yields (result (list u8) filesystem-error); on ok we decode the
; bytes to a string, on err we report the path as unreadable.
(fn read-source-from-path ((path string)) value
  (let (res (unmarshal (raw-invoke "theater:simple/filesystem" "read-file" (marshal (text path)))))
    (value-case res
      ((compound ty case-name fields)
        (if (string=? case-name "ok")
          (if (i32.ge_s (list-len fields) 1)
            (apply-bytes-to-string (list-push (list-new value) (list-get fields 0)))
            (failure (string-append "empty source: " path)))
          (failure (string-append "cannot read source: " path))))
      (else (failure (string-append "cannot read source: " path))))))

; Read source text from a URL through the actor's HTTP-CLIENT capability
; (theater:simple/http-client request). Same boundary story as the filesystem: deny
; the capability and the fetch fails, so the actor cannot pull remote code. GET the
; url; request yields (result http-response string); on ok, the http-response's body
; (option (list u8), field index 2) is decoded to a string. There is no cache — the
; module lives in memory once loaded (load-once), so this is a one-time read.
(fn http-response-body ((resp value) (url string)) value
  (value-case resp
    ((aggregate name id case-name fields)
      (if (i32.ge_s (list-len fields) 3)
        (value-case (list-get fields 2)
          ((compound oty ocase ofields)
            (if (i32.and (string=? ocase "some") (i32.ge_s (list-len ofields) 1))
              (apply-bytes-to-string (list-push (list-new value) (list-get ofields 0)))
              (failure (string-append "empty response body: " url))))
          (else (failure (string-append "unexpected response body: " url))))
        (failure (string-append "unexpected response: " url))))
    (else (failure (string-append "unexpected response: " url)))))
(fn read-source-from-url ((url string)) value
  (let (res (unmarshal (raw-invoke "theater:simple/http-client" "request" (http-request-blob "GET" url))))
    (value-case res
      ((compound ty case-name fields)
        (if (i32.and (string=? case-name "ok") (i32.ge_s (list-len fields) 1))
          (http-response-body (list-get fields 0) url)
          (failure (string-append "cannot fetch source: " url))))
      (else (failure (string-append "cannot fetch source: " url))))))

; The source locator's form selects the capability: an http(s) URL fetches over the
; network, anything else is a filesystem path. (No resolver — the locator is explicit.)
(fn char-at ((s string) (i s32)) s32
  (if (i32.lt_s i (string-len s)) (string-ref s i) -1))
(fn url-source? ((s string)) s32
  (i32.and (i32.eq (char-at s 0) 104)
    (i32.and (i32.eq (char-at s 1) 116)
      (i32.and (i32.eq (char-at s 2) 116) (i32.eq (char-at s 3) 112)))))
; A path the filesystem cannot give (absent, or the capability denied) falls back
; to the daemon's source bundle, which is how std/* reaches every session whatever
; its filesystem root. Disk comes first, so a file at the same path shadows the
; bundled one. If the bundle has no such path either, report the filesystem error.
; A typed import decodes its result with no check that the call worked, so a path
; the host can't decode must not reach it.
(fn read-source-from-bundle ((path string) (not-found value)) value
  (if (utf8-valid? path)
    (match (resolve-path "" path)
      ((err message) not-found)
      ((ok canonical)
        (match (read-source canonical)
          ((err message) not-found)
          ((ok source) (text source)))))
    not-found))
; A relative source, "./NAME" or "../NAME", names a file next to the module that requires
; it, so a library's modules can require one another wherever the library sits under the
; root (or at a URL). It joins onto the requiring source's directory, the root at top
; level, and is normalized before it is read: "." and empty parts drop, ".." takes off
; the part before it, and a ".." with nothing left to take off is refused, so a relative
; require never climbs above its root (or above a URL's host). The read itself still
; goes through the filesystem capability, which applies the root and refuses a symlink
; out of it. Any other source is used as written.
(fn has-prefix? ((s string) (p string)) s32
  (if (i32.lt_s (string-len s) (string-len p)) 0 (string=? (substring s 0 (string-len p)) p)))
(fn relative-source? ((s string)) s32
  (i32.or (has-prefix? s "./") (has-prefix? s "../")))
(fn path-parts ((s string) (i s32) (start s32) (out (list string))) (list string)
  (if (i32.ge_s i (string-len s)) (list-push out (substring s start i))
    (if (i32.eq (string-ref s i) 47) (path-parts s (i32.add i 1) (i32.add i 1) (list-push out (substring s start i)))
      (path-parts s (i32.add i 1) start out))))
(fn join-parts ((parts (list string)) (i s32) (out string)) string
  (if (i32.ge_s i (list-len parts)) out
    (join-parts parts (i32.add i 1) (if (i32.eq i 0) (list-get parts i) (string-append out (string-append "/" (list-get parts i)))))))
(fn fold-parts ((parts (list string)) (i s32) (out (list string)) (whole string)) value
  (if (i32.ge_s i (list-len parts))
    (if (i32.eq (list-len out) 0) (failure (string-append "require path names no file: " whole)) (text (join-parts out 0 "")))
    (let (p (list-get parts i))
      (if (i32.or (i32.eq (string-len p) 0) (string=? p "."))
        (fold-parts parts (i32.add i 1) out whole)
        (if (string=? p "..")
          (if (i32.eq (list-len out) 0) (failure (string-append "require path climbs above its root: " whole))
            (fold-parts parts (i32.add i 1) (list-prefix out (i32.sub (list-len out) 1) 0 (list-new string)) whole))
          (fold-parts parts (i32.add i 1) (list-push out p) whole))))))
(fn normalize-source ((joined string) (whole string)) value
  (fold-parts (path-parts joined 0 0 (list-new string)) 0 (list-new string) whole))
; everything up to and including the last "/", or "" if there is none
(fn source-dir ((s string) (i s32)) string
  (if (i32.lt_s i 0) ""
    (if (i32.eq (string-ref s i) 47) (substring s 0 (i32.add i 1)) (source-dir s (i32.sub i 1)))))
; the outermost URL source being evaluated, or "": a URL module's relative requires stay
; inside its directory, as a file's stay inside the root (lux: on a host like
; raw.githubusercontent.com a ".." could otherwise leave a commit-pinned library for
; another ref or repo)
(fn outermost-url ((stack (list string)) (i s32)) string
  (if (i32.ge_s i (list-len stack)) ""
    (if (url-source? (list-get stack i)) (list-get stack i) (outermost-url stack (i32.add i 1)))))
(fn resolve-source ((path string)) value
  (if (i32.eq (relative-source? path) 0) (text path)
    (let (base (if (i32.eq (list-len (global.get $source-stack)) 0) ""
                 (list-get (global.get $source-stack) (i32.sub (list-len (global.get $source-stack)) 1))))
      (let (joined (string-append (source-dir base (i32.sub (string-len base) 1)) path))
        (if (url-source? base)
          (let (outer (outermost-url (global.get $source-stack) 0))
            (let (root (source-dir outer (i32.sub (string-len outer) 1)))
              (value-case (normalize-source (substring joined (string-len root) (string-len joined)) path)
                ((text rest) (text (string-append root rest)))
                (else (normalize-source (substring joined (string-len root) (string-len joined)) path)))))
          (normalize-source joined path))))))

; A bundled package's sources (0290): an actor built with sources embedded in its
; wasm installs them here once, at init (embed, from its embedded-install). Such an
; actor reads ONLY these, never the disk, a URL or the daemon's bundle, so nothing
; outside the package can shadow one of its modules (lux). Paths are as require
; resolves them: relative to the package root, like "field/store.wisp".
; The lists exist only once the first source is embedded (a list global starts as
; no list at all), so everything tests the count.
(global $embedded-count s32 mut 0)
(global $embedded-paths (list string) mut 0)
(global $embedded-texts (list string) mut 0)
(fn embedded? () s32 (i32.gt_s (global.get $embedded-count) 0))
(fn embed ((path string) (source string)) s32
  (begin
    (if (i32.eq (global.get $embedded-count) 0)
      (begin
        (global.set $embedded-paths (list-new string))
        (global.set $embedded-texts (list-new string))
        0)
      0)
    (global.set $embedded-paths (list-push (global.get $embedded-paths) path))
    (global.set $embedded-texts (list-push (global.get $embedded-texts) source))
    (global.set $embedded-count (i32.add (global.get $embedded-count) 1))
    0))
(fn embedded-source-at ((path string) (i s32)) value
  (if (i32.ge_s i (global.get $embedded-count))
    (failure (string-append "source is not in this package: " path))
    (if (string=? path (list-get (global.get $embedded-paths) i))
      (text (list-get (global.get $embedded-texts) i))
      (embedded-source-at path (i32.add i 1)))))
(fn embedded-source ((path string)) value (embedded-source-at path 0))

(fn read-source-at ((source string)) value
  (if (embedded?) (embedded-source source)
    (if (url-source? source) (read-source-from-url source)
      (let (on-disk (read-source-from-path source))
        (if (failed? on-disk) (read-source-from-bundle source on-disk) on-disk)))))

; Load an explicit source as a module and evaluate its forms at top level. A
; well-formed file defines (module NAME ...), which registers NAME in $modules on
; completion.
(fn load-module-source ((path string)) value
  (begin
    (global.set $source-stack (list-push (global.get $source-stack) path))
    (let (result (load-module-source-at path))
      (begin
        (global.set $source-stack (list-prefix (global.get $source-stack) (i32.sub (list-len (global.get $source-stack)) 1) 0 (list-new string)))
        result))))
(fn load-module-source-at ((path string)) value
  (let (source (read-source-at path))
    (value-case source
      ((text text-source)
        (let (forms (expand-source text-source path 0))
          (value-case forms
            ((sequence items) (source-failure (eval-program items 0 0) path))
            (else forms))))
      (else source))))

; Ensure NAME is instantiated: a no-op if already loaded. Without an explicit source
; path (require with no source), an unloaded module is an error — nothing is resolved
; implicitly. With a path, load it (guarded against dependency cycles).
; A module this build compiled (compiled.wisp): registered with each provide bound to a
; call into its package, instead of reading its source.
(fn compiled-binds ((name string) (fns (list string)) (i s32) (env (list binding))) (list binding)
  (if (i32.ge_s i (list-len fns)) env
    (compiled-binds name fns (i32.add i 1)
      (list-push env (binding (list-get fns i)
        (builtin (string-append "pkg:" (string-append name (string-append "/" (list-get fns i))))))))))
(fn register-compiled-module ((name string) (fns (list string)) (path string)) value
  (begin
    (global.set $modules
      (list-push (global.get $modules)
        (module name (compiled-binds name fns 0 (list-new binding)) fns (list-new imported) path (list-new binding))))
    (let (declared (compiled-records name (compiled-module-records name) 1))
      (if (failed? declared) declared
        (compiled-records name (compiled-module-types name) 0)))))

; A compiled module's records (compiled.wisp), declared in its env as its source declares
; them, and (PROVIDED 1) provided with their accessors: a record its package answers is then
; a value of a type this interpreter knows (the caller builds it with this declaration's id).
; PROVIDED 0 declares a required module's record its contracts name, without providing it.
(fn compiled-records ((name string) (forms (list value)) (provided s32)) value
  (if (i32.eq (list-len forms) 0) (nil)
    (let (previous (global.get $current-module))
      (begin
        (switch-module name)
        (let (r (declare-compiled-records forms 0 provided))
          (begin (switch-module previous) r))))))
(fn declare-compiled-records ((forms (list value)) (i s32) (provided s32)) value
  (if (i32.ge_s i (list-len forms)) (nil)
    (let (items (items-of (list-get forms i)))
      (let (r (if provided (eval-record items 1) (declare-required-record items)))
        (if (failed? r) r
          (let (rname (symbol-name (list-get items 1)))
            (begin
              (if provided
                (begin
                  (global.set $current-exports
                    (record-export-names rname items 2 (list-push (global.get $current-exports) rname)))
                  (nil))
                (nil))
              (declare-compiled-records forms (i32.add i 1) provided))))))))
; A required module's record a compiled module's contracts name (PROVIDED 0): declared,
; unless a record of that name is already declared with the same fields (a module that
; required it interpreted, say), which its values then share. Different fields are refused:
; the package's values would be misread.
(fn declare-required-record ((items (list value))) value
  (let (name (symbol-name (list-get items 1)))
    (let (index (type-index name))
      (if (i32.lt_s index 0) (eval-record items 1)
        (let (checked (normalize-fields (declaration-tail items) 0 (list-new value) name 0))
          (if (failed? checked) checked
            (if (string=? (show (sequence (named-type.schema (list-get (global.get $types) index)))) (show checked))
              (nil)
              (failure (string-append "a compiled module's record " (string-append name " differs from the one declared here"))))))))))
(fn record-export-names ((rname string) (items (list value)) (i s32) (out (list string))) (list string)
  (if (i32.ge_s i (list-len items)) out
    (record-export-names rname items (i32.add i 1)
      (list-push out (string-append rname (string-append "." (field-name (list-get items i))))))))

(fn ensure-module-loaded ((name string) (path string)) value
  (if (string=? name (global.get $current-module)) (failure (string-append "module cannot require itself: " name))
    (if (module-loaded? name) (nil)
      (if (i32.gt_s (list-len (compiled-module-exports name)) 0)
        ; its top level runs now, at require, as an interpreted module's does when it loads
        ; (0330): a failing define fails the require, and effects happen here
        (let (started (compiled-module-start name))
          (if (failed? started)
            (failure (string-append "cannot load module " (string-append name (string-append ": " (failure-message started)))))
            (register-compiled-module name (compiled-module-exports name) path)))
      (if (i32.gt_s (string-len (compiled-module-embedded name)) 0)
        (failure (string-append "module " (string-append name (string-append " keeps its state inside the compiled package " (string-append (compiled-module-embedded name) ", which doesn't share it; loading it here would be a second copy")))))
      (if (i32.eq (string-len path) 0)
        (failure (string-append "module is not loaded; give its source like (require name \"path\"): " name))
        (if (name-member? (global.get $loading) 0 name) (failure (string-append "module dependency cycle: " name))
          (let (mark (load-mark-now))
            (begin
              (global.set $loading (list-push (global.get $loading) name))
              (let (loaded (load-module-source path))
                (begin
                  (global.set $loading (drop-name (global.get $loading) 0 name (list-new string)))
                  (let (problem (if (failed? loaded) loaded (loaded-module-problem name)))
                    (if (failed? problem)
                      (roll-back-load mark (failure (string-append "cannot load module " (string-append name (string-append ": " (failure-message problem))))))
                      (set-module-source name path))))))))))))))

; Why a load that evaluated cleanly still did not give a usable NAME, or nil.
(fn loaded-module-problem ((name string)) value
  (let (index (find-module (global.get $modules) (i32.sub (list-len (global.get $modules)) 1) name))
    (if (i32.lt_s index 0) (failure (string-append "source did not define module " name))
      (let (m (list-get (global.get $modules) index))
        (let (missing (undefined-export (module.env m) (module.macros m) (module.exports m) 0))
          (if (string-len missing)
            (failure (string-append "module " (string-append name (string-append " provides undefined name " missing))))
            (nil)))))))

(fn failure-message ((v value)) string
  (value-case v ((failure message) message) (else (show v))))

; A failed load leaves nothing behind, so a later require reads the file again
; and can declare the same names. The mark is taken before the load: the modules
; that existed then, and the sizes of the session-wide tables a module's forms add
; to (types, globals, traits, instances), and the macros of the module that asked for it.
; Rolling back drops every module
; registered since (the half-built one and any dependency it loaded) and shrinks
; the tables back. A type keeps its slot, because values carry its index as their
; id, but loses its name.
(record load-mark (modules (list string)) (types s32) (globals s32) (traits s32) (instances s32) (macros (list binding)))

(fn module-names ((modules (list module)) (index s32) (out (list string))) (list string)
  (if (i32.ge_s index (list-len modules)) out
    (module-names modules (i32.add index 1) (list-push out (module.name (list-get modules index))))))

(fn load-mark-now () load-mark
  (load-mark (module-names (global.get $modules) 0 (list-new string))
    (list-len (global.get $types)) (list-len (global.get $session-globals)) (list-len (global.get $traits))
    (list-len (global.get $instances)) (global.get $session-macros)))

(fn keep-modules ((modules (list module)) (index s32) (names (list string)) (out (list module))) (list module)
  (if (i32.ge_s index (list-len modules)) out
    (keep-modules modules (i32.add index 1) names
      (if (name-member? names 0 (module.name (list-get modules index))) (list-push out (list-get modules index)) out))))

(fn unname-types ((types (list named-type)) (index s32) (keep s32) (out (list named-type))) (list named-type)
  (if (i32.ge_s index (list-len types)) out
    (unname-types types (i32.add index 1) keep
      (list-push out
        (let (t (list-get types index))
          (if (i32.lt_s index keep) t (named-type "" (named-type.id t) (named-type.variant? t) (named-type.schema t))))))))

(fn list-prefix ((items (list T)) (n s32) (index s32) (out (list T))) (list T)
  (where T)
  (if (i32.ge_s index n) out
    (list-prefix items n (i32.add index 1) (list-push out (list-get items index)))))

(fn roll-back-load ((mark load-mark) (error value)) value
  (begin
    (global.set $modules (keep-modules (global.get $modules) 0 (load-mark.modules mark) (list-new module)))
    (if (i32.gt_s (list-len (global.get $types)) (load-mark.types mark))
      (begin (global.set $types (unname-types (global.get $types) 0 (load-mark.types mark) (list-new named-type))) 0) 0)
    (if (i32.gt_s (list-len (global.get $session-globals)) (load-mark.globals mark))
      (begin (global.set $session-globals (list-prefix (global.get $session-globals) (load-mark.globals mark) 0 (list-new global-binding))) 0) 0)
    (if (i32.gt_s (list-len (global.get $traits)) (load-mark.traits mark))
      (begin (global.set $traits (list-prefix (global.get $traits) (load-mark.traits mark) 0 (list-new trait-definition))) 0) 0)
    (if (i32.gt_s (list-len (global.get $instances)) (load-mark.instances mark))
      (begin (global.set $instances (list-prefix (global.get $instances) (load-mark.instances mark) 0 (list-new trait-implementation))) 0) 0)
    (global.set $session-macros (load-mark.macros mark))
    error))

; Remember where a just-loaded (suspended) module came from, for (reload NAME).
(fn set-module-source ((name string) (path string)) value
  (let (index (find-module (global.get $modules) (i32.sub (list-len (global.get $modules)) 1) name))
    (if (i32.lt_s index 0) (nil)
      (let (m (list-get (global.get $modules) index))
        (begin
          (global.set $modules
            (list-push (drop-module (global.get $modules) 0 name (list-new module))
              (module name (module.env m) (module.exports m) (module.imports m) path (module.macros m))))
          (nil))))))

; The index of the import bound as NAME, or -1.
(fn import-index ((imports (list imported)) (index s32) (name string)) s32
  (if (i32.lt_s index 0) -1
    (if (string=? name (imported.name (list-get imports index))) index
      (import-index imports (i32.sub index 1) name))))

; ---- What a require brings in ----------------------------------------------
; A require names an import set, and import sets nest:
;
;   NAME                       every name module NAME provides
;   (only-in SET name ...)     only those names of SET
;   (prefix-in PREFIX SET)     SET, each name with PREFIX in front
;
; so (prefix-in s/ (only-in str split)) brings in s/split alone. PREFIX is any symbol;
; it is used as written, separator included. An import set only chooses which provides
; are bound and as what; the module is loaded the same way, once, whatever the set.

; The module an import set takes from, as a symbol, or why it isn't an import set.
; Checks the whole set, so a malformed one is refused before anything loads.
(fn import-set-module ((spec value)) value
  (if (symbol? spec) spec
    (let (items (items-of spec))
      (let (head (form-head spec))
        (if (string=? head "only-in")
          (if (i32.lt_s (list-len items) 2) (failure "only-in expects (only-in MODULE name ...)")
            (if (all-symbols? items 2) (import-set-module (list-get items 1))
              (failure "only-in expects symbols after the module")))
          (if (string=? head "prefix-in")
            (if (i32.ne (list-len items) 3) (failure "prefix-in expects (prefix-in PREFIX MODULE)")
              (if (symbol? (list-get items 1)) (import-set-module (list-get items 2))
                (failure "prefix-in expects a symbol prefix")))
            (failure "require expects a module name, (only-in MODULE name ...) or (prefix-in PREFIX MODULE)")))))))
(fn all-symbols? ((items (list value)) (index s32)) s32
  (if (i32.ge_s index (list-len items)) 1
    (if (symbol? (list-get items index)) (all-symbols? items (i32.add index 1)) 0)))

; What a checked import set brings in from module SOURCE, which provides EXPORTS.
; MISSING is the first name an only-in asks for that isn't there, or "".
(record import-set (names (list imported)) (missing string))
; The ones among MACROS come in as macros.
(fn import-set-of ((spec value) (source string) (exports (list string)) (macros (list binding))) import-set
  (if (symbol? spec) (import-set (plain-imports exports 0 source macros (list-new imported)) "")
    (let (items (items-of spec))
      (if (string=? (form-head spec) "only-in")
        (let (inner (import-set-of (list-get items 1) source exports macros))
          (if (string-len (import-set.missing inner)) inner
            (only-imports (import-set.names inner) items 2 (list-new imported))))
        (let (inner (import-set-of (list-get items 2) source exports macros))
          (import-set
            (prefix-imports (symbol-name (list-get items 1)) (import-set.names inner) 0 (list-new imported))
            (import-set.missing inner)))))))
(fn plain-imports ((exports (list string)) (index s32) (source string) (macros (list binding)) (out (list imported))) (list imported)
  (if (i32.ge_s index (list-len exports)) out
    (plain-imports exports (i32.add index 1) source macros
      (list-push out (imported (list-get exports index) source (list-get exports index)
        (i32.eq (unbound-in? (list-get exports index) macros) 0))))))
(fn only-imports ((names (list imported)) (items (list value)) (index s32) (out (list imported))) import-set
  (if (i32.ge_s index (list-len items)) (import-set out "")
    (let (n (symbol-name (list-get items index)))
      (let (at (import-index names (i32.sub (list-len names) 1) n))
        (if (i32.lt_s at 0) (import-set out n)
          (only-imports names items (i32.add index 1) (list-push out (list-get names at))))))))
(fn prefix-imports ((prefix string) (names (list imported)) (index s32) (out (list imported))) (list imported)
  (if (i32.ge_s index (list-len names)) out
    (let (i (list-get names index))
      (prefix-imports prefix names (i32.add index 1)
        (list-push out (imported (string-append prefix (imported.name i)) (imported.source i) (imported.export i) (imported.macro? i)))))))

(fn same-import? ((a imported) (b imported)) s32
  (i32.and (string=? (imported.source a) (imported.source b)) (string=? (imported.export a) (imported.export b))))
(fn current-import ((name string)) s32
  (import-index (global.get $current-imports) (i32.sub (list-len (global.get $current-imports)) 1) name))

; Why the current module can't take in NAMES from an env, or nil: a name it already
; imports as something else, or one the module provides but doesn't define (or defines with
; defmacro: only a session, which has no end to check at, gets this far with one).
(fn imports-problem ((names (list imported)) (index s32) (env (list binding)) (macros (list binding))) value
  (if (i32.ge_s index (list-len names)) (nil)
    (let (i (list-get names index))
      (let (at (current-import (imported.name i)))
        (if (if (i32.lt_s at 0) 0 (i32.eq (same-import? (list-get (global.get $current-imports) at) i) 0))
          (import-conflict (list-get (global.get $current-imports) at) i)
          (if (if (imported.macro? i) 0 (unbound-in? (imported.export i) env))
            (failure (string-append "module " (string-append (imported.source i) (string-append " provides undefined name " (imported.export i)))))
            (if (if (imported.macro? i) (defmacro? (macro-named (imported.export i) macros)) 0) (provide-defmacro-problem (imported.export i))
              (imports-problem names (i32.add index 1) env macros))))))))
(fn import-conflict ((prior imported) (new imported)) value
  (let (source (imported.source new))
    (failure (string-append "conflicting import: " (string-append (imported.name new)
      (string-append " from " (string-append (imported.source prior)
        (string-append " and " (string-append source
          (string-append "; rename one side, like (require (prefix-in " (string-append source
            (string-append "/ " (string-append source ")), or take only some names with only-in")))))))))))))

; Bind checked imports into the current module, each wrapped if contracted. One already
; bound from the same provide is left as it is.
(fn bind-imports ((names (list imported)) (index s32) (env (list binding)) (macros (list binding))) value
  (if (i32.ge_s index (list-len names)) (nil)
    (let (i (list-get names index))
      (begin
        (if (i32.lt_s (current-import (imported.name i)) 0)
          (begin
            (if (imported.macro? i) (import-macro (imported.name i) (macro-named (imported.export i) macros))
              (begin (import-over-macro (imported.name i)) (publish (imported.name i) (import-value i env)) 0))
            (global.set $current-imports (list-push (global.get $current-imports) i))
            0)
          0)
        (bind-imports names (i32.add index 1) env macros)))))
; In the session the last of a require, a define and a macro declaration to name NAME has
; it. In a module, a macro and another kind of thing under one name stay side by side here,
; and module-problem refuses them at its end.
(fn import-macro ((name string) (definition value)) s32
  (begin
    (if (string=? (global.get $current-module) "main")
      (begin (global.set $bindings (drop-binding (global.get $bindings) 0 name (list-new binding))) 0) 0)
    (global.set $session-macros (upsert-binding (global.get $session-macros) name definition))
    0))
(fn import-over-macro ((name string)) s32
  (if (string=? (global.get $current-module) "main") (drop-macro name) 0))
(fn drop-macro ((name string)) s32
  (if (unbound-in? name (global.get $session-macros)) 0
    (begin (global.set $session-macros (drop-binding (global.get $session-macros) 0 name (list-new binding))) 0)))
; The import of a macro as NAME in the current module, or -1; and forgetting it, so that
; what the module itself gives the name stays when the macro's module reloads.
(fn macro-import ((name string)) s32
  (let (at (current-import name))
    (if (i32.lt_s at 0) -1
      (if (imported.macro? (list-get (global.get $current-imports) at)) at -1))))
(fn forget-macro-import ((name string)) s32
  (let (at (macro-import name))
    (if (i32.lt_s at 0) 0
      (begin (global.set $current-imports (drop-at (global.get $current-imports) at 0 (list-new imported))) 1))))
; A session's define shadows a macro it required.
(fn shadow-imported-macro ((name string)) s32
  (if (string=? (global.get $current-module) "main")
    (if (forget-macro-import name) (drop-macro name) 0) 0))
(fn import-value ((i imported) (env (list binding))) value
  (contract-wrap (imported.source i) (imported.export i) (lookup-local (imported.export i) env (i32.sub (list-len env) 1))))

; Bind what SPEC takes from loaded module NAME into the current module: all of it, or
; on a failure none of it, so a clash can be put right by requiring again.
(fn import-exports ((spec value) (name string)) value
  (let (index (find-module (global.get $modules) (i32.sub (list-len (global.get $modules)) 1) name))
    (if (i32.lt_s index 0) (failure (string-append "required source did not define module " name))
      (let (m (list-get (global.get $modules) index))
        (let (set (import-set-of spec name (module.exports m) (module.macros m)))
          (if (string-len (import-set.missing set))
            (failure (string-append "only-in: module " (string-append name (string-append " does not provide " (import-set.missing set)))))
            (let (problem (imports-problem (import-set.names set) 0 (module.env m) (module.macros m)))
              (if (failed? problem) problem
                (bind-imports (import-set.names set) 0 (module.env m) (module.macros m))))))))))

; Resolve the module SPEC takes from (loading it from the explicit PATH if it is not
; already loaded), then bind what SPEC names into the current module.
(fn require-named ((spec value) (path string)) value
  (let (source (import-set-module spec))
    (if (failed? source) source
      (let (name (symbol-name source))
        (value-case (resolve-source path)
          ((text resolved)
            (let (loaded (ensure-module-loaded name resolved))
              (if (failed? loaded) loaded (import-exports spec name))))
          (else (resolve-source path)))))))

; (require NAME "source") loads NAME from the explicit source (once) and binds its
; provides. (require NAME) with no source reuses an already-loaded NAME; nothing is
; resolved implicitly by name. The source is read through the actor's capabilities.
; NAME may be an import set (above): (require (prefix-in s/ str) "std/str.wisp").
(fn eval-require ((items (list value)) (top s32)) value
  (if (i32.eq top 0) (failure "require is only supported at top level")
    (if (i32.eq (list-len items) 2)
      (require-named (list-get items 1) "")
      (if (i32.eq (list-len items) 3)
        (value-case (list-get items 2)
          ((text path) (require-named (list-get items 1) path))
          (else (failure "require source must be a string path")))
        (failure "require expects (require name) or (require name \"source\")")))))

; (reload NAME) re-reads an already-loaded module from the source it was loaded
; from, evaluates it into a fresh env that replaces the old one (so definitions
; removed from the file disappear), then rebinds the copies that EVERY importer in
; the session holds. Shallow: NAME's own requires are already loaded, so they are
; reused, not re-read. If the new source fails (read, eval, no module, a provided
; but undefined name) the old module stays registered and no importer is touched.
; Returns the names importers lost because the new version no longer provides them.
; A value copied by hand (`(define f imported-f)`) is not an import and keeps the
; old version (a copied closure keeps its old body, though top-level names in it
; still resolve in NAME's current env). Likewise a macro: importers expand with the new one
; from now on, and code already expanded keeps the old expansion.
(fn eval-reload ((items (list value)) (top s32)) value
  (if (i32.eq top 0) (failure "reload is only supported at top level")
    (if (i32.ne (list-len items) 2) (failure "reload expects (reload name)")
      (if (symbol? (list-get items 1))
        (reload-named (symbol-name (list-get items 1)))
        (failure "reload expects a symbol module name")))))

(fn reload-named ((name string)) value
  (if (string=? name (global.get $current-module)) (failure (string-append "module cannot reload itself: " name))
    (if (name-member? (global.get $loading) 0 name) (failure (string-append "module dependency cycle: " name))
      (let (index (find-module (global.get $modules) (i32.sub (list-len (global.get $modules)) 1) name))
        (if (i32.lt_s index 0) (failure (string-append "module is not loaded: " name))
          (let (old (list-get (global.get $modules) index))
            (if (i32.eq (string-len (module.source old)) 0)
              (failure (string-append "module has no source to reload (it was defined in-session): " name))
              (begin
                ; Unregister NAME so its (module NAME ...) form starts from an empty env.
                (global.set $modules (drop-module (global.get $modules) 0 name (list-new module)))
                (let (saved (begin-redeclaring name))
                  (let (saved-contracts (global.get $contracts))
                  (begin
                    (global.set $loading (list-push (global.get $loading) name))
                    (let (loaded (load-module-source (module.source old)))
                      (begin
                        (global.set $loading (drop-name (global.get $loading) 0 name (list-new string)))
                        (let (retired (global.get $redeclarable))
                          (let (problem (if (failed? loaded) loaded (retire-problem retired 0)))
                            (let (result (if (failed? problem) problem (install-reloaded name old)))
                              (if (failed? result)
                                (begin (restore-declarations saved) (global.set $contracts saved-contracts) (restore-module name old result))
                                (begin (end-redeclaring) (retire-declarations retired 0) result))))))))))))))))))

; The new source evaluated cleanly; check it defined NAME with every provided name
; bound, then commit: keep the old source path and refresh the importers.
(fn install-reloaded ((name string) (old module)) value
  (let (found (find-module (global.get $modules) (i32.sub (list-len (global.get $modules)) 1) name))
    (if (i32.lt_s found 0) (restore-module name old (failure (string-append "source did not define module " name)))
      (let (fresh (list-get (global.get $modules) found))
        (let (missing (undefined-export (module.env fresh) (module.macros fresh) (module.exports fresh) 0))
          (if (string-len missing)
            (restore-module name old
              (failure (string-append "module " (string-append name (string-append " provides undefined name " missing)))))
            (begin
              (set-module-source name (module.source old))
              (rebind-importers name fresh ""))))))))

; Put the old module back, discarding whatever the failed reload registered.
(fn restore-module ((name string) (old module) (error value)) value
  (begin
    (global.set $modules (list-push (drop-module (global.get $modules) 0 name (list-new module)) old))
    error))

; The first provided name that neither the env nor the macros define, or "".
(fn undefined-export ((env (list binding)) (macros (list binding)) (exports (list string)) (index s32)) string
  (if (i32.ge_s index (list-len exports)) ""
    (if (i32.and (unbound-in? (list-get exports index) env) (unbound-in? (list-get exports index) macros)) (list-get exports index)
      (undefined-export env macros exports (i32.add index 1)))))

(fn drop-binding ((env (list binding)) (index s32) (name string) (out (list binding))) (list binding)
  (if (i32.ge_s index (list-len env)) out
    (drop-binding env (i32.add index 1) name
      (if (string=? name (binding.name (list-get env index))) out
        (list-push out (list-get env index))))))

; One importer's env/macros/imports after a reload, plus the names dropped so far.
(record rebound (env (list binding)) (macros (list binding)) (imports (list imported)) (dropped (list string)))

; ONLY selects one export for an interactive edit. Reload passes "" for all.
; Walk one importer's imports. An import from SOURCE-NAME that the new version FRESH
; still provides is overwritten, under the name it was imported as, with the new value or
; macro (the overwrite path require's idempotent skip lacks); one it no longer provides is
; unbound and reported. Imports from other modules pass through. drop-binding copies, so
; the importer's original lists are never mutated.
(fn rebind-imports ((source-name string) (fresh module) (only string) (imports (list imported)) (index s32) (acc rebound)) rebound
  (if (i32.ge_s index (list-len imports)) acc
    (let (entry (list-get imports index))
      (rebind-imports source-name fresh only imports (i32.add index 1)
        (if (i32.or (i32.eq (string=? source-name (imported.source entry)) 0)
              (if (string-len only) (i32.eq (string=? only (imported.export entry)) 0) 0))
          (rebound (rebound.env acc) (rebound.macros acc) (list-push (rebound.imports acc) entry) (rebound.dropped acc))
          (let (n (imported.name entry))
            (let (env (if (imported.macro? entry) (rebound.env acc) (drop-binding (rebound.env acc) 0 n (list-new binding))))
              (let (macros (if (imported.macro? entry) (drop-binding (rebound.macros acc) 0 n (list-new binding)) (rebound.macros acc)))
                (if (name-member? (module.exports fresh) 0 (imported.export entry))
                  (rebind-import entry fresh (rebound env macros (rebound.imports acc) (rebound.dropped acc)))
                  (rebound env macros (rebound.imports acc)
                    (if (name-member? (rebound.dropped acc) 0 n) (rebound.dropped acc)
                      (list-push (rebound.dropped acc) n))))))))))))
; The new version may have turned a function into a macro, or back.
(fn rebind-import ((entry imported) (fresh module) (acc rebound)) rebound
  (let (n (imported.name entry))
    (let (definition (macro-named (imported.export entry) (module.macros fresh)))
      (let (macro? (i32.eq (failed? definition) 0))
        (rebound
          (if macro? (rebound.env acc) (list-push (rebound.env acc) (binding n (import-value entry (module.env fresh)))))
          (if macro? (list-push (rebound.macros acc) (binding n definition)) (rebound.macros acc))
          (list-push (rebound.imports acc) (imported n (imported.source entry) (imported.export entry) macro?))
          (rebound.dropped acc))))))

; Refresh every suspended module in the registry; returns the dropped names.
(fn rebind-modules ((mods (list module)) (index s32) (source-name string) (fresh module) (only string) (out (list module)) (dropped (list string))) (list string)
  (if (i32.ge_s index (list-len mods))
    (begin (global.set $modules out) dropped)
    (let (m (list-get mods index))
      (let (r (rebind-imports source-name fresh only (module.imports m) 0 (rebound (module.env m) (module.macros m) (list-new imported) dropped)))
        (rebind-modules mods (i32.add index 1) source-name fresh only
          (list-push out (module (module.name m) (rebound.env r) (module.exports m) (rebound.imports r) (module.source m) (rebound.macros r)))
          (rebound.dropped r))))))

(fn name-symbols ((names (list string)) (index s32) (out (list value))) value
  (if (i32.ge_s index (list-len names)) (sequence out)
    (name-symbols names (i32.add index 1) (list-push out (symbol (list-get names index))))))

; Refresh the suspended modules, then the current one (which lives in the globals).
(fn rebind-importers ((name string) (fresh module) (only string)) value
  (let (dropped (rebind-modules (global.get $modules) 0 name fresh only (list-new module) (list-new string)))
    (let (r (rebind-imports name fresh only (global.get $current-imports) 0 (rebound (global.get $bindings) (global.get $session-macros) (list-new imported) dropped)))
      (begin
        (global.set $bindings (rebound.env r))
        (global.set $session-macros (rebound.macros r))
        (global.set $current-imports (rebound.imports r))
        (name-symbols (rebound.dropped r) 0 (list-new value))))))

; ---- Declarations and reload ----------------------------------------------
; Types, globals, traits and instances live in session-wide tables, not in a
; module's env, so a fresh env does not clear them. $declared-by records which
; module made each declaration, keyed "type NAME", "global $NAME", "trait NAME"
; or "instance TRAIT (TYPES)". During (reload M), $reloading is M and
; $redeclarable holds the keys M declared before that its new source has not yet
; declared again: only those may be declared a second time (once each), and only
; by M. What is left at the end was removed from the source and is retired.
; Design: docs/proposals/RELOAD-DECLARATIONS.md.
(global $declared-by (list binding) mut 0)
(global $reloading string mut 0)
(global $redeclarable (list string) mut 0)

(fn type-key ((name string)) string (string-append "type " name))
(fn global-key ((name string)) string (string-append "global " name))
(fn trait-key ((name string)) string (string-append "trait " name))
(fn instance-key ((trait string) (types (list value))) string
  (string-append "instance " (string-append trait (string-append " " (show (sequence types))))))

(fn declared! ((key string)) s32
  (begin
    (global.set $declared-by (upsert-binding (global.get $declared-by) key (symbol (global.get $current-module))))
    0))

; The module that declared KEY, or "".
(fn declarer ((key string)) string
  (let (owner (lookup-local key (global.get $declared-by) (i32.sub (list-len (global.get $declared-by)) 1)))
    (if (failed? owner) "" (symbol-name owner))))

; KEY may be declared again: M is being reloaded, M is evaluating, and M
; declared KEY before and has not declared it again in this reload.
(fn redeclarable? ((key string)) s32
  (if (string=? (global.get $reloading) (global.get $current-module))
    (name-member? (global.get $redeclarable) 0 key) 0))

(fn redeclared! ((key string)) s32
  (begin
    (global.set $redeclarable (drop-name (global.get $redeclarable) 0 key (list-new string)))
    (declared! key)))

(fn replace-at ((items (list T)) (target s32) (v T) (index s32) (out (list T))) (list T)
  (where T)
  (if (i32.ge_s index (list-len items)) out
    (replace-at items target v (i32.add index 1)
      (list-push out (if (i32.eq index target) v (list-get items index))))))

(fn drop-at ((items (list T)) (target s32) (index s32) (out (list T))) (list T)
  (where T)
  (if (i32.ge_s index (list-len items)) out
    (drop-at items target (i32.add index 1)
      (if (i32.eq index target) out (list-push out (list-get items index))))))

; Declare a record or variant: a new entry, unless this replaces M's own
; declaration and is identical to it (same kind, and the same field or case
; names and types in order). Then the old id is kept, so values made before the
; reload stay valid. A changed type gets a new id; the name resolves to it, and
; old values keep their old entry (they print and match, but fail the new
; type's checks). Returns the id.
(fn declare-type ((name string) (variant s32) (schema (list value))) s32
  (let (key (type-key name))
    (let (old (type-index name))
      (let (same (if (i32.and (redeclarable? key) (i32.ge_s old 0))
                   (let (t (list-get (global.get $types) old))
                     (i32.and (i32.eq (named-type.variant? t) variant)
                       (string=? (show (sequence (named-type.schema t))) (show (sequence schema)))))
                   0))
        (begin
          (if (redeclarable? key) (redeclared! key) (declared! key))
          (if same old
            (let (id (list-len (global.get $types)))
              (begin
                (global.set $types (list-push (global.get $types) (named-type name id variant schema)))
                id))))))))

; Whether NAME is taken for a new type declaration.
(fn type-name-taken? ((name string)) s32
  (if (redeclarable? (type-key name)) 0 (known-type? (symbol name) "")))

; Declare a global. Replacing M's own mutable global of the same type keeps its
; current value, so a reload does not reset the module's state; any other
; replacement (a const, or a changed type or mutability) takes the new initializer.
(fn declare-session-global ((entry global-binding)) value
  (let (name (global-binding.name entry))
    (let (index (global-index name))
      (if (i32.and (redeclarable? (global-key name)) (i32.ge_s index 0))
        (let (old (list-get (global.get $session-globals) index))
          (begin
            (redeclared! (global-key name))
            (if (i32.and (i32.and (global-binding.mutable old) (global-binding.mutable entry))
                  (string=? (show (global-binding.type old)) (show (global-binding.type entry))))
              (nil)
              (begin
                (global.set $session-globals (replace-at (global.get $session-globals) index entry 0 (list-new global-binding)))
                (nil)))))
        (begin
          (declared! (global-key name))
          (global.set $session-globals (list-push (global.get $session-globals) entry))
          (nil))))))

(fn global-name-taken? ((name string)) s32
  (if (redeclarable? (global-key name)) 0 (i32.ge_s (global-index name) 0)))

; The index of the trait that a declaration of NAME replaces, or -1.
(fn replaced-trait ((name string)) s32
  (if (redeclarable? (trait-key name)) (trait-index name) -1))

(fn trait-name-taken? ((name string)) s32
  (if (redeclarable? (trait-key name)) 0 (i32.ge_s (trait-index name) 0)))

; The first instance of trait NAME, or -1. During a reload M's own instances
; are already removed, so this finds only other modules' instances.
(fn instance-of ((name string) (index s32)) s32
  (if (i32.ge_s index (list-len (global.get $instances))) -1
    (if (string=? name (trait-implementation.name (list-get (global.get $instances) index))) index
      (instance-of name (i32.add index 1)))))

(fn instance-owner ((index s32)) string
  (let (entry (list-get (global.get $instances) index))
    (declarer (instance-key (trait-implementation.name entry) (trait-implementation.types entry)))))

; Declare a trait. Replacing M's own identical trait keeps it; a changed one
; replaces it in place, unless another module has an instance of it.
(fn declare-session-trait ((def trait-definition)) value
  (let (name (trait-definition.name def))
    (let (old (replaced-trait name))
      (if (i32.lt_s old 0)
        (begin
          (declared! (trait-key name))
          (global.set $traits (list-push (global.get $traits) def))
          (nil))
        (let (prev (list-get (global.get $traits) old))
          (if (i32.and (string=? (show (sequence (trait-definition.vars prev))) (show (sequence (trait-definition.vars def))))
                (string=? (show (sequence (trait-definition.methods prev))) (show (sequence (trait-definition.methods def)))))
            (begin (redeclared! (trait-key name)) (nil))
            (let (other (instance-of name 0))
              (if (i32.ge_s other 0)
                (failure (string-append "trait " (string-append name
                  (string-append " changed, but module " (string-append (instance-owner other) " has an instance of it")))))
                (begin
                  (redeclared! (trait-key name))
                  (global.set $traits (replace-at (global.get $traits) old def 0 (list-new trait-definition)))
                  (nil))))))))))

(fn declare-session-instance ((entry trait-implementation)) value
  (begin
    (declared! (instance-key (trait-implementation.name entry) (trait-implementation.types entry)))
    (global.set $instances (list-push (global.get $instances) entry))
    (nil)))

; The keys MODULE declared (instances aside).
(fn declared-keys ((owners (list binding)) (index s32) (module string) (out (list string))) (list string)
  (if (i32.ge_s index (list-len owners)) out
    (let (entry (list-get owners index))
      (declared-keys owners (i32.add index 1) module
        (if (i32.and (string=? module (symbol-name (binding.item entry)))
              (i32.eq (string-prefix? (binding.name entry) "instance ") 0))
          (list-push out (binding.name entry)) out)))))

(fn other-instances ((items (list trait-implementation)) (index s32) (module string) (out (list trait-implementation))) (list trait-implementation)
  (if (i32.ge_s index (list-len items)) out
    (let (entry (list-get items index))
      (other-instances items (i32.add index 1) module
        (if (string=? module (declarer (instance-key (trait-implementation.name entry) (trait-implementation.types entry)))) out
          (list-push out entry))))))

; What a reload must restore if it fails.
(record reload-snapshot (modules (list string)) (types (list named-type)) (globals (list global-binding))
  (traits (list trait-definition)) (instances (list trait-implementation)) (owners (list binding)))

; Start reloading NAME: snapshot the tables, open NAME's own declarations for
; replacement, and remove NAME's instances (its new source declares them again).
(fn begin-redeclaring ((name string)) reload-snapshot
  (let (saved (reload-snapshot (module-names (global.get $modules) 0 (list-new string))
                (global.get $types) (global.get $session-globals) (global.get $traits)
                (global.get $instances) (global.get $declared-by)))
    (begin
      (global.set $reloading name)
      (global.set $redeclarable (declared-keys (global.get $declared-by) 0 name (list-new string)))
      (global.set $instances (other-instances (global.get $instances) 0 name (list-new trait-implementation)))
      saved)))

(fn end-redeclaring () s32
  (begin (global.set $reloading "") (global.set $redeclarable (list-new string)) 0))

; Restore the snapshot. A type made since keeps its slot (values may carry its
; id) but loses its name, as a failed require does.
(fn restore-declarations ((saved reload-snapshot)) s32
  (begin
    (global.set $modules (keep-modules (global.get $modules) 0 (reload-snapshot.modules saved) (list-new module)))
    (global.set $types (restore-types (reload-snapshot.types saved) (global.get $types) (list-len (reload-snapshot.types saved))))
    (global.set $session-globals (reload-snapshot.globals saved))
    (global.set $traits (reload-snapshot.traits saved))
    (global.set $instances (reload-snapshot.instances saved))
    (global.set $declared-by (reload-snapshot.owners saved))
    (end-redeclaring)))

(fn restore-types ((saved (list named-type)) (now (list named-type)) (index s32)) (list named-type)
  (if (i32.ge_s index (list-len now)) saved
    (let (t (list-get now index))
      (restore-types (list-push saved (named-type "" (named-type.id t) (named-type.variant? t) (named-type.schema t))) now (i32.add index 1)))))

; Why the declarations left in $redeclarable cannot be retired, or nil: a trait
; that another module has an instance of.
(fn retire-problem ((keys (list string)) (index s32)) value
  (if (i32.ge_s index (list-len keys)) (nil)
    (let (key (list-get keys index))
      (if (string-prefix? key "trait ")
        (let (name (substring key 6 (string-len key)))
          (let (other (instance-of name 0))
            (if (i32.ge_s other 0)
              (failure (string-append "trait " (string-append name
                (string-append " was removed, but module " (string-append (instance-owner other) " has an instance of it")))))
              (retire-problem keys (i32.add index 1)))))
        (retire-problem keys (i32.add index 1))))))

; Retire what the new source no longer declares: the name is free again. A
; type keeps its slot for old values.
(fn retire-declarations ((keys (list string)) (index s32)) s32
  (if (i32.ge_s index (list-len keys)) 0
    (let (key (list-get keys index))
      (begin
        (global.set $declared-by (drop-binding (global.get $declared-by) 0 key (list-new binding)))
        (if (string-prefix? key "type ")
          (let (at (type-index (substring key 5 (string-len key))))
            (if (i32.ge_s at 0)
              (let (t (list-get (global.get $types) at))
                (begin
                  (global.set $types (replace-at (global.get $types) at
                    (named-type "" (named-type.id t) (named-type.variant? t) (named-type.schema t)) 0 (list-new named-type)))
                  0))
              0))
          (if (string-prefix? key "global ")
            (let (at (global-index (substring key 7 (string-len key))))
              (if (i32.ge_s at 0)
                (begin (global.set $session-globals (drop-at (global.get $session-globals) at 0 (list-new global-binding))) 0)
                0))
            (if (string-prefix? key "trait ")
              (let (at (trait-index (substring key 6 (string-len key))))
                (if (i32.ge_s at 0)
                  (begin (global.set $traits (drop-at (global.get $traits) at 0 (list-new trait-definition))) 0)
                  0))
              0)))
        (retire-declarations keys (i32.add index 1))))))

; Experiment: (in-module NAME (define ...)) replaces one existing binding.
; Only the session can request an edit, never a module being loaded.
(fn eval-in-module ((items (list value)) (depth s32) (top s32)) value
  (if (i32.eq (i32.and top (string=? (global.get $current-module) "main")) 0)
    (failure "in-module is only supported at session top level")
    (if (i32.ne (list-len items) 3) (failure "in-module expects a module and one define")
      (let (name (symbol-name (list-get items 1)))
        (if (i32.eq (module-loaded? name) 0) (failure (string-append "expected a loaded module: " name))
          (if (list-len (compiled-module-exports name)) (failure "cannot edit a compiled module")
            (edit-module name (list-get items 2) depth)))))))

; Expand in the target's macro environment. Restore the session before
; returning an error or refreshing copies of the edited export.
(fn edit-module ((name string) (form value) (depth s32)) value
  (begin
    (switch-module name)
    (let (expanded (expand-top-form form))
      (let (result (if (failed? expanded) expanded (edit-definition expanded depth)))
        (begin
          (switch-module "main")
          (if (failed? result) result
            (let (index (find-module (global.get $modules) (i32.sub (list-len (global.get $modules)) 1) name))
              (rebind-importers name (list-get (global.get $modules) index) (symbol-name result)))))))))

(fn edit-definition ((form value) (depth s32)) value
  (let (items (items-of form))
    (if (i32.or (i32.lt_s (list-len items) 3) (i32.eq (string=? (form-head form) "define") 0))
      (failure "expected one define")
      (let (header (list-get items 1))
        (let (key (if (sequence? header) (form-head header) (binding-key header)))
          (if (i32.ge_s (current-import key) 0) (failure "edit the definition in its exporting module")
            (let (old (lookup-local key (global.get $bindings) (i32.sub (list-len (global.get $bindings)) 1)))
              (if (failed? old) (failure (string-append "no local definition: " key))
                (if (value-case old ((map-value m) 1) ((vector-value v) 1) (else 0))
                  (failure "replacing live maps and vectors needs an explicit reset")
                  (let (v (eval-define items (list-new binding) depth 1))
                    (if (failed? v) v (symbol key))))))))))))
