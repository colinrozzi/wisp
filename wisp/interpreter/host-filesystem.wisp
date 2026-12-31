; theater:simple/filesystem: its types, its imports with their typed signatures (so
; the interface hash is Theater's) and the fs-* verbs. The root a path is under is the
; handler's (config.toml [filesystem] root); these check only their arguments.
; Included by rpc.wisp, and by a compiled package that calls these (wisp-compiler).

; filesystem: read/write files and dirs. Named types like runtime; filesystem.exists
; collides with store.exists by bare name — the raw symbol is now interface-qualified
; so both coexist (this interface is the proof of that compiler change).
(variant filesystem-error
  (not-found string) (permission-denied string) (already-exists string)
  (not-a-directory string) (is-a-directory string) (invalid-path string) (io-error string))
(record dir-entry (name string) (is-dir bool))
(record file-metadata (size u64) (is-dir bool) (read-only bool))
(import theater:simple/filesystem read-file ((path string)) (result (list u8) filesystem-error))
(import theater:simple/filesystem exists ((path string)) (result bool filesystem-error))
(import theater:simple/filesystem list-dir ((path string)) (result (list dir-entry) filesystem-error))
(import theater:simple/filesystem metadata ((path string)) (result file-metadata filesystem-error))
(import theater:simple/filesystem write-file ((path string) (content (list u8))) (result unit filesystem-error))
(import theater:simple/filesystem append-file ((path string) (content (list u8))) (result unit filesystem-error))
(import theater:simple/filesystem delete-file ((path string)) (result unit filesystem-error))
(import theater:simple/filesystem create-dir ((path string)) (result unit filesystem-error))
(import theater:simple/filesystem remove-dir ((path string)) (result unit filesystem-error))
(import theater:simple/filesystem sync-file ((path string)) (result unit filesystem-error))
(import theater:simple/filesystem sync-dir ((path string)) (result unit filesystem-error))
(import theater:simple/filesystem rename ((from string) (to string)) (result unit filesystem-error))
(import theater:simple/filesystem write-file-durable ((path string) (content (list u8))) (result unit filesystem-error))
; Single-path verbs marshal the path bare; write/append send (path, list<u8>).
(fn apply-fs-read ((args (list value))) value
  (if (i32.ne (list-len args) 1) (failure "fs-read expects (fs-read path)")
    (if (string-arg? (list-get args 0)) (unmarshal (raw-invoke "theater:simple/filesystem" "read-file" (marshal (list-get args 0))))
      (failure "fs-read expects a string path"))))
; fs-read-text is fs-read with the bytes decoded: (ok "text") or the same (err ...).
; The file's bytes arrive as one string (unmarshal-text), never as a list.
(fn apply-fs-read-text ((args (list value))) value
  (if (i32.ne (list-len args) 1) (failure "fs-read-text expects (fs-read-text path)")
    (let (res (if (string-arg? (list-get args 0))
                (unmarshal-text (raw-invoke "theater:simple/filesystem" "read-file" (marshal (list-get args 0))))
                (failure "fs-read-text expects a string path")))
      (value-case res
        ((compound ty case-name fields)
          (if (i32.and (string=? case-name "ok") (i32.eq (list-len fields) 1))
            (let (decoded (value-case (list-get fields 0)
                            ((text s) (list-get fields 0))
                            (else (apply-bytes-to-string fields))))
              (if (failed? decoded) decoded
                (compound (result-type (symbol "string") (list-get (items-of ty) 2)) "ok"
                  (list-push (list-new value) decoded))))
            res))
        (else res)))))
(fn apply-fs-exists ((args (list value))) value
  (if (i32.ne (list-len args) 1) (failure "fs-exists expects (fs-exists path)")
    (if (string-arg? (list-get args 0)) (unmarshal (raw-invoke "theater:simple/filesystem" "exists" (marshal (list-get args 0))))
      (failure "fs-exists expects a string path"))))
(fn apply-fs-list ((args (list value))) value
  (if (i32.ne (list-len args) 1) (failure "fs-list expects (fs-list path)")
    (if (string-arg? (list-get args 0)) (unmarshal (raw-invoke "theater:simple/filesystem" "list-dir" (marshal (list-get args 0))))
      (failure "fs-list expects a string path"))))
(fn apply-fs-meta ((args (list value))) value
  (if (i32.ne (list-len args) 1) (failure "fs-meta expects (fs-meta path)")
    (if (string-arg? (list-get args 0)) (unmarshal (raw-invoke "theater:simple/filesystem" "metadata" (marshal (list-get args 0))))
      (failure "fs-meta expects a string path"))))
(fn apply-fs-delete ((args (list value))) value
  (if (i32.ne (list-len args) 1) (failure "fs-delete expects (fs-delete path)")
    (if (string-arg? (list-get args 0)) (unmarshal (raw-invoke "theater:simple/filesystem" "delete-file" (marshal (list-get args 0))))
      (failure "fs-delete expects a string path"))))
(fn apply-fs-mkdir ((args (list value))) value
  (if (i32.ne (list-len args) 1) (failure "fs-mkdir expects (fs-mkdir path)")
    (if (string-arg? (list-get args 0)) (unmarshal (raw-invoke "theater:simple/filesystem" "create-dir" (marshal (list-get args 0))))
      (failure "fs-mkdir expects a string path"))))
(fn apply-fs-rmdir ((args (list value))) value
  (if (i32.ne (list-len args) 1) (failure "fs-rmdir expects (fs-rmdir path)")
    (if (string-arg? (list-get args 0)) (unmarshal (raw-invoke "theater:simple/filesystem" "remove-dir" (marshal (list-get args 0))))
      (failure "fs-rmdir expects a string path"))))
(fn apply-fs-write ((args (list value))) value
  (if (i32.ne (list-len args) 2) (failure "fs-write expects (fs-write path content)")
    (if (i32.and (string-arg? (list-get args 0)) (string-arg? (list-get args 1)))
      (unmarshal (raw-invoke "theater:simple/filesystem" "write-file" (str-bytes-tuple (list-get args 0) (list-get args 1))))
      (failure "fs-write expects two strings: path and content"))))
(fn apply-fs-append ((args (list value))) value
  (if (i32.ne (list-len args) 2) (failure "fs-append expects (fs-append path content)")
    (if (i32.and (string-arg? (list-get args 0)) (string-arg? (list-get args 1)))
      (unmarshal (raw-invoke "theater:simple/filesystem" "append-file" (str-bytes-tuple (list-get args 0) (list-get args 1))))
      (failure "fs-append expects two strings: path and content"))))
(fn apply-fs-sync ((args (list value))) value
  (if (i32.ne (list-len args) 1) (failure "fs-sync expects (fs-sync path)")
    (if (string-arg? (list-get args 0)) (unmarshal (raw-invoke "theater:simple/filesystem" "sync-file" (marshal (list-get args 0))))
      (failure "fs-sync expects a string path"))))
(fn apply-fs-sync-dir ((args (list value))) value
  (if (i32.ne (list-len args) 1) (failure "fs-sync-dir expects (fs-sync-dir path)")
    (if (string-arg? (list-get args 0)) (unmarshal (raw-invoke "theater:simple/filesystem" "sync-dir" (marshal (list-get args 0))))
      (failure "fs-sync-dir expects a string path"))))
(fn apply-fs-rename ((args (list value))) value
  (if (i32.ne (list-len args) 2) (failure "fs-rename expects (fs-rename from to)")
    (if (all-strings? args 0) (unmarshal (raw-invoke "theater:simple/filesystem" "rename" (arg-tuple args)))
      (failure "fs-rename expects two strings: from and to"))))
(fn apply-fs-write-durable ((args (list value))) value
  (if (i32.ne (list-len args) 2) (failure "fs-write-durable expects (fs-write-durable path content)")
    (if (i32.and (string-arg? (list-get args 0)) (string-arg? (list-get args 1)))
      (unmarshal (raw-invoke "theater:simple/filesystem" "write-file-durable" (str-bytes-tuple (list-get args 0) (list-get args 1))))
      (failure "fs-write-durable expects two strings: path and content"))))
