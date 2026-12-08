; Compiled Wisp M3: a module whose contracts name a record a module it requires declares
; (eventmodel's event), as store.wisp's will. parse answers one; author-of takes one back.
(module wrapper
  (provide (contract-out
    (parse (-> string (result event string)))
    (author-of (-> event string))))
  (require eventmodel "./eventmodel.wisp")
  (define parse (lambda (text) (event-parse "id" "sig" text)))
  (define author-of (lambda (e) (event.author e))))
