; Forms the evaluator handles that build values: a numeric ascription (x : s64), and
; (ok e) / (err e) and the other collection forms. They evaluate their parts, so they are
; the evaluator's, not the runtime's (runtime.wisp; compiler plan M1).


(fn eval-numeric-ascription ((items (list value)) (env (list binding)) (depth s32)) value
  (let (name (symbol-name (list-get items 2)))
    (if (cast-type? name)
      (let (v (eval-expected (list-get items 0) env (i32.add depth 1) 0 name))
        (if (failed? v) v (numeric-cast name v)))
      (failure "unsupported ascription type"))))

; (ok v) / (err e) / (some v) infer the payload's label; a side with no payload is
; (tuple), as a host result labels the side it does not declare. So (ok 1) is
; (ok s32 (tuple) 1). These are the forms results and options print as.
(fn eval-inferred-payload ((name string) (expr value) (env (list binding)) (depth s32)) value
  (let (payload (eval expr env (i32.add depth 1) 0))
    (if (failed? payload) payload
      (if (string=? name "some") (some-value payload)
      (let (ty (limited (inferred-type payload)))
        (let (other (sequence (list-push (list-new value) (symbol "tuple"))))
          (compound (if (string=? name "ok") (result-type ty other) (result-type other ty))
            name (list-push (list-new value) payload))))))))

(fn eval-collection-form ((name string) (items (list value)) (env (list binding)) (depth s32)) value
  (let (empty (i32.or (string=? name "list-new") (string=? name "none")))
    (let (result (i32.or (string=? name "ok") (string=? name "err")))
      (if (i32.and (i32.or result (string=? name "some")) (i32.eq (list-len items) 2))
        (eval-inferred-payload name (list-get items 1) env depth)
      (if (i32.and (string=? name "none") (i32.eq (list-len items) 1)) (none-value)
      (if (i32.ne (list-len items) (if empty 2 (if result 4 3)))
        (failure "wrong number of constructor arguments")
        (let (first (resolve-type (list-get items 1) ""))
          (if (i32.eq (known-type? first "") 0) (failure (type-diagnostic first "unsupported element or payload type"))
            (if (string=? name "list-new") (typed-list first (list-new value))
              (let (ty (if result (result-type first (resolve-type (list-get items 2) "")) (unary-type "option" first)))
                (if (i32.eq (known-type? ty "") 0) (failure (type-diagnostic ty "unsupported result type"))
                  (if empty (compound ty name (list-new value))
                    (let (payload-type (if (string=? name "err") (resolve-type (list-get items 2) "") first))
                      (let (payload (require-type
                        (eval-expected (list-get items (i32.sub (list-len items) 1)) env (i32.add depth 1) 0 (symbol-name payload-type)) payload-type))
                        (if (failed? payload) payload (compound ty name (list-push (list-new value) payload)))))))))))))))))
