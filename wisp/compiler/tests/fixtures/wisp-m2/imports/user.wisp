; one and two both provide size: import sets keep them apart. A record's constructor and
; accessors take the prefix; its name as a type or a match pattern doesn't.
(module user
  (provide sizes boxes)
  (require (prefix-in one/ one) "./one.wisp")
  (require (only-in two size) "./two.wisp")
  (define sizes (lambda () (+ (* 10 (one/size)) (size))))
  (define boxes (lambda ()
    (let (all (list-push (list-new box) (one/box 3)))
      (match (one/box 4) ((box w) (+ w (one/box.w (list-get all 0)))))))))
