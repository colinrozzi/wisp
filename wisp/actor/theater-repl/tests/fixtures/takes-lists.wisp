; An actor whose functions take lists, for tests/call_lists.rs (which compiles it): each
; answers what it was given, so that a test sees what arrived.
(record label (name string) (weight s32))

(export "theater:simple/actor.init"
  (fn actor-init ((state option<list<u8>>))
    result<tuple<option<list<u8>>> string>
    (ok tuple<option<list<u8>>> string (tuple (none list<u8>)))))

(fn joined ((xs list<string>) (i s32) (out string)) string
  (if (i32.ge_s i (list-len xs)) out
    (joined xs (i32.add i 1) (string-append out (string-append "|" (list-get xs i))))))
(fn joined-rows ((rows list<list<string>>) (i s32) (out string)) string
  (if (i32.ge_s i (list-len rows)) out
    (joined-rows rows (i32.add i 1) (joined (list-get rows i) 0 (string-append out "/")))))
(fn total ((xs list<u8>) (i s32) (out s32)) s32
  (if (i32.ge_s i (list-len xs)) out
    (total xs (i32.add i 1) (i32.add out (s32 (list-get xs i))))))
(fn weight ((xs list<label>) (i s32) (out s32)) s32
  (if (i32.ge_s i (list-len xs)) out
    (weight xs (i32.add i 1) (i32.add out (label.weight (list-get xs i))))))

(export "test:lists/core.start"
  (fn start ((name string) (peers list<string>)) result<string string>
    (ok string string (joined peers 0 name))))
(export "test:lists/core.rows"
  (fn rows ((rows list<list<string>>)) string (joined-rows rows 0 "")))
(export "test:lists/core.sum"
  (fn sum ((data list<u8>)) s32 (total data 0 0)))
(export "test:lists/core.count"
  (fn count ((numbers list<s64>)) s32 (list-len numbers)))
(export "test:lists/core.weigh"
  (fn weigh ((labels list<label>)) s32 (weight labels 0 0)))
(export "test:lists/core.pairs"
  (fn pairs ((pairs list<tuple<string s32>>)) s32 (list-len pairs)))
(export "test:lists/core.pair"
  (fn pair ((name string) (pair tuple<string s32>)) string "a pair"))
(export "test:lists/core.only-pair"
  (fn only-pair ((pair tuple<string s32>)) tuple<string s32> pair))
(export "test:lists/core.maybe"
  (fn maybe ((names option<list<string>>)) string
    (match names ((some xs) (joined xs 0 "")) ((none) "none"))))
