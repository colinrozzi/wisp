; A stand-in for ntwk-tickets' tickets-core, for tests/ticket_viewer.rs (which compiles it): the
; exports the ticket viewer calls, with that core's types (its core/core.pact), over fixed tickets.
(record project (id string) (name string) (author string) (members list<string>)
                (managers list<string>) (tickets u32) (here bool))
(record ticket (id string) (was string) (project string) (parent string) (title string) (body string)
               (reporter string) (owner string) (assignee string) (status string) (comments u32) (links u32))
(record change (id string) (author string) (kind string) (text string) (parents list<string>) (depth u32))

(export "theater:simple/actor.init"
  (fn actor-init ((state option<list<u8>>))
    result<tuple<option<list<u8>>> string>
    (ok tuple<option<list<u8>>> string (tuple (none list<u8>)))))

(export "ntwk:tickets/peers.setup"
  (fn setup ((node string) (listen string)) result<string string>
    (if (string=? listen "127.0.0.1:0") (ok string string "aaaa1111") (err string string listen))))
(export "ntwk:tickets/peers.add-peer"
  (fn add-peer ((address string)) result<string string>
    (if (string=? address "127.0.0.1:7802") (ok string string "") (err string string address))))
(export "ntwk:tickets/peers.tick" (fn tick () result<string string> (ok string string "")))

(export "ntwk:tickets/core.projects"
  (fn projects () result<list<project> string>
    (ok list<project> string
      (list-push (list-push (list-new project)
        (project "aa11aa11" "de<mo>" "aaaa1111"
          (list-push (list-push (list-push (list-new string) "aaaa1111") "cccc3333") "dddd4444")
          (list-push (list-new string) "cccc3333") 3u32 (bool 1)))
        (project "bb22bb22" "" "" (list-new string) (list-new string) 0u32 (bool 0))))))   ; still being joined

(export "ntwk:tickets/core.tickets"
  (fn tickets () result<list<ticket> string>
    (ok list<ticket> string
      (list-push (list-push (list-push (list-new ticket)
        (ticket "c0ffee01" "01dbeef1" "aa11aa11" "" "Close <idle> & \"old\"" "<script>alert(1)</script>"
          "aaaa1111" "" "" "open" 1u32 2u32))
        ; opened by a runner, for the one whose it is
        (ticket "c0ffee02" "" "aa11aa11" "c0ffee01" "A part" "" "dddd4444" "aaaa1111" "aaaa1111" "in-progress" 0u32 0u32))
        (ticket "dead0003" "" "aa11aa11" "" "Unreadable" "" "aaaa1111" "" "" "closed" 0u32 0u32)))))

(fn said ((kind string) (text string)) change
  (change "e1" "bbbb2222" kind text (list-new string) 1u32))
(export "ntwk:tickets/core.changes"
  (fn changes ((id string)) result<list<change> string>
    (if (string=? id "dead0003") (err list<change> string "no <such> ticket")
      (ok list<change> string
        (if (string=? id "c0ffee01")
          (list-push (list-push (list-push (list-new change)
            (said "comment" "It was the <b>timer</b>"))
            (said "link" "https://example.com/pull/12"))
            (said "link" "javascript:alert(1)"))
          (list-new change))))))
