; core — an ntwk node and a tickets core of this actor's own, and what the core knows.
;
; As in ntwk-tickets (its app/), the core is composed with the rules of projects and tickets,
; signs in to its peers with your key, and keeps its events in the node; this asks it for
; what it has made of them. It only reads: nothing here writes an event.
(module core
  (require pages "./pages.wisp")
  (require list "std/list.wisp")
  (require str "std/str.wisp")
  (provide core-start core-sync core-projects core-tickets core-notes)

  ; ── the two actors ────────────────────────────────────────────────────
  ; ntwk's node/manifest.toml and ntwk-tickets' core/manifest.toml, with their blanks: PACKAGES
  ; the folder their wasms are in, STORE where the node keeps its events, both full paths, and
  ; CORE the core's id. The core signs with your key, so only this actor may call it, and only
  ; the core the node: `callers` says so.
  (define node-manifest "inline:
name = \"ntwk-node\"
version = \"0.1.0\"
package = \"PACKAGES/ntwk-node.wasm\"
[[handler]]
type = \"self\"
[[handler]]
type = \"filesystem\"
path = \"STORE\"
[[handler]]
type = \"rpc\"
callers = [\"CORE\"]
[[handler]]
type = \"message-server\"
")
  ; It listens on a free port nobody is told of: it finds its peers, not they it.
  (define core-manifest "inline:
name = \"tickets-core\"
version = \"0.1.0\"
package = \"PACKAGES/tickets-core.wasm\"
[[handler]]
type = \"self\"
[[handler]]
type = \"rpc\"
callers = [\"spawner\"]
[[handler]]
type = \"tcp\"
allowed_listen = [\"127.0.0.1:0\"]
[[handler]]
type = \"keys\"
keys = [\"ntwk-me\"]
[[handler]]
type = \"random\"
[[handler]]
type = \"message-server\"
")
  (define fill (lambda (s blank x) (join (split s blank) x)))

  ; What a call gave, or an error saying what was being done
  (define need (lambda (doing r)
    (match r ((ok v) v) ((err e) (error (string-append doing ": " e))))))

  ; Their ends are this actor's end too (link), so whoever keeps this one up starts all three
  ; afresh. Its end isn't theirs, though: a node left running would write to the store the
  ; next one reads. So their ids are kept in the file CHILDREN, and the next start stops them.
  (define CHILDREN "children")
  (define spawn (lambda (manifest)
    (match (spawn-actor manifest)
      ((err e) (error e))   ; a variant, not text, so `need` couldn't add to it
      ((ok id) (begin
        (need "keeping a child's id" (fs-append CHILDREN (string-append id "\n")))
        (need "linking a child" (link id))
        id)))))
  (define stop-left-over (lambda ()
    (begin
      (match (fs-read-text CHILDREN)
        ((ok ids) (map (lambda (id) (if (string=? id "") 0 (stop-actor id))) (split ids "\n")))
        ((err e) 0))   ; no such file: the first start
      (need "clearing the children's ids" (fs-write CHILDREN "")))))

  ; (core-start packages home peers): both actors, up and syncing with the cores at the
  ; addresses `peers`. home is this actor's filesystem root, as a full path: the node's store
  ; goes in <home>/node. Gives the core, as the others here take it.
  (define core-start (lambda (packages home peers)
    (begin
      (stop-left-over)
      (fs-mkdir "node")   ; an error if it's there already, which is fine
      (let (core (spawn (fill core-manifest "PACKAGES" packages)))
        (let (node (spawn (fill (fill (fill node-manifest "PACKAGES" packages) "STORE" (string-append home "/node")) "CORE" core)))
          (begin
            (need "setting up tickets-core" (call core "ntwk:tickets/peers.setup" node "127.0.0.1:0"))
            (map (lambda (peer) (need "adding a peer" (call core "ntwk:tickets/peers.add-peer" peer))) peers)
            core))))))
  ; To be called every few seconds: connects again to a peer that went away
  (define core-sync (lambda (core) (need "syncing" (call core "ntwk:tickets/peers.tick"))))

  ; ── what it knows ─────────────────────────────────────────────────────
  ; Each of these is (ok list), of pages.wisp's records, or (err why). The core's own records
  ; are taken apart by position, as a module has no names for the fields of a host's record:
  ; the order is ntwk-tickets' core/core.pact's.
  (define ask (lambda (f r) (match r ((ok xs) (ok (map f xs))) ((err e) (err e)))))

  (define here? (lambda (p) (match p ((project id name author members managers tickets here) here))))
  (define to-proj (lambda (p) (match p ((project id name author members managers tickets here)
    (proj id name author members managers (s32 tickets))))))
  (define to-tick (lambda (t) (match t ((ticket id was project parent title body reporter owner assignee status comments links)
    (tick id was project parent title body reporter owner assignee status (s32 comments) (s32 links))))))
  (define to-note (lambda (c) (match c ((change id author kind said parents depth) (note author kind said)))))

  ; The projects that have arrived (not one that is still being joined)
  (define core-projects (lambda (core)
    (match (call core "ntwk:tickets/core.projects")
      ((ok ps) (ok (map to-proj (filter here? ps))))
      ((err e) (err e)))))
  (define core-tickets (lambda (core) (ask to-tick (call core "ntwk:tickets/core.tickets"))))
  ; What happened to a ticket after it was opened, in order
  (define core-notes (lambda (core id) (ask to-note (call core "ntwk:tickets/core.changes" id)))))
