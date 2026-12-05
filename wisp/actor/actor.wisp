; The Wisp actor as the daemon ships it: the interpreter (actor-main.wisp) with
; no embedded sources. A bundled package (0290) is actor-main.wisp plus a
; generated embedded-install that loads its sources; see bundle.rs in legacy-host.
(include "actor-main.wisp")
(fn embedded-install () s32 0)
