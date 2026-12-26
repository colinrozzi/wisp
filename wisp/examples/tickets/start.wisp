; The ticket viewer's start file: manifest.toml says how to run it, and gives the args.
(require viewer "./viewer.wisp")
(viewer-start (start-arg "listen") (start-arg "packages") (start-arg "home") (list (start-arg "peer")))
