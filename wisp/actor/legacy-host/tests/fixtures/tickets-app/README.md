# ntwk-tickets, as its flake builds it

The app that `tests/project.rs` runs in a project: github.com/colinrozzi/ntwk-tickets at
`774d563faf1635d824fc7565f865942f2c56ca80`, without its host. The files are that build's,
unchanged. To take a newer one:

```sh
nix build github:colinrozzi/ntwk-tickets/<commit>#app -o app
install -m644 app/* wisp/actor/legacy-host/tests/fixtures/tickets-app/
```
