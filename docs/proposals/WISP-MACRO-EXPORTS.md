# Exporting macros from Wisp modules

**Status**: Proposed, nothing built. The questions at the end need an answer first.
**Started**: 2026-12-25 (ticket t-48a793a527aa)
**Related**: [WISP-MODULES.md](../changes/WISP-MODULES.md) decision 4, which deferred
this; the macro sections of [the interpreter README](../../wisp/interpreter/README.md).

## The goal

```lisp
(module check
  (provide check)
  (define fail (lambda (what) (car what)))            ; private
  (define-syntax check
    (syntax-rules () ((_ e) (if e 1 (fail 'e))))))

(module app
  (require (prefix-in c/ check) "check.wisp")
  (define ok (lambda (x) (c/check (> x 0)))))
```

`c/check` expands in `app`, and the `fail` it introduces is `check`'s private one.

## What happens today

Checked in the REPL's evaluator on 2026-12-25:

- **A required file can't define or use a macro at all.** `defmacro` in one, inside or
  outside its `(module ...)`, is `unbound symbol: defmacro`, and a macro the session
  already has is an unbound symbol there. Only text typed or loaded as input is expanded
  (`prepare-macros`, called by `evaluate-with`); `load-module-source-at` evaluates the
  file's forms as they are.
- **In a typed `(module ...)`, a macro declaration is refused**: `macro declarations are
  only supported as top-level source directives`.
- **Macros share one table, `$session-macros`.** The latest declaration of a name wins,
  whichever module it is used in.
- **A template's free names mean whatever the user's module means by them.** With
  `(define-syntax bump (syntax-rules () ((_ x) (+ x step))))`, `(bump 1)` in a module
  that defines `step` as 7 is 8, whatever `step` is where `bump` was written. Hygiene
  covers the caller's locals (`lookup-identifier`), not modules.
- **All of an input is expanded before any of it is evaluated**, so a `require` can't
  affect the forms after it in the same input, or in the same module body.

So exporting needs three things: expansion in modules, a table per module, and
introduced names that remember their module.

## Proposal

1. **A macro belongs to the module that declares it.** The `module` record gains
   `macros`, and `switch-module` swaps it as it does `env`. The session's own macros are
   `main`'s, so nothing changes for a session that declares no modules, except that its
   macros stop applying inside modules.

2. **A module body is expanded one top-level form at a time.** Its macro declarations are
   collected first, as an input's are now, so order among them doesn't matter. Then each
   form is expanded just before it is evaluated. A `require` therefore brings macros to
   the forms after it. A file and a typed module take the same path. A failed expansion
   fails the load, which already rolls back.

3. **`provide` and `require` take macros by name, like anything else.** A module has one
   namespace: a name that is both a macro and a define in one module is an error when the
   module ends. An import records whether it is a macro, and import sets, clashes and
   `reload`'s list of lost names then work as they do for values. `(contract-out ...)` of
   a macro is refused.

4. **An introduced name resolves in the macro's home module.** An introduced identifier
   already carries a fresh key per expansion; it would carry its home module too, and
   `lookup-identifier` would look there instead of in `$bindings`. The template can then
   use the module's private functions and private macros, under any prefix the importer
   chose. It sees the plain function, not the contracted one, because the call is the
   module's own code.

5. **Only `define-syntax` macros can be provided.** `defmacro` is name-based by design:
   its template's names are looked up where it is used, so an exported one would break
   under a prefix or capture the importer's names. `provide` of one is an error that says
   to write it with `syntax-rules`. A `defmacro` stays usable inside its own module.

6. **There are no phases.** Racket needs them because a transformer runs ordinary code at
   compile time. Wisp's don't: `syntax-rules` only substitutes, and `syntax-case-lambda`
   has its own small language that never calls session code. So there is no `for-syntax`.
   If transformers are ever allowed to call functions, that decision has to be reopened.

7. **`reload` changes later expansions only.** Importers get the new macro. Code already
   expanded keeps the old expansion until its own module is reloaded, which the help text
   should say, since a reloaded function does reach its callers at once.

8. **Compiled modules refuse macros at first, then share the interpreter's expander.**
   `wisp_emit` already refuses `defmacro` and `define-syntax` by name. It would also have
   to refuse requiring a macro. To support them, the bundle should run the interpreter's
   own expander over the module before emitting it, not a second one written in Rust, so
   the two can't disagree.

## Bricks

Each is a PR with its own tests, and useful alone:

- **A. Macros inside modules** (1 and 2): declared, used and private there, in files too.
- **B. Home-module resolution** (4). It must come before C, or exports would freeze the
  wrong meaning into libraries.
- **C. `provide` and `require` of macros** (3, 5 and 7), with import sets and `reload`.
- **D. Compiled modules** (8).

## Questions for Colin

1. **Should typed input also expand form by form?** Then
   `(require check "check.wisp") (check 1)` works on one line. The cost: today a failed
   expansion in an input leaves nothing changed, and then the forms before it would have
   run. Recommended: yes, so that the REPL and a file mean the same thing.
2. **Should `main`'s macros stop applying inside modules (1)?** It breaks a session that
   declares a macro and then types a module using it. Recommended: yes, since that module
   already fails when it is loaded from a file.
3. **Is refusing to export `defmacro` (5) acceptable?** Recommended: yes. Allowing it
   later is easy, and withdrawing it is not.
