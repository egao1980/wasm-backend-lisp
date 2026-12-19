---
system: wasm-backend-lisp
test-system: wasm-backend-lisp/tests
brief: ../lane-cl-stack-wasm-3/docs/capabilities/wasm.md
---

# WebAssembly 3.0, slice 4 in the interpreter (wasm-backend-lisp#10)

Make `lisp-engine` run the brief's section "WebAssembly 3.0, slice 4:
exceptions" against wasm-protocol 0.11.0 (bump the `:depends-on` version;
system version 0.7.0):

- Tags: defined tags are fresh `tag-extern`s per instance (engine subclass
  allowed, `tag-extern-name` from the `$name`); imported tags link by identity;
  `instance-extern :tag`, exports of kind `:tag`.
- `throw`, `throw_ref`, `try_table` with its four catch kinds: a throw unwinds
  the interpreter's own frame stack to the nearest enclosing `try_table` (in
  this call, across wasm frames and across host functions in between) whose
  catch matches; `catch_ref` / `catch_all_ref` push an `exception-object`.
  Traps are never caught.
- Uncaught: `wasm-exception` signalled at the throw site with `error`, frames in
  place (a stop like a trap, same restarts); a host function's `wasm-exception`
  (e.g. from `throw-exception`) is caught by a `try_table` above it.
- `exnref` values in locals, globals, tables, params and results.
- Debugger, redefinition and snapshots keep working; a snapshot of an instance
  with tags reloads and runs.

Acceptance: `tests/spec.lisp` (`spec-3-suite`: every command of the 87 wg-3.0
files passes) and `tests/exceptions.lisp`. Every existing test stays green.
The benchmark (recursive fac(20) per call, a 10^6-iteration loop) must not get
measurably slower.
