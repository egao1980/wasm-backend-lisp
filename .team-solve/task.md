---
system: wasm-backend-lisp
test-system: wasm-backend-lisp/tests
brief: ../lane-cl-stack-wasm-3/docs/capabilities/wasm.md
---

# WebAssembly 3.0, slice 3 in the interpreter (wasm-backend-lisp#9)

Make `lisp-engine` run the brief's section "WebAssembly 3.0, slice 3: typed
function references" against wasm-protocol 0.10.0 (bump the `:depends-on`
version; system version 0.6.0):

- `call_ref $t` and `return_call_ref $t` (the latter replaces the top frame,
  like `return_call`); a null callee traps `wasm-null-function-reference`.
- `ref.as_non_null` (null traps `wasm-null-reference`), `br_on_null`,
  `br_on_non_null`.
- Typed tables: `(table n (ref $t) init-expr)` fills every slot from the init
  expression at instantiation; `table.grow` keeps its explicit init value.
- `(ref $t)` / `(ref null $t)` values pass through params, results, locals,
  globals, tables and host calls as the existing funcref values.
- Debugger, redefinition and snapshots keep working; a snapshot of an
  instance with a typed table and table init reloads and runs.

Acceptance: `tests/spec.lisp` (`spec-3-suite`: every command of the 81
wg-3.0 files passes; the 2.0 suite with superseded commands skipped by the
runner) and `tests/typed-refs.lisp`. Every existing test stays green. The
benchmark (recursive fac(20) per call, a 10^6-iteration loop) must not get
measurably slower.
