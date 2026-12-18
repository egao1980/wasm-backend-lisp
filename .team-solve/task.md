---
system: wasm-backend-lisp
test-system: wasm-backend-lisp/tests
brief: ../lane-cl-stack-wasm-engine/docs/capabilities/wasm.md
---

# Slice 4b: the interpreter (wasm-backend-lisp#1)

Implement `wasm-backend-lisp:lisp-engine`, an engine for wasm-protocol 0.4.0's
engine protocol that runs WebAssembly 2.0 without SIMD, as the brief's section
"Slice 4b: the interpreter (wasm-backend-lisp)" says: its own frame stack (no
wasm call recurses on the Lisp stack), calls through cells, traps signalled at
the site, exact depth and fuel bounds, exact IEEE numbers with the locked NaN
rule, little-endian memory. Portable CL on SBCL, CCL, ECL and ABCL; public
interface of wasm-protocol only; no new dependencies.

Done when:

- `(asdf:test-system "wasm-backend-lisp")` passes: every test in `tests/`,
  including all 90 `spec-suite/<file>` tests (every command of the frozen
  wg-2.0 suite, N of N per kind).
- The PR quotes the per-file `<file>: <kind> N of M` lines and a simple
  benchmark (no target).

Not here: live frames, restarts of traps, stepping, interrupt, redefinition
(wasm-backend-lisp#2); snapshots / save as .wasm (#3); WebAssembly 3.0
(wasm-protocol#4); SIMD; speed.
