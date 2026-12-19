---
system: wasm-backend-lisp
test-system: wasm-backend-lisp/tests
brief: ../lane-cl-stack-wasm-3/docs/capabilities/wasm.md
---

# WebAssembly 3.0, slice 5 in the interpreter (wasm-backend-lisp#11)

Make `lisp-engine` run the brief's section "WebAssembly 3.0, slice 5: SIMD"
against wasm-protocol 0.12.0 (bump the `:depends-on` version; system version
0.8.0):

- `v128` values (one unsigned integer, lane 0 in the low bits) in params,
  results, locals (zero default), globals, `select`, blocks, host calls.
- Every fixed-width SIMD instruction as plain lane arithmetic on the 128-bit
  integer: lane ops, shifts, saturating and widening ops, conversions, float
  lanes with the spec's NaN and rounding rules (bits kept as in the scalar
  float ops), loads and stores (incl. splat, extend, zero, lane forms) with
  the usual bounds traps.
- Relaxed SIMD with the spec's deterministic-profile results.
- Debugger, redefinition and snapshots keep working; a `v128` global survives
  a snapshot.

Acceptance: `tests/spec.lisp` (`spec-3-suite`: every command of the 153 wg-3.0
files passes) and `tests/simd.lisp`. Every existing test stays green. The
benchmark (recursive fac(20) per call, a 10^6-iteration loop: non-SIMD code)
must not get measurably slower.
