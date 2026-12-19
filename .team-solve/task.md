---
system: wasm-backend-lisp
test-system: wasm-backend-lisp/tests
brief: ../lane-cl-stack-wasm-snapshot/docs/capabilities/wasm.md
---

# Slice 6: snapshots in the interpreter (wasm-backend-lisp#3)

Make `wasm-backend-lisp:lisp-engine` support the snapshot protocol of
wasm-protocol 0.6.0, as the brief's section "Slice 6: snapshots" says. The
protocol builds the module (`snapshot-instance`, its conditions and `use-null`
are in wasm-protocol); the engine adds only:

- `:snapshot` in `engine-capabilities`: now
  `(:fuel :live-frames :step :interrupt :redefine :snapshot)`.
- A `segment-dropped-p (instance kind index)` method for lisp-engine instances,
  KIND `:data` or `:elem`, true for every way a segment is dropped: an active
  segment applied at instantiation (an empty one too), a declarative element
  segment, `data.drop`, `elem.drop`. Passive segments are not dropped, an
  empty passive one neither (today the backend marks "dropped" by emptying the
  contents, which cannot tell these apart: track it). `redefine-fields`: a
  redefined segment is no longer dropped (slice 5 table), then active ones of
  the fields are applied and dropped again; added segments likewise.
- Anything else needed so snapshots of lisp-engine instances pass the tests
  end to end (save, `write-wasm`, `read-wasm`, instantiate on a fresh engine,
  compare; the external runtimes).
- Version 0.3.0 in `wasm-backend-lisp.asd`; README status line names
  `:snapshot` and #3 as done.

Slice 6 of the brief is locked.

## Contract

The tests are the contract: `tests/snapshot-helpers.lisp` (helpers, no tests),
`tests/snapshot-dropped.lisp`, `tests/snapshot-state.lisp`,
`tests/snapshot-conditions.lisp`, `tests/snapshot-runtimes.lisp` (18 deftests),
plus every earlier test file, which must keep passing (`tests/engine.lisp` and
`tests/debug-frames.lisp`: the capability assertions now expect the list above
and `:snapshot` present).

Done when `(asdf:test-system "wasm-backend-lisp")` passes: every test in
`tests/`, the 90 spec files included.

External runtimes (`tests/snapshot-runtimes.lisp`): `wasm-tools validate`,
Node (`node -e`) and Wasmtime (`uv run --with wasmtime python -I -c`), each
found on PATH (then /opt/homebrew/bin, /usr/local/bin) and run through
process-protocol (`stack-process:run`, backend process-backend-uiop, a test
dependency now); a missing tool skips its test. Files go to `tests/out/`
(git-ignored).

## Decided by this contract where the brief is silent

- **Dropped on a loaded snapshot**: a segment saved as an empty passive one
  (dropped or applied in the original) is *not* dropped on the loaded instance;
  it behaves the same (`memory.init` of a non-zero length traps with the same
  condition class, length 0 works).
- **Funcref comparison** across instances: by index in the instance's function
  space (`instance-extern :func k`, imports first); the table element holding
  the imported host function is index 0 after loading.
- **Redefined immutable global**: its new init is in `instance-module`, so the
  snapshot (which keeps immutable inits) loads with the redefined value.
- **wasm-call-running** is also signalled from inside a host function of a
  running call, and for another instance of the same engine (brief: "any
  running call on that engine refuses").

## Notes for the solver

- The contract was checked with a throwaway in a live image (never saved):
  the `:snapshot` capability plus a `segment-dropped-p` that guessed "dropped"
  from empty contents made all 18 deftests pass, Node, Wasmtime and
  wasm-tools included. A real implementation must track dropped state (an
  empty passive segment, and `data.drop` of one, are cases the guess gets
  wrong).

Not here: WebAssembly 3.0 (GC objects as global initialisers), SIMD.
