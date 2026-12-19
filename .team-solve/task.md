---
system: wasm-backend-lisp
test-system: wasm-backend-lisp/tests
brief: /Users/nikolaimatiushev/Projects/cl-workspace/lane-cl-stack-wasm-debug/docs/capabilities/wasm.md
---

# Slice 5b: the debugger in the interpreter (wasm-backend-lisp#2)

Make `wasm-backend-lisp:lisp-engine` implement the debugger protocol of
wasm-protocol 0.5.0, as the brief's section "Slice 5b: the debugger in the
interpreter (wasm-backend-lisp)" says, for the protocol of "Slice 5: the
debugger (protocol)" (stops, restarts, stepping, interrupt, the redefinition
table). Slices 4 and 4b give the engine protocol and the interpreter's
execution model; all their rows stay.

Capabilities `(:fuel :live-frames :step :interrupt :redefine)`: running calls
(`wasm-call`, `*current-call*`, `engine-calls`, `call-fuel` / `call-max-depth`
setf-able, `call-depth`), frames (`call-frames` and every frame reader,
`frame-local` and its setf, `frame-live-p`), `engine-eval-in-frame`, the
restarts of every stop kind (traps, host errors, interrupts, breaks),
`step-call` and `invoke :step`, breakpoints, `interrupt-call`,
`engine-redefine-fields`.

## Contract

The tests are the contract: `tests/debug-helpers.lisp` (helpers, no tests),
`tests/debug-frames.lisp`, `tests/debug-eval.lisp`, `tests/debug-restarts.lisp`,
`tests/debug-step.lisp`, `tests/debug-interrupt.lisp`,
`tests/debug-redefine.lisp` (33 deftests), plus every earlier test file, which
must keep passing (`tests/engine.lisp`: the capability assertion now expects the
list above and `:snapshot` absent).

Done when `(asdf:test-system "wasm-backend-lisp")` passes: every test in
`tests/`, the 90 spec files included. The PR reports the benchmark before and
after.

## Locked decisions

From the brief (Slice 5b, Slice 5, Slice 4b):

- **Plain-run speed**: no breakpoints, not stepping, no interrupt: at most 10%
  slower than 0.1.0. Baseline here (SBCL 2.6.11): recursive `fac(20)` about
  8.8 µs per call; a 10⁶-iteration loop about 0.18–0.23 s. Breakpoints, stepping
  and interrupt cost a plain run one check per instruction at most (folded into
  the fuel check).
- **Spec suite** stays green on SBCL, CCL, ECL and ABCL.
- **Threads**: the interrupt flag and the call registry go through
  `atomic-protocol` / `concurrency-protocol` (dependencies of the main system
  now; the solver adds them to `wasm-backend-lisp.asd`); never `sb-*` or
  bordeaux-threads.
- **Type space**: `wasm-protocol:module-type-space` (0.5.0) replaces the copy in
  `src/store.lisp`; the instance's type space grows with the merged module.
- **Own frame stack, calls through cells, trap at the site, bounded depth and
  fuel, exact numbers** (slice 4b rows) all stay.

Decided by this contract where the brief is silent:

- **Operands**: a caller's `frame-operands` do not include the arguments of the
  call it is in (they became the callee's params, or the host function's
  arguments). At a trap the trapping instruction's operands are on the stack
  (`(10 0)` at `i32.div_s`).
- **use-value values that do not fit** signal `wasm-value-error` in the
  handler's dynamic extent (the stop is still there and the handler can catch it
  and choose again), as `return-from-frame` does. A `restart-case` clause body
  would run after unwinding to the restart point, outside the handler; use
  `restart-bind` (or check before the transfer).
- **Restart-frame** re-enters with the arguments the frame was entered with,
  whatever its locals hold now; fuel is not refunded.
- **wasm-interrupted** says where like a trap: `:call`, field the func
  running, the instruction about to run; `wasm-unreachable`,
  `wasm-fuel-exhausted` and `wasm-interrupted` have no `use-value`.
- **Stepping and breakpoints**: a breakpoint inside a call being stepped over
  still stops. A step and a breakpoint at one instruction give one
  `wasm-breakpoint-reached`. `breakpoint-instruction` is the node (also for a
  breakpoint given by path; NIL for an entry breakpoint). A path or node not in
  the function's *current* body → `wasm-access-error` "unknown instruction"
  (a node of the body a redefinition replaced included). `remove-breakpoint`
  of a removed breakpoint → NIL.
- **Eval in frame**: a call made by the evaluated code counts toward the call's
  depth and fuel; whether the evaluation itself takes a frame is left open (the
  tests pass either way). A trap inside unwinds the evaluation only; the outer
  stop and its frames stay live.
- **Redefinition**: an added function takes the next index in the function
  space; added exports are appended to `instance-exports`; a smaller new minimum
  never shrinks a memory or table.

## Notes for the solver (found while writing the contract)

- With wasm-protocol 0.5.0 the backend's own internals collide with the
  protocol's exports, because the package uses `wasm-protocol`:
  `run.lisp` defines `frame-path` and `return-from-frame` (defun), `store.lisp`
  defines `module-type-space`, and the `frame` defstruct's accessors
  `frame-locals`, `frame-instance`, `frame-entry-p` replace the protocol's
  generic functions. Rename them (or shadow in the package); compiled callers
  may have inlined the struct accessors.
- The contract was checked with a throwaway prototype in a live image (not
  committed): all 33 new deftests passed against it. The state of a call lives
  in the run; each interpreter loop owns the frames from its entry frame up, so
  `restart-frame` / `return-from-frame` throw to the loop that owns the frame
  (Lisp frames between, host functions included, unwind).
- Thread tests (`tests/debug-interrupt.lisp`) are bounded: the looping call has
  a fuel guard of 2·10⁸ (about 7 s on SBCL); every wait and join has a deadline.

Not here: snapshots (#3), WebAssembly 3.0, SIMD.
