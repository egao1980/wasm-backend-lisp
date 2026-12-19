# wasm-backend-lisp

A WebAssembly interpreter written in Common Lisp, the first engine for [wasm-protocol](https://github.com/egao1980/wasm-protocol). Part of [cl-stack](https://github.com/egao1980/cl-stack).

**Status: alpha, 0.9.0.** WebAssembly 3.0 garbage collection runs ([#12](https://github.com/egao1980/wasm-backend-lisp/issues/12)): structs, arrays and i31refs are Lisp objects (wasm-protocol's `gc-struct`, `gc-array`, `i31`), casts and linking use wasm-protocol's canonical type identity, and all 175 wg-3.0 files pass. WebAssembly 3.0 multiple memories and 64-bit memories and tables run ([#7](https://github.com/egao1980/wasm-backend-lisp/issues/7)): the 66 wg-3.0 `multi-memory/` and `memory64/` files pass. Tail calls too ([#8](https://github.com/egao1980/wasm-backend-lisp/issues/8)): `return_call` and `return_call_indirect` replace the top frame. WebAssembly 2.0 without SIMD runs: the whole wg-2.0 spec suite passes (90 files; assert_return 21453 of 21453, assert_trap 2388 of 2388, assert_exhaustion 15 of 15, assert_unlinkable 83 of 83). The debugger ([#2](https://github.com/egao1980/wasm-backend-lisp/issues/2)) and saving a session as a standard `.wasm` ([#3](https://github.com/egao1980/wasm-backend-lisp/issues/3): `snapshot-instance` then `write-wasm`) are in: capabilities `(:fuel :live-frames :step :interrupt :redefine :snapshot)`. Plan in [cl-stack#946](https://github.com/egao1980/cl-stack/issues/946). Claude does most of the typing here, I steer.

```lisp
(defvar *e* (make-instance 'wasm-backend-lisp:lisp-engine :max-depth 100000))  ; :fuel too
(defvar *i* (stack-wasm:instantiate *e* (stack-wasm:read-wat "(module
  (func $fac (export \"fac\") (param i64) (result i64)
    (if (result i64) (i64.eqz (local.get 0)) (then (i64.const 1))
      (else (i64.mul (local.get 0) (call $fac (i64.sub (local.get 0) (i64.const 1))))))))")))
(stack-wasm:invoke *i* "fac" '(20))             ; => (2432902008176640000)
(stack-wasm:invoke *i* "fac" '(20) :fuel 10)    ; signals the protocol's fuel condition
```

- The whole engine API is [wasm-protocol](https://github.com/egao1980/wasm-protocol)'s engine protocol; this package exports only `lisp-engine`.
- Own frame stack: wasm calls and blocks never recurse on the Lisp stack, so deep recursion ends in the protocol's exhaustion trap, never a Lisp stack overflow. Calls go through the function's cell.
- Traps are signalled where they happen, with the wasm stack still in place. Every stop (trap, host error, interrupt, step, breakpoint) has the protocol's restarts: `retry-instruction`, `use-value`, `restart-frame`, `return-from-frame`, `continue`, `step-into` / `step-over` / `step-out`.
- While a call is stopped, `call-frames` gives its frames (locals, operands, path; readable from any thread), `eval-in-frame` runs wasm in one, and `redefine-fields` changes the live instance: restart the frame and it runs the new body.
- `interrupt-call` stops a running call from another thread; breakpoints by function entry, instruction node or path.
- Floats are computed on bit patterns and exact rationals, no host float arithmetic: results are bit-exact on SBCL, CCL, ECL and ABCL, NaN payloads included.
- Not fast: on SBCL a recursive `fac(20)` takes about 9 µs, a 10⁶-iteration loop about 0.2–0.3 s. The debugger costs a plain run nothing measurable: one countdown check per instruction, in place of the old fuel check.

Why an interpreter in Lisp when fast runtimes exist: I want a trap to stop with the wasm stack still live, so the code can be fixed and the call carried on, the way a Lisp image does it. It keeps its own frame stack, so frames, locals and stepping are plain data, a session can be saved as a standard `.wasm` file, and GC objects are Lisp objects. It will be slow next to a JIT.

## License

MIT
