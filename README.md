# wasm-backend-lisp

A WebAssembly interpreter written in Common Lisp, the first engine for [wasm-protocol](https://github.com/egao1980/wasm-protocol). Part of [cl-stack](https://github.com/egao1980/cl-stack).

**Status: nothing works yet.** This is the first commit; the plan is in [cl-stack#946](https://github.com/egao1980/cl-stack/issues/946). Claude does most of the typing here, I steer.

Why an interpreter in Lisp when fast runtimes exist: I want a trap to stop with the wasm stack still live, so the code can be fixed and the call carried on, the way a Lisp image does it. It keeps its own frame stack, so frames, locals and stepping are plain data, a session can be saved as a standard `.wasm` file, and GC objects are Lisp objects. It will be slow next to a JIT.

## License

MIT
