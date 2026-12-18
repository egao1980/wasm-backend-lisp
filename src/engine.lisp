(in-package #:wasm-backend-lisp)

;;; Slice 4b: the interpreter. Contract stub: to implement
;;; (cl-stack docs/capabilities/wasm.md, "Slice 4b").

(defclass lisp-engine (wasm-engine)
  ()
  (:documentation "The wasm-protocol engine of this system: an interpreter for
WebAssembly 2.0 without SIMD, with its own frame stack. Initargs :max-depth and
:fuel as wasm-engine."))
