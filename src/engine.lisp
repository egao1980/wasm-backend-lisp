(in-package #:wasm-backend-lisp)

;;; Slice 4b: the interpreter (cl-stack docs/capabilities/wasm.md, "Slice 4b").

(defclass lisp-engine (wasm-engine)
  ((calls :initform (atomic-protocol:make-atomic-reference :value '()) :reader engine-call-list)
   (breakpoints :initform (atomic-protocol:make-atomic-reference :value '())
                :reader engine-breakpoint-list))
  (:documentation "The wasm-protocol engine of this system: an interpreter for
WebAssembly 2.0 and the 3.0 slices shipped so far (SIMD, relaxed SIMD and
garbage collection included), with its own frame stack and a live debugger
(slice 5b). Initargs :max-depth and :fuel as wasm-engine. CALLS and BREAKPOINTS
are atomic references to lists (atomic-protocol): other threads read them."))

(defmethod engine-capabilities ((engine lisp-engine))
  "Fuel, the debugger (#2) and snapshots (#3)."
  (list :fuel :live-frames :step :interrupt :redefine :snapshot))

(defmethod engine-calls ((engine lisp-engine))
  (atomic-protocol:atomic-reference-value (engine-call-list engine)))

(defmethod engine-breakpoints ((engine lisp-engine))
  (atomic-protocol:atomic-reference-value (engine-breakpoint-list engine)))
