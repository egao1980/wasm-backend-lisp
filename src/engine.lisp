(in-package #:wasm-backend-lisp)

;;; Slice 4b: the interpreter (cl-stack docs/capabilities/wasm.md, "Slice 4b").

(defclass lisp-engine (wasm-engine)
  ((calls :initform (atomic-protocol:make-atomic-reference :value '()) :reader engine-call-list)
   (breakpoints :initform (atomic-protocol:make-atomic-reference :value '())
                :reader engine-breakpoint-list)
   (max-array-length :initarg :max-array-length :initform (expt 2 26)
                     :accessor engine-max-array-length
                     :documentation "The longest array array.new and array.new_default
allocate; a longer one traps (wasm-exhaustion, \"out of memory\")."))
  (:documentation "The wasm-protocol engine of this system: an interpreter for
WebAssembly 3.0 (SIMD, relaxed SIMD and garbage collection included), with its
own frame stack and a live debugger (slice 5b). Initargs :max-depth and :fuel as
wasm-engine, :max-array-length (default 2^26 elements) bounds array.new. CALLS
and BREAKPOINTS are atomic references to lists (atomic-protocol): other threads
read them."))

(defmethod engine-capabilities ((engine lisp-engine))
  "Fuel, the debugger (#2) and snapshots (#3)."
  (list :fuel :live-frames :step :interrupt :redefine :snapshot))

(defmethod engine-calls ((engine lisp-engine))
  (atomic-protocol:atomic-reference-value (engine-call-list engine)))

(defmethod engine-breakpoints ((engine lisp-engine))
  (atomic-protocol:atomic-reference-value (engine-breakpoint-list engine)))
