(defsystem "wasm-backend-lisp"
  :version "0.12.0"
  :description "WebAssembly interpreter in Common Lisp for wasm-protocol: live frames, traps as conditions with restarts, stepping, sessions saved as .wasm"
  :author "Nikolai Matiushev"
  :license "MIT"
  :depends-on ((:version "wasm-protocol" "0.17.0") "atomic-protocol" "concurrency-protocol")
  :pathname "src"
  :serial t
  :components ((:file "package")
               (:file "engine")
               (:file "store")
               (:file "run")
               (:file "numbers")
               (:file "ops")
               (:file "tiers")
               (:file "loops")
               (:file "gc")
               (:file "simd")
               (:file "call")
               (:file "frames")
               (:file "debug")
               (:file "redefine")
               (:file "instantiate"))
  :in-order-to ((test-op (test-op "wasm-backend-lisp/tests"))))

(defsystem "wasm-backend-lisp/tests"
  :depends-on ("wasm-backend-lisp" "wasm-protocol/conformance" "rove" "concurrency-protocol" "process-backend-uiop")
  :pathname "tests"
  :serial t
  :components ((:file "package")
               (:file "engine")
               (:file "traps")
               (:file "limits")
               (:file "numbers")
               (:file "spec")
               (:file "debug-helpers")
               (:file "debug-frames")
               (:file "debug-eval")
               (:file "debug-restarts")
               (:file "debug-step")
               (:file "debug-interrupt")
               (:file "debug-redefine")
               (:file "snapshot-helpers")
               (:file "snapshot-dropped")
               (:file "snapshot-state")
               (:file "snapshot-conditions")
               (:file "snapshot-runtimes")
               (:file "memory64")
               (:file "tail-call")
               (:file "typed-refs")
               (:file "exceptions")
               (:file "simd")
               (:file "gc")
               (:file "gc-checks")
               (:file "tiers")
               (:file "whole-loops"))
  :perform (test-op (o c)
                    (unless (symbol-call :rove :run c)
                      (error "Tests failed: ~A" (component-name c)))))
