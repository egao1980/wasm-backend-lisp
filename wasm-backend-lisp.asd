(defsystem "wasm-backend-lisp"
  :version "0.1.0"
  :description "WebAssembly interpreter in Common Lisp for wasm-protocol: live frames, traps as conditions with restarts, stepping, sessions saved as .wasm"
  :author "Nikolai Matiushev"
  :license "MIT"
  :depends-on ((:version "wasm-protocol" "0.4.0"))
  :pathname "src"
  :serial t
  :components ((:file "package")
               (:file "engine")
               (:file "store")
               (:file "run")
               (:file "numbers")
               (:file "ops")
               (:file "instantiate"))
  :in-order-to ((test-op (test-op "wasm-backend-lisp/tests"))))

(defsystem "wasm-backend-lisp/tests"
  :depends-on ("wasm-backend-lisp" "wasm-protocol/conformance" "rove")
  :pathname "tests"
  :serial t
  :components ((:file "package")
               (:file "engine")
               (:file "traps")
               (:file "limits")
               (:file "numbers")
               (:file "spec"))
  :perform (test-op (o c)
                    (unless (symbol-call :rove :run c)
                      (error "Tests failed: ~A" (component-name c)))))
