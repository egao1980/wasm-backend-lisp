(defsystem "wasm-backend-lisp"
  :version "0.0.1"
  :description "WebAssembly interpreter in Common Lisp for wasm-protocol: live frames, traps as conditions with restarts, stepping, sessions saved as .wasm"
  :author "Nikolai Matiushev"
  :license "MIT"
  :depends-on ("wasm-protocol")
  :pathname "src"
  :serial t
  :components ((:file "package"))
  :in-order-to ((test-op (test-op "wasm-backend-lisp/tests"))))

(defsystem "wasm-backend-lisp/tests"
  :depends-on ("wasm-backend-lisp" "rove")
  :pathname "tests"
  :serial t
  :components ((:file "package"))
  :perform (test-op (o c)
             (unless (symbol-call :rove :run c)
               (error "Tests failed: ~A" (component-name c)))))
