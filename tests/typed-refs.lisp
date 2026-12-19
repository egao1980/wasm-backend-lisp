(in-package #:wasm-backend-lisp/tests)

;;; WebAssembly 3.0 slice 3 (wasm-backend-lisp#9): typed function references.

(defparameter *refs-wat*
  "(module (type $ii (func (param i32) (result i32)))
     (func $inc (type $ii) (i32.add (local.get 0) (i32.const 1)))
     (elem declare func $inc)
     (table $t 2 (ref null $ii))
     (table $nn 1 (ref $ii) (ref.func $inc))
     (func (export `call`) (param i32) (result i32)
       (call_ref $ii (local.get 0) (ref.func $inc)))
     (func (export `call-null`) (result i32)
       (call_ref $ii (i32.const 0) (ref.null $ii)))
     (func (export `tail`) (param i32) (result i32)
       (return_call_ref $ii (local.get 0) (table.get $nn (i32.const 0))))
     (func (export `non-null`) (result i32)
       (drop (ref.as_non_null (table.get $t (i32.const 0)))) (i32.const 1))
     (func (export `on-null`) (result i32)
       (block $l (br_on_null $l (table.get $t (i32.const 0))) (drop) (return (i32.const 1)))
       (i32.const 0))
     (func (export `get-nn`) (result (ref $ii)) (table.get $nn (i32.const 0))))")

(deftest typed-refs-run
  (let ((i (inst *refs-wat*)))
    (ok (equal '(42) (invoke i "call" '(41))) "call_ref")
    (ok (equal '(8) (invoke i "tail" '(7))) "return_call_ref")
    (ok (equal '(0) (invoke i "on-null" '())) "br_on_null branches on null")
    (ok (typep (first (invoke i "get-nn" '())) 'function-extern) "a (ref $t) result is the function")))

(deftest typed-refs-traps
  (let ((i (inst *refs-wat*)))
    (ok (signals (invoke i "call-null" '()) 'wasm-null-function-reference))
    (ok (signals (invoke i "non-null" '()) 'wasm-null-reference))))

(deftest typed-refs-snapshot-reloads
  (let* ((i (inst *refs-wat*))
         (again (inst (write-wat (snapshot-instance i)))))
    (ok (equal '(8) (invoke again "tail" '(7))) "the table init expression survives")))
