(in-package #:wasm-backend-lisp/tests)

;;; WebAssembly 3.0 slice 2 (wasm-backend-lisp#8): a tail call replaces the top frame.

(defparameter *tail-wat*
  "(module (type $ii (func (param i64) (result i64)))
     (table 1 funcref) (elem (i32.const 0) $odd)
     (func $count (export `count`) (param i64) (result i64)
       (if (result i64) (i64.eqz (local.get 0)) (then (i64.const 0))
         (else (return_call $count (i64.sub (local.get 0) (i64.const 1))))))
     (func $even (export `even`) (param i64) (result i64)
       (if (result i64) (i64.eqz (local.get 0)) (then (i64.const 1))
         (else (return_call_indirect (type $ii) (i64.sub (local.get 0) (i64.const 1)) (i32.const 0)))))
     (func $odd (param i64) (result i64)
       (if (result i64) (i64.eqz (local.get 0)) (then (i64.const 0))
         (else (return_call $even (i64.sub (local.get 0) (i64.const 1))))))
     (func $deep (export `deep`) (param i64) (result i64)
       (if (result i64) (i64.eqz (local.get 0)) (then (i64.const 0))
         (else (call $deep (i64.sub (local.get 0) (i64.const 1)))))))")

(deftest tail-call-runs-in-constant-frames
  (let ((i (inst *tail-wat*)))
    (ok (equal '(0) (invoke i "count" '(100000))) "return_call: 100000 deep, past the depth bound")
    (ok (equal '(1) (invoke i "even" '(100000))) "return_call_indirect and return_call, mutually")
    (ok (equal '(0) (invoke i "even" '(99999))))
    (ok (signals (invoke i "deep" '(100000)) 'wasm-call-stack-exhausted)
        "a plain call still counts frames")))
