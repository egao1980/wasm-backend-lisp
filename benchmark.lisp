;;; Run with cl-repo run -- sbcl --no-userinit --no-sysinit --script benchmark.lisp
(require :asdf)
(asdf:load-system "wasm-backend-lisp")

(defpackage #:wasm-backend-lisp/benchmark (:use #:cl))
(in-package #:wasm-backend-lisp/benchmark)

(defparameter *micro*
  (stack-wasm:instantiate
   (make-instance 'wasm-backend-lisp:lisp-engine)
   (stack-wasm:read-wat "(module
(func $id (export \"id\") (param i32) (result i32) local.get 0)
(func (export \"call\") (param i32) (result i32)
 loop local.get 0 call $id i32.const 1 i32.sub local.tee 0 br_if 0 end local.get 0)
(func (export \"block\") (param i32) (result i32)
 loop local.get 0 if local.get 0 i32.const 1 i32.sub local.set 0 end local.get 0 br_if 0 end local.get 0)
(func (export \"f32\") (param i32) (result i32) (local f32)
 loop local.get 1 f32.const 0.999 f32.mul f32.const 0.03 f32.add local.set 1
 local.get 0 i32.const 1 i32.sub local.tee 0 br_if 0 end local.get 1 i32.reinterpret_f32)
(func (export \"f64\") (param i32) (result i64) (local f64)
 loop local.get 1 f64.const 0.999 f64.mul f64.const 0.03 f64.add local.set 1
 local.get 0 i32.const 1 i32.sub local.tee 0 br_if 0 end local.get 1 i64.reinterpret_f64))")))

(defun measure (which n calls expected)
  (let ((f (stack-wasm:instance-export *micro* which)) (args (list n)) (result nil))
    (assert (= (first (stack-wasm:invoke *micro* f args)) expected))
    (let ((before (sb-ext:get-bytes-consed)) (start (get-internal-run-time)))
      (dotimes (i calls) (setf result (first (stack-wasm:invoke *micro* f args))))
      (let ((elapsed (- (get-internal-run-time) start))
            (bytes (- (sb-ext:get-bytes-consed) before)))
        (assert (= result expected))
        (list (/ (* 1000d0 elapsed) internal-time-units-per-second) bytes)))))

(format t "~&~A ~A / wasm-backend-lisp ~A~%kernel    CPU ms         bytes~%"
        (lisp-implementation-type) (lisp-implementation-version)
        (asdf:component-version (asdf:find-system "wasm-backend-lisp")))

(dolist (test '(("id" 10 150000 10)
                ("call" 500000 1 0)
                ("block" 1000000 1 0)
                ("f32" 100000 1 1106247743)
                ("f64" 100000 1 4629137466983448389)))
  (let ((samples (loop repeat 5 collect (apply #'measure test))))
    (destructuring-bind (ms bytes) (third (sort samples #'< :key #'first))
      (format t "~5A ~10,3F ~13D~%" (first test) ms bytes))))
