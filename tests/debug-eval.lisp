(in-package #:wasm-backend-lisp/tests)

;;; Slice 5b (#2): eval-in-frame at a stop: read and write locals, call
;;; functions, a trap inside is a nested stop with its own restarts, depth and
;;; fuel count toward the call, another thread is refused.

(defparameter *eval-wat*
  "(module
     (func $sq (param $x i32) (result i32) (i32.mul (local.get $x) (local.get $x)))
     (func $down (param i32) (result i32)
       (if (result i32) (i32.eqz (local.get 0))
         (then (i32.const 0))
         (else (call $down (i32.sub (local.get 0) (i32.const 1))))))
     (func $spin (loop $l (br $l)))
     (func $work (export `work`) (param $a i32) (param $b i32) (result i32) (local $t i32)
       (local.set $t (i32.add (local.get $a) (local.get $b)))
       (i32.div_s (local.get $t) (local.get $b)))
     (func $top (export `top`) (param $a i32) (param $b i32) (result i32)
       (call $work (local.get $a) (local.get $b))))")

(defun eval-at-trap (function)
  "top(6, 0) with :max-depth 10 and :fuel 100000 traps in work (depth 2). Calls
FUNCTION with the condition and work's frame inside the handler, then
use-value (2). Returns (values result what-function-returned)."
  (let* ((i (inst *eval-wat*))
         (seen nil)
         (result (run-stopping (lambda () (invoke i "top" '(6 0) :max-depth 10 :fuel 100000))
                               (first-time (lambda (c)
                                             (setf seen (funcall function c (top-frame c)))
                                             (use-value '(2) c)))
                               :type 'wasm-integer-divide-by-zero)))
    (values result seen)))

(deftest eval-in-frame-locals
  (multiple-value-bind (result seen)
      (eval-at-trap (lambda (c frame)
                      (declare (ignore c))
                      (list :read (value-or-condition (eval-in-frame frame "(local.get $t)"))
                            :params (value-or-condition
                                     (eval-in-frame frame "(local.get $a) (local.get $b)"))
                            :write (value-or-condition
                                    (eval-in-frame frame "(local.set $b (i32.const 3))"))
                            :local (value-or-condition (frame-local frame "b"))
                            :use (value-or-condition
                                  (eval-in-frame frame "(i32.div_s (local.get $t) (local.get $b))"))
                            :tee (value-or-condition
                                  (eval-in-frame frame "(local.tee $a (i32.const -4))"))
                            :locals (value-or-condition (frame-locals frame))
                            :operands (value-or-condition (frame-operands frame)))))
    (ok (equal '(2) result) "use-value after the evals: the call finishes")
    (ok (equal '(6) (getf seen :read)) "read a local by name")
    (ok (equal '(6 0) (getf seen :params)) "several values")
    (ok (equal '() (getf seen :write)) "local.set leaves nothing")
    (ok (eql 3 (getf seen :local)) "and wrote the frame's local")
    (ok (equal '(2) (getf seen :use)) "the new value is seen")
    (ok (equal '(-4) (getf seen :tee)))
    (ok (equal '(-4 3 6) (getf seen :locals)) "the frame's locals after the evals")
    (ok (equal '(6 0) (getf seen :operands)) "the operand stack of the frame is untouched")))

(deftest eval-in-frame-calls-depth-and-fuel
  (multiple-value-bind (result seen)
      (eval-at-trap
       (lambda (c frame)
         (let ((call (wasm-stop-call c)))
           ;; LIST evaluates left to right: each value is read where it stands.
           (list :sq (value-or-condition (eval-in-frame frame "(call $sq (i32.const 4))"))
                 :fuel-before (call-fuel call)
                 :add (value-or-condition (eval-in-frame frame "(i32.add (i32.const 1) (i32.const 2))"))
                 :fuel-after (call-fuel call)
                 :down (value-or-condition (eval-in-frame frame "(call $down (i32.const 5))"))
                 :too-deep (value-or-condition (eval-in-frame frame "(call $down (i32.const 20))"))
                 :depth (call-depth call)
                 :no-fuel (progn (setf (call-fuel call) 50)
                            (value-or-condition (eval-in-frame frame "(call $spin)")))
                 :refuel (progn (setf (call-fuel call) 1000) (call-fuel call))
                 :live (frame-live-p frame)))))
    (ok (equal '(2) result) "the stopped call finishes after the evals")
    (ok (equal '(16) (getf seen :sq)) "call a function of the instance")
    (ok (and (integerp (getf seen :fuel-before)) (integerp (getf seen :fuel-after))
             (= 3 (- (getf seen :fuel-before) (getf seen :fuel-after))))
        "three instructions cost the call three units of fuel")
    (ok (equal '(0) (getf seen :down)) "6 more frames fit under :max-depth 10")
    (ok (typep (getf seen :too-deep) 'wasm-call-stack-exhausted)
        "21 more frames do not: depth counts toward the call")
    (ok (eql 2 (getf seen :depth)) "the nested stops unwound to the stopped frames")
    (ok (typep (getf seen :no-fuel) 'wasm-fuel-exhausted) "fuel counts toward the call")
    (ok (eql 1000 (getf seen :refuel)))
    (ok (getf seen :live) "the stopped frame is still live after nested stops unwound")))

(deftest eval-in-frame-nested-stop
  (multiple-value-bind (result seen)
      (eval-at-trap
       (lambda (c frame)
         (let ((nested-call nil)
               (nested-restarts nil))
           (list :use-value
                 (value-or-condition
                  (handler-bind ((wasm-trap
                                   (lambda (c2)
                                     (setf nested-call (wasm-stop-call c2)
                                           nested-restarts
                                           (list (and (find-restart 'use-value c2) t)
                                                 (and (find-restart 'retry-instruction c2) t)))
                                     (use-value '(42) c2))))
                    (eval-in-frame frame "(i32.add (i32.const 1) (i32.div_s (i32.const 1) (i32.const 0)))")))
                 :same-call (eq nested-call (wasm-stop-call c))
                 :restarts nested-restarts
                 :unwound (value-or-condition
                           (eval-in-frame frame "(i32.div_s (i32.const 1) (i32.const 0))"))
                 :live (frame-live-p frame)
                 :after (value-or-condition (eval-in-frame frame "(local.get $a)"))))))
    (ok (equal '(2) result))
    (ok (equal '(43) (getf seen :use-value)) "a trap inside has its own use-value")
    (ok (getf seen :same-call) "the nested stop is a stop of the same call")
    (ok (equal '(t t) (getf seen :restarts)) "use-value and retry-instruction of the nested trap")
    (ok (typep (getf seen :unwound) 'wasm-integer-divide-by-zero) "unhandled: it unwinds the eval only")
    (ok (getf seen :live))
    (ok (equal '(6) (getf seen :after)) "the frame still evaluates")))

(deftest eval-in-frame-other-thread
  (multiple-value-bind (result seen)
      (eval-at-trap
       (lambda (c frame)
         (declare (ignore c))
         (list :eval (in-thread (lambda () (eval-in-frame frame "(local.get $a)")))
               :read (in-thread (lambda () (frame-locals frame)))
               :here (value-or-condition (eval-in-frame frame "(local.get $a)")))))
    (ok (equal '(2) result))
    (ok (access-error-p (getf seen :eval) "not the call's thread")
        (format nil "eval-in-frame from another thread is refused, got ~S" (getf seen :eval)))
    (ok (equal '(6 0 6) (getf seen :read)) "readers work from another thread during the stop")
    (ok (equal '(6) (getf seen :here)) "the call's thread evaluates")))
