(in-package #:wasm-backend-lisp/tests)

;;; Slice 4b: depth and fuel. Wasm calls never recurse on the Lisp stack: deep
;;; recursion completes, and running out is the protocol's condition, never a
;;; Lisp stack overflow. Fuel: one unit per instruction executed.

(defparameter *limits-wat*
  "(module
     (import `h` `host-down` (func $host-down (param i32) (result i32)))
     (import `h` `host-count` (func $host-count (param i32)))
     (func $down (export `down`) (param i32) (result i32)
       (if (result i32) (i32.eqz (local.get 0))
         (then (i32.const 0))
         (else (call $down (i32.sub (local.get 0) (i32.const 1))))))
     (func $runaway (export `runaway`) (call $runaway))
     (func $spin (export `spin`) (loop $l (br $l)))
     (func $count (export `count`) (param i32)
       (loop $l (br_if $l (local.tee 0 (i32.sub (local.get 0) (i32.const 1))))))
     (func (export `call-count`) (param i32) (call $count (local.get 0)))
     (func (export `via-host`) (param i32) (result i32) (call $host-down (local.get 0)))
     (func (export `count-via-host`) (param i32) (call $host-count (local.get 0))))")

(defun limits-instance (&key (engine (engine)))
  "host-down calls down, host-count calls count with a large fuel of its own:
nested calls, which count toward the running call."
  (let ((instance nil))
    (setf instance
          (inst *limits-wat*
                :engine engine
                :imports `(("h" . (("host-down" . ,(host '(:i32) '(:i32)
                                                        (lambda (n)
                                                          (first (invoke instance "down" (list n)
                                                                         :max-depth 1000000)))))
                                   ("host-count" . ,(host '(:i32) '()
                                                         (lambda (n)
                                                           (invoke instance "count" (list n)
                                                                   :fuel 1000000)
                                                           (values)))))))))
    instance))

(deftest deep-recursion-is-not-lisp-recursion
  (let ((i (limits-instance :engine (engine :max-depth 100000))))
    (ok (equal '(0) (invoke i "down" '(50000))) "50 001 wasm frames complete")
    (let ((c (caught (invoke i "down" '(200000)))))
      (ok (typep c 'wasm-call-stack-exhausted)
          (format nil "past 100 000 frames: call stack exhausted, got ~A" c)))
    (let ((c (caught (invoke i "runaway" '()))))
      (ok (typep c 'wasm-call-stack-exhausted) "runaway recursion stops")
      (ok (and (typep c 'wasm-trap) (equal "call stack exhausted" (wasm-trap-message c)))))
    (ok (equal '(0) (invoke i "down" '(50000))) "the instance runs on")))

(deftest depth-bound-is-exact
  (let* ((i (limits-instance :engine (engine :max-depth 10)))
         (down (func-named (instance-module i) "down")))
    (ok (equal '(0) (invoke i "down" '(9))) "10 frames fit in max-depth 10")
    (let ((c (caught (invoke i "down" '(10)))))
      (ok (typep c 'wasm-call-stack-exhausted) "the 11th frame does not")
      (when (typep c 'wasm-trap)
        (ok (eq down (wasm-trap-field c)) "field: the caller")
        (ok (equal '(:body 2 :else 3) (wasm-trap-path c))
            (format nil "path: the call in the caller, got ~S" (wasm-trap-path c)))
        (ok (eq (instruction-at down '(:body 2 :else 3)) (wasm-trap-instruction c))
            "instruction: the call")))
    (ok (equal '(0) (invoke i "down" '(20) :max-depth 21)) "the call's max-depth wins")
    (ok (typep (caught (invoke i "down" '(5) :max-depth 5)) 'wasm-call-stack-exhausted))
    (ok (equal '(0) (invoke i "down" '(9))) "the engine's bound again")
    (setf (engine-max-depth (instance-engine i)) 30)
    (ok (equal '(0) (invoke i "down" '(29))) "engine-max-depth is setf-able")))

(deftest depth-counts-through-host-callbacks
  ;; via-host (1 frame) -> host-down (a host function: no wasm frame) -> down(10)
  ;; (11 frames): 12 wasm frames. The nested call's own :max-depth is ignored.
  (let ((i (limits-instance)))
    (ok (equal '(0) (invoke i "via-host" '(10) :max-depth 12)) "12 frames fit in 12")
    (ok (typep (caught (invoke i "via-host" '(10) :max-depth 11)) 'wasm-call-stack-exhausted)
        "not in 11")))

(deftest fuel-counts-instructions
  ;; count(3): loop (1) + 3 iterations of local.get, i32.const, i32.sub,
  ;; local.tee, br_if (15) = 16 instructions.
  (let* ((i (limits-instance))
         (count (func-named (instance-module i) "count")))
    (ok (equal '() (invoke i "count" '(3) :fuel 16)) "16 units run 16 instructions")
    (let ((c (caught (invoke i "count" '(3) :fuel 15))))
      (ok (typep c 'wasm-fuel-exhausted) "15 do not")
      (when (typep c 'wasm-trap)
        (ok (equal "fuel exhausted" (wasm-trap-message c)))
        (ok (eq count (wasm-trap-field c)) "field: the function running")
        (ok (equal '(:body 0 4) (wasm-trap-path c))
            (format nil "the 16th instruction, br_if, did not run: ~S" (wasm-trap-path c)))
        (ok (eq (instruction-at count '(:body 0 4)) (wasm-trap-instruction c)))))
    (ok (equal '() (invoke i "call-count" '(3) :fuel 18))
        "a call costs its instruction: local.get + call + 16")
    (ok (typep (caught (invoke i "call-count" '(3) :fuel 17)) 'wasm-fuel-exhausted))
    (ok (typep (caught (invoke i "count" '(3) :fuel 0)) 'wasm-fuel-exhausted) "no fuel, nothing runs")))

(deftest fuel-stops-loops
  (let ((i (limits-instance)))
    (ok (typep (caught (invoke i "spin" '() :fuel 100000)) 'wasm-fuel-exhausted) "an endless loop stops")
    (ok (typep (caught (invoke i "runaway" '() :fuel 1000 :max-depth 1000000)) 'wasm-fuel-exhausted)
        "recursion consumes fuel too"))
  (let ((i (limits-instance :engine (engine :fuel 20))))
    (ok (typep (caught (invoke i "spin" '())) 'wasm-fuel-exhausted) "the engine's fuel bounds every call")
    (ok (equal '() (invoke i "count" '(3))) "16 of 20")
    (ok (equal '() (invoke i "count" '(3))) "each call starts with the full bound")
    (ok (typep (caught (invoke i "count" '(5))) 'wasm-fuel-exhausted) "26 of 20")
    (ok (equal '() (invoke i "count" '(5) :fuel 26)) "the call's fuel wins")
    (setf (engine-fuel (instance-engine i)) nil)
    (ok (equal '() (invoke i "count" '(1000))) "engine-fuel NIL: no bound")))

(deftest fuel-counts-through-host-callbacks
  ;; count-via-host(3): local.get + call (2) -> host-count -> count(3) (16) = 18.
  ;; The nested call's :fuel 1000000 is ignored.
  (let ((i (limits-instance)))
    (ok (equal '() (invoke i "count-via-host" '(3) :fuel 18)) "18 units are enough")
    (let ((c (caught (invoke i "count-via-host" '(3) :fuel 17))))
      (ok (typep c 'wasm-fuel-exhausted) "17 are not")
      (ok (and (typep c 'wasm-trap) (eq (func-named (instance-module i) "count") (wasm-trap-field c)))
          "it runs out inside the nested call"))))
