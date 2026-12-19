(in-package #:wasm-backend-lisp/tests)

;;; Slice 5b (#2): each restart at each stop kind. Traps: retry-instruction after
;;; a fix, use-value, restart-frame and return-from-frame of the top, a middle
;;; and an entry frame, across a host function. Host errors: retry, use-value,
;;; restart-frame, return-from-frame. Breaks: continue, restart-frame,
;;; return-from-frame. After every kind of stop the engine stays usable.

(defparameter *fix-wat*
  "(module
     (type $v2i (func (result i32)))
     (global $dv (export `dv`) (mut i32) (i32.const 0))
     (memory (export `mem`) 1 3)
     (table (export `tab`) 2 funcref)
     (func $byl (export `byl`) (param $n i32) (result i32)
       (i32.div_s (i32.const 100) (local.get $n)))
     (func $byg (export `byg`) (result i32)
       (i32.div_s (i32.const 100) (global.get $dv)))
     (func $ld (export `ld`) (param i32) (result i32) (i32.load (local.get 0)))
     (func $nine (export `nine`) (type $v2i) (i32.const 9))
     (func $ic (export `ic`) (param i32) (result i32) (call_indirect (type $v2i) (local.get 0)))
     (func $boom (export `boom`) (result i32) (unreachable))
     (func $down (export `down`) (param i32) (result i32)
       (if (result i32) (i32.eqz (local.get 0))
         (then (i32.const 0))
         (else (call $down (i32.sub (local.get 0) (i32.const 1)))))))")

(deftest retry-instruction-after-a-fix
  (let ((i (inst *fix-wat*)))
    (testing "memory grown"
      (let* ((mem (instance-export i "mem"))
             (result (run-stopping (lambda () (invoke i "ld" '(65536)))
                                   (first-time (lambda (c)
                                                 (memory-grow mem 1)
                                                 (memory-write mem 65536 (octets 42 0 0 0))
                                                 (retry-instruction c)))
                                   :type 'wasm-memory-out-of-bounds)))
        (ok (equal '(42) result) (format nil "the load runs again in the grown memory: ~S" result))))
    (testing "table entry set"
      (let ((result (run-stopping (lambda () (invoke i "ic" '(1)))
                                  (first-time (lambda (c)
                                                (setf (table-ref (instance-export i "tab") 1)
                                                      (instance-export i "nine"))
                                                (retry-instruction c)))
                                  :type 'wasm-uninitialized-element)))
        (ok (equal '(9) result) (format nil "call_indirect runs again: ~S" result))))
    (testing "local set at fuel exhaustion"
      (let* ((seen '())
             (result (run-stopping
                      (lambda () (invoke i "byl" '(0) :fuel 1))
                      (first-time (lambda (c)
                                    (let ((call (wasm-stop-call c)))
                                      (setf seen (list :where (frame-where (top-frame c))
                                                       :fuel (call-fuel call)
                                                       :use-value (and (find-restart 'use-value c) t)
                                                       :retry (and (find-restart 'retry-instruction c) t)))
                                      (setf (frame-local (top-frame c) "n") 5)
                                      (setf (call-fuel call) 10)
                                      (retry-instruction c))))
                      :type 'wasm-fuel-exhausted)))
        (ok (equal '("byl" :local.get (:body 1)) (getf seen :where)) "stopped before the second instruction")
        (ok (eql 0 (getf seen :fuel)) "no fuel left")
        (ok (getf seen :retry))
        (ng (getf seen :use-value) "fuel exhaustion has no use-value")
        (ok (equal '(20) result) (format nil "local.get reads the new local: ~S" result))))
    (testing "global set at fuel exhaustion"
      (let ((result (run-stopping (lambda () (invoke i "byg" '() :fuel 1))
                                  (first-time (lambda (c)
                                                (setf (global-value (instance-export i "dv")) 4)
                                                (setf (call-fuel (wasm-stop-call c)) 10)
                                                (retry-instruction c)))
                                  :type 'wasm-fuel-exhausted)))
        (ok (equal '(25) result) (format nil "global.get reads the new global: ~S" result))))
    (testing "depth bound raised"
      (let* ((bound nil)
             (result (run-stopping (lambda () (invoke i "down" '(10) :max-depth 5))
                                   (first-time (lambda (c)
                                                 (let ((call (wasm-stop-call c)))
                                                   (setf bound (call-max-depth call))
                                                   (setf (call-max-depth call) 100)
                                                   (retry-instruction c))))
                                   :type 'wasm-call-stack-exhausted)))
        (ok (eql 5 bound))
        (ok (equal '(0) result) (format nil "the call goes deeper: ~S" result))))
    (ok (null (engine-calls (instance-engine i))))
    (ok (equal '(50) (invoke i "byl" '(2))) "a plain run afterwards")))

(deftest use-value-at-a-trap
  (let ((i (inst *fix-wat*)))
    (ok (equal '(7) (run-stopping (lambda () (invoke i "byl" '(0)))
                                  (first-time (lambda (c) (use-value '(7) c)))
                                  :type 'wasm-integer-divide-by-zero))
        "the division is skipped, 7 its result")
    (ok (equal '(-1) (run-stopping (lambda () (invoke i "byl" '(0)))
                                   (first-time (lambda (c) (use-value (list #xFFFFFFFF) c)))
                                   :type 'wasm-integer-divide-by-zero))
        "converted against the result type")
    (let* ((refused nil)
           (result (run-stopping (lambda () (invoke i "byl" '(0)))
                                 (first-time (lambda (c)
                                               (setf refused (caught (use-value (list 1.5d0 2) c)))
                                               (use-value '(3) c)))
                                 :type 'wasm-integer-divide-by-zero)))
      (ok (typep refused 'wasm-value-error) "values that do not fit: wasm-value-error at the stop")
      (ok (equal '(3) result) "the stop is still there after the refusal"))
    (let ((restarts nil))
      (run-stopping (lambda () (invoke i "boom" '()))
                    (lambda (c)
                      (setf restarts (list (and (find-restart 'use-value c) t)
                                           (and (find-restart 'retry-instruction c) t)
                                           (and (find-restart 'restart-frame c) t)
                                           (and (find-restart 'return-from-frame c) t))))
                    :type 'wasm-unreachable)
      (ok (equal '(nil t t t) restarts) "unreachable: no use-value; retry, restart-frame, return-from-frame"))))

(defun chain-restart (action frame-name &optional values)
  "outer(10) on a fresh chain: at the trap set $d to 2 and leaf's $x to 99, then
ACTION (:restart or :return with VALUES) on the frame of FRAME-NAME. Returns
(result entries-of-leaf host-unwinds host-calls engine-calls)."
  (multiple-value-bind (i record) (chain-instance)
    (let ((result (run-stopping
                   (lambda () (invoke i "outer" '(10) :fuel 100000))
                   (first-time (lambda (c)
                                 (setf (global-value (instance-export i "d")) 2)
                                 (setf (frame-local (top-frame c) "x") 99)
                                 (let ((frame (frame-named c frame-name)))
                                   (ecase action
                                     (:restart (restart-frame frame c))
                                     (:return (return-from-frame frame values c))))))
                   :type 'wasm-trap)))
      (list result
            (global-value (instance-export i "entries"))
            (chain-host-unwinds record)
            (chain-host-calls record)
            (engine-calls (instance-engine i))))))

(deftest restart-frame-at-a-trap
  ;; (result leaf-entries host-unwinds host-calls engine-calls)
  (ok (equal '((101020) 2 0 1 ()) (chain-restart :restart "leaf"))
      "the top frame, with its original argument 10 (not 20, not 99)")
  (ok (equal '((101020) 2 0 1 ()) (chain-restart :restart "inner")) "a middle frame")
  (ok (equal '((101020) 2 0 1 ()) (chain-restart :restart "mid"))
      "an entry frame called back from the host; the host is not unwound")
  (ok (equal '((101020) 2 1 2 ()) (chain-restart :restart "outer"))
      "the outermost frame, below the host function: the host unwinds and runs again"))

(deftest return-from-frame-at-a-trap
  (ok (equal '((101087) 1 0 1 ()) (chain-restart :return "leaf" '(77))) "the top frame")
  (ok (equal '((101009) 1 0 1 ()) (chain-restart :return "leaf" (list #xFFFFFFFF)))
      "values converted (unsigned in, signed out)")
  (ok (equal '((101005) 1 0 1 ()) (chain-restart :return "inner" '(5))) "a middle frame")
  (ok (equal '((100003) 1 0 1 ()) (chain-restart :return "mid" '(3)))
      "an entry frame: the host's invoke returns the values")
  (ok (equal '((9) 1 1 1 ()) (chain-restart :return "outer" '(9)))
      "the outermost frame: invoke returns them, the host unwinds"))

;;; Host errors

(defparameter *flaky-wat*
  "(module
     (import `h` `flaky` (func $flaky (param i32) (result i32)))
     (func $hcall (export `hcall`) (param $n i32) (result i32)
       (i32.add (i32.const 1) (call $flaky (local.get $n))))
     (func $htop (export `htop`) (param $n i32) (result i32)
       (i32.mul (i32.const 10) (call $hcall (local.get $n)))))")

(defun host-error-run (on-stop)
  "htop(5) on a fresh instance whose host function flaky errs on its first call
only, else returns twice its argument; ON-STOP at the wasm-host-error. Returns
(result flaky-calls engine-calls)."
  (let* ((calls 0)
         (i (inst *flaky-wat*
                  :imports `(("h" . (("flaky" . ,(host '(:i32) '(:i32)
                                                      (lambda (x)
                                                        (if (= 1 (incf calls))
                                                            (error "flaky")
                                                            (* 2 x)))
                                                      :name "flaky")))))))
         (result (run-stopping (lambda () (invoke i "htop" '(5)))
                               (first-time on-stop)
                               :type 'wasm-host-error)))
    (list result calls (engine-calls (instance-engine i)))))

(deftest restarts-at-a-host-error
  (let ((seen '()))
    (host-error-run (lambda (c)
                      (setf seen (list :where (mapcar #'frame-where (stop-frames c))
                                       :restarts (mapcar (lambda (name) (and (find-restart name c) t))
                                                         '(use-value retry-instruction
                                                           restart-frame return-from-frame))))))
    (ok (equal '(("hcall" :call (:body 2)) ("htop" :call (:body 2))) (getf seen :where))
        "the frames below the host function")
    (ok (equal '(t t t t) (getf seen :restarts))))
  ;; (result flaky-calls engine-calls)
  (ok (equal '((110) 2 ()) (host-error-run (lambda (c) (retry-instruction c))))
      "retry-instruction calls the host function again")
  (ok (equal '((50) 1 ()) (host-error-run (lambda (c) (use-value '(4) c)))) "use-value")
  (ok (equal '((110) 2 ()) (host-error-run (lambda (c) (restart-frame (frame-named c "hcall") c))))
      "restart-frame of the frame that called the host")
  (ok (equal '((110) 2 ()) (host-error-run (lambda (c) (restart-frame (frame-named c "htop") c))))
      "restart-frame of the entry frame")
  (ok (equal '((70) 1 ()) (host-error-run (lambda (c) (return-from-frame (frame-named c "hcall") '(7) c))))
      "return-from-frame of the caller")
  (ok (equal '((3) 1 ()) (host-error-run (lambda (c) (return-from-frame (frame-named c "htop") '(3) c))))
      "return-from-frame of the entry frame"))

;;; Breaks

(deftest restarts-at-a-break
  (let ((i (inst *step-wat*)))
    (ok (equal '(10) (run-stopping (lambda () (invoke i "main" '(3) :step t))
                                   (lambda (c) (continue c))
                                   :type 'wasm-stepped))
        "continue at a step stop: the call runs to its end")
    (ok (equal '(10) (value-or-condition (invoke i "main" '(3) :step t)))
        "an unhandled break goes on")
    (ok (equal '(42) (run-stopping (lambda () (invoke i "main" '(3) :step t))
                                   (lambda (c) (return-from-frame (top-frame c) '(42) c))
                                   :type 'wasm-stepped))
        "return-from-frame of the entry frame at a step stop")
    (let ((bp (value-or-condition (add-breakpoint (instance-export i "sq")))))
      (unwind-protect
           (progn
             (ok (equal '(101) (run-stopping (lambda () (invoke i "main" '(3)))
                                             (lambda (c) (return-from-frame (top-frame c) '(100) c))
                                             :type 'wasm-breakpoint-reached))
                 "return-from-frame of the callee at a breakpoint")
             (let* ((stops 0)
                    (result (run-stopping (lambda () (invoke i "main" '(3)))
                                          (lambda (c)
                                            (when (= 1 (incf stops))
                                              (restart-frame (frame-named c "main") c)))
                                          :type 'wasm-breakpoint-reached)))
               (ok (equal '(10) result) "restart-frame of the caller at a breakpoint")
               (ok (eql 2 stops) "the restarted caller reaches the breakpoint again")))
        (when (typep bp 'wasm-breakpoint)
          (remove-breakpoint bp))))
    (ok (null (engine-calls (instance-engine i))))))

;;; After every kind of stop

(defun abort-at (type thunk)
  "Run THUNK, leaving at the first stop of TYPE by a non-local exit (the
caller's abort). Returns engine-calls during the stop, :NONE when no stop came.
THUNK must not catch errors itself (its handler would run before this one)."
  (let ((calls :none))
    (value-or-condition
     (block run
       (handler-bind ((wasm-stop (lambda (c)
                                   (when (typep c type)
                                     (setf calls (engine-calls (call-engine (wasm-stop-call c))))
                                     (return-from run)))))
         (funcall thunk))))
    calls))

(deftest engine-usable-after-each-stop-kind
  (let* ((e (engine))
         (fix (inst *fix-wat* :engine e))
         (steps (inst *step-wat* :engine e))
         (errs (inst "(module (import `h` `bad` (func $bad)) (func (export `f`) (call $bad)))"
                     :engine e
                     :imports `(("h" . (("bad" . ,(host '() '() (lambda () (error "bad")))))))))
         (bp nil))
    (flet ((usable (what calls)
             (ok (and (listp calls) (= 1 (length calls))) (format nil "~A: one call during the stop" what))
             (ok (null (engine-calls e)) (format nil "~A: no call left" what))
             (ok (null *current-call*) (format nil "~A: *current-call* unbound" what))
             (ok (equal '(50) (value-or-condition (invoke fix "byl" '(2)))) (format nil "~A: next invoke" what))
             (ok (equal '(10) (value-or-condition (invoke steps "main" '(3)))) (format nil "~A: and another" what))))
      (usable "trap" (abort-at 'wasm-integer-divide-by-zero (lambda () (invoke fix "byl" '(0)))))
      (usable "fuel" (abort-at 'wasm-fuel-exhausted (lambda () (invoke fix "down" '(100) :fuel 20))))
      (usable "depth" (abort-at 'wasm-call-stack-exhausted (lambda () (invoke fix "down" '(100) :max-depth 20))))
      (usable "host error" (abort-at 'wasm-host-error (lambda () (invoke errs "f" '()))))
      (usable "step" (abort-at 'wasm-stepped (lambda () (invoke steps "main" '(3) :step t))))
      (setf bp (value-or-condition (add-breakpoint (instance-export steps "sq"))))
      (usable "breakpoint" (abort-at 'wasm-breakpoint-reached (lambda () (invoke steps "main" '(3)))))
      (when (typep bp 'wasm-breakpoint)
        (remove-breakpoint bp))
      (usable "restart then trap"
              (abort-at 'wasm-unreachable
                        (lambda ()
                          (handler-bind ((wasm-unreachable (first-time (lambda (c) (restart-frame (top-frame c) c)))))
                            (invoke fix "boom" '()))))))))
