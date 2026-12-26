(in-package #:wasm-backend-lisp/tests)

;;; Slice 5b (#2): interrupt an endless loop from another thread. The looping
;;; call has a fuel bound as a hang guard: without interrupt it ends in
;;; wasm-fuel-exhausted (some seconds) and the assertions fail; every wait and
;;; join has a deadline.

(defparameter *spin-wat*
  "(module
     (func $spin (export `spin`) (result i32)
       (loop $l (br $l))
       (i32.const 0)))")

(defparameter *spin-fuel* 200000000
  "The hang guard: about 7 s of looping on SBCL, far more than the test needs.")

(deftest interrupt-continue-and-unwind
  (let* ((e (engine))
         (i (inst *spin-wat* :engine e))
         (stopped (concurrency-protocol:make-semaphore))
         (resume (concurrency-protocol:make-semaphore))
         (stops 0)
         (worker
           (spawn (lambda ()
                    (handler-case
                        (handler-bind ((wasm-interrupted
                                         (lambda (c)
                                           (when (= 1 (incf stops))
                                             (concurrency-protocol:signal-semaphore stopped)
                                             (concurrency-protocol:wait-on-semaphore resume :timeout 20)
                                             (continue c)))))
                          (list :returned (invoke i "spin" '() :fuel *spin-fuel*)))
                      (wasm-interrupted (c) (list :interrupted c))
                      (error (c) (list :error c))))))
         (call (wait-until (lambda () (first (engine-calls e)))))
         (seen '()))
    (ok (typep call 'wasm-call) "engine-calls lists the running call")
    (when call
      (ok (eq e (call-engine call)))
      (ok (interrupt-call call) "interrupt-call: true for a running call")
      (ok (concurrency-protocol:wait-on-semaphore stopped :timeout 20) "it stops")
      ;; Stopped in the worker; read its frames from this thread.
      (setf seen (value-or-condition
                  (let ((frames (call-frames call)))
                    (list :calls (engine-calls e)
                          :count (length frames)
                          :function (frame-function (first frames))
                          :name (frame-name (first frames))
                          :live (frame-live-p (first frames))))))
      (concurrency-protocol:signal-semaphore resume)
      ;; Interrupt again until the worker is done: the second stop unwinds.
      (wait-until (lambda ()
                    (or (not (concurrency-protocol:thread-alive-p worker))
                        (progn (interrupt-call call) nil)))
                  :timeout 30))
    (let ((outcome (join worker)))
      (ok (and (consp seen) (equal (list call) (getf seen :calls))) "the stopped call is still listed")
      (ok (and (consp seen) (eql 1 (getf seen :count))) "one frame")
      (ok (and (consp seen) (eq (instance-export i "spin") (getf seen :function))))
      (ok (and (consp seen) (getf seen :live)) "frames readable from another thread while stopped")
      (ok (eql 2 stops) (format nil "two stops, got ~D" stops))
      (ok (and (consp outcome) (eq :interrupted (first outcome)))
          (format nil "the second interrupt unwinds the call: ~S" outcome))
      (when (and (consp outcome) (eq :interrupted (first outcome)))
        (let ((c (second outcome)))
          (ok (equal "interrupted" (wasm-trap-message c)))
          (ok (eq call (wasm-stop-call c)))
          (ok (eq (export-func i "spin") (wasm-trap-field c)) "field: the func running")))
      (ok (null (engine-calls e)) "nothing running")
      (ok (and call (null (interrupt-call call))) "interrupt-call of a finished call: NIL")
      (ok (equal '(0) (value-or-condition (invoke (inst "(module (func (export `z`) (result i32) (i32.const 0)))"
                                                        :engine e)
                                                  "z" '())))
          "the engine runs on"))))

(deftest on-start-hands-over-the-call
  (let* ((e (engine))
         (calls '())
         (i nil)
         (back (make-host-function '(() ())
                                   (lambda ()
                                     (invoke i "one" '() :on-start (lambda (c) (push c calls)))
                                     (values)))))
    (setf i (inst "(module
                     (import `env` `back` (func $back))
                     (func (export `one`) (result i32) (i32.const 1))
                     (func (export `out`) (call $back)))"
                  :engine e :imports `(("env" . (("back" . ,back))))))
    (flet ((note-call (c) (push (list c (engine-calls e) (call-depth c)) calls)))
      (ok (equal '(1) (invoke i "one" '() :on-start #'note-call)))
      (destructuring-bind (call running depth) (first calls)
        (ok (equal (list call) running) "the new call is listed")
        (ok (eql 0 depth) "before the first instruction")
        (ok (null (interrupt-call call)) "finished by now"))
      (testing "an interrupt from ON-START stops exactly this call"
        (ok (typep (value-or-condition
                    (invoke (inst *spin-wat* :engine e) "spin" '() :fuel *spin-fuel* :on-start #'interrupt-call))
                   'wasm-interrupted)))
      (setf calls '())
      (invoke i "out" '() :on-start (lambda (c) (push c calls)))
      (ok (and (= 2 (length calls)) (eq (first calls) (second calls)))
          "a call from a host function joins the running call")
      (setf calls '())
      (handler-bind ((wasm-stepped #'continue))
        (invoke i "one" '() :step t :on-start #'note-call))
      (ok (= 1 (length calls)) "with :step"))))

(deftest interrupt-then-step-and-return
  (let* ((e (engine))
         (i (inst *spin-wat* :engine e))
         (seen '())
         (worker
           (spawn (lambda ()
                    (handler-case
                        (handler-bind ((wasm-stop
                                         (lambda (c)
                                           (typecase c
                                             (wasm-interrupted
                                              (push (list :interrupted
                                                          (mapcar (lambda (name) (and (find-restart name c) t))
                                                                  '(continue step-into step-over step-out
                                                                    restart-frame return-from-frame)))
                                                    seen)
                                              (step-into c))
                                             (wasm-stepped
                                              (push (list :stepped (frame-where (top-frame c))) seen)
                                              (return-from-frame (top-frame c) '(7) c))))))
                          (list :returned (invoke i "spin" '() :fuel *spin-fuel*)))
                      (error (c) (list :error c))))))
         (call (wait-until (lambda () (first (engine-calls e))))))
    (ok (typep call 'wasm-call) "engine-calls lists the running call")
    (when call
      (ok (interrupt-call call)))
    (let ((outcome (join worker)))
      (ok (equal '(:returned (7)) outcome) (format nil "return-from-frame ends the loop: ~S" outcome))
      (ok (equal '((:stepped ("spin" :br (:body 0 0)))
                   (:interrupted (t t t t t t)))
                 seen)
          (format nil "interrupted, then a step into the loop's br: ~S" seen))
      (ok (null (engine-calls e)))
      (ok (and call (null (interrupt-call call))) "finished: NIL"))))
