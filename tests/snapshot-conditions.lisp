(in-package #:wasm-backend-lisp/tests)

;;; Slice 6 (#3): the snapshot conditions on the real engine. A call stopped in
;;; the debugger (inside the handler of a trap), a call running a host
;;; function, and a call on another instance of the same engine all refuse with
;;; wasm-call-running; host references in a mutable externref global or an
;;; externref table signal wasm-snapshot-value-error, and use-null goes on.

(defparameter *running-wat*
  "(module
     (import `h` `cb` (func $cb))
     (global $n (export `n`) (mut i32) (i32.const 0))
     (func (export `boom`) (result i32) (global.set $n (i32.const 1)) (unreachable))
     (func (export `viahost`) (call $cb) (global.set $n (i32.const 2))))")

(defun running-instance (&key (engine (engine)) (callback (lambda () nil)))
  "A *running-wat* instance on ENGINE whose import h.cb calls CALLBACK."
  (inst *running-wat*
        :engine engine
        :imports `(("h" . (("cb" . ,(host '() '() (lambda () (funcall callback) (values)))))))))

(deftest snapshot-refused-while-stopped
  (let* ((i (running-instance))
         (seen nil)
         (call nil)
         (result (run-stopping (lambda () (invoke i "boom" '()))
                               (lambda (c)
                                 (setf call (wasm-stop-call c)
                                       seen (caught (snapshot-instance i)))))))
    (ok (typep result 'wasm-trap) "the trap unwinds after the handler declines")
    (ok (typep seen 'wasm-call-running) "saving in the debugger: wasm-call-running")
    (when (typep seen 'wasm-call-running)
      (ok (typep seen 'wasm-snapshot-error))
      (ok (eq i (wasm-snapshot-error-instance seen)))
      (ok (member call (wasm-call-running-calls seen)) "the stopped call is among the calls")
      (ok (starts-with "cannot save an instance while a call runs" (princ-to-string seen))))
    (ok (null (engine-calls (instance-engine i))) "the call is over")
    (ok (typep (value-or-condition (snapshot-instance i)) 'wasm-module) "then saving works")))

(deftest snapshot-refused-from-a-host-function
  (let* ((seen :none)
         (i nil))
    (setf i (running-instance :callback (lambda () (setf seen (caught (snapshot-instance i))))))
    (ok (equal '() (value-or-condition (invoke i "viahost" '()))) "the call finishes")
    (ok (typep seen 'wasm-call-running) "a running call (in a host function) refuses")
    (ok (eql 2 (global-value (instance-export i "n"))))))

(deftest snapshot-refused-for-another-instance-of-the-engine
  (let* ((e (engine))
         (other (inst "(module (global $g (export `g`) (mut i32) (i32.const 4)))" :engine e))
         (seen :none)
         (i (running-instance :engine e :callback (lambda () (setf seen (caught (snapshot-instance other)))))))
    (ok (equal '() (value-or-condition (invoke i "viahost" '()))))
    (ok (typep seen 'wasm-call-running) "any running call on the engine refuses")
    (ok (typep (value-or-condition (snapshot-instance other)) 'wasm-module) "idle again: saved")))

(defparameter *host-ref-wat*
  "(module
     (global $n (export `n`) (mut i32) (i32.const 5))
     (global $x (export `x`) (mut externref) (ref.null extern))
     (table $et (export `et`) 3 externref)
     (func (export `xnull`) (result i32) (ref.is_null (global.get $x)))
     (func (export `enull`) (param i32) (result i32) (ref.is_null (table.get $et (local.get 0)))))")

(defvar *host-object* (list :a-host-object))

(defun host-ref-instance ()
  "A *host-ref-wat* instance holding *host-object* in global $x and element 1 of $et."
  (let ((i (inst *host-ref-wat*)))
    (setf (global-value (instance-export i "x")) *host-object*)
    (setf (table-ref (instance-export i "et") 1) *host-object*)
    i))

(deftest snapshot-host-reference-unhandled
  (let* ((i (host-ref-instance))
         (c (caught (snapshot-instance i))))
    (ok (typep c 'wasm-snapshot-value-error) "a host reference has no constant form")
    (when (typep c 'wasm-snapshot-value-error)
      (ok (eq i (wasm-snapshot-error-instance c)))
      (ok (eq (instance-export i "x") (wasm-snapshot-value-error-extern c)) "the global first")
      (ok (null (wasm-snapshot-value-error-index c)))
      (ok (eq *host-object* (wasm-snapshot-value-error-value c)))
      (ok (starts-with "no constant form for a value: global 1" (princ-to-string c))))))

(deftest snapshot-host-reference-use-null
  (let* ((i (host-ref-instance))
         (seen '())
         (snapshot (value-or-condition
                    (handler-bind ((wasm-snapshot-value-error
                                     (lambda (c)
                                       (push (list (wasm-snapshot-value-error-extern c)
                                                   (wasm-snapshot-value-error-index c))
                                             seen)
                                       (use-null c))))
                      (snapshot-instance i)))))
    (ok (typep snapshot 'wasm-module) "use-null: the snapshot goes on")
    (ok (equal (list (list (instance-export i "x") nil)
                     (list (instance-export i "et") 1))
               (reverse seen))
        "the global, then the table element")
    (when (typep snapshot 'wasm-module)
      (let ((loaded (value-or-condition (instantiate (engine) (read-wasm (write-wasm snapshot))))))
        (ok (typep loaded 'wasm-instance))
        (when (typep loaded 'wasm-instance)
          (ok (equal '(1) (invoke loaded "xnull" '())) "the global is null")
          (ok (equal '(1 1 1) (loop for e below 3 append (invoke loaded "enull" (list e))))
              "the table element is null")
          (ok (eql 5 (global-value (instance-export loaded "n"))) "the rest is saved")
          (ok (eq *host-object* (global-value (instance-export i "x"))) "the instance keeps its value"))))))
