(in-package #:wasm-backend-lisp/tests)

;;; WebAssembly 3.0 slice 4 (wasm-backend-lisp#10): exceptions in the
;;; interpreter. A throw unwinds the interpreter's own frames to the nearest
;;; try_table that catches it; an uncaught one is signalled at the throw site.

(defparameter *exn-wat*
  "(module
     (import `h` `cb` (func $cb (param i32)))
     (tag $e (export `e`) (param i32))
     (tag $other)
     (func $thrower (param i32) (throw $e (local.get 0)))
     (func $deep (param i32)
       (if (i32.eqz (local.get 0))
         (then (call $thrower (i32.const 7)))
         (else (call $deep (i32.sub (local.get 0) (i32.const 1))))))
     (func (export `catch-deep`) (param i32) (result i32)
       (block $h (result i32)
         (try_table (catch $e $h) (call $deep (local.get 0)))
         (i32.const -1)))
     (func (export `catch-all`) (result i32)
       (block $h
         (try_table (catch_all $h) (throw $other)))
       (i32.const 1))
     (func (export `rethrow`) (param i32) (result i32)
       (block $outer (result i32)
         (try_table (catch $e $outer)
           (block $h (result i32 exnref)
             (try_table (catch_ref $e $h) (call $thrower (local.get 0)))
             (unreachable))
           (throw_ref))
         (i32.const -1)))
     (func (export `through-host`) (param i32) (result i32)
       (block $h (result i32)
         (try_table (catch $e $h) (call $cb (local.get 0)))
         (i32.const -1)))
     (func (export `uncaught`) (param i32) (call $thrower (local.get 0)))
     (func (export `no-catch-trap`) (result i32)
       (block $h
         (try_table (catch_all $h) (unreachable)))
       (i32.const 0)))")

(defun exn-instance (&key (callback (lambda (x) (declare (ignore x)) (values))))
  "An instance of *EXN-WAT*, the host import h.cb calling CALLBACK."
  (inst *exn-wat* :imports `(("h" . (("cb" . ,(host '(:i32) '() callback)))))))

(deftest exceptions-caught
  (let ((i (exn-instance)))
    (ok (equal '(7) (invoke i "catch-deep" '(0))) "caught one frame down")
    (ok (equal '(7) (invoke i "catch-deep" '(50))) "caught 50 frames down")
    (ok (equal '(1) (invoke i "catch-all" '())) "catch_all")
    (ok (equal '(9) (invoke i "rethrow" '(9))) "catch_ref, then throw_ref to an outer catch")
    (ok (equal '(7) (invoke i "catch-deep" '(3))) "the instance runs on after a catch")))

(deftest exceptions-do-not-catch-traps
  (let ((i (exn-instance)))
    (ok (typep (caught (invoke i "no-catch-trap" '())) 'wasm-unreachable)
        "catch_all does not catch a trap")))

(deftest exceptions-through-host-functions
  (let* ((tag nil)
         (i (exn-instance :callback (lambda (x) (throw-exception tag (* 2 x))))))
    (setf tag (instance-extern i :tag 0))
    (ok (typep tag 'tag-extern))
    (ok (equal '(10) (invoke i "through-host" '(5)))
        "a host function's throw-exception is caught by wasm above it")
    (let ((c (caught (invoke i "through-host" '(5) :fuel 1000000))))
      (ok (null c) "no condition escapes"))))

(deftest exceptions-uncaught
  (let* ((i (exn-instance))
         (c (caught (invoke i "uncaught" '(42)))))
    (ok (typep c 'wasm-exception) "an uncaught exception reaches the caller")
    (ng (typep c 'wasm-trap))
    (when (typep c 'wasm-exception)
      (ok (eq (instance-extern i :tag 0) (wasm-exception-tag c)) "its tag is the instance's $e")
      (ok (equal '(42) (wasm-exception-values c)) "the payload"))
    (ok (equal '(7) (invoke i "catch-deep" '(2))) "the instance runs on")))

(deftest exceptions-stop-at-the-throw-site
  (let* ((i (exn-instance))
         (seen nil)
         (result (run-stopping (lambda () (invoke i "uncaught" '(3)))
                               (lambda (c)
                                 (when (typep c 'wasm-exception)
                                   (setf seen (mapcar #'frame-where (stop-frames c))))))))
    (ok (typep result 'wasm-exception))
    (ok (equal "thrower" (first (first seen))) "the innermost frame is the thrower's")
    (ok (eq :throw (second (first seen))) "stopped at the throw instruction")
    (ok (equal "thrower" (first (find "thrower" seen :key #'first :test #'equal))))
    (ok (= 2 (length seen)) "frames still in place: thrower and the export")))

(deftest exceptions-snapshot-reloads
  (let* ((i (exn-instance))
         (again (reload i :imports `(("h" . (("cb" . ,(host '(:i32) '() (lambda (x) (declare (ignore x)) (values))))))))))
    (ok (equal '(7) (invoke again "catch-deep" '(5))) "tags and try_table survive a save")
    (ok (typep (caught (invoke again "uncaught" '(1))) 'wasm-exception))))
