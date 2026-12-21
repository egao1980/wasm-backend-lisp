(in-package #:wasm-backend-lisp/tests)

(defparameter *inline-wat*
  "(module
     (memory (export \"mem\") 1)
     (func $id (param i32) (result i32) local.get 0)
     (func $add (export \"add\") (param i32 i32) (result i32)
       local.get 0 local.get 1 i32.sub)
     (func $helper (param i32) (result i32) (local i32)
       local.get 0 i32.const 3 i32.mul local.set 1
       local.get 1 i32.const 2 call $add)
     (func $direct (export \"direct\") (param i32) (result i32)
       local.get 0 call $helper i32.const 1 i32.add)
     (func $identity (export \"identity\") (param i32) (result i32)
       loop local.get 0 call $id i32.const 1 i32.sub local.tee 0 br_if 0 end local.get 0)
     (func $sum (export \"sum\") (param i32) (result i32) (local i32)
       loop
         local.get 1 local.get 0 call $helper i32.add local.set 1
         i32.const 0 local.get 1 i32.store
         local.get 0 i32.const 1 i32.sub local.tee 0 br_if 0
       end local.get 1))")

(defun inline-instance (tier &optional (module (read-wat *inline-wat*))
                               (engine (make-instance 'lisp-engine :execution-tier tier)))
  (instantiate engine module))

(deftest generated-call-sites
  (dolist (case '(("identity" 100 0 80) ("direct" 11 32 2) ("sum" 100 14950 160)))
    (destructuring-bind (name n result minimum) case
      (let ((i (inline-instance :compiled)))
        (warm-whole i name (list n))
        (let ((before (loop-metric i :inlined-calls))
              (iterations (loop-metric i :loop-iterations)))
          (ok (equal (list result) (invoke i name (list n))))
          (ok (>= (- (loop-metric i :inlined-calls) before) minimum) name)
          (unless (string= name "direct")
            (ok (> (loop-metric i :loop-iterations) iterations) name))))))
  (dolist (tier '(:interpreter :predecoded))
    (let ((i (inline-instance tier)))
      (warm-whole i "sum" '(100))
      (ok (eql 0 (getf (wasm-backend-lisp:execution-statistics (instance-engine i))
                       :inlined-calls))))))

(deftest inline-fuel-and-depth
  (let ((a (inline-instance :interpreter)) (b (inline-instance :compiled)))
    (warm-whole b "sum" '(100))
    (ok (plusp (loop-metric b :inlined-calls)))
    (ok (loop for fuel from 0 to 150
              always (equalp (budget-observation a "sum" '(5) fuel)
                             (budget-observation b "sum" '(5) fuel))))
    (dolist (name '("direct" "sum"))
      (warm-whole b name '(10))
      (flet ((observe (i depth)
               (handler-case (invoke i name '(7) :max-depth depth)
                 (wasm-call-stack-exhausted (c)
                   (list :depth (wasm-trap-path c))))))
        (loop for depth from 1 to 3 do
          (ok (equal (observe a depth) (observe b depth))))))))

(deftest inline-edit-and-step
  (let* ((a (inline-instance :interpreter)) (b (inline-instance :compiled))
         (add (instance-export b "add")) (seen nil))
    (warm-whole b "direct" '(4))
    (ok (plusp (loop-metric b :inlined-calls)))
    (flet ((trace-call (i)
             (multiple-value-list
              (step-trace (lambda () (invoke i "direct" '(4) :step t))
                          (make-list 20 :initial-element :into)))))
      (ok (equal (trace-call a) (trace-call b))))
    (let ((bp (add-breakpoint add)))
      (unwind-protect
           (ok (equal '(39)
                      (run-stopping
                       (lambda () (invoke b "direct" '(4)))
                       (lambda (stop)
                         (let ((frame (top-frame stop)))
                           (setf seen (frame-where frame))
                           (eval-in-frame frame "(local.set 0 (i32.const 40))")))
                       :type 'wasm-breakpoint-reached)))
        (remove-breakpoint bp)))
    (ok (equal '("add" :local.get (:body 0)) seen))
    (ok (equal '(11) (invoke b "direct" '(4))))))

(deftest transitive-redefinition-and-instance-isolation
  (let* ((m (read-wat *inline-wat*))
         (e (make-instance 'lisp-engine :execution-tier :compiled))
         (a (inline-instance :compiled m e)) (b (inline-instance :compiled m e))
         (saved (instance-export a "direct")))
    (dolist (name '("direct" "sum"))
      (warm-whole a name '(10)))
    (ok (plusp (loop-metric a :inlined-calls)))
    (redefine-fields a (w "(func $add (param i32 i32) (result i32)
                             local.get 0 local.get 1 i32.add)"))
    (ok (equal '(15) (invoke a saved '(4))))
    (ok (equal '(185) (invoke a "sum" '(10))))
    (ok (equal '(11) (invoke b "direct" '(4))))
    (ok (equal '(145) (invoke b "sum" '(10))))
    (warm-whole a "sum" '(10))
    (let ((before (loop-metric a :inlined-calls)))
      (ok (equal '(185) (invoke a "sum" '(10))))
      (ok (> (loop-metric a :inlined-calls) before) "new body can become hot again"))
    (redefine-fields a (w "(func $add (param i32 i32) (result i32) unreachable)"))
    (ok (typep (caught (invoke a saved '(4))) 'wasm-trap))
    (ok (typep (caught (invoke a "sum" '(10))) 'wasm-trap))
    (ok (equal '(11) (invoke b "direct" '(4))))))
