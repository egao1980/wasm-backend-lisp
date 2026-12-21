(in-package #:wasm-backend-lisp/tests)

(defun persistent-instance (cache &optional (wat *region-wat*))
  (instantiate (if cache
                   (make-instance 'lisp-engine :execution-tier :compiled :region-cache cache)
                   (make-instance 'lisp-engine :execution-tier :compiled))
               (read-wat wat)))

(defun persistent-stats (i)
  (let ((stats (wasm-backend-lisp:execution-statistics (instance-engine i))))
    (loop for k in '(:region-cache-hits :region-cache-misses :region-cache-entries
                     :region-cache-evictions :compilation-deferrals :region-compilations
                     :region-backedges :nested-region-runs)
          collect (getf stats k -1))))

(defun persistent-trace ()
  (let* ((cache (make-instance 'wasm-backend-lisp:region-cache :capacity 16))
         (a (persistent-instance cache)) (b (persistent-instance cache)))
    (ok (equal '(12000) (invoke a "walk" '(12000 -1 0))))
    (ok (equal '(8000) (invoke a "grid" '(2000 -1))))
    (let ((stats (persistent-stats a)))
      (ok (every (lambda (n) (and (integerp n) (not (minusp n)))) stats))
      (ok (plusp (second stats)))
      (ok (<= 2 (third stats) 16)))
    (ok (equal '(12000) (invoke b "walk" '(12000 -1 0))))
    (ok (equal '(101001) (invoke b "walk" '(12000 1001 0))))
    (ok (equalp (memory-read (instance-export b "mem") 0 4) (octets 2 2 2 2)))
    (ok (equalp (memory-read (instance-export a "mem") 0 4) (octets 60 61 62 63)))
    (ok (equal '(8000) (invoke b "grid" '(2000 -1))))
    (let ((stats (persistent-stats b)))
      (ok (>= (first stats) 2))
      (ok (zerop (sixth stats)) "no fresh region compilation on a reparse")
      (ok (> (seventh stats) 6000))
      (ok (plusp (eighth stats)))
      stats)))

(deftest persistent-reparse
  (ok (equal (persistent-trace) (persistent-trace))))

(defun persistent-walk (step &optional (padding 0))
  (format nil "(module (func $go (export \"go\") (param i32) (result i32) (local i32)
                 block loop local.get 0 i32.const 1 i32.lt_s br_if 1
                 ~A
                 local.get 1 i32.const ~D i32.add local.set 1
                 local.get 0 i32.const 1 i32.sub local.set 0 br 0 end end local.get 1))"
          (with-output-to-string (out)
            (dotimes (k padding)
              (write-string "local.get 1 i32.const 0 i32.add local.set 1 " out)))
          step))

(deftest persistent-eviction-and-key
  (let ((cache (make-instance 'wasm-backend-lisp:region-cache :capacity 2)))
    (loop for step from 1 to 5
          for i = (persistent-instance cache (persistent-walk step))
          do (ok (equal (list (* 12000 step)) (invoke i "go" '(12000))))
             (ok (<= 1 (third (persistent-stats i)) 2))
             (when (> step 2) (ok (plusp (fourth (persistent-stats i)))))))
  (let ((i (persistent-instance nil (persistent-walk 3))))
    (ok (equal '(36000) (invoke i "go" '(12000))))
    (ok (equal '(0 0 0 0) (subseq (persistent-stats i) 0 4)))))

(deftest persistent-cost
  (let ((small (persistent-instance nil (persistent-walk 1)))
        (large (persistent-instance nil (persistent-walk 1 32))))
    (dolist (i (list small large)) (ok (equal '(32) (invoke i "go" '(32)))))
    (ok (plusp (sixth (persistent-stats small))))
    (ok (zerop (sixth (persistent-stats large))))
    (ok (plusp (fifth (persistent-stats large))))
    (ok (equal '(12000) (invoke large "go" '(12000))))
    (ok (> (seventh (persistent-stats large)) 6000))))

(deftest persistent-debug
  (let* ((cache (make-instance 'wasm-backend-lisp:region-cache :capacity 16))
         (a (persistent-instance cache)) (b (persistent-instance cache))
         (reference (region-instance :interpreter))
         (saved (instance-export b "grid")))
    (dolist (i (list a b)) (ok (equal '(8000) (invoke i "grid" '(2000 -1)))))
    (ok (plusp (first (persistent-stats b))))
    (ok (loop for fuel from 0 to 180
              always (equalp (budget-observation reference "grid" '(4 6) fuel)
                             (budget-observation b "grid" '(4 6) fuel))))
    (let ((bp (add-breakpoint saved (instruction-at (export-func b "grid") '(:body 0 0 2 0)))))
      (unwind-protect
           (ok (equal '(14)
                      (run-stopping
                       (lambda () (invoke b saved '(1 -1)))
                       (first-time (lambda (stop)
                                     (eval-in-frame (top-frame stop)
                                                    "(local.set 3 (i32.const 10))")))
                       :type 'wasm-breakpoint-reached)))
        (remove-breakpoint bp)))
    (redefine-fields b (w "(func $grid (param i32 i32) (result i32) i32.const 77)"))
    (ok (equal '(77) (invoke b saved '(2000 -1))))
    (ok (equal '(8000) (invoke a "grid" '(2000 -1))))))
