(in-package #:wasm-backend-lisp/tests)

(defparameter *whole-loop-wat*
  "(module
     (memory (export \"mem\") 1 2)
     (func $count (export \"count\") (param $n i32) (result i32) (local $a i32)
       loop
         local.get $a local.get $n i32.add local.set $a
         local.get $n i32.const 1 i32.sub local.tee $n br_if 0
       end local.get $a)
     (func $words (export \"words\") (param $p i32) (param $n i32) (result i32)
       loop
         local.get $p local.get $p i32.load offset=1 align=1
         i32.const 1 i32.add i32.store offset=1 align=1
         local.get $n i32.const 1 i32.sub local.tee $n br_if 0
       end local.get $p i32.load offset=1 align=1)
     (func $copy (export \"copy\") (param $p i32) (param $n i32) (result i32)
       loop
         local.get $p local.get $p i32.load8_u i32.const 1 i32.add i32.store8
         local.get $p i32.const 1 i32.add local.set $p
         local.get $n i32.const 1 i32.sub local.tee $n br_if 0
       end local.get $p)
     (func $scan (export \"scan\") (param $p i32) (param $n i32) (result i32) (local $a i32)
       block
         loop
           local.get $n i32.eqz br_if 1
           local.get $a local.get $p i32.load8_u i32.add local.set $a
           local.get $p i32.const 1 i32.add local.set $p
           local.get $n i32.const 1 i32.sub local.set $n br 0
         end
       end local.get $a)
     (func $choose (export \"choose\") (param $n i32) (result i32) (local $a i32)
       loop
         local.get $n i32.const 1 i32.and
         if
           local.get $a i32.const 2 i32.add local.set $a
         else
           local.get $a i32.const 3 i32.add local.set $a
         end
         local.get $n i32.const 1 i32.sub local.tee $n br_if 0
       end local.get $a)
     (func $retry (export \"retry\") (param $p i32) (param $n i32) (result i32) (local $v i32)
       loop
         local.get $p local.get $n i32.store8
         local.get $p i32.load8_u offset=1 local.set $v
         local.get $p i32.const 1 i32.add local.set $p
         local.get $n i32.const 1 i32.sub local.tee $n br_if 0
       end local.get $v))")

(defun whole-instance (tier)
  (instantiate (make-instance 'lisp-engine :execution-tier tier)
               (read-wat *whole-loop-wat*)))

(defun loop-metric (i key)
  (getf (wasm-backend-lisp:execution-statistics (instance-engine i)) key 0))

(defun warm-whole (i name args)
  (dotimes (k 24) (invoke i name args)))

(defun budget-observation (i name args fuel)
  (let ((mem (instance-export i "mem")))
    (memory-write mem 0 (octets 254 255 0 1 2 3 4 5))
    (let ((result (handler-case (invoke i name args :fuel fuel)
                    (wasm-fuel-exhausted (e) (list :fuel (wasm-trap-path e))))))
      (list result (memory-read mem 0 8)))))

(deftest whole-loop-compilation-and-effects
  (dolist (case '(("count" (1024) 524800)
                  ("choose" (1024) 2560)
                  ("words" (0 1024) 1024)
                  ("copy" (8 1024) 1032)
                  ("scan" (8 1024) 0)
                  ("retry" (8 1024) 0)))
    (destructuring-bind (name args expected) case
      (let ((i (whole-instance :compiled)))
        (warm-whole i name args)
        (let ((mem (instance-export i "mem"))
              (runs (loop-metric i :loop-runs))
              (steps (loop-metric i :loop-iterations)))
          (memory-write mem 0 (make-array 1034 :element-type '(unsigned-byte 8) :initial-element 0))
          (ok (equal (invoke i name args) (list expected)) name)
          (when (equal name "copy")
            (ok (every (lambda (v) (= v 1)) (memory-read mem 8 1024))))
          (when (equal name "words")
            (ok (equalp (memory-read mem 0 6) (octets 0 0 4 0 0 0))))
          (let ((entries (- (loop-metric i :loop-runs) runs))
                (iterations (- (loop-metric i :loop-iterations) steps)))
            (ok (and (plusp (loop-metric i :loop-compilations))
                     (plusp entries) (< entries iterations) (<= 512 iterations 1025))
                (format nil "~A: ~D generated iterations in ~D entries" name iterations entries))))))))

(deftest whole-loop-budget-observations
  (let ((a (whole-instance :interpreter)) (b (whole-instance :compiled)))
    (dolist (case '(("choose" (3)) ("copy" (0 3)) ("words" (0 3)) ("scan" (0 3))))
      (destructuring-bind (name args) case
        (warm-whole b name args)
        (ok (loop for fuel from 0 to 70
                  always (equalp (budget-observation a name args fuel)
                                 (budget-observation b name args fuel))) name)))
    (ok (plusp (loop-metric b :loop-iterations)))
    (ok (zerop (loop-metric a :loop-iterations)))))

(deftest whole-loop-precise-retry
  (let* ((i (whole-instance :compiled)) (mem (instance-export i "mem")) (seen nil))
    (warm-whole i "retry" '(0 100))
    (let* ((before (loop-metric i :loop-iterations))
           (result
             (run-stopping
              (lambda () (invoke i "retry" '(65436 100)))
              (first-time
               (lambda (stop)
                 (let ((frame (top-frame stop)))
                   (setf seen (list (frame-where frame) (frame-local frame 0)
                                    (aref (memory-read mem 65535 1) 0)))
                   (memory-grow mem 1)
                   (memory-write mem 65535 (octets 77 42))
                   (retry-instruction stop))))
              :type 'wasm-memory-out-of-bounds)))
      (ok (equal seen '(("retry" :i32.load8_u (:body 0 4)) 65535 1)))
      (ok (equal result '(42)))
      (ok (equalp (memory-read mem 65534 3) (octets 2 77 42)) "earlier store was not repeated")
      (ok (> (loop-metric i :loop-iterations) before)))
    (ok (typep (caught (invoke i "words" '(-1 1))) 'wasm-memory-out-of-bounds)
        "static offset does not wrap the effective address")))

(deftest whole-loop-live-repl
  (let* ((i (whole-instance :compiled))
         (f (instance-export i "count"))
         (body (export-func i "count"))
         (node (instruction-at body '(:body 0 0)))
         (seen nil))
    (warm-whole i "count" '(128))
    (ok (plusp (loop-metric i :loop-iterations)))
    (let ((bp (add-breakpoint f node)))
      (unwind-protect
           (ok (equal '(6)
                      (run-stopping
                       (lambda () (invoke i f '(10)))
                       (first-time
                        (lambda (stop)
                          (let ((frame (top-frame stop)))
                            (setf seen (frame-where frame))
                            (eval-in-frame frame "(local.set 0 (i32.const 3))"))))
                       :type 'wasm-breakpoint-reached)))
        (remove-breakpoint bp)))
    (ok (equal seen '("count" :local.get (:body 0 0))))
    (ok (equal '(55) (invoke i f '(10))))
    (redefine-fields i (w "(func $count (param i32) (result i32) local.get 0 i32.const 9 i32.add)"))
    (ok (equal '(19) (invoke i f '(10))))))
