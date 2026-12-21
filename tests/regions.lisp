(in-package #:wasm-backend-lisp/tests)

(defparameter *region-wat*
  "(module
     (memory (export \"mem\") 1 2)
     (func $walk (export \"walk\") (param $limit i32) (param $stop i32)
           (param $base i32) (result i32) (local $i i32)
       block block block block block block
         loop
           local.get $limit i32.const 1 i32.lt_s br_if 2
           local.get $i local.get $stop i32.ge_u br_if 6
           local.get $i local.get $limit i32.ge_u br_if 1
           local.get $base local.get $i i32.add
           local.get $base local.get $i i32.add i32.load8_u
           i32.const 1 i32.add i32.store8
           local.get $i i32.const 1 i32.add local.tee $i
           local.get $limit i32.ne br_if 0
         end
       end
       local.get $i return
       end i32.const -1 return
       end end end end
       local.get $i i32.const 100000 i32.add)
     (func $grid (export \"grid\") (param $rows i32) (param $stop i32)
           (result i32) (local $j i32) (local $acc i32)
       block
         loop
           i32.const 0 local.set $j
           loop
             local.get $acc local.get $stop i32.eq br_if 2
             local.get $j local.get $acc i32.store8
             local.get $acc i32.const 1 i32.add local.set $acc
             local.get $j i32.const 1 i32.add local.tee $j
             i32.const 4 i32.lt_u br_if 0
           end
           local.get $rows i32.const 1 i32.sub local.tee $rows br_if 0
         end
       end local.get $acc))")

(defun region-instance (tier)
  (instantiate (make-instance 'lisp-engine :execution-tier tier) (read-wat *region-wat*)))

(defun region-counts (i)
  (let ((stats (wasm-backend-lisp:execution-statistics (instance-engine i))))
    (mapcar (lambda (key) (getf stats key -1))
            '(:region-compilations :region-runs :region-backedges :nested-region-runs))))

(defun region-trace ()
  (let ((i (region-instance :compiled)))
    (ok (equal '(1) (invoke i "walk" '(1 -1 0))))
    (ok (equal '(0 0 0 0) (region-counts i)))
    (ok (equal '(12000) (invoke i "walk" '(12000 -1 0))))
    (let ((stats (region-counts i)))
      (ok (plusp (first stats)))
      (ok (plusp (second stats)))
      (ok (> (third stats) 6000) "generated code owns the common path"))
    (ok (equal '(101001) (invoke i "walk" '(12000 1001 0))))
    (ok (equal '(-1) (invoke i "walk" '(-1 -1 0))))
    (ok (equal '(8000) (invoke i "grid" '(2000 -1))))
    (ok (plusp (fourth (region-counts i))) "outer and inner loops in the same generated region")
    (ok (equal '(1237) (invoke i "grid" '(2000 1237))))
    (ok (equalp (memory-read (instance-export i "mem") 0 4) (octets 212 209 210 211)))
    (region-counts i)))

(deftest region-profile-replay
  (ok (equal (region-trace) (region-trace)))
  (dolist (tier '(:interpreter :predecoded))
    (let ((i (region-instance tier)))
      (ok (equal '(8000) (invoke i "grid" '(2000 -1))))
      (ok (equal '(0 0 0 0) (region-counts i))))))

(deftest region-precise-fuel
  (let ((a (region-instance :interpreter)) (b (region-instance :compiled)))
    (invoke b "grid" '(2000 -1))
    (invoke b "walk" '(12000 -1 0))
    (ok (plusp (fourth (region-counts b))))
    (dolist (case '(("grid" (3 -1)) ("grid" (4 6)) ("walk" (6 4 0)) ("walk" (6 -1 0))))
      (destructuring-bind (name args) case
        (ok (loop for fuel from 0 to 220
                  always (equalp (budget-observation a name args fuel)
                                 (budget-observation b name args fuel))) name)))))

(deftest region-side-exit-and-retry
  (let* ((i (region-instance :compiled)) (mem (instance-export i "mem")) (seen nil))
    (invoke i "walk" '(12000 -1 0))
    (let ((before (third (region-counts i))))
      (ok (equal '(1025)
                 (run-stopping
                  (lambda () (invoke i "walk" '(1025 -1 64512)))
                  (first-time
                   (lambda (stop)
                     (let ((frame (top-frame stop)))
                       (setf seen (list (second (frame-where frame)) (frame-local frame 3)))
                       (memory-grow mem 1)
                       (memory-write mem 65535 (octets 55 98))
                       (retry-instruction stop))))
                  :type 'wasm-memory-out-of-bounds)))
      (ok (> (third (region-counts i)) before))
      (ok (equal '(:i32.load8_u 1024) seen))
      (ok (equalp (memory-read mem 65535 2) (octets 55 99))))))

(deftest region-debug-and-edit
  (let* ((i (region-instance :compiled)) (saved (instance-export i "grid"))
         (node (instruction-at (export-func i "grid") '(:body 0 0 2 0))))
    (invoke i saved '(2000 -1))
    (ok (plusp (fourth (region-counts i))))
    (let ((bp (add-breakpoint saved node)))
      (unwind-protect
           (ok (equal '(14)
                      (run-stopping
                       (lambda () (invoke i saved '(1 -1)))
                       (first-time (lambda (stop)
                                     (eval-in-frame (top-frame stop)
                                                    "(local.set 3 (i32.const 10))")))
                       :type 'wasm-breakpoint-reached)))
        (remove-breakpoint bp)))
    (redefine-fields i (w "(func $grid (param i32 i32) (result i32) i32.const 77)"))
    (ok (equal '(77) (invoke i saved '(2000 -1))))))

(deftest region-beyond-sixty-four
  (let* ((source
           (with-output-to-string (s)
             (write-string "(module (func (export \"long\") (param i32) (result i32)
                             (local i32) block loop
                               local.get 0 i32.eqz br_if 1 " s)
             (dotimes (k 18)
               (format s "local.get 1 i32.const ~D i32.add local.set 1 " (1+ k)))
             (write-string "local.get 0 i32.const 1 i32.sub local.set 0 br 0 end end local.get 1))" s)))
         (i (instantiate (make-instance 'lisp-engine :execution-tier :compiled)
                         (read-wat source))))
    (ok (equal '(684000) (invoke i "long" '(4000))))
    (ok (> (third (region-counts i)) 2000))))
