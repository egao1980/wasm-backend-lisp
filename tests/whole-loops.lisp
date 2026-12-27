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

(defparameter *parity-wat*
  "(module
     (memory $m (export `mem`) 1 2)
     (memory $m2 (export `mem2`) 1 2)
     (memory $m64 (export `mem64`) i64 1 2)
     ;; Faults inside an arm of a nested if, with an operand waiting below it.
     (func $arms (export `arms`) (param $p i32) (param $n i32) (result i32) (local $a i32) (local $b i32)
       loop
         local.get $a
         local.get $n i32.const 1 i32.and
         if
           local.get $n i32.const 2 i32.and
           if
             local.get $p local.get $n i32.store8
             local.get $p i32.load8_u offset=3 local.set $b
           else
             local.get $p local.get $a i32.store offset=2 align=1
             local.get $p i32.load offset=4 align=1 local.set $b
           end
         else
           local.get $p i32.load8_u offset=1 local.set $b
         end
         local.get $b i32.add local.set $a
         local.get $p i32.const 1 i32.add local.set $p
         local.get $n i32.const 1 i32.sub local.tee $n br_if 0
       end local.get $a)
     ;; An if with a result: not compiled.
     (func $value-arms (export `value-arms`) (param $p i32) (param $n i32) (result i32) (local $a i32)
       loop
         local.get $a
         local.get $n i32.const 1 i32.and
         if (result i32)
           local.get $p local.get $n i32.store8
           local.get $p i32.load8_u offset=3
         else
           local.get $p i32.load8_u offset=1
         end
         i32.add local.set $a
         local.get $p i32.const 1 i32.add local.set $p
         local.get $n i32.const 1 i32.sub local.tee $n br_if 0
       end local.get $a)
     (func $f32s (export `f32s`) (param $p i32) (param $n i32) (result f32) (local $a f32)
       loop
         local.get $a f32.const 1.1 f32.mul f32.const 0.7 f32.add local.set $a
         local.get $n i32.const 1 i32.sub local.tee $n br_if 0
       end local.get $a)
     (func $f64s (export `f64s`) (param $p i32) (param $n i32) (result f64) (local $a f64)
       loop
         local.get $a f64.const -1.0625 f64.mul f64.const 0.1 f64.sub local.set $a
         local.get $n i32.const 1 i32.sub local.tee $n br_if 0
       end local.get $a)
     (func $two (export `two`) (param $p i32) (param $n i32) (result i32)
       loop
         local.get $p local.get $p i32.load8_u $m local.get $n i32.add i32.store8 $m2
         local.get $p local.get $p i32.load8_u $m2 i32.store8 $m offset=1
         local.get $p i32.const 1 i32.add local.set $p
         local.get $n i32.const 1 i32.sub local.tee $n br_if 0
       end local.get $p)
     ;; A 64-bit memory: not compiled.
     (func $wide (export `wide`) (param $p i32) (param $n i32) (result i32) (local $q i64)
       local.get $p i64.extend_i32_u local.set $q
       loop
         local.get $q local.get $n i32.store8 $m64
         local.get $q local.get $q i32.load8_u $m64 i32.store8 $m64 offset=2
         local.get $q i64.const 1 i64.add local.set $q
         local.get $n i32.const 1 i32.sub local.tee $n br_if 0
       end local.get $n))")

(defun parity-instance (tier)
  (inst *parity-wat* :engine (engine :execution-tier tier)))

(defun parity-observation (i name args fuel)
  "What a call shows: its stops (kind, place, locals, operands), each fault repaired
by growing the memories and retried, then its result and the memories."
  (let ((mems (mapcar (lambda (m) (instance-export i m)) '("mem" "mem2" "mem64")))
        (stops '()))
    (dolist (mem mems)
      (memory-write mem 65500 (make-array 36 :element-type '(unsigned-byte 8) :initial-element 7)))
    (let ((result
            (block call
              (handler-bind
                  ((wasm-trap
                     (lambda (stop)
                       (let ((frame (top-frame stop)))
                         (push (list (type-of stop) (frame-where frame)
                                     (frame-locals frame) (frame-operands frame))
                               stops))
                       (if (and (typep stop 'wasm-memory-out-of-bounds)
                                (every (lambda (mem) (memory-grow mem 1)) mems))
                           (retry-instruction stop)
                           (return-from call :stopped)))))
                (invoke i name args :fuel fuel)))))
      (list result (reverse stops)
            (mapcar (lambda (mem)
                      (memory-read mem 65500 (- (min 65600 (* 65536 (memory-size mem))) 65500)))
                    mems)))))

(deftest whole-loop-parity
  "Faults in nested arms, float loops, two memories and memory64 stop, resume and
end as in the interpreter, whether or not the loop compiles (#33)."
  (flet ((warmed (tier name)
           (let ((i (parity-instance tier)))
             (warm-whole i name '(0 100))
             i)))
    (loop for (name compiles-p) in '(("arms" t) ("value-arms" nil) ("f32s" t) ("f64s" t) ("two" t) ("wide" nil))
          do (testing name
               (ok (eq compiles-p (plusp (loop-metric (warmed :compiled name) :loop-iterations)))
                   (if compiles-p "compiled" "declined"))
               ;; Fresh instances each time: the calls grow the memories.
               (ok (null (loop for args in '((65510 40) (65529 9) (65530 9) (65531 9) (65532 10))
                               nconc (loop for fuel in '(nil 1 20 50 77 100 128 200)
                                           for expected = (parity-observation (warmed :interpreter name) name args fuel)
                                           for actual = (parity-observation (warmed :compiled name) name args fuel)
                                           unless (equalp expected actual)
                                             collect (list args fuel expected actual))))
                   "the same stops, values and memories")))))

(deftest whole-loop-growth-while-stopped
  "Growing a memory while the call is stopped loses no store of a compiled batch;
growing it from another thread while the call runs is not supported (#33)."
  (dolist (tier '(:interpreter :compiled))
    (let* ((i (inst "(module (memory (export `mem`) 1 100)
                       (func (export `fill`) (param $p i32) (param $n i32)
                         loop
                           local.get $p i32.const 1 i32.store8
                           local.get $p i32.const 1 i32.add local.set $p
                           local.get $n i32.const 1 i32.sub local.tee $n br_if 0
                         end))"
                    :engine (engine :execution-tier tier)))
           (mem (instance-export i "mem"))
           (stops 0))
      (warm-whole i "fill" '(0 100))
      (memory-write mem 0 (make-array 60000 :element-type '(unsigned-byte 8) :initial-element 0))
      (handler-bind ((wasm-interrupted
                       (lambda (stop)
                         (incf stops)
                         (memory-grow mem 1)
                         (when (< stops 50)
                           (interrupt-call (wasm-stop-call stop)))
                         (continue stop))))
        (invoke i "fill" '(0 60000) :on-start #'interrupt-call))
      (ok (= 50 stops) (format nil "~A: grown at each stop" tier))
      (ok (= 51 (memory-size mem)))
      (ok (every #'plusp (memory-read mem 0 60000)) "every store is there"))))
