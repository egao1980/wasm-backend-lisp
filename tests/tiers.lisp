(in-package #:wasm-backend-lisp/tests)

(defparameter *tier-wat*
  "(module
     (memory (export \"mem\") 1)
     (func $inc (export \"inc\") (param $x i32) (result i32)
       local.get $x i32.const 1 i32.add)
     (func $call (export \"call\") (param i32) (result i32)
       local.get 0 call $inc)
     (func $count (export \"count\") (param i32)
       loop local.get 0 i32.const 1 i32.sub local.tee 0 br_if 0 end)
     (func $mix (export \"mix\") (param i32 i32) (result i32)
       local.get 0 local.get 1 i32.mul i32.const -37 i32.add
       local.get 0 i32.xor i32.const 19 i32.shl)
     (func $store (export \"store\") (param i32 i32)
       local.get 0 local.get 1 i32.store)
     (func $load (export \"load\") (param i32) (result i32)
       local.get 0 i32.load)
     (func $div (export \"div\") (param $d i32) (result i32)
       i32.const 30 local.get $d i32.div_s)
     (func (export \"float\") (param i32) (result i32)
       local.get 0 f32.reinterpret_i32 f32.const 0.5 f32.mul i32.reinterpret_f32))")

(defun tier-instance (tier)
  (let* ((engine (make-instance 'lisp-engine :execution-tier tier))
         (i (instantiate engine (read-wat *tier-wat*))))
    (dotimes (k 80)
      (invoke i "call" (list k))
      (invoke i "mix" (list k 7))
      (invoke i "div" '(3))
      (invoke i "float" '(0))
      (invoke i "store" (list 0 k))
      (invoke i "load" '(0)))
    (invoke i "count" '(2048))
    i))

(deftest tier-work-and-determinism
  (let ((reference (tier-instance :interpreter)))
    (dolist (tier '(:predecoded :compiled))
      (let* ((i (tier-instance tier))
             (stats (wasm-backend-lisp:execution-statistics (instance-engine i))))
        (ok (plusp (getf stats (if (eq tier :compiled) :compiled-runs :predecoded-runs) 0))
            (format nil "~A actually executed: ~S" tier stats))
        (loop for x in '(0 1 -1 2147483647 -2147483648 1073741824 2141192193 -2147483647)
              for y from 31 do
          (let ((args (list x y)))
            (ok (equal (invoke reference "mix" args) (invoke i "mix" args)))
            (ok (equal (invoke reference "float" (list x)) (invoke i "float" (list x))))
            (invoke i "store" (list y x))
            (ok (equal (list x) (invoke i "load" (list y))))))))))

(deftest tier-fuel-and-traps
  (dolist (tier '(:interpreter :predecoded :compiled :compact))
    (let* ((i (tier-instance tier))
           (c (caught (invoke i "count" '(3) :fuel 15))))
      (ok (null (invoke i "count" '(3) :fuel 16)))
      (ok (and (typep c 'wasm-fuel-exhausted)
               (equal '(:body 0 4) (wasm-trap-path c))))
      (let ((seen nil))
        (ok (equal '(6)
                   (run-stopping (lambda () (invoke i "div" '(0)))
                                 (first-time
                                  (lambda (stop)
                                    (let ((frame (top-frame stop)))
                                      (setf seen (frame-where frame))
                                      (setf (frame-local frame 0) 5)
                                      (eval-in-frame frame "(local.get 0)")
                                      (use-value '(6) stop)))))))
        (ok (equal '("div" :i32.div_s (:body 2)) seen)))
      (ok (equal '(42)
                 (run-stopping (lambda () (invoke i "load" '(65536)))
                               (first-time
                                (lambda (stop)
                                  (let ((memory (instance-export i "mem")))
                                    (memory-grow memory 1)
                                    (memory-write memory 65536 (octets 42 0 0 0))
                                    (retry-instruction stop))))
                               :type 'wasm-memory-out-of-bounds))))))

(deftest tier-interactive-edit-and-redefine
  (dolist (tier '(:interpreter :predecoded :compiled :compact))
    (let* ((i (tier-instance tier)) (inc (instance-export i "inc"))
           (bp (add-breakpoint inc)) (seen nil))
      (ok (equal '(13)
                 (run-stopping (lambda () (invoke i "call" '(3)))
                               (lambda (stop)
                                 (let ((frame (top-frame stop)))
                                   (setf seen (frame-where frame))
                                   (eval-in-frame frame "(local.set 0 (i32.const 12))")))
                               :type 'wasm-breakpoint-reached)))
      (ok (equal '("inc" :local.get (:body 0)) seen))
      (remove-breakpoint bp)
      (multiple-value-bind (stops result)
          (step-trace (lambda () (invoke i "inc" '(3) :step t)) '(:into :into :into))
        (ok (equal result '(4)))
        (ok (equal (mapcar #'third stops) '(:local.get :i32.const :i32.add))))
      (redefine-fields i (w "(func $inc (param $x i32) (result i32)
                                local.get $x i32.const 10 i32.add)"))
      (ok (equal '(13) (invoke i inc '(3))))
      (ok (equal '(13) (invoke i "call" '(3)))))))

(deftest tier-live-body-replacement
  (dolist (tier '(:interpreter :predecoded :compiled :compact))
    (let* ((i nil)
           (update nil)
           (hook (host '() '()
                       (lambda ()
                         (when update
                           (redefine-fields i (w "(func $f (result i32) i32.const 22)")))
                         (values)))))
      (setf i (instantiate (make-instance 'lisp-engine :execution-tier tier)
                           (read-wat "(module
                              (import \"h\" \"hook\" (func $hook))
                              (func $f (export \"f\") (result i32)
                                call $hook i32.const 9 i32.const 2 i32.add))")
                           :imports (list (cons "h" (list (cons "hook" hook))))))
      (dotimes (k 80) (invoke i "f" nil))
      (setf update t)
      (ok (equal '(11) (invoke i "f" nil)))
      (ok (equal '(22) (invoke i "f" nil))))))

(deftest tier-selection
  (ok (typep (caught (make-instance 'lisp-engine :execution-tier :invalid)) 'type-error))
  (let* ((engine (make-instance 'lisp-engine))
         (i (instantiate engine (read-wat *tier-wat*))))
    (invoke i "count" '(2048))
    (let ((stats (wasm-backend-lisp:execution-statistics engine)))
      (ok (eql 0 (getf stats :compiled-runs)))
      (ok (eql 0 (getf stats :compilations)))
      (ok (eql 0 (getf stats :predecoded-runs))))))

(defclass recording-logger (stack-log:log-backend)
  ((records :initform '() :accessor logger-records)))

(defmethod stack-log:backend-log ((logger recording-logger) level name message &key fields &allow-other-keys)
  (push (list* level name message fields) (logger-records logger)))

(defun records-of (thunk &optional (level :debug))
  "The log records of THUNK at LEVEL, oldest first: (level logger message . fields)."
  (let* ((logger (make-instance 'recording-logger))
         (stack-log:*log-backend* logger)
         (stack-log:*log-async* nil)
         (stack-log:*log-filters* '())
         (stack-log:*log-layout* :text)
         (stack-log:*log-level* level))
    (funcall thunk)
    (reverse (logger-records logger))))

(deftest tier-log
  "Each compilation and each decline of the compiled tier is one line (#62)."
  (let ((wat "(module
                (func $plain (export `plain`) (param $n i32) (result i32) (local $a i32)
                  loop
                    local.get $a local.get $n i32.add local.set $a
                    local.get $n i32.const 1 i32.sub local.tee $n br_if 0
                  end local.get $a)
                (func $odd (export `odd`) (param $n i32) (result i32) (local $a i32)
                  loop
                    local.get $n i32.popcnt local.set $a
                    local.get $n i32.const 1 i32.sub local.tee $n br_if 0
                  end local.get $a))"))
    (labels ((instance (&rest initargs)
               (inst wat :engine (apply #'engine :execution-tier :compiled initargs)))
             (loops (records message)
               (remove-if-not (lambda (r)
                                (and (equal message (third r))
                                     (member (getf (cdddr r) :unit) '(:loop :region))))
                              records)))
      (testing "a compiled loop"
        (let* ((records (records-of (lambda () (invoke (instance) "plain" '(4000)))))
               (compiled (loops records "compiled"))
               (fields (cdddr (first compiled))))
          (ok (= 1 (length compiled)))
          (ok (equal '(:debug "WASM-BACKEND-LISP") (subseq (first compiled) 0 2)))
          (ok (equal '(0 "plain" :loop) (list (getf fields :function) (getf fields :name) (getf fields :unit))))
          (ok (typep (getf fields :ms) '(real 0)))
          (ok (null (loops records "declined")))))
      (testing "a declined loop"
        (let* ((i (instance))
               (records (records-of (lambda () (invoke i "odd" '(4000)) (invoke i "odd" '(4000)))))
               (declined (loops records "declined")))
          (ok (= 1 (length declined)) "one line, not one per run")
          (ok (eql 1 (getf (cdddr (first declined)) :function)))
          (ok (null (loops records "compiled")))))
      (testing "a cached loop"
        (let ((cache (make-instance 'wasm-backend-lisp:region-cache)))
          (invoke (instance :region-cache cache) "plain" '(4000))
          (let ((records (records-of (lambda () (invoke (instance :region-cache cache) "plain" '(4000))))))
            (ok (= 1 (length (loops records "reused from the region cache"))))
            (ok (null (loops records "compiled"))))))
      (ok (null (records-of (lambda () (invoke (instance) "plain" '(4000))) :info))
          "nothing above debug when all is well"))))

(deftest compact-dispatch-and-replay
  (let ((ref (tier-instance :interpreter)) (counts nil))
    (ok (zerop (getf (wasm-backend-lisp:execution-statistics
                      (instance-engine ref)) :compact-dispatches -1)))
    (dotimes (pass 2)
      (let* ((item (handler-case (tier-instance :compact) (type-error (e) e))))
        (ok (typep item 'wasm-instance))
        (when (typep item 'wasm-instance)
          (dolist (v '(0 -1 2147483647 -2147483648 65537 -19))
            (ok (equal (invoke ref "mix" (list v 7)) (invoke item "mix" (list v 7))))
            (ok (equal (invoke ref "float" (list v)) (invoke item "float" (list v))))
            (invoke item "store" (list 5 v))
            (ok (equal (list v) (invoke item "load" '(5)))))
          (let ((n (getf (wasm-backend-lisp:execution-statistics
                          (instance-engine item)) :compact-dispatches 0)))
            (ok (> n 4096) "directly dispatch the loop body")
            (push n counts)))))
    (ok (and (= 2 (length counts)) (apply #'= counts)))))

(deftest compact-binary-validation-and-repl
  (let* ((bytes (write-wasm (read-wat *tier-wat*)))
         (decoded (read-wasm bytes :compact t))
         (module (wasm-backend-lisp:compact-module decoded))
         (engine (make-instance 'lisp-engine :execution-tier :compact))
         (app (instantiate engine module))
         (saved (instance-export app "inc"))
         (stop nil))
    (mapc (lambda (source target)
            (ok (eq (func-code source) (func-code target))))
          (module-funcs decoded) (module-funcs module))
    (dolist (m (list decoded module))
      (let ((code (func-code (first (module-funcs m)))))
        (ok (not (listp code)))
        (ok (= 3 (code-length code)))
        (ok (eq :local.get (code-values code 0))))
      (ok (eq m (validate-module m)))
      (ok (equalp (write-wasm (read-wasm bytes)) (write-wasm m))))
    (ok (equal '(4) (invoke app saved '(3))))
    (let ((bp (add-breakpoint saved '(:body 0))))
      (unwind-protect
           (ok (equal '(13)
                      (run-stopping
                       (lambda () (invoke app "call" '(3)))
                       (lambda (c)
                         (let ((f (top-frame c)))
                           (setf stop (frame-where f))
                           (eval-in-frame f "(local.set 0 (i32.const 12))")
                           (redefine-fields app (w "(func $inc (param $x i32) (result i32)
                                                        local.get $x i32.const 10 i32.add)"))))
                       :type 'wasm-breakpoint-reached)))
        (remove-breakpoint bp)))
    (ok (equal '("inc" :local.get (:body 0)) stop))
    (ok (equal '(17) (invoke app saved '(7))))
    (ok (equal '(17) (invoke app "call" '(7))))
    ;; Redefinition publishes a new function only in the edited instance.
    (ok (equal '(4) (invoke (instantiate engine module) "inc" '(3))))
    (ok (equalp (write-wasm (read-wasm bytes)) (write-wasm decoded)))
    (ok (plusp (getf (wasm-backend-lisp:execution-statistics engine) :compact-dispatches)))))

(deftest invalid-compact-binary
  (let* ((bytes (write-wasm (read-wat "(module (func block i32.const 1 i32.add drop end))")))
         (app (wasm-backend-lisp:compact-module (read-wasm bytes :compact t)))
         (error (handler-case (instantiate (make-instance 'lisp-engine :execution-tier :compact) app)
                  (wasm-validation-error (c) c))))
    (ok (typep error 'wasm-validation-error))
    (when (typep error 'wasm-validation-error)
      (ok (eq :i32.add (instruction-op (wasm-validation-error-instruction error)))))))

(deftest compact-i64-shift-boundaries
  (let* ((wat "(module
                (func (export \"shift\") (param i64 i64) (result i64 i64)
                  local.get 0 local.get 1 i64.shl
                  local.get 0 local.get 1 i64.shr_u))")
         (bytes (write-wasm (read-wat wat)))
         (module (wasm-backend-lisp:compact-module (read-wasm bytes :compact t)))
         (app (instantiate (make-instance 'lisp-engine :execution-tier :compact) module))
         (sign (ash 1 63))
         (modulus (ash 1 64)))
    (flet ((signed (x) (- (mod (+ x sign) modulus) sign)))
      (dolist (a (list (- sign) (1+ (- sign)) -255 -1 0 1 255 (1- sign)))
        (dolist (b (list (- sign) -129 -64 -1 0 1 31 32 61 62 63 64 65 128 (1- sign)))
          (let ((scale (ash 1 (mod b 64))))
            (ok (equal (list (signed (* a scale))
                             (signed (floor (mod a modulus) scale)))
                       (invoke app "shift" (list a b))))))))))

(deftest compact-spans-match-the-interpreter
  ;; Nested blocks and runs of i32 operations take shortcuts in the compact
  ;; tier. Results, fuel and the place of every fuel stop stay the same.
  (let* ((module (read-wasm
                  (write-wasm
                   (read-wat "(module
 (func (export \"ints\") (param i32 i32) (result i32 i32 i32 i32 i32 i32 i32 i32
                                               i32 i32 i32 i32 i32 i32 i32 i32 i32)
  local.get 0 local.get 1 i32.add   local.get 0 local.get 1 i32.sub
  local.get 0 local.get 1 i32.and   local.get 0 local.get 1 i32.or
  local.get 0 local.get 1 i32.shl   local.get 0 local.get 1 i32.shr_u
  local.get 0 local.get 1 i32.eq    local.get 0 local.get 1 i32.ne
  local.get 0 local.get 1 i32.lt_s  local.get 0 local.get 1 i32.gt_s
  local.get 0 local.get 1 i32.le_s  local.get 0 local.get 1 i32.ge_s
  local.get 0 local.get 1 i32.lt_u  local.get 0 local.get 1 i32.gt_u
  local.get 0 local.get 1 i32.le_u  local.get 0 local.get 1 i32.ge_u
  local.get 0 i32.eqz)
 (func (export \"switch\") (param i32) (result i32) (local i32)
  loop
   block block block (result i32) block block
    local.get 0 br_table 0 1 3 4
   end local.get 1 i32.const 1 i32.add local.set 1 end
   local.get 1 i32.const 10 i32.add end
   local.tee 1 drop end local.get 1 i32.const 100 i32.add local.set 1 end
   local.get 0 i32.const 1 i32.sub local.tee 0 i32.const 0 i32.ge_s br_if 0
  end
  local.get 1))"))
                  :compact t))
         (ref (instantiate (make-instance 'lisp-engine :execution-tier :interpreter) module))
         (app (instantiate (make-instance 'lisp-engine :execution-tier :compact)
                           (wasm-backend-lisp:compact-module module)))
         (edges '(0 1 -1 31 32 33 255 65536 2147483647 -2147483648 -2147483647)))
    (ok (loop for a in edges
              always (loop for b in edges
                           always (equal (invoke ref "ints" (list a b))
                                         (invoke app "ints" (list a b))))))
    (flet ((outcome (i n fuel)
             (handler-case (invoke i "switch" (list n) :fuel fuel)
               (wasm-fuel-exhausted (c) (list :stop (wasm-trap-path c))))))
      (dolist (n '(0 1 2 3 5))
        (let ((all (loop for fuel from 0 to 150 collect (outcome ref n fuel))))
          (ok (integerp (first (car (last all)))) "the last fuel is enough")
          (ok (equal all (loop for fuel from 0 to 150 collect (outcome app n fuel)))))))))

(deftest reused-frame-locals
  ;; Match total local counts with different parameter counts, then force
  ;; two different lengths through the large-frame bucket.
  (let* ((wat (format nil "(module
            (func $dirty (param i32 i32))
            (func $clean (param i32) (result i32) (local i32)
              local.get 0 local.get 1 i32.add)
            (func $large (local ~{~A ~}) i32.const 99 local.set 64)
            (func $larger (result i32) (local ~{~A ~}) local.get 65)
            (func (export \"probe\") (result i32 i32)
              i32.const 2 i32.const 77 call $dirty
              i32.const 11 call $clean
              call $large call $larger))"
                      (make-list 65 :initial-element "i32")
                      (make-list 66 :initial-element "i32")))
         (bytes (write-wasm (read-wat wat))))
    (dolist (tier '(:interpreter :compact))
      (let* ((raw (read-wasm bytes :compact (eq tier :compact)))
             (module (if (eq tier :compact) (wasm-backend-lisp:compact-module raw) raw))
             (app (instantiate (make-instance 'lisp-engine :execution-tier tier) module)))
        (ok (equal '(11 0) (invoke app "probe" nil)))))))
