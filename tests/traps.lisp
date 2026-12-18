(in-package #:wasm-backend-lisp/tests)

;;; Slice 4b: every trap class, with where it happened (instance, field, index,
;;; instruction, path); traps of instantiation; a trap is signalled at the trap
;;; site, with the wasm stack still in place.

(defparameter *traps-wat*
  "(module
     (type $v2i (func (result i32)))
     (type $v2v (func))
     (func $seven (type $v2i) (i32.const 7))
     (table $t 3 funcref)
     (elem (i32.const 0) $seven)
     (memory 1)
     (func $unreachable (export `unreachable`) (unreachable))
     (func $nested (export `nested`) (param i32)
       (if (local.get 0) (then (nop)) (else (unreachable))))
     (func $in-block (export `in-block`) (block (nop) (unreachable)))
     (func $load (export `load`) (param i32) (result i32) (i32.load (local.get 0)))
     (func $table-get (export `table-get`) (param i32) (result funcref)
       (table.get $t (local.get 0)))
     (func $div (export `div`) (param i32 i32) (result i32)
       (i32.div_s (local.get 0) (local.get 1)))
     (func $trunc (export `trunc`) (param f32) (result i32) (i32.trunc_f32_s (local.get 0)))
     (func $icall (export `icall`) (param i32) (call_indirect (type $v2v) (local.get 0)))
     (func $caller (export `caller`) (drop (call $div (i32.const 1) (i32.const 0)))))")

(defun check-trap (instance name args class message func-name path &key element)
  "Invoke NAME with ARGS on INSTANCE; the trap must be of CLASS with MESSAGE, and
name the function FUNC-NAME (the field EQ to the module's node, the index with
its value and name), the instruction at PATH (EQ to the body's node) and PATH."
  (let* ((module (instance-module instance))
         (func (func-named module func-name))
         (c (caught (invoke instance name args))))
    (ok (typep c class) (format nil "~A ~S: ~(~A~), got ~A" name args class c))
    (when (typep c 'wasm-trap)
      (ok (equal message (wasm-trap-message c))
          (format nil "~A: message ~S, got ~S" name message (wasm-trap-message c)))
      (ok (eq instance (wasm-trap-instance c)) (format nil "~A: instance" name))
      (ok (eq func (wasm-trap-field c))
          (format nil "~A: field $~A, got ~S" name func-name (trap-where c)))
      (ok (and (wasm-trap-index c)
               (eql (func-index module func-name) (idx-value (wasm-trap-index c)))
               (equal func-name (idx-name (wasm-trap-index c))))
          (format nil "~A: index ~D $~A, got ~S" name (func-index module func-name) func-name
                  (trap-where c)))
      (ok (equal path (wasm-trap-path c))
          (format nil "~A: path ~S, got ~S" name path (wasm-trap-path c)))
      (ok (eq (instruction-at func path) (wasm-trap-instruction c))
          (format nil "~A: the instruction node at ~S, got ~S" name path (trap-where c)))
      (when element
        (ok (eql element (wasm-trap-element c))
            (format nil "~A: element ~D, got ~S" name element (wasm-trap-element c)))))))

(deftest trap-classes-and-where
  (let ((i (inst *traps-wat*)))
    (check-trap i "unreachable" '() 'wasm-unreachable "unreachable executed"
                "unreachable" '(:body 0))
    (check-trap i "nested" '(0) 'wasm-unreachable "unreachable executed"
                "nested" '(:body 1 :else 0))
    (check-trap i "in-block" '() 'wasm-unreachable "unreachable executed"
                "in-block" '(:body 0 1))
    (check-trap i "load" '(65536) 'wasm-memory-out-of-bounds "out of bounds memory access"
                "load" '(:body 1))
    (check-trap i "load" '(65533) 'wasm-memory-out-of-bounds "out of bounds memory access"
                "load" '(:body 1))
    (ok (equal '(0) (invoke i "load" '(65532))) "the last four bytes load")
    (check-trap i "load" '(-1) 'wasm-memory-out-of-bounds "out of bounds memory access"
                "load" '(:body 1))
    (check-trap i "table-get" '(3) 'wasm-table-out-of-bounds "out of bounds table access"
                "table-get" '(:body 1))
    (check-trap i "div" '(1 0) 'wasm-integer-divide-by-zero "integer divide by zero"
                "div" '(:body 2))
    (check-trap i "div" '(#x80000000 -1) 'wasm-integer-overflow "integer overflow"
                "div" '(:body 2))
    (check-trap i "trunc" (list (f32 #x7FC00000)) 'wasm-invalid-conversion
                "invalid conversion to integer" "trunc" '(:body 1))
    (check-trap i "trunc" (list (f32 #x4F32D05E)) 'wasm-integer-overflow "integer overflow"
                "trunc" '(:body 1))
    (check-trap i "icall" '(0) 'wasm-indirect-call-type-mismatch "indirect call type mismatch"
                "icall" '(:body 1))
    (check-trap i "icall" '(1) 'wasm-uninitialized-element "uninitialized element 1"
                "icall" '(:body 1) :element 1)
    (check-trap i "icall" '(5) 'wasm-undefined-element "undefined element 5"
                "icall" '(:body 1) :element 5)
    (check-trap i "caller" '() 'wasm-integer-divide-by-zero "integer divide by zero"
                "div" '(:body 2))
    (ok (equal '(7) (invoke i "div" '(14 2))) "the instance runs on after traps")))

(deftest traps-of-instantiation
  (let* ((m (module-of "(module (memory 1) (data (i32.const 0) `a`) (data (i32.const 65535) `bc`))"))
         (c (caught (instantiate (engine) m))))
    (ok (typep c 'wasm-memory-out-of-bounds) "an active data segment out of bounds")
    (ok (and (typep c 'wasm-trap) (eq (second (module-datas m)) (wasm-trap-field c)))
        "field: the data segment")
    (ok (and (typep c 'wasm-trap) (wasm-trap-index c) (eql 1 (idx-value (wasm-trap-index c))))
        "index: data segment 1"))
  (let* ((m (module-of "(module (table 1 funcref) (func $f) (elem (i32.const 1) $f))"))
         (c (caught (instantiate (engine) m))))
    (ok (typep c 'wasm-table-out-of-bounds) "an active element segment out of bounds")
    (ok (and (typep c 'wasm-trap) (eq (first (module-elems m)) (wasm-trap-field c)))
        "field: the element segment")
    (ok (and (typep c 'wasm-trap) (wasm-trap-index c) (eql 0 (idx-value (wasm-trap-index c))))))
  (let* ((m (module-of "(module (func $s (unreachable)) (start $s))"))
         (c (caught (instantiate (engine) m))))
    (ok (typep c 'wasm-unreachable) "a trap in the start function")
    (ok (and (typep c 'wasm-trap) (eq (first (module-funcs m)) (wasm-trap-field c))))
    (ok (and (typep c 'wasm-trap) (equal '(:body 0) (wasm-trap-path c))))))

;;; At the site

(defparameter *site-wat*
  "(module
     (import `h` `call-boom` (func $call-boom))
     (func $boom (export `boom`) (unreachable))
     (func (export `via-host`) (call $call-boom))
     (func $deep (export `deep`) (param i32)
       (if (i32.eqz (local.get 0))
         (then (unreachable))
         (else (call $deep (i32.sub (local.get 0) (i32.const 1))))))
     (func $down (export `down`) (param i32) (result i32)
       (if (result i32) (i32.eqz (local.get 0))
         (then (i32.const 0))
         (else (call $down (i32.sub (local.get 0) (i32.const 1)))))))")

(defvar *in-host* nil "T while the host function of SITE-INSTANCE runs.")
(defvar *host-unwound* nil "Set by the host function's cleanup when it unwinds.")

(defun site-instance (&key (engine (engine)))
  (let ((instance nil))
    (setf instance
          (inst *site-wat*
                :engine engine
                :imports `(("h" . (("call-boom"
                                    . ,(host '() '()
                                             (lambda ()
                                               (let ((*in-host* t))
                                                 (unwind-protect (invoke instance "boom" '())
                                                   (setf *host-unwound* t)))
                                               (values)))))))))
    instance))

(deftest trap-passes-through-host-frames
  (let* ((i (site-instance))
         (c (caught (invoke i "via-host" '()))))
    (ok (typep c 'wasm-unreachable) "a trap of nested wasm is not a host error")
    (ok (and (typep c 'wasm-trap)
             (eq (func-named (instance-module i) "boom") (wasm-trap-field c)))
        "field: the function that trapped")))

(deftest trap-signalled-before-unwinding
  (testing "host frames between the call and the trap are still live"
    (let ((i (site-instance))
          (seen nil))
      (setf *host-unwound* nil)
      (let ((c (caught (handler-bind ((wasm-unreachable
                                        (lambda (c)
                                          (declare (ignore c))
                                          (setf seen (list *in-host* *host-unwound*)))))
                         (invoke i "via-host" '())))))
        (ok (typep c 'wasm-unreachable))
        (ok (equal '(t nil) seen)
            (format nil "in the handler: inside the host function, not unwound; got ~S" seen))
        (ok *host-unwound* "unwound afterwards"))))
  (testing "the wasm frames of the stopped call still count"
    ;; deep(49) traps 50 frames deep. A call made from the handler runs on top of
    ;; the stopped call, so with :max-depth 60 it has 10 frames left.
    (let ((i (site-instance))
          (shallow nil)
          (too-deep nil))
      (let ((c (caught (handler-bind ((wasm-unreachable
                                        (lambda (c)
                                          (declare (ignore c))
                                          (setf shallow (value-or-condition (invoke i "down" '(5)))
                                                too-deep (value-or-condition (invoke i "down" '(19)))))))
                         (invoke i "deep" '(49) :max-depth 60)))))
        (ok (typep c 'wasm-unreachable) "the trap still reaches the caller")
        (ok (equal '(0) shallow) (format nil "6 more frames fit (56 of 60): ~S" shallow))
        (ok (typep too-deep 'wasm-call-stack-exhausted)
            (format nil "20 more frames do not (70 of 60): ~S" too-deep)))
      (ok (equal '(0) (invoke i "down" '(19) :max-depth 60))
          "after the trap unwound, the same call fits"))))
