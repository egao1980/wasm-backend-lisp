(in-package #:wasm-backend-lisp/tests)

;;; Slice 5b (#2): redefinition of a live instance, each field kind as the
;;; brief's table (added and redefined; cells EQ; running frames keep their
;;; body, restart picks the new one; segments applied; exports; the type space);
;;; the protocol's refusals pass through; the brief's fix-and-continue example.

(defparameter *redef-wat*
  "(module
     (type $v2i (func (result i32)))
     (import `h` `hook` (func $hook))
     (func $f (export `f`) (result i32) (i32.const 1))
     (func $callf (export `callf`) (result i32) (call $f))
     (table $tab (export `tab`) 2 6 funcref)
     (elem (i32.const 0) $f)
     (elem $e func $f)
     (func $viatab (export `viatab`) (param i32) (result i32)
       (call_indirect (type $v2i) (local.get 0)))
     (func $tinit (export `tinit`) (table.init $tab $e (i32.const 1) (i32.const 0) (i32.const 1)))
     (global $g (export `g`) (mut i32) (i32.const 3))
     (memory $m (export `mem`) 1 4)
     (data $d `abc`)
     (func $dinit (export `dinit`) (memory.init $d (i32.const 0) (i32.const 0) (i32.const 3)))
     (func $ddrop (export `ddrop`) (data.drop $d))
     (func $r (export `r`) (result i32) (call $hook) (i32.const 1))
     (func $r2 (export `r2`) (result i32) (call $hook) (unreachable)))")

(defun redef-instance (&optional (hook (lambda (instance) (declare (ignore instance)))))
  "A fresh *redef-wat* instance whose import hook calls HOOK with the instance."
  (let ((instance nil))
    (setf instance (inst *redef-wat*
                         :imports `(("h" . (("hook" . ,(host '() '()
                                                            (lambda ()
                                                              (funcall hook instance)
                                                              (values)))))))))
    instance))

(defun redefine (instance text)
  "redefine-fields with TEXT (backquotes as double quotes): the fields, or the error."
  (value-or-condition (redefine-fields instance (w text))))

(defun limits-of (extern)
  "(min max) of a memory or table extern's current type."
  (let ((type (extern-type extern)))
    (let ((limits (etypecase type
                    (memory (memory-limits type))
                    (table (table-limits type)))))
      (list (limits-min limits) (limits-max limits)))))

(deftest redefine-function
  (let* ((i (redef-instance))
         (cell (instance-export i "f"))
         (old (export-func i "f"))
         (fields (redefine i "(func $f (result i32) (i32.const 2))")))
    (ok (and (consp fields) (= 1 (length fields)) (typep (first fields) 'func)) "the fields read")
    (ok (eq cell (instance-export i "f")) "the same cell (EQ extern)")
    (ok (eq cell (instance-extern i :func 1)))
    (ok (eq cell (table-ref (instance-export i "tab") 0)) "the table holds the same cell")
    (ok (equal '(2) (value-or-condition (invoke i "f" '()))) "the export runs the new body")
    (ok (equal '(2) (value-or-condition (invoke i "callf" '()))) "a caller's call reaches it")
    (ok (equal '(2) (value-or-condition (invoke i "viatab" '(0)))) "and call_indirect through the table")
    (ok (equal '(2) (value-or-condition (call-function cell '()))) "the extern held by the host")
    (ok (and (export-func i "f") (not (eq old (export-func i "f")))) "the instance's module has the new func"))
  (let* ((i (redef-instance))
         (fields (redefine i "(func $h (export `h`) (result i32) (i32.const 9))")))
    (ok (and (consp fields) (= 2 (length fields))) "a func and its export")
    (ok (equal '(9) (value-or-condition (invoke i "h" '()))) "an added function")
    (ok (and (instance-export i "h") (eq (instance-export i "h") (instance-extern i :func 9)))
        "a new index after the others, one cell")
    (ok (equal "h" (car (car (last (instance-exports i))))) "its export appended")))

(deftest redefine-running-function
  (let* ((count 0)
         (i (redef-instance (lambda (instance)
                              (when (= 1 (incf count))
                                (redefine-fields instance (w "(func $r (result i32) (i32.const 2))")))))))
    (ok (equal '(1) (value-or-condition (invoke i "r" '()))) "the running frame finishes its old body")
    (ok (equal '(2) (value-or-condition (invoke i "r" '()))) "the next call runs the new one"))
  (let* ((old nil)
         (seen '())
         (i (redef-instance (lambda (instance)
                              (setf old (export-func instance "r2"))
                              (redefine-fields instance (w "(func $r2 (result i32) (i32.const 7))")))))
         (result (run-stopping (lambda () (invoke i "r2" '()))
                               (first-time (lambda (c)
                                             (let ((frame (top-frame c)))
                                               (setf seen (list :func-is-old (eq old (frame-func frame))
                                                                :where (frame-where frame)))
                                               (restart-frame frame c))))
                               :type 'wasm-unreachable)))
    (ok (getf seen :func-is-old) "the stopped frame still runs the body it entered with")
    (ok (equal '("r2" :unreachable (:body 1)) (getf seen :where)))
    (ok (equal '(7) result) "restart-frame picks up the new body")))

(deftest redefine-global
  (let* ((i (redef-instance))
         (g (instance-export i "g")))
    (ok (consp (redefine i "(global $g (mut i32) (i32.const 42))")))
    (ok (eq g (instance-export i "g")) "the same global")
    (ok (eql 42 (global-value g)) "set from the new init")
    (ok (consp (redefine i "(global $g2 (export `g2`) i32 (i32.const 5))")))
    (ok (and (instance-export i "g2") (eql 5 (global-value (instance-export i "g2")))) "an added global")
    (ok (and (instance-export i "g2") (eq (instance-export i "g2") (instance-extern i :global 1))))))

(deftest redefine-memory-and-table
  (testing "memory"
    (let* ((i (redef-instance))
           (mem (instance-export i "mem")))
      (memory-write mem 0 (octets 104 105))
      (ok (consp (redefine i "(memory $m 2 8)")))
      (ok (eq mem (instance-export i "mem")) "the same extern")
      (ok (eql 2 (memory-size mem)) "grown to the new minimum")
      (ok (equalp (octets 104 105) (memory-read mem 0 2)) "contents kept")
      (ok (equal '(2 8) (limits-of mem)) "the new maximum")
      (ok (eql 2 (memory-grow mem 6)) "grows to the new maximum")
      (ok (null (memory-grow mem 1)) "not past it")
      (let ((module (instance-module i)))
        (ok (access-error-p (redefine i "(memory $m 1 1)") "maximum below current size"))
        (ok (eq module (instance-module i)) "a refusal leaves the module")
        (ok (eql 8 (memory-size mem))))
      (ok (consp (redefine i "(memory $m 1 9)")) "a smaller minimum does not shrink")
      (ok (eql 8 (memory-size mem)))))
  (testing "memory added"
    (let ((i (inst "(module)")))
      (ok (consp (redefine i "(memory $m2 1) (export `m2` (memory $m2))")))
      (ok (and (instance-export i "m2") (eq (instance-export i "m2") (instance-extern i :memory 0))))
      (ok (and (instance-export i "m2") (eql 1 (memory-size (instance-export i "m2")))))))
  (testing "table"
    (let* ((i (redef-instance))
           (tab (instance-export i "tab")))
      (ok (consp (redefine i "(table $tab 3 7 funcref)")))
      (ok (eq tab (instance-export i "tab")))
      (ok (eql 3 (table-size tab)))
      (ok (equal '(3 7) (limits-of tab)))
      (ok (eq (instance-export i "f") (table-ref tab 0)) "contents kept")
      (ok (consp (redefine i "(table $t2 (export `t2`) 2 funcref)")))
      (ok (and (instance-export i "t2") (eq (instance-export i "t2") (instance-extern i :table 1))))
      (ok (and (instance-export i "t2") (eql 2 (table-size (instance-export i "t2"))))))))

(deftest redefine-beyond-host-memory
  "A minimum the host cannot allocate refuses the whole redefinition (#60, #61)."
  (let* ((i (inst "(module (memory $m (export `m`) i64 1) (table $t (export `t`) i64 1 funcref)
                     (global $g (export `g`) i32 (i32.const 1))
                     (func $f (export `f`) (result i32) (i32.const 1)))"))
         (module (instance-module i))
         (others "(func $f (result i32) (i32.const 2)) (global $g i32 (i32.const 2))
                  (func $new (result i32) (i32.const 3)) (global $h i32 (i32.const 3)) "))
    (dolist (field '("(memory $m i64 200000000000000)"
                     "(table $t i64 5000000000000000000 funcref)"
                     "(memory $m2 i64 200000000000000)"
                     "(table $t2 i64 5000000000000000000 funcref)"))
      (testing field
        (ok (access-error-p (redefine i (concatenate 'string others field)) "out of memory"))
        (ok (eq module (instance-module i)) "the module is unchanged")
        (ok (equal '(1) (invoke i "f" '())) "the old function")
        (ok (eql 1 (global-value (instance-export i "g"))) "the old global")
        (ok (eql 1 (memory-size (instance-export i "m"))))
        (ok (eql 1 (table-size (instance-export i "t"))))
        (ok (notany (lambda (kind) (instance-extern i kind 1)) '(:func :global :memory :table))
            "nothing was added")))
    (ok (equal '(1 nil) (limits-of (instance-export i "m"))) "the old maximum")
    (ok (consp (redefine i (concatenate 'string others "(memory $m i64 2) (export `new` (func $new))")))
        "a later redefinition starts clean")
    (ok (equal '((2) (3) 2)
               (list (invoke i "f" '()) (invoke i "new" '()) (memory-size (instance-export i "m")))))))

(deftest redefine-segments
  (testing "data"
    (let* ((i (redef-instance))
           (mem (instance-export i "mem")))
      (ok (consp (redefine i "(data (i32.const 100) `xyz`)")))
      (ok (equalp (octets 120 121 122) (memory-read mem 100 3)) "an added active segment is applied")
      (invoke i "ddrop" '())
      (ok (typep (caught (invoke i "dinit" '())) 'wasm-memory-out-of-bounds) "dropped")
      (ok (consp (redefine i "(data $d `XYZ`)")))
      (ok (equal '() (value-or-condition (invoke i "dinit" '()))) "replaced: no longer dropped")
      (ok (equalp (octets 88 89 90) (memory-read mem 0 3)) "its new contents")))
  (testing "elem"
    (let* ((i (redef-instance))
           (tab (instance-export i "tab")))
      (ok (consp (redefine i "(func $seven (result i32) (i32.const 7)) (elem (i32.const 0) $seven)")))
      (ok (equal '(7) (value-or-condition (invoke i "viatab" '(0)))) "an added active segment is applied")
      (ok (consp (redefine i "(elem $e func $callf)")))
      (invoke i "tinit" '())
      (ok (eq (instance-export i "callf") (table-ref tab 1)) "the passive segment's new contents")))
  (testing "out of bounds"
    (let* ((i (redef-instance))
           (mem (instance-export i "mem"))
           (restarts :none)
           (c (caught (handler-bind ((wasm-trap (lambda (c)
                                                  (setf restarts
                                                        (mapcar (lambda (name) (and (find-restart name c) t))
                                                                '(retry-instruction use-value restart-frame))))))
                        (redefine-fields i (w "(data (i32.const 10) `q`) (data (i32.const 65535) `ab`)"))))))
      (ok (typep c 'wasm-memory-out-of-bounds) "the trap, from redefine-fields")
      (ok (and (typep c 'wasm-trap) (null (wasm-stop-call c))) "no call")
      (ok (equal '(nil nil nil) restarts) "no restarts")
      (ok (equalp (octets 113) (memory-read mem 10 1)) "the segment before it applied"))))

(deftest redefine-segments-after-a-trap
  "A segment out of bounds leaves the segments after it stored, as the module says."
  (let ((i (redef-instance)))
    (ok (typep (redefine i "(data (i32.const 65535) `ab`) (data $late `xyz`)
                            (func $late (export `late`)
                              (memory.init $late (i32.const 20) (i32.const 0) (i32.const 3)))")
               'wasm-memory-out-of-bounds))
    (ok (consp (redefine i "(export `l2` (func $late))")))
    (ok (equal '() (value-or-condition (invoke i "l2" '()))))
    (ok (equalp (octets 120 121 122) (memory-read (instance-export i "mem") 20 3)))))

(deftest redefine-exports-and-types
  (let* ((i (redef-instance))
         (types (length (module-type-space (instance-module i)))))
    (ok (consp (redefine i "(export `f2` (func $f))")))
    (ok (and (instance-export i "f2") (eq (instance-export i "f") (instance-export i "f2"))) "an added export")
    (ok (equal "f2" (car (car (last (instance-exports i))))))
    (ok (consp (redefine i "(type $t9 (func (param f32)))")))
    (ok (eql (+ types 1) (length (module-type-space (instance-module i)))) "a declared type added")
    (ok (consp (redefine i "(func $p (param i64) (result i64) (local.get 0))")))
    (ok (eql (+ types 2) (length (module-type-space (instance-module i)))) "the implicit type of a new func")
    (let ((p (instance-extern i :func 9)))
      (ok (and p (equal '(5) (value-or-condition (call-function p '(5))))) "the new function runs"))))

(deftest redefine-refusals-pass-through
  (let* ((i (redef-instance))
         (module (instance-module i)))
    (flet ((refused (text)
             (let ((c (redefine i text)))
               (ok (eq module (instance-module i)) (format nil "~A: the module unchanged" text))
               c)))
      (ok (access-error-p (refused "(func $f (param i32) (result i32) (local.get 0))")
                          "type of a live field cannot change")
          "a function's type")
      (ok (access-error-p (refused "(global $g i64 (i64.const 1))") "type of a live field cannot change")
          "a global's type")
      (ok (access-error-p (refused "(start $f)") "cannot add a start"))
      (ok (typep (refused "(func $bad (result i32) (i64.const 1))") 'wasm-validation-error))
      (ok (typep (refused "(import `x` `y` (func))") 'error) "an import")
      (ok (access-error-p (refused "(i32.const 1)") "not module fields")))
    (ok (equal '(1) (invoke i "f" '())) "the instance runs on unchanged")))

(deftest fix-and-continue
  ;; The brief's example, exactly.
  (let* ((i (inst "(module
                     (func $avg (export `avg`) (param $sum i32) (param $n i32) (result i32)
                       (i32.div_s (local.get $sum) (local.get $n))))"))
         (seen '())
         (result
           (run-stopping
            (lambda () (invoke i "avg" '(10 0)))
            (lambda (c)
              (let ((frame (first (call-frames (wasm-stop-call c)))))
                (setf seen (list :description (frame-description frame)
                                 :locals (frame-locals frame)
                                 :operands (frame-operands frame)
                                 :eval (eval-in-frame frame "(local.get $sum)")))
                (redefine-fields (frame-instance frame)
                                 "(func $avg (param $sum i32) (param $n i32) (result i32)
                                    (if (result i32) (i32.eqz (local.get $n)) (then (i32.const 0))
                                      (else (i32.div_s (local.get $sum) (local.get $n)))))")
                (restart-frame frame)))
            :type 'wasm-trap)))
    (ok (equal "func 0 $avg, i32.div_s (body 2)" (getf seen :description)))
    (ok (equal '(10 0) (getf seen :locals)))
    (ok (equal '(10 0) (getf seen :operands)))
    (ok (equal '(10) (getf seen :eval)))
    (ok (equal '(0) result) (format nil "the call finishes: ~S" result))
    (ok (equal '(5) (invoke i "avg" '(10 2))) "the new body divides")
    (ok (null (engine-calls (instance-engine i))))))
