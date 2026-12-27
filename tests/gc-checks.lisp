(in-package #:wasm-backend-lisp/tests)

;;; GC values from Lisp checked against their concrete type (#19), and a bound
;;; on array.new (#20).

(defparameter *checks-wat*
  "(module
     (type $a (struct (field i32) (field i32)))
     (type $b (struct (field i32)))
     (type $arr (array i32))
     (type $box (struct (field $r (mut (ref null $a)))))
     (global $g (export `g`) (mut (ref null $a)) (ref.null $a))
     (table $t (export `t`) 2 (ref null $a))
     (func (export `mka`) (result (ref $a)) (struct.new $a (i32.const 1) (i32.const 2)))
     (func (export `mkb`) (result (ref $b)) (struct.new $b (i32.const 1)))
     (func (export `mkarr`) (result (ref $arr)) (array.new $arr (i32.const 1) (i32.const 3)))
     (func (export `mkbox`) (result (ref $box)) (struct.new_default $box))
     (func (export `get`) (param (ref $a)) (result i32) (struct.get $a 1 (local.get 0)))
     (func (export `big`) (param i32) (result i32)
       (array.len (array.new_default $arr (local.get 0)))))")

(defun host-give-type ()
  "A host function type with a concrete result, (func (result (ref null 0))), read from WAT."
  (type-def-type (second (module-types (read-wat "(module (type (struct (field i32) (field i32)))
  (type (func (result (ref null 0)))))")))))

(defun checks-instance (&rest engine-initargs)
  (instantiate (apply #'engine engine-initargs) (read-wat (substitute #\" #\` *checks-wat*))))

(defmacro value-error-p (form)
  `(handler-case (progn ,form nil)
     (wasm-value-error () t)))

(deftest concrete-ref-checks
  (let* ((inst (checks-instance))
         (a (first (invoke inst "mka" '())))
         (b (first (invoke inst "mkb" '())))
         (arr (first (invoke inst "mkarr" '())))
         (box (first (invoke inst "mkbox" '())))
         (g (instance-export inst "g"))
         (tab (instance-export inst "t")))
    (ok (value-error-p (invoke inst "get" (list b))) "invoke: a $b struct is not a $a")
    (ok (value-error-p (invoke inst "get" (list arr))) "invoke: an array is not a $a")
    (ok (= 2 (first (invoke inst "get" (list a)))))
    (ok (value-error-p (setf (global-value g) b)) "global")
    (setf (global-value g) a)
    (ok (eq a (global-value g)))
    (ok (value-error-p (setf (table-ref tab 0) b)) "table set")
    (ok (value-error-p (table-grow tab 1 arr)) "table grow init")
    (setf (table-ref tab 1) a)
    (ok (eq a (table-ref tab 1)))
    (ok (value-error-p (setf (gc-struct-field box 0) b)) "struct field")
    (setf (gc-struct-field box 0) a)
    (ok (eq a (gc-struct-field box 0))))
  ;; A host function has no type context, so it cannot stand for an import of a
  ;; concrete reference type: its results are only ever of abstract types, which
  ;; to-wasm-value checks.
  (ok (handler-case
          (progn (instantiate (engine)
                              (read-wat "(module (type $a (struct (field i32) (field i32)))
  (import \"host\" \"give\" (func (result (ref null $a)))))")
                              :imports (list (cons "host" (list (cons "give" (make-host-function (host-give-type) (lambda () :null)))))))
            nil)
        (wasm-link-error () t))
      "a host function does not link at a concrete type"))

(deftest concrete-ref-array-element
  (let* ((i (instantiate (engine) (read-wat "(module (type $a (struct (field i32))) (type $b (struct (field i64)))
  (type $v (array (mut (ref null $a))))
  (func (export \"v\") (result (ref $v)) (array.new_default $v (i32.const 2)))
  (func (export \"a\") (result (ref $a)) (struct.new $a (i32.const 1)))
  (func (export \"b\") (result (ref $b)) (struct.new $b (i64.const 1))))")))
         (v (first (invoke i "v" nil))))
    (ok (value-error-p (setf (gc-array-element v 0) (first (invoke i "b" nil)))) "array element")
    (let ((a (first (invoke i "a" nil))))
      (setf (gc-array-element v 0) a)
      (ok (eq a (gc-array-element v 0))))))

(deftest array-length-bound
  (let ((inst (checks-instance :max-array-length 1000)))
    (ok (= 1000 (first (invoke inst "big" '(1000)))))
    (ok (handler-case (progn (invoke inst "big" '(1001)) nil)
          (wasm-exhaustion (c) (search "out of memory" (princ-to-string c))))
        "past the bound: an exhaustion trap")
    (ok (handler-case (progn (invoke inst "big" (list -1)) nil)
          (wasm-exhaustion () t))
        "2^32-1 elements traps instead of exhausting the heap"))
  (ok (= (expt 2 26) (wasm-backend-lisp:engine-max-array-length (engine))) "the default bound"))

(deftest array-length-bound-in-initializers
  "Constant expressions keep to :max-array-length as functions do (#59)."
  (flet ((make (text)
           (inst text :engine (engine :max-array-length 10)))
         (exhausted-p (c)
           (and (typep c 'wasm-exhaustion)
                (wasm-trap-instance c)
                (null (wasm-stop-call c))
                (search "out of memory" (princ-to-string c)))))
    (loop for (form . context) in
          '(("(array.new_default $a (i32.const ~D))" . "(global (export `g`) (ref $a) ~A)")
            ("(array.new $a (i32.const 7) (i32.const ~D))" . "(global (export `g`) (ref $a) ~A)")
            ("(array.new_default $a (i32.const ~D))" . "(table 2 (ref $a) ~A)")
            ("(array.new_default $a (i32.const ~D))" . "(elem (ref $a) (item ~A))"))
          for template = (format nil "(module (type $a (array i32)) ~A)" (format nil context form))
          do (ok (make (format nil template 10)) "at the limit")
             (ok (exhausted-p (caught (make (format nil template 11)))) (format nil template 11))
             (ok (exhausted-p (caught (make (format nil template -1)))) "2^32-1 elements"))
    (testing "redefinition"
      (let* ((i (make "(module (type $a (array i32))
                         (func (export `len`) (param (ref $a)) (result i32) (array.len (local.get 0))))"))
             (module (instance-module i)))
        (dolist (form '("(array.new_default $a (i32.const 11))"
                        "(array.new $a (i32.const 7) (i32.const 11))"))
          (ok (access-error-p (redefine i (format nil "(func $x) (global $g (export `g`) (ref $a) ~A)" form))
                              "out of memory"))
          (ok (eq module (instance-module i)))
          (ok (null (instance-extern i :func 1))))
        (ok (consp (redefine i "(global $g (export `g`) (ref $a) (array.new_default $a (i32.const 10)))")))
        (ok (equal '(10) (invoke i "len" (list (global-value (instance-export i "g"))))))))))

(deftest live-type-redefinition
  "A type keeps its shape while the instance lives, so code typed against a new
one never reaches objects of the old layout (#22)."
  (let* ((inst (checks-instance))
         (module (instance-module inst))
         (a (first (invoke inst "mka" '()))))
    (setf (global-value (instance-export inst "g")) a)
    (dolist (text '("(type $a (struct (field i32) (field i32) (field i32)))"
                    "(type $a (struct (field i32)))"
                    "(type $a (struct (field i32) (field i64)))"
                    "(type $a (struct (field i32) (field (mut i32))))"
                    "(type $a (array i32))"
                    "(type $arr (array i8))"
                    "(type $a (struct (field i32) (field i32) (field i32)))
                     (func (export `get2`) (param (ref $a)) (result i32) (struct.get $a 2 (local.get 0)))"))
      (ok (access-error-p (redefine inst text) "type of a live field cannot change") text)
      (ok (eq module (instance-module inst)) "the module is unchanged"))
    (ok (equal '(2) (invoke inst "get" (list a))) "the old object still reads")
    (testing "the same shape, or a new type, is accepted"
      (ok (consp (redefine inst "(type $a (struct (field $x i32) (field $y i32)))
                                 (type $a3 (struct (field i32) (field i32) (field i32)))
                                 (func (export `y`) (param (ref $a)) (result i32) (struct.get $a $y (local.get 0)))
                                 (func (export `z`) (param (ref $a3)) (result i32) (struct.get $a3 2 (local.get 0)))")))
      (ok (equal '(2) (invoke inst "y" (list a))))
      (ok (value-error-p (invoke inst "z" (list a))) "an old object is not of the new type"))))
