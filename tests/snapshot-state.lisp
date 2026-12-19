(in-package #:wasm-backend-lisp/tests)

;;; Slice 6 (#3): save a session, load it back on a fresh lisp-engine, compare
;;; state: globals of each value type (negative numbers, NaN payloads, a
;;; funcref), memory written from wasm and from Lisp and grown, tables set and
;;; grown with functions (an import among them), redefined and added functions
;;; and globals, a dropped passive segment; then calls give the same results,
;;; memory.init on the dropped segment traps the same way, start does not run
;;; again.

(defparameter *session-wat*
  "(module
     (import `h` `tick` (func $tick (param i32) (result i32)))
     (type $v2i (func (result i32)))
     (global $a (export `a`) (mut i32) (i32.const 0))
     (global $b (export `b`) (mut i64) (i64.const 0))
     (global $c (export `c`) (mut f32) (f32.const 0))
     (global $d (export `d`) (mut f64) (f64.const 0))
     (global $k (export `k`) i32 (i32.const 42))
     (global $fr (export `fr`) (mut funcref) (ref.null func))
     (global $starts (export `starts`) (mut i32) (i32.const 0))
     (memory $m (export `mem`) 1 4)
     (table $t (export `tab`) 2 8 funcref)
     (elem $seed (i32.const 0) $one)
     (data $p `passive!`)
     (data $q `keep`)
     (data $act (i32.const 3000) `act`)
     (func $one (export `one`) (result i32) (i32.const 1))
     (func $two (export `two`) (result i32) (i32.const 2))
     (func $set (export `set`) (param i32 i64 f32 f64)
       (global.set $a (local.get 0))
       (global.set $b (local.get 1))
       (global.set $c (local.get 2))
       (global.set $d (local.get 3)))
     (func $getc (export `getc`) (result f32) (global.get $c))
     (func $store (export `store`) (param i32 i32) (i32.store8 (local.get 0) (local.get 1)))
     (func $load (export `load`) (param i32) (result i32) (i32.load8_u (local.get 0)))
     (func $grow (export `grow`) (param i32) (result i32) (memory.grow (local.get 0)))
     (func $size (export `size`) (result i32) (memory.size))
     (func $tset (export `tset`) (param i32) (table.set $t (local.get 0) (ref.func $two)))
     (func $tgrow (export `tgrow`) (param i32) (result i32) (table.grow $t (ref.func $one) (local.get 0)))
     (func $tsize (export `tsize`) (result i32) (table.size $t))
     (func $setfr (export `setfr`) (global.set $fr (ref.func $two)))
     (func $via (export `via`) (param i32) (result i32) (call_indirect (type $v2i) (local.get 0)))
     (func $pinit (export `pinit`) (param i32) (memory.init $p (local.get 0) (i32.const 0) (i32.const 8)))
     (func $pdrop (export `pdrop`) (data.drop $p))
     (func $qinit (export `qinit`) (param i32) (memory.init $q (local.get 0) (i32.const 0) (i32.const 4)))
     (func $calltick (export `calltick`) (param i32) (result i32) (call $tick (local.get 0)))
     (func $start (global.set $starts (i32.add (global.get $starts) (i32.const 1))))
     (start $start))")

(defparameter *nan-bits* #xFFA00001
  "An f32 NaN with a payload (negative, signalling): kept bit for bit.")

(defun tick-imports ()
  "The import h.tick: x -> x + 1000."
  `(("h" . (("tick" . ,(host '(:i32) '(:i32) (lambda (x) (values (+ x 1000))) :name "tick"))))))

(defun session ()
  "A *session-wat* instance after a session of changes, and its imports."
  (let* ((imports (tick-imports))
         (i (inst *session-wat* :imports imports)))
    ;; globals from wasm, every number type, a NaN payload and negative numbers
    (invoke i "set" (list -5 (- (expt 2 40)) (f32 *nan-bits*) (f64 #xBFF8000000000000)))
    ;; a mutable global from Lisp
    (setf (global-value (instance-export i "a")) -123456)
    ;; memory from wasm and from Lisp, grown
    (invoke i "store" '(100 #xAB))
    (invoke i "store" (list (1- *page*) 7))
    (memory-write (instance-export i "mem") 1000 (octets 104 101 108 108 111))
    (invoke i "grow" '(1))
    (invoke i "store" (list (+ *page* 5) 9))
    (memory-write (instance-export i "mem") (- (* 2 *page*) 2) (octets 1 2))
    ;; tables: table.set, table.grow with ref.func, an import from Lisp
    (invoke i "tset" '(1))
    (invoke i "tgrow" '(4))
    (setf (table-ref (instance-export i "tab") 5) (instance-extern i :func 0))
    (invoke i "setfr" '())
    ;; memory.init of a passive segment, then data.drop; another one kept
    (invoke i "pinit" '(2000))
    (invoke i "pdrop" '())
    ;; redefinitions: a function replaced and one added, an immutable global
    ;; replaced, a mutable one added and set
    (redefine-fields i (w "(func $two (result i32) (i32.const 22))
                           (func $three (export `three`) (result i32) (i32.const 3))
                           (global $k i32 (i32.const 43))
                           (global $added (export `added`) (mut i32) (i32.const 77))"))
    (setf (global-value (instance-export i "added")) 78)
    (values i imports)))

(defparameter *session-calls*
  '(("one") ("two") ("three") ("getc") ("size") ("tsize")
    ("via" 0) ("via" 1) ("via" 2) ("via" 3)
    ("load" 100) ("load" 1000) ("load" 2000) ("load" 2007) ("load" 3000)
    ("load" 65535) ("load" 65541) ("load" 131070) ("load" 131071)
    ("calltick" 5))
  "Exports called on the session and on its reloaded copy: (name . args).")

(defun call-results (instance)
  "The results (or errors, by class name) of *session-calls* on INSTANCE."
  (mapcar (lambda (call)
            (let ((result (value-or-condition (invoke instance (first call) (rest call)))))
              (if (typep result 'condition)
                  (class-name (class-of result))
                  result)))
          *session-calls*))

(deftest snapshot-session-state
  (multiple-value-bind (i imports) (session)
    (let ((loaded (value-or-condition (reload i :imports imports))))
      (ok (typep loaded 'wasm-instance) "saved, read back and instantiated on a fresh engine")
      (when (typep loaded 'wasm-instance)
        (let ((differences (state-differences i loaded)))
          (ok (null differences) (format nil "the same globals, memory and tables: ~S" differences)))
        (ok (eql -123456 (global-value (instance-export loaded "a"))) "i32, negative")
        (ok (eql (- (expt 2 40)) (global-value (instance-export loaded "b"))) "i64, negative")
        (ok (wasm-value-equal (f32 *nan-bits*) (global-value (instance-export loaded "c")))
            "f32 NaN, payload kept")
        (ok (wasm-value-equal (f64 #xBFF8000000000000) (global-value (instance-export loaded "d")))
            "f64, negative")
        (ok (eql 43 (global-value (instance-export loaded "k"))) "the redefined immutable global")
        (ok (eql 78 (global-value (instance-export loaded "added"))) "the added global")
        (ok (eql 2 (memory-size (instance-export loaded "mem"))) "memory size after memory.grow")
        (ok (eql 6 (table-size (instance-export loaded "tab"))) "table size after table.grow")
        (let ((fr (global-value (instance-export loaded "fr"))))
          (ok (eql (func-space-index i (global-value (instance-export i "fr")))
                   (func-space-index loaded fr))
              "the funcref global: the same function index")
          (ok (equal '(22) (value-or-condition (call-function fr '())))
              "and it runs the redefined body"))
        (ok (eql 0 (func-space-index loaded (table-ref (instance-export loaded "tab") 5)))
            "the table entry holding the import is the import")
        (ok (equalp (call-results i) (call-results loaded)) "every call gives the same result")
        (ok (equal '(22) (value-or-condition (invoke loaded "two" '()))) "the redefined function's new body")
        (ok (equal '(3) (value-or-condition (invoke loaded "three" '()))) "the added function")
        (ok (equal '(1005) (value-or-condition (invoke loaded "calltick" '(5)))) "the import is linked")))))

(deftest snapshot-dropped-segments-behave-the-same
  (multiple-value-bind (i imports) (session)
    (let ((loaded (value-or-condition (reload i :imports imports))))
      (ok (typep loaded 'wasm-instance))
      (when (typep loaded 'wasm-instance)
        (let ((original (trap-kind (lambda () (invoke i "pinit" '(0)))))
              (copy (trap-kind (lambda () (invoke loaded "pinit" '(0))))))
          (ok (and original (subtypep original 'wasm-trap)) "memory.init on the dropped segment traps")
          (ok (eq original copy) "the same trap after loading"))
        (ok (equal '() (value-or-condition (invoke loaded "qinit" '(500)))) "the kept passive segment")
        (ok (equal (mapcar #'char-code (coerce "keep" 'list)) (octets-at loaded 500 4))
            "its bytes are kept")
        (ok (equal '(nil nil nil) (value-or-condition
                                   (loop for k below 3 collect (and (segment-dropped-p loaded :data k) t))))
            "on the loaded instance $p and the applied active one are empty passive segments, not dropped; $q kept")))))

(deftest snapshot-start-does-not-run-again
  (multiple-value-bind (i imports) (session)
    (ok (eql 1 (global-value (instance-export i "starts"))) "start ran once")
    (let ((loaded (value-or-condition (reload i :imports imports))))
      (ok (typep loaded 'wasm-instance))
      (when (typep loaded 'wasm-instance)
        (ok (eql 1 (global-value (instance-export loaded "starts")))
            "its effect is in the state; it does not run on load")
        (let ((again (value-or-condition (reload loaded :imports imports))))
          (ok (and (typep again 'wasm-instance)
                   (eql 1 (global-value (instance-export again "starts"))))
              "nor on a snapshot of the snapshot"))))))

(deftest snapshot-of-a-snapshot
  (multiple-value-bind (i imports) (session)
    (let* ((loaded (value-or-condition (reload i :imports imports)))
           (again (and (typep loaded 'wasm-instance)
                       (value-or-condition (reload loaded :imports imports)))))
      (ok (typep again 'wasm-instance) "a loaded session saves and loads again")
      (when (typep again 'wasm-instance)
        (ok (null (state-differences i again)) "with the same state")
        (ok (equalp (call-results i) (call-results again)) "and the same results")))))

(deftest snapshot-leaves-the-instance-alone
  (multiple-value-bind (i imports) (session)
    (declare (ignore imports))
    (let ((module (instance-module i))
          (before (call-results i))
          (snapshot (value-or-condition (snapshot-instance i))))
      (ok (typep snapshot 'wasm-module) "snapshot-instance gives a module")
      (ok (eq module (instance-module i)) "the instance keeps its module")
      (ok (module-start module) "which still has its start")
      (ok (equalp before (call-results i)) "and runs as before"))))
