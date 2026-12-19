(in-package #:wasm-backend-lisp/tests)

;;; Slice 6 (#3): the :snapshot capability and segment-dropped-p for every way
;;; a segment is dropped: active segments applied at instantiation (an empty one
;;; too), declarative element segments, data.drop and elem.drop; passive ones
;;; are not dropped (an empty one neither). redefine-fields: a redefined
;;; segment is no longer dropped (the slice-5 table), then active ones are
;;; applied again, so they are dropped again; added segments likewise.

(deftest snapshot-capability
  (let ((e (engine)))
    (ok (equal '(:fuel :live-frames :step :interrupt :redefine :snapshot) (engine-capabilities e))
        "slice 5's capabilities and :snapshot")
    (ok (engine-capability-p e :snapshot))
    (ok (eq :snapshot (operation-capability 'snapshot-instance)))
    (ok (eq :snapshot (operation-capability 'segment-dropped-p)))))

(defparameter *segments-wat*
  "(module
     (memory $m (export `mem`) 1)
     (table $t (export `tab`) 4 funcref)
     (func $f (result i32) (i32.const 7))
     (data $active (i32.const 0) `ab`)
     (data $passive `cd`)
     (data $empty ``)
     (data $later `ef`)
     (data $zero (i32.const 8) ``)
     (elem $eactive (i32.const 0) $f)
     (elem $epassive func $f)
     (elem $edeclared declare func $f)
     (elem $elater func $f)
     (func (export `ddrop`) (data.drop $later))
     (func (export `edrop`) (elem.drop $elater))
     (func (export `dagain`) (data.drop $active))
     (func (export `dinit`) (param i32) (memory.init $passive (local.get 0) (i32.const 0) (i32.const 2))))"
  "Data 0 active, 1 passive, 2 passive and empty, 3 passive (dropped by ddrop), 4
active and empty. Elem 0 active, 1 passive, 2 declarative, 3 passive (dropped by
edrop).")

(defun dropped (instance kind count)
  "(segment-dropped-p INSTANCE KIND k) for k below COUNT, each as T or NIL, or the
error the first call signals."
  (value-or-condition
   (loop for k below count
         collect (and (segment-dropped-p instance kind k) t))))

(deftest segment-dropped-at-instantiation
  (let ((i (inst *segments-wat*)))
    (ok (equal '(t nil nil nil t) (dropped i :data 5))
        "active data segments are dropped once applied (an empty one too); passive ones are not")
    (ok (equal '(t nil t nil) (dropped i :elem 4))
        "the active element segment is dropped once applied, the declarative one at once")
    (ok (equal '(#\a #\b) (mapcar #'code-char (octets-at i 0 2))) "the active data was applied")))

(deftest segment-dropped-by-instructions
  (let ((i (inst *segments-wat*)))
    (ok (equal '() (value-or-condition (invoke i "ddrop" '()))))
    (ok (equal '(t nil nil t t) (dropped i :data 5)) "data.drop drops data 3")
    (ok (equal '(t nil t nil) (dropped i :elem 4)) "element segments untouched")
    (ok (equal '() (value-or-condition (invoke i "edrop" '()))))
    (ok (equal '(t nil t t) (dropped i :elem 4)) "elem.drop drops elem 3")
    (ok (equal '() (value-or-condition (invoke i "dagain" '()))) "data.drop of a dropped segment")
    (ok (equal '(t nil nil t t) (dropped i :data 5)) "stays dropped")
    (ok (equal '() (value-or-condition (invoke i "dinit" '(16)))) "memory.init does not drop")
    (ok (equal '(t nil nil t t) (dropped i :data 5)))))

(deftest segment-dropped-after-redefinition
  (let ((i (inst *segments-wat*)))
    (invoke i "ddrop" '())
    (invoke i "edrop" '())
    (ok (consp (redefine i "(data $later `xy`)")) "redefine a dropped passive data segment")
    (ok (equal '(t nil nil nil t) (dropped i :data 5)) "its contents replaced: no longer dropped")
    (ok (consp (redefine i "(elem $elater func $f)")) "redefine a dropped passive element segment")
    (ok (equal '(t nil t nil) (dropped i :elem 4)) "no longer dropped")
    (ok (consp (redefine i "(data $active (i32.const 32) `zz`)")) "redefine an active data segment")
    (ok (equal '(#\z #\z) (mapcar #'code-char (octets-at i 32 2))) "applied again")
    (ok (equal '(t nil nil nil t) (dropped i :data 5)) "and so dropped again")
    (ok (consp (redefine i "(elem $eactive (i32.const 2) $f)")) "redefine an active element segment")
    (ok (equal '(t nil t nil) (dropped i :elem 4)) "applied again, dropped again")
    (ok (consp (redefine i "(data $new `pq`) (data $newactive (i32.const 40) `r`)")) "add two data segments")
    (ok (equal '(t nil nil nil t nil t) (dropped i :data 7)) "the added passive one kept, the active one dropped")
    (ok (consp (redefine i "(elem $enew func $f) (elem $enewactive (i32.const 3) $f) (elem $enewdecl declare func $f)"))
        "add three element segments")
    (ok (equal '(t nil t nil nil t t) (dropped i :elem 7)) "passive kept; active and declarative dropped")))
