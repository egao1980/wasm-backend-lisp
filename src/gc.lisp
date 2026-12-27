(in-package #:wasm-backend-lisp)

;;; WebAssembly 3.0 slice 6 (#12): garbage collection. Structs and arrays are Lisp
;;; structure instances including wasm-protocol's gc-struct / gc-array; each holds
;;; the gc-layout of the instance type that made it (its module's own type-def and
;;; its canonical-type), so casts compare protocol identities only. i31refs are
;;; the protocol's i31. The host's garbage collector owns them all.

(defstruct (lisp-struct (:include gc-struct)
                        (:constructor make-lisp-struct (layout fields))
                        (:copier nil))
  "A struct: its LAYOUT and its FIELDS (packed fields as unsigned stored bits)."
  (layout nil :type gc-layout :read-only t)
  (fields #() :type simple-vector :read-only t))

(defstruct (lisp-array (:include gc-array)
                       (:constructor make-lisp-array (layout elements))
                       (:copier nil))
  "An array: its LAYOUT and its ELEMENTS (packed as unsigned stored bits)."
  (layout nil :type gc-layout :read-only t)
  (elements #() :type simple-vector :read-only t))

(defmethod print-object ((object lisp-struct) stream)
  (print-unreadable-object (object stream :type t :identity t)
    (format stream "~@[$~A~]" (type-def-name (gc-layout-def (lisp-struct-layout object))))))

(defmethod print-object ((object lisp-array) stream)
  (print-unreadable-object (object stream :type t :identity t)
    (format stream "~@[$~A ~]~D" (type-def-name (gc-layout-def (lisp-array-layout object)))
            (length (lisp-array-elements object)))))

(defmethod value-type-identity ((object lisp-struct))
  (gc-layout-identity (lisp-struct-layout object)))

(defmethod value-type-identity ((object lisp-array))
  (gc-layout-identity (lisp-array-layout object)))

;;; Field values

(declaim (inline pack))
(defun pack (layout i value)
  "VALUE as field I of LAYOUT stores it: a packed field keeps its low bits."
  (let ((width (svref (gc-layout-packs layout) i)))
    (if width (ldb (byte width 0) value) value)))

(defun unpack-signed (layout i stored)
  "STORED, field I of LAYOUT, sign-extended when packed (get_s)."
  (let ((width (svref (gc-layout-packs layout) i)))
    (if width (sx stored width) stored)))

(defun lisp-field-value (layout i value object)
  "VALUE from Lisp for field I of OBJECT (of LAYOUT), converted and packed.
Signals wasm-access-error for an immutable field."
  (unless (svref (gc-layout-mutables layout) i)
    (error 'wasm-access-error :message "immutable field" :object object))
  (let ((storage (svref (gc-layout-storages layout) i)))
    (pack layout i (check-concrete-ref (to-wasm-value value storage) storage
                                       (gc-layout-identities layout) object))))

(defun check-lisp-index (object index length)
  (unless (and (integerp index) (< -1 index length))
    (error 'wasm-access-error :message (format nil "index ~A out of range" index)
                              :object object)))

(defmethod gc-struct-type ((struct lisp-struct))
  (gc-layout-def (lisp-struct-layout struct)))

(defmethod gc-struct-field ((struct lisp-struct) index)
  (let ((fields (lisp-struct-fields struct)))
    (check-lisp-index struct index (length fields))
    (svref fields index)))

(defmethod (setf gc-struct-field) (value (struct lisp-struct) index)
  (let ((fields (lisp-struct-fields struct)))
    (check-lisp-index struct index (length fields))
    (setf (svref fields index)
          (lisp-field-value (lisp-struct-layout struct) index value struct))))

(defmethod gc-array-type ((array lisp-array))
  (gc-layout-def (lisp-array-layout array)))

(defmethod gc-array-length ((array lisp-array))
  (length (lisp-array-elements array)))

(defmethod gc-array-element ((array lisp-array) index)
  (let ((elements (lisp-array-elements array)))
    (check-lisp-index array index (length elements))
    (svref elements index)))

(defmethod (setf gc-array-element) (value (array lisp-array) index)
  (let ((elements (lisp-array-elements array)))
    (check-lisp-index array index (length elements))
    (setf (svref elements index)
          (lisp-field-value (lisp-array-layout array) 0 value array))))

;;; Constructors (instructions and constant expressions)

(defun type-layout (instance idx)
  "The gc-layout of struct or array type IDX of INSTANCE."
  (svref (instance-types instance) (idx-n idx)))

(defun new-struct (layout values)
  "A struct of LAYOUT with field VALUES (a list of wasm values)."
  (let ((fields (make-array (length values))))
    (loop for value in values
          for i from 0
          do (setf (svref fields i) (pack layout i value)))
    (make-lisp-struct layout fields)))

(defun default-struct (layout)
  (make-lisp-struct layout (copy-seq (gc-layout-defaults layout))))

(defun array-length-operand (run)
  "The popped length of a new array, or a trap (wasm-exhaustion, \"out of memory\")
when it is above the engine's :max-array-length. EVAL-CONST has its own check."
  (let ((n (ux (pop-value run) 32)))
    (when (> n (engine-max-array-length (run-engine run)))
      (trap 'wasm-exhaustion :message "out of memory"))
    n))

(defun new-array (layout n value)
  (make-lisp-array layout (make-array n :initial-element (pack layout 0 value))))

(defun default-array (layout n)
  (make-lisp-array layout (make-array n :initial-element (svref (gc-layout-defaults layout) 0))))

(defun fixed-array (layout values)
  (make-lisp-array layout (map 'simple-vector (lambda (value) (pack layout 0 value)) values)))

(defun element-size (layout)
  "Octets per element of LAYOUT's array type in a data segment."
  (ecase (svref (gc-layout-kinds layout) 0)
    (:i8 1) (:i16 2) ((:i32 :f32) 4) ((:i64 :f64) 8) (:v128 16)))

(defun data-element (layout octets start)
  "The element of LAYOUT's array type stored little-endian at START of OCTETS."
  (let* ((size (element-size layout))
         (u 0))
    (dotimes (k size)
      (setf u (logior u (ash (aref octets (+ start k)) (* 8 k)))))
    (ecase (svref (gc-layout-kinds layout) 0)
      ((:i8 :i16 :v128) u)
      (:i32 (sx u 32))
      (:i64 (sx u 64))
      ((:f32 :f64) (make-wasm-float (svref (gc-layout-kinds layout) 0) u)))))

(defun data-elements-into (vector layout octets d s n)
  "Fill VECTOR from D with N elements of LAYOUT decoded from OCTETS at S."
  (let ((size (element-size layout)))
    (dotimes (k n vector)
      (setf (svref vector (+ d k)) (data-element layout octets (+ s (* k size)))))))

;;; Operands

(defun struct-operand (run)
  (let ((value (pop-value run)))
    (if (eq value :null)
        (trap 'wasm-null-reference :message "null structure reference")
        value)))

(defun array-operand (run)
  (let ((value (pop-value run)))
    (if (eq value :null)
        (trap 'wasm-null-reference :message "null array reference")
        value)))

(defun array-index (array i)
  "I (an i32 operand) as an index of ARRAY's elements, else the bounds trap."
  (let ((i (ux i 32)))
    (if (< i (length (lisp-array-elements array)))
        i
        (trap 'wasm-array-out-of-bounds))))

(defun check-array-range (array start n)
  (unless (<= (+ start n) (length (lisp-array-elements array)))
    (trap 'wasm-array-out-of-bounds)))

(defun frame-data (frame idx)
  (svref (instance-datas (act-instance frame)) (idx-n idx)))

(defun frame-elem (frame idx)
  (svref (instance-elems (act-instance frame)) (idx-n idx)))

;;; Structs

(defop :struct.new (run frame node)
  (let ((layout (type-layout (act-instance frame) (arg node))))
    (push-value run (new-struct layout (pop-values run (length (gc-layout-packs layout)))))
    nil))

(defop :struct.new_default (run frame node)
  (push-value run (default-struct (type-layout (act-instance frame) (arg node))))
  nil)

(defop :struct.get (run frame node)
  (let ((struct (struct-operand run)))
    (push-value run (svref (lisp-struct-fields struct) (idx-n (second (instruction-args node)))))
    nil))

(defop :struct.get_u (run frame node)
  (let ((struct (struct-operand run)))
    (push-value run (svref (lisp-struct-fields struct) (idx-n (second (instruction-args node)))))
    nil))

(defop :struct.get_s (run frame node)
  (let* ((struct (struct-operand run))
         (i (idx-n (second (instruction-args node)))))
    (push-value run (unpack-signed (lisp-struct-layout struct) i (svref (lisp-struct-fields struct) i)))
    nil))

(defop :struct.set (run frame node)
  (let* ((value (pop-value run))
         (struct (struct-operand run))
         (i (idx-n (second (instruction-args node)))))
    (setf (svref (lisp-struct-fields struct) i) (pack (lisp-struct-layout struct) i value))
    nil))

;;; Arrays

(defop :array.new (run frame node)
  (let* ((n (array-length-operand run))
         (value (pop-value run)))
    (push-value run (new-array (type-layout (act-instance frame) (arg node)) n value))
    nil))

(defop :array.new_default (run frame node)
  (push-value run (default-array (type-layout (act-instance frame) (arg node)) (array-length-operand run)))
  nil)

(defop :array.new_fixed (run frame node)
  (destructuring-bind (type n) (instruction-args node)
    (push-value run (fixed-array (type-layout (act-instance frame) type) (pop-values run n)))
    nil))

(defop :array.new_data (run frame node)
  (destructuring-bind (type data) (instruction-args node)
    (let* ((layout (type-layout (act-instance frame) type))
           (octets (frame-data frame data))
           (n (ux (pop-value run) 32))
           (s (ux (pop-value run) 32)))
      (when (> (+ s (* n (element-size layout))) (length octets))
        (trap 'wasm-memory-out-of-bounds))
      (push-value run (make-lisp-array layout (data-elements-into (make-array n) layout octets 0 s n)))
      nil)))

(defop :array.new_elem (run frame node)
  (destructuring-bind (type elem) (instruction-args node)
    (let* ((layout (type-layout (act-instance frame) type))
           (segment (frame-elem frame elem))
           (n (ux (pop-value run) 32))
           (s (ux (pop-value run) 32)))
      (when (> (+ s n) (length segment))
        (trap 'wasm-table-out-of-bounds))
      (push-value run (make-lisp-array layout (subseq segment s (+ s n))))
      nil)))

(defop :array.get (run frame node)
  (let* ((i (pop-value run))
         (array (array-operand run)))
    (push-value run (svref (lisp-array-elements array) (array-index array i)))
    nil))

(defop :array.get_u (run frame node)
  (let* ((i (pop-value run))
         (array (array-operand run)))
    (push-value run (svref (lisp-array-elements array) (array-index array i)))
    nil))

(defop :array.get_s (run frame node)
  (let* ((i (pop-value run))
         (array (array-operand run)))
    (push-value run (unpack-signed (lisp-array-layout array) 0
                                   (svref (lisp-array-elements array) (array-index array i))))
    nil))

(defop :array.set (run frame node)
  (let* ((value (pop-value run))
         (i (pop-value run))
         (array (array-operand run)))
    (setf (svref (lisp-array-elements array) (array-index array i))
          (pack (lisp-array-layout array) 0 value))
    nil))

(defop :array.len (run frame node)
  (push-value run (length (lisp-array-elements (array-operand run))))
  nil)

(defop :array.fill (run frame node)
  (let* ((n (ux (pop-value run) 32))
         (value (pop-value run))
         (d (ux (pop-value run) 32))
         (array (array-operand run)))
    (check-array-range array d n)
    (fill (lisp-array-elements array) (pack (lisp-array-layout array) 0 value) :start d :end (+ d n))
    nil))

(defop :array.copy (run frame node)
  (let* ((n (ux (pop-value run) 32))
         (s (ux (pop-value run) 32))
         (src (pop-value run))
         (d (ux (pop-value run) 32))
         (dst (pop-value run)))
    (when (or (eq src :null) (eq dst :null))
      (trap 'wasm-null-reference :message "null array reference"))
    (check-array-range dst d n)
    (check-array-range src s n)
    (replace (lisp-array-elements dst) (lisp-array-elements src) :start1 d :start2 s :end2 (+ s n))
    nil))

(defop :array.init_data (run frame node)
  (destructuring-bind (type data) (instruction-args node)
    (declare (ignore type))
    (let* ((octets (frame-data frame data))
           (n (ux (pop-value run) 32))
           (s (ux (pop-value run) 32))
           (d (ux (pop-value run) 32))
           (array (array-operand run))
           (layout (lisp-array-layout array)))
      (check-array-range array d n)
      (when (> (+ s (* n (element-size layout))) (length octets))
        (trap 'wasm-memory-out-of-bounds))
      (data-elements-into (lisp-array-elements array) layout octets d s n)
      nil)))

(defop :array.init_elem (run frame node)
  (destructuring-bind (type elem) (instruction-args node)
    (declare (ignore type))
    (let* ((segment (frame-elem frame elem))
           (n (ux (pop-value run) 32))
           (s (ux (pop-value run) 32))
           (d (ux (pop-value run) 32))
           (array (array-operand run)))
      (check-array-range array d n)
      (when (> (+ s n) (length segment))
        (trap 'wasm-table-out-of-bounds))
      (replace (lisp-array-elements array) segment :start1 d :start2 s :end2 (+ s n))
      nil)))

;;; i31, equality, conversions

(defun i31-operand (run)
  (let ((value (pop-value run)))
    (if (eq value :null)
        (trap 'wasm-null-reference :message "null i31 reference")
        value)))

(defop :ref.i31 (run frame node)
  (push-value run (make-i31 (pop-value run)))
  nil)

(defop :i31.get_s (run frame node)
  (push-value run (i31-value (i31-operand run)))
  nil)

(defop :i31.get_u (run frame node)
  (push-value run (ldb (byte 31 0) (i31-value (i31-operand run))))
  nil)

(defop :ref.eq (run frame node)
  (let* ((b (pop-value run))
         (a (pop-value run)))
    (push-value run (bool (wasm-value-equal a b)))
    nil))

(defop :any.convert_extern (run frame node)
  nil)

(defop :extern.convert_any (run frame node)
  nil)

;;; Casts

(defun ref-type-matches-p (instance value type)
  "VALUE (a wasm reference) is of ref-type TYPE in INSTANCE (wasm-protocol's
canonical type identity and heap-type order)."
  (if (eq value :null)
      (ref-type-nullable type)
      (ref-value-matches-p value (canonical-heap-type (ref-type-heap-type type)
                                                      (instance-identities instance)))))

(defop :ref.test (run frame node)
  (push-value run (bool (ref-type-matches-p (act-instance frame) (pop-value run) (arg node))))
  nil)

(defop :ref.cast (run frame node)
  (unless (ref-type-matches-p (act-instance frame) (peek-value run) (arg node))
    (trap 'wasm-cast-failure))
  nil)

(defop :br_on_cast (run frame node)
  (destructuring-bind (label from to) (instruction-args node)
    (declare (ignore from))
    (when (ref-type-matches-p (act-instance frame) (peek-value run) to)
      (branch run frame (idx-n label)))))

(defop :br_on_cast_fail (run frame node)
  (destructuring-bind (label from to) (instruction-args node)
    (declare (ignore from))
    (unless (ref-type-matches-p (act-instance frame) (peek-value run) to)
      (branch run frame (idx-n label)))))
