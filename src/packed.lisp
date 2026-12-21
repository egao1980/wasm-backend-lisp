(in-package #:wasm-backend-lisp)

;;; One immutable sequence per nonempty arm. A tag is an opcode index
;;; plus the argument shape, so an unnamed idx can be stored as a number.
;;; Only control instructions, comments and unknown ops need extra slots.

(defclass packed-func (func)
  ((code :initarg :code :reader packed-code)))

(defclass packed-view (instruction)
  ((arm :initarg :arm :reader view-arm)
   (position :initarg :position :reader view-position))
  (:documentation "Transient instruction with a stable breakpoint location."))

(defconstant +extra+ #x4000)

(defmethod func-code ((func packed-func))
  (packed-code func))

(defun unpack-position (arm position)
  (multiple-value-bind (op args use body alt label comments trailing else-trailing)
      (code-values arm position)
    (declare (ignore body alt))
    (make-instance 'packed-view :arm arm :position position
                                :op op :label label
                                :args (if (= 2 (ldb (byte 2 12) (aref (compact-arm-tags arm) position)))
                                          (list (make-idx (idx-value (first args))))
                                          args) :block-type use
                                :comments comments :trailing-comments trailing
                                :else-trailing-comments else-trailing)))

(defun unpack-arm (arm)
  (when arm
    (loop for i below (length (compact-arm-tags arm)) collect (unpack-position arm i))))

(defun view-extra (view)
  (let ((arm (view-arm view)) (i (view-position view)))
    (when (logtest +extra+ (aref (compact-arm-tags arm) i))
      (svref (compact-arm-operands arm) i))))

;; Read each list independently. A breakpoint on a block need not keep
;; an expansion of its children alive.
(defmethod instruction-body ((node packed-view))
  (let ((extra (view-extra node)))
    (when extra (unpack-arm (compact-extra-body extra)))))

(defmethod instruction-else ((node packed-view))
  (let ((extra (view-extra node)))
    (when extra (unpack-arm (compact-extra-else extra)))))

(defmethod func-body ((func packed-func))
  (unpack-arm (packed-code func)))

(defun compact-field (field)
  (if (and (typep field 'func) (not (typep field 'packed-func)))
      (make-instance 'packed-func
                     :name (func-name field) :type-use (func-type-use field)
                     :locals (func-locals field) :code (pack-code (func-code field))
                     :comments (node-comments field)
                     :trailing-comments (node-trailing-comments field))
      field))

(defun compact-module (module)
  "Share compact arms and pack any remaining list bodies. Call before
INSTANTIATE. The usual validation and feature checks still apply. FUNC-BODY
and the instruction readers reconstruct fresh lists for inspection."
  (check-type module wasm-module)
  (make-instance 'wasm-module
                 :name (module-name module)
                 :comments (node-comments module)
                 :trailing-comments (node-trailing-comments module)
                 :fields (mapcar #'compact-field (module-fields module))))
