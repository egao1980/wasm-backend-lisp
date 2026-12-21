(in-package #:wasm-backend-lisp)

;;; One immutable sequence per nonempty arm. A tag is an opcode index
;;; plus the argument shape, so an unnamed idx can be stored as a number.
;;; Only control instructions, comments and unknown ops need extra slots.

(defstruct packed-arm
  (tags (make-array 0 :element-type '(unsigned-byte 16)) :type (simple-array (unsigned-byte 16) (*)))
  (operands #() :type simple-vector))

(defstruct packed-extra op argument label type body else comments trailing else-trailing
  ;; Inline block signatures are immutable. Indexed signatures stay instance-relative.
  nparams nresults)

(defclass packed-func (func)
  ((code :initarg :code :reader packed-code)))

(defclass packed-view (instruction)
  ((arm :initarg :arm :reader view-arm)
   (position :initarg :position :reader view-position))
  (:documentation "Transient instruction with a stable breakpoint location."))

(defvar *compact-direct*)
(defconstant +direct+ #x8000)

;; Filled after registration of the interpreter's handlers.
(defvar *compact-ids*)
(defvar *compact-ops*)

(defconstant +single-arg+ #x1000)
(defconstant +index-arg+ #x2000)
(defconstant +many-args+ #x3000)
(defconstant +extra+ #x4000)

(defun pack-arm (source)
  "Prepare one sequence without expanding protocol code. Advance a list
tail on ordinary modules so linked bodies also take linear time."
  (let ((n (code-length source)))
    (when (plusp n)
      (let ((tags (make-array n :element-type '(unsigned-byte 16)))
            (operands (make-array n))
            (tail (and (listp source) source)))
        (dotimes (i n)
          (multiple-value-bind (op args use body alt label comments trailing else-trailing)
              (if tail (multiple-value-prog1 (code-values tail 0) (setf tail (cdr tail)))
                  (code-values source i))
            (let ((tag (gethash op *compact-ids* 0))
                  (arg (first args)))
              (when (plusp (sbit *compact-direct* tag))
                (incf tag +direct+))
              (cond ((null args))
                    ((rest args)
                     (incf tag +many-args+)
                     (setf arg (coerce args 'simple-vector)))
                    ((and (typep arg 'idx) (null (idx-name arg)))
                     (incf tag +index-arg+)
                     (setf arg (idx-value arg)))
                    (t (incf tag +single-arg+)))
              (when (or (zerop (logand tag #xfff))
                        (member op '(:block :loop :if :try_table))
                        label use
                        body alt
                        comments trailing
                        else-trailing)
                (incf tag +extra+)
                (setf arg (make-packed-extra
                           :op op :argument arg :label label
                           :type use
                           :nparams (cond ((not use) 0)
                                          ((not (type-use-index use)) (length (type-use-params use))))
                           :nresults (if use (length (type-use-results use)) 0)
                           :body (pack-arm body)
                           :else (pack-arm alt)
                           :comments comments
                           :trailing trailing
                           :else-trailing else-trailing)))
              (setf (aref tags i) tag (svref operands i) arg))))
        (make-packed-arm :tags tags :operands operands)))))

(defmethod func-code ((func packed-func))
  (packed-code func))

(defmethod code-length ((arm packed-arm))
  (length (packed-arm-tags arm)))

;; Compact sequences expose immutable arguments. Most indices in code
;; refer to a small set of locals or nearby labels, across multiple passes.
(defparameter *small-index-args*
  (coerce (loop for i below 256 collect (list (make-idx i))) 'simple-vector))

(defmethod code-values ((arm packed-arm) position)
  (let* ((tag (aref (packed-arm-tags arm) position))
         (value (svref (packed-arm-operands arm) position))
         (extra (and (logtest tag +extra+) value))
         (arg (if extra (packed-extra-argument extra) value)))
    (values (if extra (packed-extra-op extra)
                (svref *compact-ops* (logand tag #xfff)))
            (case (ldb (byte 2 12) tag)
              (1 (list arg))
              (2 (if (typep arg '(unsigned-byte 8))
                     (svref *small-index-args* arg)
                     (list (make-idx arg))))
              (3 (coerce arg 'list)))
            (and extra (packed-extra-type extra))
            (and extra (packed-extra-body extra))
            (and extra (packed-extra-else extra))
            (and extra (packed-extra-label extra))
            (and extra (packed-extra-comments extra))
            (and extra (packed-extra-trailing extra))
            (and extra (packed-extra-else-trailing extra)))))

(defun unpack-position (arm position)
  (multiple-value-bind (op args use body alt label comments trailing else-trailing)
      (code-values arm position)
    (declare (ignore body alt))
    (make-instance 'packed-view :arm arm :position position
                                :op op :label label
                                :args (if (= 2 (ldb (byte 2 12) (aref (packed-arm-tags arm) position)))
                                          (list (make-idx (idx-value (first args))))
                                          args) :block-type use
                                :comments comments :trailing-comments trailing
                                :else-trailing-comments else-trailing)))

(defun unpack-arm (arm)
  (when arm
    (loop for i below (length (packed-arm-tags arm)) collect (unpack-position arm i))))

(defun view-extra (view)
  (let ((arm (view-arm view)) (i (view-position view)))
    (when (logtest +extra+ (aref (packed-arm-tags arm) i))
      (svref (packed-arm-operands arm) i))))

;; Read each list independently. A breakpoint on a block need not keep
;; an expansion of its children alive.
(defmethod instruction-body ((node packed-view))
  (let ((extra (view-extra node)))
    (when extra (unpack-arm (packed-extra-body extra)))))

(defmethod instruction-else ((node packed-view))
  (let ((extra (view-extra node)))
    (when extra (unpack-arm (packed-extra-else extra)))))

(defmethod func-body ((func packed-func))
  (unpack-arm (packed-code func)))

(defun compact-field (field)
  (if (and (typep field 'func) (not (typep field 'packed-func)))
      (make-instance 'packed-func
                     :name (func-name field) :type-use (func-type-use field)
                     :locals (func-locals field) :code (pack-arm (func-code field))
                     :comments (node-comments field)
                     :trailing-comments (node-trailing-comments field))
      field))

(defun compact-module (module)
  "Return a module with immutable packed function bodies. Call before
INSTANTIATE. The usual validation and feature checks still apply. FUNC-BODY
and the instruction readers reconstruct fresh lists for inspection."
  (check-type module wasm-module)
  (make-instance 'wasm-module
                 :name (module-name module)
                 :comments (node-comments module)
                 :trailing-comments (node-trailing-comments module)
                 :fields (mapcar #'compact-field (module-fields module))))
