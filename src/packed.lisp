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

(defun pack-arm (nodes)
  (when nodes
    (let* ((n (length nodes))
           (tags (make-array n :element-type '(unsigned-byte 16)))
           (operands (make-array n)))
      (loop for node in nodes for i from 0
            for op = (instruction-op node)
            for args = (instruction-args node)
            for tag = (gethash op *compact-ids* 0)
            for arg = (first args)
            for use = (instruction-block-type node)
            do (when (plusp (sbit *compact-direct* tag))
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
                         (instruction-label node) use
                         (instruction-body node) (instruction-else node)
                         (node-comments node) (node-trailing-comments node)
                         (instruction-else-trailing-comments node))
                 (incf tag +extra+)
                 (setf arg (make-packed-extra
                            :op op :argument arg :label (instruction-label node)
                            :type use
                            :nparams (cond ((not use) 0)
                                           ((not (type-use-index use)) (length (type-use-params use))))
                            :nresults (if use (length (type-use-results use)) 0)
                            :body (pack-arm (instruction-body node))
                            :else (pack-arm (instruction-else node))
                            :comments (node-comments node)
                            :trailing (node-trailing-comments node)
                            :else-trailing (instruction-else-trailing-comments node))))
               (setf (aref tags i) tag (svref operands i) arg))
      (make-packed-arm :tags tags :operands operands))))

(defun unpack-position (arm position)
  (let* ((tag (aref (packed-arm-tags arm) position))
         (value (svref (packed-arm-operands arm) position))
         (extra (and (logtest tag +extra+) value))
         (arg (if extra (packed-extra-argument extra) value)))
    (make-instance 'packed-view
                   :arm arm :position position
                   :op (if extra (packed-extra-op extra)
                           (svref *compact-ops* (logand tag #xfff)))
                   :args (case (ldb (byte 2 12) tag)
                           (1 (list arg))
                           (2 (list (make-idx arg)))
                           (3 (coerce arg 'list)))
                   :label (and extra (packed-extra-label extra))
                   :block-type (and extra (packed-extra-type extra))
                   :comments (and extra (packed-extra-comments extra))
                   :trailing-comments (and extra (packed-extra-trailing extra))
                   :else-trailing-comments (and extra (packed-extra-else-trailing extra)))))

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
                     :locals (func-locals field) :code (pack-arm (func-body field))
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
