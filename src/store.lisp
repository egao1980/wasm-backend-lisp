(in-package #:wasm-backend-lisp)

;;; The store: instances, function cells, globals, memories, tables. All internal;
;;; callers reach them through the protocol's generic functions.

(defconstant +page+ 65536 "Octets per memory page.")

(defconstant +max-pages+ 65536 "Pages of the largest 32-bit memory.")

(deftype octets () '(simple-array (unsigned-byte 8) (*)))

(defun make-octets (n)
  (make-array n :element-type '(unsigned-byte 8) :initial-element 0))

(defun idx-n (x)
  "The number of index X: an idx or an integer; NIL is 0."
  (cond ((null x) 0)
        ((integerp x) x)
        (t (idx-value x))))

(defun space-vector ()
  (make-array 0 :adjustable t :fill-pointer t))

(defclass lisp-instance (wasm-instance)
  ((funcs :initform (space-vector) :reader instance-funcs)
   (tables :initform (space-vector) :reader instance-tables)
   (memories :initform (space-vector) :reader instance-memories)
   (globals :initform (space-vector) :reader instance-globals)
   (types :initform #() :accessor instance-types)
   (elems :initform #() :accessor instance-elems)
   (datas :initform #() :accessor instance-datas)
   (exports :initform '() :accessor instance-export-list))
  (:documentation "An instance of the interpreter. Index spaces are adjustable
vectors (imports first); ELEMS and DATAS the segments' contents (empty when dropped)."))

(defun index-space (instance kind)
  (case kind
    (:func (instance-funcs instance))
    (:table (instance-tables instance))
    (:memory (instance-memories instance))
    (:global (instance-globals instance))))

(defmethod instance-exports ((instance lisp-instance))
  (instance-export-list instance))

(defmethod instance-extern ((instance lisp-instance) kind index)
  (let ((space (index-space instance kind)))
    (when (and space (integerp index) (< -1 index (length space)))
      (aref space index))))

;;; Types

(defun zero-value (val-type)
  (if (typep val-type 'num-type)
      (let ((kind (num-type-kind val-type)))
        (if (member kind '(:i32 :i64)) 0 (make-wasm-float kind 0)))
      :null))

(defun type-signature (instance use)
  "Values: the params and results (val-type lists) of type use USE in INSTANCE;
NIL is the empty type. An index wins over inline params, as in validation."
  (cond ((null use) (values '() '()))
        ((type-use-index use)
         (let ((entry (svref (instance-types instance) (idx-n (type-use-index use)))))
           (values (car entry) (cdr entry))))
        (t (values (mapcar #'cdr (type-use-params use)) (type-use-results use)))))

(defun val-type-key (val-type)
  (if (typep val-type 'num-type) (num-type-kind val-type) (ref-type-heap-type val-type)))

(defun same-val-types-p (a b)
  (and (= (length a) (length b))
       (every (lambda (x y) (eq (val-type-key x) (val-type-key y))) a b)))

(defun module-type-space (module)
  "The type index space of MODULE, a simple-vector of (params . results): the type
definitions, then the implicit types the text format adds for inline type uses
that match none, in field order (function imports and functions, their block
types with params or several results, call_indirect)."
  (let ((types (make-array 8 :adjustable t :fill-pointer 0)))
    (dolist (def (module-types module))
      (let ((sig (type-def-type def)))
        (vector-push-extend (cons (mapcar #'cdr (func-type-params sig)) (func-type-results sig))
                            types)))
    (labels ((visit-use (use)
               (when (and use (null (type-use-index use)))
                 (let ((params (mapcar #'cdr (type-use-params use)))
                       (results (type-use-results use)))
                   (unless (find-if (lambda (entry)
                                      (and (same-val-types-p (car entry) params)
                                           (same-val-types-p (cdr entry) results)))
                                    types)
                     (vector-push-extend (cons params results) types)))))
             (visit-block-type (use)
               (unless (or (null use)
                           (and (null (type-use-index use))
                                (null (type-use-params use))
                                (<= (length (type-use-results use)) 1)))
                 (visit-use use)))
             (visit-body (instructions)
               (dolist (node instructions)
                 (case (instruction-op node)
                   ((:block :loop :if)
                    (visit-block-type (instruction-block-type node))
                    (visit-body (instruction-body node))
                    (visit-body (instruction-else node)))
                   (:call_indirect (visit-use (second (instruction-args node))))))))
      (dolist (field (module-fields module))
        (typecase field
          (wasm-import
           (when (eq (import-kind field) :func)
             (let ((desc (import-desc field)))
               (visit-use (if (typep desc 'func) (func-type-use desc) desc)))))
          (func
           (visit-use (func-type-use field))
           (visit-body (func-body field))))))
    (coerce types 'simple-vector)))

;;; Function cells

(defclass lisp-function (function-extern)
  ((instance :initarg :instance :reader cell-instance)
   (func :accessor cell-func)
   (idx :accessor cell-idx)
   (params :accessor cell-params)
   (results :accessor cell-results)
   (nparams :accessor cell-nparams)
   (nresults :accessor cell-nresults)
   (locals :accessor cell-locals))
  (:documentation "The cell of a function: the one extern handed out for it. Calls
reach the body through the cell at call time (#2 redefines by CELL-INSTALL)."))

(defun cell-install (cell func index)
  "Make CELL run FUNC, function INDEX of its instance. Returns CELL."
  (multiple-value-bind (params results)
      (type-signature (cell-instance cell) (func-type-use func))
    (setf (cell-func cell) func
          (cell-idx cell) (make-idx index :name (func-name func))
          (cell-params cell) params
          (cell-results cell) results
          (cell-nparams cell) (length params)
          (cell-nresults cell) (length results)
          (cell-locals cell) (map 'simple-vector (lambda (local) (zero-value (cdr local)))
                                  (func-locals func))))
  cell)

(defmethod extern-type ((cell lisp-function))
  (make-instance 'func-type :params (mapcar (lambda (v) (cons nil v)) (cell-params cell))
                            :results (copy-list (cell-results cell))))

(defun callee-signature (callee)
  "Values: params and results (val-types) of the function extern CALLEE."
  (if (typep callee 'lisp-function)
      (values (cell-params callee) (cell-results callee))
      (let ((type (extern-type callee)))
        (values (mapcar #'cdr (func-type-params type)) (func-type-results type)))))

;;; Globals

(defclass lisp-global (global-extern)
  ((val-type :initarg :val-type :reader lisp-global-val-type)
   (mutable :initarg :mutable :reader lisp-global-mutable)
   (value :initarg :value :accessor lisp-global-value)))

(defmethod extern-type ((global lisp-global))
  (make-instance 'global :val-type (lisp-global-val-type global)
                         :mutable (lisp-global-mutable global)))

(defmethod global-value ((global lisp-global))
  (lisp-global-value global))

(defmethod (setf global-value) (value (global lisp-global))
  (setf (lisp-global-value global) value))

;;; Memories

(defclass lisp-memory (memory-extern)
  ((data :initarg :data :accessor lisp-memory-data)
   (maximum :initarg :maximum :reader lisp-memory-maximum)))

(defun grow-memory (memory delta)
  "Grow MEMORY by DELTA pages, new pages zero: the old size in pages, or NIL when
the maximum (declared, else 65536) or the host refuses."
  (let* ((old (floor (length (lisp-memory-data memory)) +page+))
         (new (+ old delta)))
    (when (and (<= new (min (or (lisp-memory-maximum memory) +max-pages+) +max-pages+))
               (< (* new +page+) array-dimension-limit))
      (unless (zerop delta)
        (let ((data (handler-case (make-octets (* new +page+))
                      (storage-condition () nil))))
          (unless data
            (return-from grow-memory nil))
          (replace data (lisp-memory-data memory))
          (setf (lisp-memory-data memory) data)))
      old)))

(defmethod extern-type ((memory lisp-memory))
  (make-instance 'memory :limits (make-instance 'limits :minimum (memory-size memory)
                                                        :maximum (lisp-memory-maximum memory))))

(defmethod memory-size ((memory lisp-memory))
  (floor (length (lisp-memory-data memory)) +page+))

(defmethod memory-grow ((memory lisp-memory) delta)
  (grow-memory memory delta))

(defmethod memory-read ((memory lisp-memory) address length)
  (subseq (lisp-memory-data memory) address (+ address length)))

(defmethod memory-write ((memory lisp-memory) address octets)
  (replace (lisp-memory-data memory) octets :start1 address)
  octets)

;;; Tables

(defclass lisp-table (table-extern)
  ((elements :initarg :elements :accessor lisp-table-elements)
   (maximum :initarg :maximum :reader lisp-table-maximum)
   (ref-type :initarg :ref-type :reader lisp-table-ref-type)))

(defun grow-table (table delta init)
  "Grow TABLE by DELTA elements set to INIT: the old size, or NIL."
  (let* ((old (length (lisp-table-elements table)))
         (new (+ old delta)))
    (when (and (<= new (or (lisp-table-maximum table) (1- (expt 2 32))))
               (< new array-dimension-limit))
      (unless (zerop delta)
        (let ((elements (handler-case (make-array new :initial-element init)
                          (storage-condition () nil))))
          (unless elements
            (return-from grow-table nil))
          (replace elements (lisp-table-elements table))
          (setf (lisp-table-elements table) elements)))
      old)))

(defmethod extern-type ((table lisp-table))
  (make-instance 'table :limits (make-instance 'limits :minimum (table-size table)
                                                       :maximum (lisp-table-maximum table))
                        :ref-type (lisp-table-ref-type table)))

(defmethod table-size ((table lisp-table))
  (length (lisp-table-elements table)))

(defmethod table-grow ((table lisp-table) delta &optional (init :null))
  (grow-table table delta init))

(defmethod table-ref ((table lisp-table) index)
  (svref (lisp-table-elements table) index))

(defmethod (setf table-ref) (value (table lisp-table) index)
  (setf (svref (lisp-table-elements table) index) value))
