(in-package #:wasm-backend-lisp)

;;; The store: instances, function cells, globals, memories, tables. All internal;
;;; callers reach them through the protocol's generic functions.

(defconstant +page+ 65536 "Octets per memory page.")

(defconstant +max-pages+ 65536 "Pages of the largest 32-bit memory.")

(deftype octets () '(simple-array (unsigned-byte 8) (*)))

(defun make-octets (n)
  (make-array n :element-type '(unsigned-byte 8) :initial-element 0))

(defun allocate (n octets make)
  "MAKE called on N: an array of N elements of OCTETS each, or NIL when the host
refuses one. 2^45 octets are past any host's memory; CCL dies on 2^47."
  (and (< n array-dimension-limit)
       (< (* n octets) (expt 2 45))
       (handler-case (funcall make n)
         (storage-condition () nil))))

(defun allocate-pages (n)
  "N memory pages of zeros, or NIL when the host refuses."
  (allocate (* n +page+) 1 #'make-octets))

(defun out-of-memory (instance &optional field index)
  "Signal wasm-exhaustion, \"out of memory\", outside a running call: FIELD, at INDEX
(an idx) of INSTANCE, needs more than the host or the engine's bound gives."
  (error 'wasm-exhaustion :message "out of memory" :instance instance
                          :field field :index index))

(defun idx-n (x)
  "The number of index X: an idx or an integer; NIL is 0."
  (cond ((null x) 0)
        ((integerp x) x)
        (t (idx-value x))))

(defun space-vector ()
  (make-array 0 :adjustable t :fill-pointer t))

(defclass lisp-instance (wasm-instance)
  ((funcs :initform (space-vector) :reader instance-funcs)
   (function-lock :initform (concurrency-protocol:make-lock)
                  :reader instance-function-lock)
   (tables :initform (space-vector) :reader instance-tables)
   (memories :initform (space-vector) :reader instance-memories)
   (globals :initform (space-vector) :reader instance-globals)
   (tags :initform (space-vector) :reader instance-tags)
   (types :initform #() :accessor instance-types)
   (identities :initform #() :accessor instance-identities)
   (type-context :initform nil :accessor instance-type-context)
   (use-identities :initform (make-hash-table :test 'eq) :reader instance-use-identities)
   (use-lock :initform (concurrency-protocol:make-lock :name "wasm-backend-lisp type uses")
             :reader instance-use-lock)
   (elems :initform #() :accessor instance-elems)
   (datas :initform #() :accessor instance-datas)
   (elem-drops :initform 0 :type unsigned-byte :accessor instance-elem-drops)
   (data-drops :initform 0 :type unsigned-byte :accessor instance-data-drops)
   (exports :initform '() :accessor instance-export-list))
  (:documentation "An instance of the interpreter. Index spaces are adjustable
vectors (imports first); ELEMS and DATAS the segments' contents (empty when dropped,
an empty passive segment too); ELEM-DROPS and DATA-DROPS bitmasks, bit N set when
segment N is dropped. Only DROP-SEGMENT sets a bit, only UNDROP-SEGMENT clears one.
TYPES: the type index space as the run uses it (INSTALL-TYPES); IDENTITIES: its
canonical-types (wasm-protocol); TYPE-CONTEXT: the module they come from;
USE-IDENTITIES: inline type use -> its canonical-type, under USE-LOCK."))

(defun drop-segment (instance kind n)
  "Drop segment N of KIND (:elem or :data) of INSTANCE: its contents emptied, its
bit set. Dropping a dropped segment changes nothing."
  (ecase kind
    (:elem (setf (svref (instance-elems instance) n) #()
                 (instance-elem-drops instance) (dpb 1 (byte 1 n) (instance-elem-drops instance))))
    (:data (setf (svref (instance-datas instance) n) (make-octets 0)
                 (instance-data-drops instance) (dpb 1 (byte 1 n) (instance-data-drops instance)))))
  nil)

(defun undrop-segment (instance kind n)
  "Mark segment N of KIND of INSTANCE not dropped (its contents were just set)."
  (ecase kind
    (:elem (setf (instance-elem-drops instance) (dpb 0 (byte 1 n) (instance-elem-drops instance))))
    (:data (setf (instance-data-drops instance) (dpb 0 (byte 1 n) (instance-data-drops instance)))))
  nil)

(defmethod segment-dropped-p ((instance lisp-instance) kind index)
  "True when segment INDEX of KIND (:data or :elem) is dropped: data.drop or
elem.drop ran, an active segment was applied (instantiation or redefine-fields),
or it is a declarative element segment. Passive segments, empty ones too, are not."
  (check-type kind (member :data :elem))
  (check-type index (integer 0))
  (logbitp index (if (eq kind :data)
                     (instance-data-drops instance)
                     (instance-elem-drops instance))))

(defun index-space (instance kind)
  (case kind
    (:func (instance-funcs instance))
    (:table (instance-tables instance))
    (:memory (instance-memories instance))
    (:global (instance-globals instance))
    (:tag (instance-tags instance))))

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
        (if (member kind '(:i32 :i64 :v128)) 0 (make-wasm-float kind 0)))
      :null))

(defun type-signature (instance use)
  "Values: the params and results (val-type lists) of type use USE in INSTANCE;
NIL is the empty type. An index wins over inline params, as in validation."
  (cond ((null use) (values '() '()))
        ((type-use-index use)
         (let ((entry (svref (instance-types instance) (idx-n (type-use-index use)))))
           (values (car entry) (cdr entry))))
        (t (values (mapcar #'cdr (type-use-params use)) (type-use-results use)))))

(defun check-concrete-ref (value type identities object)
  "Signal wasm-value-error unless VALUE, a converted wasm value, is of TYPE when
TYPE is a reference to a type index: its canonical type (wasm-protocol's
identity, read in IDENTITIES) must match. OBJECT is the extern or GC object the
value goes into. Other types were checked by TO-WASM-VALUE."
  (when (and identities (typep type 'ref-type) (not (eq value :null)))
    (let ((heap (ref-type-heap-type type)))
      (unless (or (keywordp heap)
                  (ref-value-matches-p value (canonical-heap-type heap identities)))
        (error 'wasm-value-error :message (format nil "type mismatch for ~A" object)
                                 :value value :type type))))
  value)

(defun same-val-type-p (x y ix iy)
  "X (of instance IX) and Y (of IY) are the same value type; type indices are
compared structurally in their instances (NIL: compared by number)."
  (if (typep x 'num-type)
      (and (typep y 'num-type) (eq (num-type-kind x) (num-type-kind y)))
      (and (typep y 'ref-type)
           (eq (not (ref-type-nullable x)) (not (ref-type-nullable y)))
           (let ((hx (ref-type-heap-type x))
                 (hy (ref-type-heap-type y)))
             (cond ((keywordp hx) (eq hx hy))
                   ((keywordp hy) nil)
                   ((or (null ix) (null iy)) (= (idx-n hx) (idx-n hy)))
                   ((and (eq ix iy) (= (idx-n hx) (idx-n hy))) t)
                   (t (let ((ex (svref (instance-types ix) (idx-n hx)))
                            (ey (svref (instance-types iy) (idx-n hy))))
                        (and (same-val-types-p (car ex) (car ey) ix iy)
                             (same-val-types-p (cdr ex) (cdr ey) ix iy)))))))))

(defun same-val-types-p (a b &optional ia ib)
  "Lists A (of instance IA) and B (of IB) hold the same value types."
  (and (= (length a) (length b))
       (every (lambda (x y) (same-val-type-p x y ia ib)) a b)))

(defstruct (gc-layout (:constructor make-gc-layout
                                    (def identity kinds packs storages mutables defaults
                                         &optional identities))
                      (:copier nil))
  "A struct or array type of an instance: DEF the module's own type-def, IDENTITY
its canonical-type; per field (an array has one): KINDS (:i8 :i16 :i32 :i64 :f32
:f64 :v128 or :ref), PACKS (8, 16 or NIL), STORAGES (the val-type a Lisp value is
converted to; :i32 for a packed field), MUTABLES, DEFAULTS (the zero value).
IDENTITIES: the instance's canonical types, the context of type indices in
STORAGES."
  def identity
  (kinds #() :type simple-vector)
  (packs #() :type simple-vector)
  (storages #() :type simple-vector)
  (mutables #() :type simple-vector)
  (defaults #() :type simple-vector)
  (identities nil))

(defun make-type-layout (type def identity &optional identities)
  "The gc-layout of TYPE, a struct-type or array-type, defined by DEF; IDENTITIES
are the canonical types of its module."
  (let ((fields (if (typep type 'struct-type)
                    (struct-type-fields type)
                    (list (array-type-field type)))))
    (flet ((each (fn)
             (map 'simple-vector fn fields)))
      (make-gc-layout
       def identity
       (each (lambda (f)
               (let ((storage (field-type-storage f)))
                 (typecase storage
                   (keyword storage)
                   (num-type (num-type-kind storage))
                   (t :ref)))))
       (each (lambda (f)
               (case (field-type-storage f) (:i8 8) (:i16 16))))
       (each (lambda (f)
               (let ((storage (field-type-storage f)))
                 (if (keywordp storage) :i32 storage))))
       (each (lambda (f) (and (field-type-mutable f) t)))
       (each (lambda (f)
               (let ((storage (field-type-storage f)))
                 (if (keywordp storage) 0 (zero-value storage)))))
       identities))))

(defun type-space-vector (module identities)
  "The type index space of MODULE (wasm-protocol:module-type-space) as a
simple-vector, the form the run uses: (params . results) val-type lists for a
function type, a gc-layout for a struct or array type. IDENTITIES: its
canonical-types."
  (let ((defs (coerce (module-types module) 'simple-vector)))
    (map 'simple-vector
         (lambda (type def identity)
           (if (typep type 'func-type)
               (cons (mapcar #'cdr (func-type-params type)) (func-type-results type))
               (make-type-layout type def identity identities)))
         (module-type-space module)
         (concatenate 'simple-vector defs
                      (make-array (max 0 (- (length identities) (length defs)))
                                  :initial-element nil))
         identities)))

(defun install-types (instance module)
  "Set the type data of INSTANCE from MODULE (instantiation, redefinition)."
  (let ((identities (module-type-identities module)))
    (setf (instance-identities instance) identities
          (instance-type-context instance) module
          (instance-types instance) (type-space-vector module identities))
    (concurrency-protocol:with-lock ((instance-use-lock instance))
      (clrhash (instance-use-identities instance)))
    instance))

(defun use-identity (instance use)
  "The canonical-type of type use USE (NIL: the empty function type) in INSTANCE.
An inline use is a final singleton function type, computed once per use."
  (let ((index (and use (type-use-index use))))
    (if index
        (svref (instance-identities instance) (idx-n index))
        (let ((table (instance-use-identities instance)))
          (or (concurrency-protocol:with-lock ((instance-use-lock instance))
                (gethash use table))
              (let ((identity
                      (multiple-value-bind (params results) (type-signature instance use)
                        (func-type-identity
                         (make-instance 'func-type :params (mapcar (lambda (v) (cons nil v)) params)
                                                   :results results)
                         (instance-type-context instance)))))
                (concurrency-protocol:with-lock ((instance-use-lock instance))
                  (setf (gethash use table) identity))))))))

;;; Function cells

(defstruct compact-entry func code locals)

;; Publish the definition, code and local template together. The arities
;; of a live cell cannot change under redefinition.
(defclass lisp-function (function-extern)
  ((instance :initarg :instance :reader cell-instance)
   (func :accessor cell-func)
   (compact :initform nil :accessor cell-compact)
   (idx :accessor cell-idx)
   (params :accessor cell-params)
   (results :accessor cell-results)
   (nparams :accessor cell-nparams)
   (nresults :accessor cell-nresults)
   (locals :accessor cell-locals)
   (identity :initform nil :accessor cell-identity))
  (:documentation "The cell of a function: the one extern handed out for it. Calls
reach the body through the cell at call time (#2 redefines by CELL-INSTALL).
IDENTITY: the canonical-type of its type."))

(defun cell-install (cell func index)
  "Make CELL run FUNC, function INDEX of its instance. Returns CELL."
  (let ((instance (cell-instance cell)))
    (multiple-value-bind (params results)
        (type-signature instance (func-type-use func))
      (setf (cell-func cell) func
            (cell-idx cell) (make-idx index :name (func-name func))
            (cell-params cell) params
            (cell-results cell) results
            (cell-nparams cell) (length params)
            (cell-nresults cell) (length results)
            (cell-identity cell) (use-identity instance (func-type-use func))
            (cell-locals cell) (map 'simple-vector (lambda (local) (zero-value (cdr local)))
                                    (func-locals func)))
      (when (eq (execution-tier (instance-engine instance)) :compact)
        (let ((entry (make-compact-entry
                      :func func :locals (cell-locals cell)
                      :code (pack-code (func-code func)))))
          (if (cell-compact cell)
              (atomic-protocol:atomic-reference-update
               (cell-compact cell) (constantly entry))
              (setf (cell-compact cell)
                    (atomic-protocol:make-atomic-reference :value entry)))))))
  cell)

(declaim (inline current-compact-entry))
(defun current-compact-entry (cell)
  (let ((reference (cell-compact cell)))
    (and reference (atomic-protocol:atomic-reference-value reference))))

(defmethod extern-type-identity ((cell lisp-function))
  (cell-identity cell))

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

;;; Tags

(defclass lisp-tag (tag-extern)
  ((identity :initarg :identity :reader lisp-tag-identity))
  (:documentation "A tag defined by a module: its type's canonical-type is the
module's (a rec group member or a non-final type keeps its identity)."))

(defmethod extern-type-identity ((tag lisp-tag))
  (lisp-tag-identity tag))

(defun make-tag (instance tag)
  "A fresh tag-extern for the tag field TAG of INSTANCE (its params, its $name)."
  (let ((use (tag-type-use tag)))
    (make-instance 'lisp-tag
                   :type (make-instance 'func-type
                                        :params (mapcar (lambda (v) (cons nil v))
                                                        (type-signature instance use))
                                        :results '())
                   :name (tag-name tag)
                   :identity (use-identity instance use))))

(defclass lisp-global (global-extern)
  ((val-type :initarg :val-type :reader lisp-global-val-type)
   (mutable :initarg :mutable :reader lisp-global-mutable)
   (value :initarg :value :accessor lisp-global-value)
   (instance :initarg :instance :initform nil :reader lisp-global-instance
             :documentation "The instance that defined it: the context of its type indices.")))

(defmethod extern-type ((global lisp-global))
  (make-instance 'global :val-type (lisp-global-val-type global)
                         :mutable (lisp-global-mutable global)))

(defmethod global-value ((global lisp-global))
  (lisp-global-value global))

(defmethod (setf global-value) (value (global lisp-global))
  (let ((instance (lisp-global-instance global)))
    (check-concrete-ref value (lisp-global-val-type global)
                        (and instance (instance-identities instance)) global))
  (setf (lisp-global-value global) value))

;;; Memories

(defun address-bits (limits)
  "64 for the limits of a 64-bit memory or table, else 32."
  (if (eq (limits-address-type limits) :i64) 64 32))

(defun bits-address-type (bits)
  (if (= bits 64) :i64 :i32))

(defclass lisp-memory (memory-extern)
  ((data :initarg :data :accessor lisp-memory-data)
   (maximum :initarg :maximum :accessor lisp-memory-maximum)
   (address-bits :initarg :address-bits :initform 32 :reader lisp-memory-address-bits)))

(defun make-memory (instance memory)
  "A fresh lisp-memory for the memory field MEMORY, the next one of INSTANCE."
  (let ((limits (memory-limits memory)))
    (make-instance 'lisp-memory
                   :data (or (allocate-pages (limits-min limits))
                             (out-of-memory instance memory
                                            (make-idx (length (instance-memories instance))
                                                      :name (memory-name memory))))
                   :maximum (limits-max limits)
                   :address-bits (address-bits limits))))

(defun grow-memory (memory delta)
  "Grow MEMORY by DELTA pages, new pages zero: the old size in pages, or NIL when
the maximum (declared, else 65536 pages for a 32-bit memory and 2^48 for a
64-bit one) or the host refuses."
  (let* ((old (floor (length (lisp-memory-data memory)) +page+))
         (new (+ old delta))
         (limit (if (= 64 (lisp-memory-address-bits memory)) (expt 2 48) +max-pages+)))
    (when (<= new (min (or (lisp-memory-maximum memory) limit) limit))
      (if (zerop delta)
          old
          (let ((data (allocate-pages new)))
            (when data
              (replace data (lisp-memory-data memory))
              (setf (lisp-memory-data memory) data)
              old))))))

(defmethod extern-type ((memory lisp-memory))
  (make-instance 'memory :limits (make-instance 'limits :minimum (memory-size memory)
                                                        :maximum (lisp-memory-maximum memory)
                                                        :address-type (bits-address-type
                                                                       (lisp-memory-address-bits memory)))))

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
   (maximum :initarg :maximum :accessor lisp-table-maximum)
   (ref-type :initarg :ref-type :reader lisp-table-ref-type)
   (address-bits :initarg :address-bits :initform 32 :reader lisp-table-address-bits)
   (instance :initarg :instance :initform nil :reader lisp-table-instance
             :documentation "The instance that defined it: the context of its type indices.")))

(defun check-table-value (table value)
  (let ((instance (lisp-table-instance table)))
    (check-concrete-ref value (lisp-table-ref-type table)
                        (and instance (instance-identities instance)) table)))

(defun allocate-elements (n init)
  "N table elements set to INIT, or NIL when the host refuses."
  (allocate n 8 (lambda (n) (make-array n :initial-element init))))

(defun make-table (instance table init)
  "A fresh lisp-table for the table field TABLE, the next one of INSTANCE, its
elements set to INIT."
  (let ((limits (table-limits table)))
    (make-instance 'lisp-table
                   :elements (or (allocate-elements (limits-min limits) init)
                                 (out-of-memory instance table
                                                (make-idx (length (instance-tables instance))
                                                          :name (table-name table))))
                   :maximum (limits-max limits)
                   :ref-type (table-ref-type table)
                   :address-bits (address-bits limits)
                   :instance instance)))

(defun grow-table (table delta init)
  "Grow TABLE by DELTA elements set to INIT: the old size, or NIL."
  (let* ((old (length (lisp-table-elements table)))
         (new (+ old delta)))
    (when (<= new (or (lisp-table-maximum table) (1- (expt 2 (lisp-table-address-bits table)))))
      (if (zerop delta)
          old
          (let ((elements (allocate-elements new init)))
            (when elements
              (replace elements (lisp-table-elements table))
              (setf (lisp-table-elements table) elements)
              old))))))

(defmethod extern-type ((table lisp-table))
  (make-instance 'table :limits (make-instance 'limits :minimum (table-size table)
                                                       :maximum (lisp-table-maximum table)
                                                       :address-type (bits-address-type
                                                                      (lisp-table-address-bits table)))
                        :ref-type (lisp-table-ref-type table)))

(defmethod table-size ((table lisp-table))
  (length (lisp-table-elements table)))

(defmethod table-grow ((table lisp-table) delta &optional (init :null))
  (grow-table table delta (check-table-value table init)))

(defmethod table-ref ((table lisp-table) index)
  (svref (lisp-table-elements table) index))

(defmethod (setf table-ref) (value (table lisp-table) index)
  (setf (svref (lisp-table-elements table) index) (check-table-value table value)))
