(in-package #:wasm-backend-lisp)

;;; Slice 5b (#2): redefinition of a live instance (the brief's table). The
;;; protocol has read, refused and validated the fields; MODULE is the merged
;;; module. Refusals here (a maximum below the current size) come before any
;;; change. Then: types, funcs (a redefined func goes into its cell; running
;;; frames keep their body until restart-frame), globals, tables, memories,
;;; exports, then segments replaced and the active ones applied in field order.

(defun old-index (module old kind)
  "The index of the field OLD of MODULE in the KIND index space (imports first)."
  (+ (count kind (module-imports module) :key #'import-kind)
     (position old (ecase kind
                     (:func (module-funcs module))
                     (:global (module-globals module))
                     (:memory (module-memories module))
                     (:table (module-tables module))
                     (:tag (module-tags module))))))

(defun refuse-below-size (instance module replaces)
  (loop for (new . old) in replaces
        do (multiple-value-bind (maximum size)
               (typecase new
                 (memory (values (limits-max (memory-limits new))
                                 (memory-size (aref (instance-memories instance)
                                                    (old-index module old :memory)))))
                 (table (values (limits-max (table-limits new))
                                (table-size (aref (instance-tables instance)
                                                  (old-index module old :table))))))
             (when (and maximum (< maximum size))
               (error 'wasm-access-error :message "maximum below current size"
                                         :object instance)))))

(defun redefine-memory (instance new old module)
  (let ((limits (memory-limits new)))
    (if old
        (let ((memory (aref (instance-memories instance) (old-index module old :memory))))
          (setf (lisp-memory-maximum memory) (limits-max limits))
          (let ((delta (- (limits-min limits) (memory-size memory))))
            (when (plusp delta)
              (grow-memory memory delta))))
        (vector-push-extend (make-instance 'lisp-memory
                                           :data (make-octets (* (limits-min limits) +page+))
                                           :maximum (limits-max limits)
                                           :address-bits (address-bits limits))
                            (instance-memories instance)))))

(defun redefine-table (instance new old module)
  (let* ((limits (table-limits new))
         (init (if (table-init new) (eval-const instance (table-init new)) :null)))
    (if old
        (let ((table (aref (instance-tables instance) (old-index module old :table))))
          (setf (lisp-table-maximum table) (limits-max limits))
          (let ((delta (- (limits-min limits) (table-size table))))
            (when (plusp delta)
              (grow-table table delta init))))
        (vector-push-extend (make-instance 'lisp-table
                                           :elements (make-array (limits-min limits) :initial-element init)
                                           :maximum (limits-max limits)
                                           :ref-type (table-ref-type new)
                                           :address-bits (address-bits limits)
                                           :instance instance)
                            (instance-tables instance)))))

(defun redefine-export (instance new old)
  (let ((entry (cons (export-name new)
                     (aref (index-space instance (export-kind new)) (idx-n (export-index new))))))
    (setf (instance-export-list instance)
          (if old
              (substitute entry (export-name old) (instance-export-list instance)
                          :key #'car :test #'equal :count 1)
              (append (instance-export-list instance) (list entry))))))

(defun segment-slot (vector old olds)
  "Values: the index of the segment replacing OLD (in OLDS), or of a new one, and
VECTOR extended for it when new."
  (if old
      (values (position old olds) vector)
      (values (length vector) (concatenate 'simple-vector vector (vector nil)))))

(defun redefine-segment (instance new old module)
  "Put NEW in place of OLD (or add it): not dropped, then applied and dropped when
active, dropped when declarative."
  (etypecase new
    (element-segment
     (multiple-value-bind (n elems)
         (segment-slot (instance-elems instance) old (module-elems module))
       (setf (svref elems n)
             (map 'simple-vector (lambda (item) (eval-const instance item)) (elem-items new))
             (instance-elems instance) elems)
       (undrop-segment instance :elem n)
       (case (elem-mode new)
         (:active (init-table instance new n)
                  (drop-segment instance :elem n))
         (:declarative (drop-segment instance :elem n)))))
    (data-segment
     (multiple-value-bind (n datas)
         (segment-slot (instance-datas instance) old (module-datas module))
       (setf (svref datas n) (coerce (data-bytes new) 'octets)
             (instance-datas instance) datas)
       (undrop-segment instance :data n)
       (when (eq (data-mode new) :active)
         (init-memory instance new n)
         (drop-segment instance :data n))))))

(defun read-compact-fields (instance module source)
  (let ((originals (make-hash-table :test 'eq)))
    (flet ((header (field)
             (if (typep field 'packed-func)
                 (let ((header (make-instance 'func :name (func-name field)
                                                    :type-use (func-type-use field)
                                                    :locals (func-locals field))))
                   (setf (gethash header originals) field)
                   header)
                 field)))
      (let ((context (make-instance 'wasm-module :name (module-name module)
                                                 :fields (mapcar #'header (module-fields module)))))
        (multiple-value-bind (new kind matches)
            (read-wat-input source :module context :redefine t)
          (unless (eq kind :fields)
            (error 'wasm-access-error :message "not module fields" :object instance))
          (values new (loop for (field . old) in matches
                            collect (cons field (gethash old originals old)))))))))

(defmethod redefine-fields ((instance lisp-instance) source &key replaces)
  "The parser and validator both match exact classes. Parse against
ordinary headers, then pair packed replacements with the actual old
fields. The protocol still checks all live types and validates the change."
  (let ((module (instance-module instance)))
    (unless (some (lambda (x) (typep x 'packed-func)) (module-fields module))
      (return-from redefine-fields (call-next-method)))
    (unless (and (listp source) (every (lambda (x) (typep x 'wasm-node)) source))
      (multiple-value-setq (source replaces)
                           (read-compact-fields instance module source)))
    (let ((packed (make-hash-table :test 'eq)))
      (dolist (field source)
        (when (typep field 'func)
          (let ((old (cdr (assoc field replaces))))
            (when (or (null old) (typep old 'packed-func))
              (setf (gethash field packed) (compact-field field))))))
      (flet ((replacement (field) (gethash field packed field)))
        (call-next-method instance (mapcar #'replacement source)
                          :replaces (loop for (new . old) in replaces
                                          collect (cons (replacement new) old)))))))

(defmethod engine-redefine-fields ((instance lisp-instance) fields replaces module)
  (let ((old-module (instance-module instance))
        (merged module))
    (refuse-below-size instance old-module replaces)
    (install-types instance merged)
    (flet ((old-of (field) (cdr (assoc field replaces :test #'eq))))
      (concurrency-protocol:with-lock ((instance-function-lock instance))
        (let ((funcs (instance-funcs instance)))
          (dolist (field fields)
            (when (typep field 'func)
              (let ((old (old-of field)))
                (if old
                    (let ((index (old-index old-module old :func)))
                      (cell-install (aref funcs index) field index))
                    (vector-push-extend (cell-install (make-instance 'lisp-function :instance instance)
                                                      field (fill-pointer funcs))
                                        funcs)))))))
      (dolist (field fields)
        (let ((old (old-of field)))
          (typecase field
            (global
             (let ((value (eval-const instance (global-init field))))
               (if old
                   (setf (lisp-global-value
                          (aref (instance-globals instance) (old-index old-module old :global)))
                         value)
                   (vector-push-extend (make-instance 'lisp-global
                                                      :val-type (global-val-type field)
                                                      :mutable (global-mutable field)
                                                      :value value
                                                      :instance instance)
                                       (instance-globals instance)))))
            (table (redefine-table instance field old old-module))
            (tag (unless old
                   (vector-push-extend (make-tag instance field) (instance-tags instance))))
            (memory (redefine-memory instance field old old-module)))))
      (dolist (field fields)
        (when (typep field 'wasm-export)
          (redefine-export instance field (old-of field))))
      (dolist (field fields)
        (when (typep field '(or element-segment data-segment))
          (redefine-segment instance field (old-of field) old-module))))
    fields))
