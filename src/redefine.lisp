(in-package #:wasm-backend-lisp)

;;; Slice 5b (#2): redefinition of a live instance (the brief's table). The
;;; protocol has read, refused and validated the fields; MODULE is the merged
;;; module. PREPARE-FIELDS does what can fail (evaluate initializers, allocate) and
;;; puts the instance back when it does. Then nothing fails until the active
;;; segments are applied, last, in field order: a trap there leaves the instance
;;; running MODULE. A redefined func goes into its cell; running frames keep their
;;; body until restart-frame.

(defun old-index (module old kind)
  "The index of the field OLD of MODULE in the KIND index space."
  (position old (module-index-space module kind)))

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

(defun prepare-memory (instance new old module)
  "Allocate what the memory field NEW needs. A new memory is added; for a redefined
one, returns the function that installs it."
  (if old
      (let* ((index (old-index module old :memory))
             (memory (aref (instance-memories instance) index))
             (limits (memory-limits new))
             (data (when (> (limits-min limits) (memory-size memory))
                     (or (allocate (* (limits-min limits) +page+) #'make-octets)
                         (out-of-memory instance new (make-idx index :name (memory-name new)))))))
        (lambda ()
          (setf (lisp-memory-maximum memory) (limits-max limits))
          (when data
            (setf (lisp-memory-data memory) (replace data (lisp-memory-data memory))))))
      (vector-push-extend (make-memory instance new) (instance-memories instance))))

(defun prepare-table (instance new old module)
  "PREPARE-MEMORY for the table field NEW."
  (let ((init (if (table-init new) (eval-const instance (table-init new)) :null)))
    (if old
        (let* ((index (old-index module old :table))
               (table (aref (instance-tables instance) index))
               (limits (table-limits new))
               (elements (when (> (limits-min limits) (table-size table))
                           (or (allocate-elements (limits-min limits) init)
                               (out-of-memory instance new (make-idx index :name (table-name new)))))))
          (lambda ()
            (setf (lisp-table-maximum table) (limits-max limits))
            (when elements
              (setf (lisp-table-elements table)
                    (replace elements (lisp-table-elements table))))))
        (vector-push-extend (make-table instance new init) (instance-tables instance)))))

(defun redefine-export (instance new old)
  (let ((entry (cons (export-name new)
                     (aref (index-space instance (export-kind new)) (idx-n (export-index new))))))
    (setf (instance-export-list instance)
          (if old
              (substitute entry (export-name old) (instance-export-list instance)
                          :key #'car :test #'equal :count 1)
              (append (instance-export-list instance) (list entry))))))

(defun store-segment (vector n contents)
  "VECTOR with CONTENTS as segment N, extended when N is the next one."
  (if (= n (length vector))
      (concatenate 'simple-vector vector (vector contents))
      (progn (setf (svref vector n) contents)
        vector)))

(defun prepare-segment (instance segment module)
  "Evaluate the contents of SEGMENT, a field of the merged MODULE; the function that
stores them, not dropped."
  (etypecase segment
    (element-segment
     (let ((n (position segment (module-elems module)))
           (contents (segment-elements instance segment)))
       (lambda ()
         (setf (instance-elems instance) (store-segment (instance-elems instance) n contents))
         (undrop-segment instance :elem n))))
    (data-segment
     (let ((n (position segment (module-datas module)))
           (contents (coerce (data-bytes segment) 'octets)))
       (lambda ()
         (setf (instance-datas instance) (store-segment (instance-datas instance) n contents))
         (undrop-segment instance :data n))))))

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

(defun prepare-fields (instance fields replaces module)
  "Add what is new in FIELDS to INSTANCE, set the redefined globals and return
functions that install the rest, in order. When an initializer or an allocation
fails, INSTANCE is as before: a wasm-access-error for the engine's own refusals
(a wasm-trap would make MODULE the instance's module)."
  (let ((old-module (instance-module instance))
        (lengths (mapcar (lambda (space) (cons space (fill-pointer space)))
                         (list (instance-funcs instance) (instance-globals instance)
                               (instance-tables instance) (instance-memories instance)
                               (instance-tags instance))))
        (old-values '())
        (installers '())
        (done nil))
    (flet ((prepare (type function)
             ;; FUNCTION returns an installer for a redefined field.
             (dolist (field fields)
               (when (typep field type)
                 (let* ((old (cdr (assoc field replaces :test #'eq)))
                        (installer (funcall function field old)))
                   (when (functionp installer)
                     (push installer installers)))))))
      (handler-case
          (unwind-protect
               (progn
                 (install-types instance module)
                 (prepare 'func
                          (lambda (func old)
                            (let ((funcs (instance-funcs instance)))
                              (if old
                                  (let ((index (old-index old-module old :func)))
                                    (lambda () (cell-install (aref funcs index) func index)))
                                  (concurrency-protocol:with-lock ((instance-function-lock instance))
                                    (vector-push-extend
                                     (cell-install (make-instance 'lisp-function :instance instance)
                                                   func (fill-pointer funcs))
                                     funcs))))))
                 (prepare 'global
                          (lambda (global old)
                            (let ((value (eval-const instance (global-init global)))
                                  (globals (instance-globals instance)))
                              (if old
                                  (let ((cell (aref globals (old-index old-module old :global))))
                                    (push (cons cell (lisp-global-value cell)) old-values)
                                    (setf (lisp-global-value cell) value))
                                  (vector-push-extend (make-instance 'lisp-global
                                                                     :val-type (global-val-type global)
                                                                     :mutable (global-mutable global)
                                                                     :value value
                                                                     :instance instance)
                                                      globals)))))
                 (prepare 'tag
                          (lambda (tag old)
                            (unless old
                              (vector-push-extend (make-tag instance tag) (instance-tags instance)))))
                 (prepare 'table
                          (lambda (table old) (prepare-table instance table old old-module)))
                 (prepare 'memory
                          (lambda (memory old) (prepare-memory instance memory old old-module)))
                 (prepare '(or element-segment data-segment)
                          (lambda (segment old)
                            (declare (ignore old))
                            (prepare-segment instance segment module)))
                 (setf done t)
                 (nreverse installers))
            (unless done
              (concurrency-protocol:with-lock ((instance-function-lock instance))
                (loop for (space . length) in lengths
                      do (setf (fill-pointer space) length)))
              (loop for (cell . value) in old-values
                    do (setf (lisp-global-value cell) value))
              (install-types instance old-module)))
        (wasm-exhaustion (c)
          (error 'wasm-access-error :message (princ-to-string c) :object instance))))))

(defmethod engine-redefine-fields ((instance lisp-instance) fields replaces module)
  (refuse-below-size instance (instance-module instance) replaces)
  (let ((installers (prepare-fields instance fields replaces module)))
    (concurrency-protocol:with-lock ((instance-function-lock instance))
      (mapc #'funcall installers)))
  (dolist (field fields)
    (when (typep field 'wasm-export)
      (redefine-export instance field (cdr (assoc field replaces :test #'eq)))))
  (dolist (field fields)
    (typecase field
      (element-segment (apply-elem instance field (position field (module-elems module))))
      (data-segment (apply-data instance field (position field (module-datas module))))))
  fields)
