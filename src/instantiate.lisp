(in-package #:wasm-backend-lisp)

;;; Instantiation in the spec's order: imports first in each index space, functions
;;; (cells), globals, tables, memories, exports, active element then data segments
;;; (a segment out of bounds traps naming it; earlier ones stay applied),
;;; declarative segments dropped, start.

(defun eval-const (instance expression)
  "The value of the constant EXPRESSION (an instruction list) in INSTANCE."
  (let ((stack '()))
    (dolist (node expression (first stack))
      (let ((arg (first (instruction-args node))))
        (push (ecase (instruction-op node)
                ((:i32.const :i64.const) arg)
                (:f32.const (make-wasm-float :f32 arg))
                (:f64.const (make-wasm-float :f64 arg))
                (:ref.null :null)
                (:ref.func (aref (instance-funcs instance) (idx-n arg)))
                (:global.get (global-value (aref (instance-globals instance) (idx-n arg)))))
              stack)))))

(defun init-table (instance segment n)
  (let* ((elements (lisp-table-elements
                    (aref (instance-tables instance) (idx-n (elem-table segment)))))
         (items (svref (instance-elems instance) n))
         (d (ux (eval-const instance (elem-offset segment)) 32)))
    (when (> (+ d (length items)) (length elements))
      (error 'wasm-table-out-of-bounds :instance instance :field segment
                                       :index (make-idx n :name (elem-name segment))))
    (replace elements items :start1 d)))

(defun init-memory (instance segment n)
  (let* ((data (lisp-memory-data
                (aref (instance-memories instance) (idx-n (data-memory segment)))))
         (octets (svref (instance-datas instance) n))
         (d (ux (eval-const instance (data-offset segment)) 32)))
    (when (> (+ d (length octets)) (length data))
      (error 'wasm-memory-out-of-bounds :instance instance :field segment
                                        :index (make-idx n :name (data-name segment))))
    (replace data octets :start1 d)))

(defmethod engine-instantiate ((engine lisp-engine) module externs)
  (let ((instance (make-instance 'lisp-instance :engine engine :module module))
        (elems (module-elems module))
        (datas (module-datas module)))
    (setf (instance-types instance) (module-type-space module))
    (loop for import in (module-imports module)
          for extern in externs
          do (vector-push-extend extern (index-space instance (import-kind import))))
    (let ((funcs (instance-funcs instance)))
      (dolist (func (module-funcs module))
        (vector-push-extend (cell-install (make-instance 'lisp-function :instance instance)
                                          func (fill-pointer funcs))
                            funcs)))
    (dolist (global (module-globals module))
      (vector-push-extend (make-instance 'lisp-global
                                         :val-type (global-val-type global)
                                         :mutable (global-mutable global)
                                         :value (eval-const instance (global-init global)))
                          (instance-globals instance)))
    (dolist (table (module-tables module))
      (let ((limits (table-limits table)))
        (vector-push-extend (make-instance 'lisp-table
                                           :elements (make-array (limits-min limits)
                                                                 :initial-element :null)
                                           :maximum (limits-max limits)
                                           :ref-type (table-ref-type table))
                            (instance-tables instance))))
    (dolist (memory (module-memories module))
      (let ((limits (memory-limits memory)))
        (vector-push-extend (make-instance 'lisp-memory
                                           :data (make-octets (* (limits-min limits) +page+))
                                           :maximum (limits-max limits))
                            (instance-memories instance))))
    (setf (instance-export-list instance)
          (mapcar (lambda (export)
                    (cons (export-name export)
                          (aref (index-space instance (export-kind export))
                                (idx-n (export-index export)))))
                  (module-exports module)))
    (setf (instance-elems instance)
          (map 'simple-vector
               (lambda (segment)
                 (map 'simple-vector (lambda (item) (eval-const instance item))
                      (elem-items segment)))
               elems)
          (instance-datas instance)
          (map 'simple-vector (lambda (segment) (coerce (data-bytes segment) 'octets)) datas))
    (loop for segment in elems
          for n from 0
          do (case (elem-mode segment)
               (:active
                (init-table instance segment n)
                (setf (svref (instance-elems instance) n) #()))
               (:declarative
                (setf (svref (instance-elems instance) n) #()))))
    (loop for segment in datas
          for n from 0
          when (eq (data-mode segment) :active)
            do (init-memory instance segment n)
               (setf (svref (instance-datas instance) n) (make-octets 0)))
    (let ((start (module-start module)))
      (when start
        (call-function (aref (instance-funcs instance) (idx-n (start-func start))) '())))
    instance))
