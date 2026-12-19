(in-package #:wasm-backend-lisp)

;;; Instantiation in the spec's order: imports first in each index space, functions
;;; (cells), globals, tables, memories, exports, active element then data segments
;;; (a segment out of bounds traps naming it; earlier ones stay applied),
;;; declarative segments dropped, start.

(defun eval-const (instance expression)
  "The value of the constant EXPRESSION (an instruction list) in INSTANCE: 2.0
constants, extended constants (i32/i64 add, sub, mul) and the GC constructors."
  (let ((stack '()))
    (flet ((pop-n (n)
             (let ((values (reverse (subseq stack 0 n))))
               (setf stack (nthcdr n stack))
               values))
           (arith (function bits)
             (let* ((b (pop stack))
                    (a (pop stack)))
               (sx (funcall function a b) bits))))
      (dolist (node expression (first stack))
        (let* ((args (instruction-args node))
               (arg (first args))
               (value
                 (ecase (instruction-op node)
                   ((:i32.const :i64.const :v128.const) arg)
                   (:f32.const (make-wasm-float :f32 arg))
                   (:f64.const (make-wasm-float :f64 arg))
                   (:ref.null :null)
                   (:ref.func (aref (instance-funcs instance) (idx-n arg)))
                   (:global.get (global-value (aref (instance-globals instance) (idx-n arg))))
                   (:i32.add (arith #'+ 32))
                   (:i32.sub (arith #'- 32))
                   (:i32.mul (arith #'* 32))
                   (:i64.add (arith #'+ 64))
                   (:i64.sub (arith #'- 64))
                   (:i64.mul (arith #'* 64))
                   (:ref.i31 (make-i31 (pop stack)))
                   ((:any.convert_extern :extern.convert_any) (pop stack))
                   (:struct.new
                    (let ((layout (type-layout instance arg)))
                      (new-struct layout (pop-n (length (gc-layout-packs layout))))))
                   (:struct.new_default (default-struct (type-layout instance arg)))
                   (:array.new
                    (let* ((n (ux (pop stack) 32))
                           (value (pop stack)))
                      (new-array (type-layout instance arg) n value)))
                   (:array.new_default (default-array (type-layout instance arg) (ux (pop stack) 32)))
                   (:array.new_fixed (fixed-array (type-layout instance arg) (pop-n (second args)))))))
          (push value stack))))))

(defun init-table (instance segment n)
  (let* ((table (aref (instance-tables instance) (idx-n (elem-table segment))))
         (elements (lisp-table-elements table))
         (items (svref (instance-elems instance) n))
         (d (ux (eval-const instance (elem-offset segment)) (lisp-table-address-bits table))))
    (when (> (+ d (length items)) (length elements))
      (error 'wasm-table-out-of-bounds :instance instance :field segment
                                       :index (make-idx n :name (elem-name segment))))
    (replace elements items :start1 d)))

(defun init-memory (instance segment n)
  (let* ((memory (aref (instance-memories instance) (idx-n (data-memory segment))))
         (data (lisp-memory-data memory))
         (octets (svref (instance-datas instance) n))
         (d (ux (eval-const instance (data-offset segment)) (lisp-memory-address-bits memory))))
    (when (> (+ d (length octets)) (length data))
      (error 'wasm-memory-out-of-bounds :instance instance :field segment
                                        :index (make-idx n :name (data-name segment))))
    (replace data octets :start1 d)))

(defmethod engine-instantiate ((engine lisp-engine) module externs)
  (let ((instance (make-instance 'lisp-instance :engine engine :module module))
        (elems (module-elems module))
        (datas (module-datas module)))
    (install-types instance module)
    (loop for import in (module-imports module)
          for extern in externs
          do (vector-push-extend extern (index-space instance (import-kind import))))
    (let ((funcs (instance-funcs instance)))
      (dolist (func (module-funcs module))
        (vector-push-extend (cell-install (make-instance 'lisp-function :instance instance)
                                          func (fill-pointer funcs))
                            funcs)))
    (dolist (tag (module-tags module))
      (vector-push-extend (make-tag instance tag) (instance-tags instance)))
    (dolist (global (module-globals module))
      (vector-push-extend (make-instance 'lisp-global
                                         :val-type (global-val-type global)
                                         :mutable (global-mutable global)
                                         :value (eval-const instance (global-init global))
                                         :instance instance)
                          (instance-globals instance)))
    (dolist (table (module-tables module))
      (let ((limits (table-limits table))
            (init (table-init table)))
        (vector-push-extend (make-instance 'lisp-table
                                           :elements (make-array (limits-min limits)
                                                                 :initial-element (if init
                                                                                      (eval-const instance init)
                                                                                      :null))
                                           :maximum (limits-max limits)
                                           :ref-type (table-ref-type table)
                                           :address-bits (address-bits limits)
                                           :instance instance)
                            (instance-tables instance))))
    (dolist (memory (module-memories module))
      (let ((limits (memory-limits memory)))
        (vector-push-extend (make-instance 'lisp-memory
                                           :data (make-octets (* (limits-min limits) +page+))
                                           :maximum (limits-max limits)
                                           :address-bits (address-bits limits))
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
                (drop-segment instance :elem n))
               (:declarative
                (drop-segment instance :elem n))))
    (loop for segment in datas
          for n from 0
          when (eq (data-mode segment) :active)
            do (init-memory instance segment n)
               (drop-segment instance :data n))
    (let ((start (module-start module)))
      (when start
        (call-function (aref (instance-funcs instance) (idx-n (start-func start))) '())))
    instance))
