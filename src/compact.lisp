(in-package #:wasm-backend-lisp)

;;; Build a fixed opcode table from the completed registrations. Only the
;;; packer consults the hash table. Index 0 preserves unknown instructions
;;; for validation. Keep fallback handlers prebound as well.

(defparameter *compact-ops*
  (let ((ops (append '(:local.get :local.set :local.tee :i32.const :i64.const
                       :f32.const :f64.const)
                     (loop for op being the hash-keys of *ops* collect op))))
    (assert (< (length ops) #x1000))
    (coerce (cons nil (sort ops #'string<)) 'simple-vector)))

(defparameter *compact-ids*
  (let ((ids (make-hash-table :test 'eq)))
    (loop for i from 1 below (length *compact-ops*)
          do (setf (gethash (svref *compact-ops* i) ids) i))
    ids))

(defparameter *compact-handlers*
  (map 'simple-vector (lambda (op)
                        (or (gethash op *memory-kernels*) (gethash op *ops*)))
       *compact-ops*))

(defun direct-op-p (op)
  ;; The scalar families have no node-dependent operations apart from
  ;; constants and memory access, which take their operand directly.
  (or (member op '(:local.get :local.set :local.tee :block :loop :if :try_table
                   :br :br_if :br_table :return :call :return_call
                   :call_indirect :return_call_indirect :drop :select :nop
                   :unreachable))
      (let ((name (symbol-name op)))
        (and (> (length name) 4)
             (member (subseq name 0 4) '("I32." "I64." "F32." "F64.") :test #'string=)))))

(defparameter *compact-direct*
  (map 'simple-bit-vector (lambda (op) (if (direct-op-p op) 1 0)) *compact-ops*))

(defun compact-control (run act op extra)
  (let* ((kind (case op
                 (:if (if (zerop (pop-value run)) :else :if))
                 (:try_table :block)
                 (otherwise op)))
         (code (if (eq kind :else) (packed-extra-else extra) (packed-extra-body extra))))
    (multiple-value-bind (params results)
        (type-signature (act-instance act) (packed-extra-type extra))
      (enter-block run act kind code (length params) (length results)))
    (when (eq op :try_table)
      (setf (label-catches (first (act-labels act))) (packed-extra-argument extra)))
    :jump))

(defun compact-jump-p (run act arm pos)
  "The normal interpreter has already polled and charged this instruction.
Return true only if control moved, regardless of the value of a local."
  (declare (type packed-arm arm) (type fixnum pos))
  (let* ((tag (aref (packed-arm-tags arm) pos))
         (id (logand tag #xfff))
         (value (svref (packed-arm-operands arm) pos))
         (arg (if (logtest tag +extra+) (packed-extra-argument value) value))
         (op (svref *compact-ops* id)))
    (when (zerop (sbit *compact-direct* id))
      (let ((node (unpack-position arm pos)))
        (return-from compact-jump-p
          (eq :jump (funcall (or (svref *compact-handlers* id)
                                 (op-handler (instruction-op node)))
                             run act node)))))
    (incf (run-compact-dispatches run))
    (case op
      (:local.get (push-value run (svref (act-locals act) (idx-n arg))))
      (:local.set (setf (svref (act-locals act) (idx-n arg)) (pop-value run)))
      (:local.tee (setf (svref (act-locals act) (idx-n arg)) (peek-value run)))
      ((:i32.const :i64.const) (push-value run arg))
      (:f32.const (push-value run (make-wasm-float :f32 arg)))
      (:f64.const (push-value run (make-wasm-float :f64 arg)))
      (otherwise
       (return-from compact-jump-p
         (eq :jump
             (case op
               ((:block :loop :if :try_table) (compact-control run act op value))
               (:br (branch run act (idx-n arg)))
               (:br_if (unless (zerop (pop-value run)) (branch run act (idx-n arg))))
               (:br_table
                (let ((idx (ux (pop-value run) 32)))
                  (branch run act (idx-n (if (simple-vector-p arg)
                                             (svref arg (min idx (1- (length arg))))
                                             arg)))))
               ((:call :return_call :call_indirect :return_call_indirect)
                (let ((callee (if (member op '(:call :return_call))
                                  (aref (instance-funcs (act-instance act)) (idx-n arg))
                                  (indirect-callee run act (svref arg 0) (svref arg 1)))))
                  (if (member op '(:return_call :return_call_indirect))
                      (tail-call-extern run act callee)
                      (call-extern run callee))))
               (otherwise
                (funcall (the function (svref *compact-handlers* id)) run act arg)))))))
    nil))
