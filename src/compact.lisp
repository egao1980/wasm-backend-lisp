(in-package #:wasm-backend-lisp)

;;; The protocol owns the immutable opcode numbering. Bind handlers and
;;; direct-dispatch eligibility once per opcode, shared by all modules.

(defparameter *compact-handlers*
  (map 'simple-vector (lambda (op)
                        (or (gethash op *memory-kernels*) (gethash op *ops*)))
       (compact-opcodes)))

(defun direct-op-p (op)
  ;; The scalar families have no node-dependent operations apart from
  ;; constants and memory access, which take their operand directly.
  (or (member op '(:local.get :local.set :local.tee :global.get :global.set
                   :block :loop :if :try_table
                   :br :br_if :br_table :return :call :return_call
                   :call_indirect :return_call_indirect :drop :select :nop
                   :unreachable))
      (let ((name (symbol-name op)))
        (and (> (length name) 4)
             (member (subseq name 0 4) '("I32." "I64." "F32." "F64.") :test #'string=)))))

(defparameter *compact-direct*
  ;; A NIL entry selects the node-based fallback. One indexed read gives
  ;; both the opcode and its dispatch mode without changing shared tags.
  (map 'simple-vector (lambda (op) (when (direct-op-p op) op)) (compact-opcodes)))

(defun compact-control (run act op extra)
  (let* ((kind (case op
                 (:if (if (zerop (pop-value run)) :else :if))
                 (:try_table :block)
                 (otherwise op)))
         (code (if (eq kind :else) (compact-extra-else extra) (compact-extra-body extra))))
    (if (compact-extra-nparams extra)
        (enter-block run act kind code (compact-extra-nparams extra) (compact-extra-nresults extra))
        (multiple-value-bind (params results)
            (type-signature (act-instance act) (compact-extra-type extra))
          (enter-block run act kind code (length params) (length results))))
    (when (eq op :try_table)
      (setf (label-catches (first (act-labels act))) (compact-extra-argument extra)))
    :jump))

(defun run-packed-arm (run act label arm)
  "Stay in this arm until a jump, end or poll. Publish the exact position,
stack boundary and remaining fuel before each potentially trapping operation."
  (declare (type run run) (type activation act) (type label label)
           (type compact-arm arm))
  (let* ((tags (the (simple-array (unsigned-byte 16) (*)) (compact-arm-tags arm)))
         (operands (the simple-vector (compact-arm-operands arm)))
         (end (length tags))
         (ops (the simple-vector *compact-direct*))
         (handlers (the simple-vector *compact-handlers*)))
    (loop for pos of-type fixnum from (label-pos label) below end
          for left of-type fixnum = (run-countdown run)
          for tag = (aref tags pos)
          for id = (logand tag #xfff)
          for value = (svref operands pos)
          for arg = (if (logtest tag +extra+) (compact-extra-argument value) value)
          for op = (svref ops id)
          while (plusp left)
          do (setf (run-countdown run) (1- left)
                   (run-isp run) (run-sp run))
             (cond
               ((null op)
                (let ((node (unpack-position arm pos)))
                  (when (eq :jump (funcall (or (svref handlers id)
                                               (op-handler (instruction-op node)))
                                           run act node))
                    (return))))
               (t
                (incf (run-compact-dispatches run))
                (case op
                  (:local.get (push-value run (svref (act-locals act) (idx-n arg))))
                  (:local.set (setf (svref (act-locals act) (idx-n arg)) (pop-value run)))
                  (:local.tee (setf (svref (act-locals act) (idx-n arg)) (peek-value run)))
                  ((:i32.const :i64.const) (push-value run arg))
                  (:f32.const (push-value run (make-wasm-float :f32 arg)))
                  (:f64.const (push-value run (make-wasm-float :f64 arg)))
                  (otherwise
                   (when (eq :jump
                             (case op
                               ((:block :loop :if :try_table) (compact-control run act op value))
                               (:global.get (read-global-operand run act arg))
                               (:global.set (write-global-operand run act arg))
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
                                (funcall (the function (svref handlers id)) run act arg))))
                     (return))))))
             (setf (label-view label) nil
                   (label-pos label) (1+ pos))
             (when (= (1+ pos) end)
               (setf (label-rest label) nil)))))
