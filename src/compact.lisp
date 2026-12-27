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

(declaim (ftype function open-blocks))

(defun compact-control (run act op extra)
  (let* ((kind (case op
                 (:if (if (zerop (pop-value run)) :else :if))
                 (:try_table :block)
                 (otherwise op)))
         (code (if (eq kind :else) (compact-extra-else extra) (compact-extra-body extra))))
    (cond ((null (compact-extra-nparams extra))
           (multiple-value-bind (params results)
               (type-signature (act-instance act) (compact-extra-type extra))
             (enter-block run act kind code (length params) (length results))))
          ((eq op :block)
           (open-blocks run act extra))
          (t
           (enter-block run act kind code (compact-extra-nparams extra)
                        (compact-extra-nresults extra))))
    (when (eq op :try_table)
      (setf (label-catches (first (act-labels act))) (compact-extra-argument extra)))
    :jump))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *span-ops*
    '(:local.get :local.set :local.tee :i32.const :i64.const :drop :br_if
      :i32.eqz :i32.add :i32.sub :i32.and :i32.or :i32.shl :i32.shr_u
      :i32.eq :i32.ne :i32.lt_s :i32.gt_s :i32.le_s :i32.ge_s
      :i32.lt_u :i32.gt_u :i32.le_u :i32.ge_u)
    "Operations RUN-ARM-SPAN executes. They cannot trap, call or enter a block."))

(deftype vector-index () '(integer 0 (#.(1- array-dimension-limit))))

(defparameter *span-codes*
  (map '(simple-array (unsigned-byte 8) (*))
       (lambda (op) (1+ (or (position op *span-ops*) -1)))
       (compact-opcodes))
  "By opcode id: 1 + the position in *SPAN-OPS*, or 0.")

(defmacro span-case (code &body clauses)
  "CASE on a span code with operation names as keys: a dense jump table."
  `(case ,code
     ,@(loop for (op . body) in clauses
             collect `(,(if (eq op t) t (1+ (position op *span-ops*))) ,@body))))

(defun run-arm-span (run act label arm pos)
  "Run the operations of *SPAN-OPS* from POS of ARM with the position, the stack
height and the fuel in local variables. Stop before any other operation, a taken
branch, a full stack, the end or a poll. Publish the state; return the position."
  (declare (type run run) (type activation act) (type label label)
           (type compact-arm arm) (type vector-index pos))
  (let* ((tags (compact-arm-tags arm))
         (operands (compact-arm-operands arm))
         (end (length tags))
         (codes *span-codes*)
         (locals (act-locals act))
         (stack (run-stack run))
         (size (length stack))
         (sp (run-sp run))
         (first pos)
         (last (min end (+ pos (max 0 (run-countdown run))))))
    (declare (type (simple-array (unsigned-byte 16) (*)) tags)
             (type (simple-array (unsigned-byte 8) (*)) codes)
             (type simple-vector operands locals stack)
             (type vector-index sp last first))
    (macrolet ((binary (form)
                 `(let ((b (svref stack (- sp 1)))
                        (a (svref stack (- sp 2))))
                    (declare (type (signed-byte 32) a b))
                    (setf (svref stack (- sp 2)) ,form)
                    (decf sp)))
               (index ()
                 `(let ((index (svref operands pos)))
                    (if (typep index 'vector-index) index (return))))
               (push-operand (value)
                 `(if (= sp size)
                      (return)
                      (progn (setf (svref stack sp) ,value)
                        (incf sp)))))
      (loop
        (when (= pos last) (return))
        (let ((tag (aref tags pos)))
          (when (logtest tag +extra+) (return))
          (span-case (aref codes (logand tag #xfff))
                     (:local.get (push-operand (svref locals (index))))
                     (:local.set (setf (svref locals (index)) (svref stack (- sp 1)))
                                 (decf sp))
                     (:local.tee (setf (svref locals (index)) (svref stack (- sp 1))))
                     (:i32.const (push-operand (svref operands pos)))
                     (:i64.const (push-operand (svref operands pos)))
                     (:drop (decf sp))
                     (:br_if (if (eql 0 (svref stack (- sp 1))) (decf sp) (return)))
                     (:i32.eqz (setf (svref stack (- sp 1)) (bool (eql 0 (svref stack (- sp 1))))))
                     (:i32.add (binary (sx (+ a b) 32)))
                     (:i32.sub (binary (sx (- a b) 32)))
                     (:i32.and (binary (logand a b)))
                     (:i32.or (binary (logior a b)))
                     (:i32.shl (binary (sx (ash (ux a 32) (logand b 31)) 32)))
                     (:i32.shr_u (binary (sx (ash (ux a 32) (- (logand b 31))) 32)))
                     (:i32.eq (binary (bool (= a b))))
                     (:i32.ne (binary (bool (/= a b))))
                     (:i32.lt_s (binary (bool (< a b))))
                     (:i32.gt_s (binary (bool (> a b))))
                     (:i32.le_s (binary (bool (<= a b))))
                     (:i32.ge_s (binary (bool (>= a b))))
                     (:i32.lt_u (binary (bool (< (ux a 32) (ux b 32)))))
                     (:i32.gt_u (binary (bool (> (ux a 32) (ux b 32)))))
                     (:i32.le_u (binary (bool (<= (ux a 32) (ux b 32)))))
                     (:i32.ge_u (binary (bool (>= (ux a 32) (ux b 32)))))
                     (t (return)))
          (incf pos))))
    (let ((n (- pos first)))
      (when (plusp n)
        (decf (run-countdown run) n)
        (incf (run-compact-dispatches run) n)
        (setf (run-sp run) sp
              (label-view label) nil
              (label-pos label) pos)
        (when (= pos end)
          (setf (label-rest label) nil))))
    pos))

(defun open-blocks (run act extra)
  "Open the plain block EXTRA, the current instruction of ACT, and every plain
block that is the first instruction of the one before, while fuel lasts.
Compilers nest the targets of a br_table this way."
  (declare (type run run) (type activation act))
  (let ((ops *compact-direct*)
        (height (run-sp run))
        (labels (act-labels act))
        (left (run-countdown run))
        (n 0))
    (declare (type simple-vector ops) (type fixnum height left n))
    (loop
      (let ((body (compact-extra-body extra)))
        (setf labels (open-label :block body (- height (the fixnum (compact-extra-nparams extra)))
                                 (compact-extra-nresults extra) labels)
              (act-labels act) labels)
        (unless (and body (plusp left)) (return))
        (let ((tag (aref (the (simple-array (unsigned-byte 16) (*)) (compact-arm-tags body)) 0)))
          (unless (and (logtest tag +extra+)
                       (eq :block (svref ops (logand tag #xfff))))
            (return))
          (setf extra (svref (compact-arm-operands body) 0))
          (unless (compact-extra-nparams extra) (return))
          (decf left)
          (incf n))))
    (setf (run-countdown run) left)
    (incf (run-compact-dispatches run) n)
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
         (handlers (the simple-vector *compact-handlers*))
         (pos (label-pos label)))
    (declare (type vector-index pos))
    (loop
      (setf pos (run-arm-span run act label arm pos))
      (let ((left (run-countdown run)))
        (unless (and (< pos end) (plusp left))
          (return))
        (let* ((tag (aref tags pos))
               (id (logand tag #xfff))
               (value (svref operands pos))
               (arg (if (logtest tag +extra+) (compact-extra-argument value) value))
               (op (svref ops id)))
          (setf (run-countdown run) (1- left)
                (run-isp run) (run-sp run))
          (when op (incf (run-compact-dispatches run)))
          (when (eq :jump
                    (case op
                      ((nil)
                       (let ((node (unpack-position arm pos)))
                         (funcall (the function (or (svref handlers id)
                                                    (op-handler (instruction-op node))))
                                  run act node)))
                      (:local.get (push-value run (svref (act-locals act) (idx-n arg))) nil)
                      (:local.set (setf (svref (act-locals act) (idx-n arg)) (pop-value run)) nil)
                      (:local.tee (setf (svref (act-locals act) (idx-n arg)) (peek-value run)) nil)
                      ((:i32.const :i64.const) (push-value run arg) nil)
                      (:f32.const (push-value run (make-wasm-float :f32 arg)) nil)
                      (:f64.const (push-value run (make-wasm-float :f64 arg)) nil)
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
            (return))
          (incf pos)
          (setf (label-view label) nil
                (label-pos label) pos)
          (when (= pos end)
            (setf (label-rest label) nil)))))))
