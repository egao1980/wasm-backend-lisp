(in-package #:wasm-backend-lisp)

;;; The running state and the one interpreter loop. A running call is plain data:
;;; a RUN (one per outermost call on a thread, in *RUN*) holds a vector of
;;; ACTIVATIONs (frames) and one operand stack; an activation holds its cell,
;;; locals, its arguments' place on the stack, the operand height below its own
;;; values, and its open LABELs, innermost first. A label walks one instruction
;;; list of the model: REST is the tail at POS, and while a block, loop, if or
;;; call runs, the label stays on that node. Wasm calls and blocks never recurse
;;; on the Lisp stack. Each EXECUTE owns the frames from its entry frame up and
;;; catches the actions restarts throw (debug.lisp, call.lisp).

(defvar *run* nil
  "The run of the wasm call running on this thread, or NIL.")

(defvar *ops* (make-hash-table :test 'eq)
  "Instruction op keyword -> handler (lambda (run frame node)). A handler returns
:JUMP when it moved the position itself, else the loop goes past the node.")

(defstruct (label (:constructor make-label (kind code height arity &aux (rest code))))
  "An open block: KIND :body :block :loop :if or :else, CODE its instruction list,
REST the tail at POS, HEIGHT the operand height a branch keeps, ARITY the values
a branch carries."
  kind code rest (pos 0 :type fixnum) (height 0 :type fixnum) (arity 0 :type fixnum))

(defstruct (activation (:conc-name act-)
                       (:constructor make-act (cell instance func locals argstart base labels
                                                    entry-p nresults)))
  "A wasm frame (one activation of a function). FUNC: the func node it entered
with. Its arguments stay on the operand stack at [ARGSTART, BASE) while it is
live (restart-frame reads them there); its own operands start at BASE; its
results go to ARGSTART. ENTRY-P: pushed by a call from Lisp (no wasm caller to
advance). VIEW: its lisp-frame, made on first CALL-FRAMES. EVAL-P: pushed by
ENGINE-EVAL-IN-FRAME (not listed as a frame)."
  cell instance func locals
  (argstart 0 :type fixnum)
  (base 0 :type fixnum)
  labels entry-p
  (nresults 0 :type fixnum)
  (view nil)
  (eval-p nil))

(defstruct (run (:constructor make-run (engine reserve max-depth)))
  "A running call and its nested calls: frames (DEPTH of them), the operand stack
(SP values), the depth bound. Fuel left is RESERVE + COUNTDOWN (RESERVE NIL: no
bound). The loop decrements COUNTDOWN per instruction and calls ATTEND when it
is not positive: that is the one check of a plain run. ISP: the operand height
before the current instruction. STEP: NIL, :into, (:over . index) or (:out .
index). OWNERS: ((stop . catch-tag) ...), one per EXECUTE, innermost first.
CALL: the lisp-call of this run."
  engine call max-depth reserve
  (countdown 0 :type fixnum)
  (isp 0 :type fixnum)
  (step nil)
  (owners '())
  (frames (make-array 64 :initial-element nil) :type simple-vector)
  (depth 0 :type fixnum)
  (stack (make-array 256 :initial-element nil) :type simple-vector)
  (sp 0 :type fixnum))

(defun grow-vector (vector)
  (let ((new (make-array (* 2 (length vector)) :initial-element nil)))
    (replace new vector)
    new))

(declaim (inline push-value pop-value peek-value top-act advance))

(defun push-value (run value)
  (let ((sp (run-sp run)))
    (when (= sp (length (run-stack run)))
      (setf (run-stack run) (grow-vector (run-stack run))))
    (setf (svref (run-stack run) sp) value
          (run-sp run) (1+ sp))
    value))

(defun pop-value (run)
  (let ((sp (1- (run-sp run))))
    (setf (run-sp run) sp)
    (svref (run-stack run) sp)))

(defun peek-value (run)
  (svref (run-stack run) (1- (run-sp run))))

(defun pop-values (run n)
  "The top N operands as a list, bottom first, popped."
  (let* ((sp (run-sp run))
         (start (- sp n)))
    (setf (run-sp run) start)
    (loop for i from start below sp collect (svref (run-stack run) i))))

(defun top-act (run)
  (svref (run-frames run) (1- (run-depth run))))

(defun advance (label)
  (setf (label-rest label) (cdr (label-rest label)))
  (incf (label-pos label)))

;;; Traps

(defun label-path (labels)
  "The path of the current instruction of a frame with LABELS: (:body 2 :else 3)."
  (cons :body (loop for label in (reverse labels)
                    append (if (eq (label-kind label) :else)
                               (list :else (label-pos label))
                               (list (label-pos label))))))

(defun trap (class &rest initargs)
  "Signal the trap CLASS at the current instruction of the running call, with
every frame in place and the instruction's operands back on the stack (handlers
pop before they trap and push nothing before). INITARGS: more initargs
(:element). Restarts: retry-instruction, use-value (not for unreachable, fuel
exhausted, interrupted); the frame restarts come from the outermost call."
  (let* ((run *run*)
         (act (top-act run))
         (labels (act-labels act))
         (node (car (label-rest (first labels))))
         (tag (cdr (first (run-owners run)))))
    (setf (run-sp run) (run-isp run))
    (signal-trap run act node tag
                 (apply #'make-condition class
                        :call (run-call run)
                        :instance (act-instance act)
                        :field (act-func act)
                        :index (cell-idx (act-cell act))
                        :instruction node
                        :path (label-path labels)
                        initargs))))

;;; Frames

(defun push-act (run cell entry-p)
  "Push a frame running CELL, its arguments taken from the operand stack (they
stay there, below the frame's base). Over the depth bound:
wasm-call-stack-exhausted at the caller's call, or, for an entry frame, naming
the callee."
  (let ((depth (run-depth run)))
    (when (>= depth (run-max-depth run))
      (if entry-p
          (error 'wasm-call-stack-exhausted :call (run-call run)
                                            :instance (cell-instance cell)
                                            :field (cell-func cell)
                                            :index (cell-idx cell))
          (trap 'wasm-call-stack-exhausted)))
    (let* ((np (cell-nparams cell))
           (template (cell-locals cell))
           (locals (make-array (+ np (length template))))
           (sp (run-sp run))
           (argstart (- sp np))
           (func (cell-func cell))
           (nresults (cell-nresults cell)))
      (replace locals (run-stack run) :start2 argstart :end2 sp)
      (replace locals template :start1 np)
      (when (= depth (length (run-frames run)))
        (setf (run-frames run) (grow-vector (run-frames run))))
      (setf (svref (run-frames run) depth)
            (make-act cell (cell-instance cell) func locals argstart sp
                      (list (make-label :body (func-body func) argstart nresults))
                      entry-p nresults)
            (run-depth run) (1+ depth)))))

(defun move-results (run height n)
  "Keep the top N operands at HEIGHT, dropping what lies between."
  (let ((sp (run-sp run))
        (stack (run-stack run)))
    (unless (= sp (+ height n))
      (replace stack stack :start1 height :start2 (- sp n) :end2 sp)
      (setf (run-sp run) (+ height n)))))

(defun pop-act (run act)
  "Pop ACT (the top one) leaving its results where its arguments were; the caller
goes past its call."
  (move-results run (act-argstart act) (act-nresults act))
  (let ((depth (1- (run-depth run))))
    (setf (svref (run-frames run) depth) nil
          (run-depth run) depth)
    (unless (act-entry-p act)
      (advance (first (act-labels (top-act run)))))))

(defun branch (run act depth)
  "Branch to label DEPTH (0 innermost) of ACT. Returns :JUMP."
  (let* ((labels (nthcdr depth (act-labels act)))
         (target (first labels)))
    (move-results run (label-height target) (label-arity target))
    (case (label-kind target)
      (:loop
       (setf (act-labels act) labels
             (label-rest target) (label-code target)
             (label-pos target) 0))
      (:body
       (setf (act-labels act) labels)
       (pop-act run act))
      (t
       (setf (act-labels act) (rest labels))
       (advance (first (act-labels act)))))
    :jump))

(defun end-label (run act label)
  "LABEL ran to its end: close it (free of fuel; not an instruction)."
  (pop (act-labels act))
  (if (eq (label-kind label) :body)
      (pop-act run act)
      (advance (first (act-labels act)))))

;;; The loop

(defun op-handler (op)
  (or (gethash op *ops*)
      (error "wasm-backend-lisp: no handler for instruction ~(~A~)" op)))

(defconstant +chunk+ 4096
  "Instructions a plain run goes between two ATTENDs: the latest an interrupt or a
breakpoint added from another thread is seen.")

(defun interpret (run stop)
  "Run RUN's frames until only STOP of them are left. The only interpreter loop:
one countdown check per instruction (fuel, interrupt, breakpoints, stepping)."
  (declare (type run run) (type fixnum stop))
  (loop
    (when (<= (run-depth run) stop)
      (return nil))
    (let* ((act (top-act run))
           (label (first (act-labels act)))
           (rest (label-rest label)))
      (if (null rest)
          (end-label run act label)
          (let ((node (car rest))
                (n (run-countdown run)))
            (declare (type fixnum n))
            (setf (run-isp run) (run-sp run))
            (when (<= n 0)
              (attend run act label node)
              (setf n (run-countdown run)
                    (run-isp run) (run-sp run)))
            (setf (run-countdown run) (1- n))
            (unless (eq :jump (funcall (the function (op-handler (instruction-op node)))
                                       run act node))
              (advance label)))))))

(defun execute (run stop)
  "Run RUN's frames until only STOP of them are left. Owns the frames from STOP
up: a restart for one of them throws to this EXECUTE's tag with an action."
  (let ((tag (list stop)))
    (push (cons stop tag) (run-owners run))
    (unwind-protect
         (loop
           (let ((action (catch tag
                           (interpret run stop))))
             (if action
                 (apply-action run action)
                 (return))))
      (pop (run-owners run)))))

(defun unwind-run (run depth sp)
  (loop for i from depth below (run-depth run)
        do (setf (svref (run-frames run) i) nil))
  (setf (run-depth run) depth
        (run-sp run) sp))

(defun call-in-run (run cell args)
  "Run CELL with ARGS on top of RUN's frames; its results as a list. On any exit
RUN is left with the frames and operands it had."
  (let ((stop (run-depth run))
        (sp (run-sp run))
        (done nil))
    (unwind-protect
         (progn
           (dolist (arg args)
             (push-value run arg))
           (push-act run cell t)
           (execute run stop)
           (prog1 (pop-values run (cell-nresults cell))
             (setf done t)))
      (unless done
        (unwind-run run stop sp)))))

(defun call-extern (run callee)
  "Call the function extern CALLEE from the running frame: a cell of this engine
pushes a frame (:JUMP); anything else (a host function) is called through
CALL-FUNCTION with its arguments popped, results pushed (NIL)."
  (if (and (typep callee 'lisp-function)
           (eq (instance-engine (cell-instance callee)) (run-engine run)))
      (progn (push-act run callee nil) :jump)
      (let ((args (pop-values run (length (func-type-params (extern-type callee))))))
        (dolist (value (call-function callee args))
          (push-value run value))
        nil)))

(defun tail-call-extern (run act callee)
  "Tail-call the function extern CALLEE from ACT (the top frame). A cell of this
engine replaces ACT: its arguments move down to ACT's, ACT goes, the callee's
frame takes its place (same depth, same caller). A host function is called and
ACT returns its results. Returns :JUMP."
  (if (and (typep callee 'lisp-function)
           (eq (instance-engine (cell-instance callee)) (run-engine run)))
      (let ((depth (1- (run-depth run))))
        (move-results run (act-argstart act) (cell-nparams callee))
        (setf (svref (run-frames run) depth) nil
              (run-depth run) depth)
        (push-act run callee (act-entry-p act))
        :jump)
      (progn (call-extern run callee)
        (branch run act (1- (length (act-labels act)))))))
