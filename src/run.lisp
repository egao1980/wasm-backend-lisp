(in-package #:wasm-backend-lisp)

;;; The running state and the one interpreter loop. A running call is plain data:
;;; a RUN (one per outermost call on a thread, in *RUN*) holds a vector of FRAMEs
;;; and one operand stack; a frame holds its cell, locals, the operand height
;;; below its own values, and its open LABELs, innermost first. A label walks one
;;; instruction list of the model: REST is the tail at POS, and while a block,
;;; loop, if or call runs, the label stays on that node. Wasm calls and blocks
;;; never recurse on the Lisp stack.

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

(defstruct (frame (:constructor make-frame (cell instance locals base labels entry-p)))
  "A wasm frame. ENTRY-P: pushed by a call from Lisp (no wasm caller to advance)."
  cell instance locals (base 0 :type fixnum) labels entry-p)

(defstruct (run (:constructor make-run (engine fuel max-depth)))
  "A running call and its nested calls: frames (DEPTH of them), the operand stack
(SP values), fuel left (NIL: no bound) and the depth bound."
  engine fuel max-depth
  (frames (make-array 64 :initial-element nil) :type simple-vector)
  (depth 0 :type fixnum)
  (stack (make-array 256 :initial-element nil) :type simple-vector)
  (sp 0 :type fixnum))

(defun grow-vector (vector)
  (let ((new (make-array (* 2 (length vector)) :initial-element nil)))
    (replace new vector)
    new))

(declaim (inline push-value pop-value peek-value top-frame advance))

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

(defun top-frame (run)
  (svref (run-frames run) (1- (run-depth run))))

(defun advance (label)
  (setf (label-rest label) (cdr (label-rest label)))
  (incf (label-pos label)))

;;; Traps

(defun frame-path (frame)
  "The path of FRAME's current instruction: (:body 2 :else 3)."
  (cons :body (loop for label in (reverse (frame-labels frame))
                    append (if (eq (label-kind label) :else)
                               (list :else (label-pos label))
                               (list (label-pos label))))))

(defun trap (class &rest initargs)
  "Signal the trap CLASS at the current instruction of the running call, with
every frame in place. INITARGS: more initargs (:element)."
  (let* ((frame (top-frame *run*))
         (cell (frame-cell frame)))
    (apply #'error class
           :instance (frame-instance frame)
           :field (cell-func cell)
           :index (cell-idx cell)
           :instruction (car (label-rest (first (frame-labels frame))))
           :path (frame-path frame)
           initargs)))

;;; Frames

(defun push-frame (run cell entry-p)
  "Push a frame running CELL, its arguments taken from the operand stack. Over the
depth bound: wasm-call-stack-exhausted at the caller's call, or, for an entry
frame, naming the callee."
  (let ((depth (run-depth run)))
    (when (>= depth (run-max-depth run))
      (if entry-p
          (error 'wasm-call-stack-exhausted :instance (cell-instance cell)
                                            :field (cell-func cell)
                                            :index (cell-idx cell))
          (trap 'wasm-call-stack-exhausted)))
    (let* ((np (cell-nparams cell))
           (template (cell-locals cell))
           (locals (make-array (+ np (length template))))
           (sp (run-sp run))
           (base (- sp np))
           (body (func-body (cell-func cell))))
      (replace locals (run-stack run) :start2 base :end2 sp)
      (replace locals template :start1 np)
      (setf (run-sp run) base)
      (when (= depth (length (run-frames run)))
        (setf (run-frames run) (grow-vector (run-frames run))))
      (setf (svref (run-frames run) depth)
            (make-frame cell (cell-instance cell) locals base
                        (list (make-label :body body base (cell-nresults cell)))
                        entry-p)
            (run-depth run) (1+ depth)))))

(defun move-results (run height n)
  "Keep the top N operands at HEIGHT, dropping what lies between."
  (let ((sp (run-sp run))
        (stack (run-stack run)))
    (unless (= sp (+ height n))
      (replace stack stack :start1 height :start2 (- sp n) :end2 sp)
      (setf (run-sp run) (+ height n)))))

(defun return-from-frame (run frame)
  "Pop FRAME (the top one) leaving its results; the caller goes past its call."
  (move-results run (frame-base frame) (cell-nresults (frame-cell frame)))
  (let ((depth (1- (run-depth run))))
    (setf (svref (run-frames run) depth) nil
          (run-depth run) depth)
    (unless (frame-entry-p frame)
      (advance (first (frame-labels (top-frame run)))))))

(defun branch (run frame depth)
  "Branch to label DEPTH (0 innermost) of FRAME. Returns :JUMP."
  (let* ((labels (nthcdr depth (frame-labels frame)))
         (target (first labels)))
    (move-results run (label-height target) (label-arity target))
    (case (label-kind target)
      (:loop
       (setf (frame-labels frame) labels
             (label-rest target) (label-code target)
             (label-pos target) 0))
      (:body
       (setf (frame-labels frame) labels)
       (return-from-frame run frame))
      (t
       (setf (frame-labels frame) (rest labels))
       (advance (first (frame-labels frame)))))
    :jump))

(defun end-label (run frame label)
  "LABEL ran to its end: close it (free of fuel)."
  (pop (frame-labels frame))
  (if (eq (label-kind label) :body)
      (return-from-frame run frame)
      (advance (first (frame-labels frame)))))

;;; The loop

(defun op-handler (op)
  (or (gethash op *ops*)
      (error "wasm-backend-lisp: no handler for instruction ~(~A~)" op)))

(defun execute (run stop)
  "Run RUN's frames until only STOP of them are left. The only interpreter loop."
  (loop
    (when (<= (run-depth run) stop)
      (return))
    (let* ((frame (top-frame run))
           (label (first (frame-labels frame)))
           (rest (label-rest label)))
      (if (null rest)
          (end-label run frame label)
          (let ((node (car rest))
                (fuel (run-fuel run)))
            (when fuel
              (when (<= fuel 0)
                (trap 'wasm-fuel-exhausted))
              (setf (run-fuel run) (1- fuel)))
            (unless (eq :jump (funcall (the function (op-handler (instruction-op node)))
                                       run frame node))
              (advance label)))))))

(defun unwind-run (run depth sp)
  (loop for i from depth below (run-depth run)
        do (setf (svref (run-frames run) i) nil))
  (setf (run-depth run) depth
        (run-sp run) sp))

(defun run-call (run cell args)
  "Run CELL with ARGS on top of RUN's frames; its results as a list. On any exit
RUN is left with the frames and operands it had."
  (let ((stop (run-depth run))
        (sp (run-sp run))
        (done nil))
    (unwind-protect
         (progn
           (dolist (arg args)
             (push-value run arg))
           (push-frame run cell t)
           (execute run stop)
           (prog1 (pop-values run (cell-nresults cell))
             (setf done t)))
      (unless done
        (unwind-run run stop sp)))))

(defmethod call-function ((cell lisp-function) args &key fuel max-depth)
  "Call CELL. On a thread already running a call of the same engine, the call joins
it (its depth and fuel; FUEL and MAX-DEPTH ignored); else a new run starts."
  (let ((engine (instance-engine (cell-instance cell)))
        (run *run*))
    (if (and run (eq (run-engine run) engine))
        (run-call run cell args)
        (let ((*run* (make-run engine
                               (or fuel (engine-fuel engine))
                               (or max-depth (engine-max-depth engine)))))
          (run-call *run* cell args)))))

(defun call-extern (run callee)
  "Call the function extern CALLEE from the running frame: a cell of this engine
pushes a frame (:JUMP); anything else (a host function) is called through
CALL-FUNCTION with its arguments popped, results pushed (NIL)."
  (if (and (typep callee 'lisp-function)
           (eq (instance-engine (cell-instance callee)) (run-engine run)))
      (progn (push-frame run callee nil) :jump)
      (let ((args (pop-values run (length (func-type-params (extern-type callee))))))
        (dolist (value (call-function callee args))
          (push-value run value))
        nil)))
