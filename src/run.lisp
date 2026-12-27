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
  "An open block: KIND :body :block :loop :if or :else, CODE its instruction list or packed arm,
REST the tail at POS or the packed arm until exhausted, HEIGHT the operand height a branch keeps, ARITY the values
a branch carries. CATCHES: a try_table's catch clauses (a try_table is a :block
with them), else NIL. PLAN: :UNKNOWN until the first lookup, then a plan for CODE,
NIL to bypass, or :RETRY to try admission again at the next loop header."
  kind code rest (pos 0 :type fixnum) (height 0 :type fixnum) (arity 0 :type fixnum)
  (view nil) (catches nil)
  (plan :unknown))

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
  (compact-dispatches 0 :type fixnum)
  (step nil)
  (owners '())
  (frames (make-array 8 :initial-element nil) :type simple-vector)
  (depth 0 :type fixnum)
  (stack (make-array 16 :initial-element nil) :type simple-vector)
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
  (let ((rest (label-rest label)) (next (incf (label-pos label))))
    (if (consp rest)
        (setf (label-rest label) (cdr rest))
        (progn
          (setf (label-view label) nil)
          (when (= next (length (compact-arm-tags rest)))
            (setf (label-rest label) nil))))))

;;; Traps

(defun label-path (labels)
  "The path of the current instruction of a frame with LABELS: (:body 2 :else 3)."
  (cons :body (loop for label in (reverse labels)
                    append (if (eq (label-kind label) :else)
                               (list :else (label-pos label))
                               (list (label-pos label))))))

(defun current-instruction (act)
  "Materialize only at an observation point. Preserve the original node
identity on ordinary inputs and reuse a compact view throughout a stop."
  (let* ((labels (act-labels act)) (label (first labels)) (rest (label-rest label)))
    (if (typep rest 'compact-arm)
        (or (label-view label)
            (setf (label-view label)
                  (if (typep (act-func act) 'packed-func)
                      (unpack-position rest (label-pos label))
                      (path-instruction (act-func act) (label-path labels)))))
        (car rest))))

(defun trap (class &rest initargs)
  "Signal the trap CLASS at the current instruction of the running call, with
every frame in place and the instruction's operands back on the stack (handlers
pop before they trap and push nothing before). INITARGS: more initargs
(:element). Restarts: retry-instruction, use-value (not for unreachable, fuel
exhausted, interrupted); the frame restarts come from the outermost call."
  (let* ((run *run*)
         (act (top-act run))
         (labels (act-labels act))
         (node (current-instruction act))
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

(defvar *free-labels* nil
  "Recyclable label list cells, dynamically bound per outermost interpreter call.")

(defconstant +frame-buckets+ 65
  "Exact sizes 0 through 63, plus a shared bucket for larger frames.")

(defvar *spare-acts* nil
  "Bound to NIL for each outermost call. Lazily hold up to two retired
activations per size for functions with fewer than 64 slots and one
shared bucket for larger functions.")

(declaim (inline open-label))

(defun open-label (kind code height arity outer)
  "Link a fresh or fully reset label onto OUTER."
  (if *free-labels*
      (let* ((link *free-labels*) (label (car link)))
        (setf *free-labels* (cdr link)
              (cdr link) outer
              (label-kind label) kind
              (label-code label) code
              (label-rest label) code
              (label-pos label) 0
              (label-height label) height
              (label-arity label) arity
              (label-catches label) nil)
        link)
      (cons (make-label kind code height arity) outer)))

(defun close-labels (act remaining)
  "Retire the innermost labels up to, but excluding, the tail REMAINING."
  (loop for link = (act-labels act) until (eq link remaining)
        do (setf (label-plan (car link)) :unknown
                 (label-view (car link)) nil
                 (act-labels act) (cdr link)
                 (cdr link) *free-labels*
                 *free-labels* link)))

(defun retire-act (act &optional (reuse t))
  (close-labels act nil)
  ;; An observed activation must never become live again. Evaluation
  ;; frames borrow the stopped frame's locals and cannot own a slot.
  (when (and reuse (not (act-view act)) (not (act-eval-p act)))
    (let* ((locals (act-locals act))
           (slot (min (1- +frame-buckets+) (length locals)))
           (pool (or *spare-acts*
                     (setf *spare-acts* (make-array (* 2 +frame-buckets+) :initial-element nil)))))
      (setf (svref pool (+ slot +frame-buckets+)) (svref pool slot)
            (svref pool slot) act))))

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
           (entry (current-compact-entry cell))
           (template (if entry (compact-entry-locals entry) (cell-locals cell)))
           (size (+ np (length template)))
           (pool *spare-acts*)
           (slot (min (1- +frame-buckets+) size))
           (spare (and pool (svref pool slot)))
           (locals (if (and spare (= size (length (act-locals spare))))
                       (act-locals spare)
                       (make-array size)))
           (sp (run-sp run))
           (argstart (- sp np))
           (func (if entry (compact-entry-func entry) (cell-func cell)))
           (nresults (cell-nresults cell))
           (code (if entry (compact-entry-code entry) (func-body func)))
           (body (open-label :body code argstart nresults nil)))
      (when spare
        (setf (svref pool slot) (svref pool (+ slot +frame-buckets+))
              (svref pool (+ slot +frame-buckets+)) nil))
      (case np
        (0)
        (1 (setf (svref locals 0) (svref (run-stack run) argstart)))
        (otherwise (replace locals (run-stack run) :start2 argstart :end2 sp)))
      (unless (zerop (length template))
        (replace locals template :start1 np))
      (when (= depth (length (run-frames run)))
        (setf (run-frames run) (grow-vector (run-frames run))))
      (setf (svref (run-frames run) depth)
            (if spare
                (progn
                  (setf (act-cell spare) cell (act-instance spare) (cell-instance cell)
                        (act-func spare) func (act-locals spare) locals
                        (act-argstart spare) argstart (act-base spare) sp
                        (act-labels spare) body (act-entry-p spare) entry-p
                        (act-nresults spare) nresults)
                  spare)
                (make-act cell (cell-instance cell) func locals argstart sp body entry-p nresults))
            (run-depth run) (1+ depth)))))

(defun move-results (run height n)
  "Keep the top N operands at HEIGHT, dropping what lies between."
  (let ((sp (run-sp run))
        (stack (run-stack run)))
    (unless (= sp (+ height n))
      (case n
        (0)
        (1 (setf (svref stack height) (svref stack (1- sp))))
        (otherwise (replace stack stack :start1 height :start2 (- sp n) :end2 sp)))
      (setf (run-sp run) (+ height n)))))

(defun pop-act (run act)
  "Pop ACT (the top one) leaving its results where its arguments were; the caller
goes past its call."
  (move-results run (act-argstart act) (act-nresults act))
  (let ((depth (1- (run-depth run))))
    (setf (svref (run-frames run) depth) nil
          (run-depth run) depth)
    (unless (act-entry-p act)
      (advance (first (act-labels (top-act run)))))
    (retire-act act (plusp depth))))

(defun branch (run act depth)
  "Branch to label DEPTH (0 innermost) of ACT. Returns :JUMP."
  (let* ((labels (nthcdr depth (act-labels act)))
         (target (first labels)))
    (move-results run (label-height target) (label-arity target))
    (case (label-kind target)
      (:loop
       (close-labels act labels)
       (setf (label-rest target) (label-code target)
             (label-pos target) 0
             (label-view target) nil))
      (:body
       (pop-act run act))
      (t
       (close-labels act (rest labels))
       (advance (first (act-labels act)))))
    :jump))

(defun end-label (run act label)
  "LABEL ran to its end: close it (free of fuel; not an instruction)."
  (close-labels act (cdr (act-labels act)))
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

(declaim (inline dispatch-jump-p))

(defun dispatch-jump-p (run act node)
  "Execute one instruction. Handle frequent locals and constants directly.
Only a handler that moved the program counter can suppress ADVANCE."
  (let ((op (instruction-op node)))
    (flet ((argument () (first (instruction-args node))))
      (case op
        (:local.get (push-value run (svref (act-locals act) (idx-n (argument)))))
        (:local.set (setf (svref (act-locals act) (idx-n (argument))) (pop-value run)))
        (:local.tee (setf (svref (act-locals act) (idx-n (argument))) (peek-value run)))
        ((:i32.const :i64.const) (push-value run (argument)))
        (:f32.const (push-value run (make-wasm-float :f32 (argument))))
        (:f64.const (push-value run (make-wasm-float :f64 (argument))))
        (otherwise
         (return-from dispatch-jump-p
           (eq :jump (funcall (the function (op-handler op)) run act node))))))
    nil))

(defun interpret (run stop)
  "Run RUN's frames until only STOP of them are left. The only interpreter
loop, checking fuel and the next poll before each instruction or span."
  (declare (type run run) (type fixnum stop))
  (let* ((state (engine-tier-state (run-engine run)))
         (compile-p (and state (tier-state-compile-p state))))
    (loop
      (when (<= (run-depth run) stop)
        (return nil))
      (let* ((act (top-act run))
             (label (first (act-labels act)))
             (rest (label-rest label)))
        (if (null rest)
            (end-label run act label)
            (let ((n (run-countdown run)))
              (declare (type fixnum n))
              (setf (run-isp run) (run-sp run))
              (when (<= n 0)
                (attend run act label)
                (setf n (run-countdown run)
                      (run-isp run) (run-sp run)))
              ;; ATTEND issues one instruction at a time for stops. A block
              ;; must fit the entire allowance, including the next poll.
              (unless (and state (label-plan label) (> n 1)
                           ;; A transient expansion must never become a plan key.
                           (not (typep (act-func act) 'packed-func))
                           (or (zerop (label-pos label))
                               (cddr rest)
                               ;; Include terminal branches during compiled warmup.
                               (and compile-p (eq (label-kind label) :loop)))
                           (run-plan state run act label n))
                (if (consp rest)
                    (progn
                      (setf (run-countdown run) (1- n))
                      (unless (dispatch-jump-p run act (car rest))
                        (advance label)))
                    (run-packed-arm run act label rest)))))))))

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

;;; Exceptions (3.0): a throw searches the open try_tables of the run's frames,
;;; innermost first, down to an eval-in-frame activation; only a throw pays for
;;; it. A catch in a frame of the running EXECUTE unwinds in place; one further
;;; down (below a host function) throws a :catch action to its owner, as frame
;;; restarts do. No catch: wasm-exception at the throw site, as a trap.

(defun catch-matches-p (clause act tag)
  (case (first clause)
    ((:catch :catch_ref)
     (eq tag (aref (instance-tags (act-instance act)) (idx-n (second clause)))))
    (t t)))

(defun find-catch (run object)
  "Values: the frame index, the try_table label and the catch clause that catch
OBJECT (an exception-object), or NIL."
  (let ((tag (exception-object-tag object)))
    (loop for index from (1- (run-depth run)) downto 0
          for act = (svref (run-frames run) index)
          do (dolist (label (act-labels act))
               (dolist (clause (label-catches label))
                 (when (catch-matches-p clause act tag)
                   (return-from find-catch (values index label clause)))))
             (when (act-eval-p act)
               (return nil)))))

(defun catch-exception (run index label clause object)
  "Unwind to the try_table LABEL of the frame at INDEX and branch to CLAUSE's
label with OBJECT's payload (and OBJECT for the _ref kinds). Returns :JUMP."
  (let ((act (svref (run-frames run) index)))
    (unwind-run run (1+ index) (label-height label))
    (setf (act-labels act) (rest (member label (act-labels act) :test #'eq)))
    (when (member (first clause) '(:catch :catch_ref))
      (dolist (value (exception-object-values object))
        (push-value run value)))
    (when (member (first clause) '(:catch_ref :catch_all_ref))
      (push-value run object))
    (branch run act (idx-n (car (last clause))))))

(defun throw-object (run object)
  "Throw OBJECT from the current instruction: caught (:JUMP) or wasm-exception."
  (multiple-value-bind (index label clause) (find-catch run object)
    (if (null index)
        (trap 'wasm-exception :object object)
        (let ((tag (owner-tag run index)))
          (if (eq tag (cdr (first (run-owners run))))
              (catch-exception run index label clause object)
              (throw tag (list :catch index label clause object)))))))

(defun catch-from-host (run condition)
  "Handler for a wasm-exception CONDITION out of a host function called by RUN's
top frame: a try_table of RUN that catches it takes it; else it goes on."
  (let ((object (wasm-exception-object condition)))
    (multiple-value-bind (index label clause) (find-catch run object)
      (when index
        (throw (owner-tag run index) (list :catch index label clause object))))))

(defun call-host (run callee)
  "Call the function extern CALLEE (not a cell of this engine) with its arguments
popped, its results pushed. A wasm-exception out of it goes to a try_table of RUN
that catches it, if any. Returns NIL."
  (let ((args (pop-values run (length (func-type-params (extern-type callee))))))
    (dolist (value (handler-bind ((wasm-exception
                                    (lambda (c) (catch-from-host run c))))
                     (call-function callee args)))
      (push-value run value))
    nil))

(defun call-extern (run callee)
  "Call the function extern CALLEE from the running frame: a cell of this engine
pushes a frame (:JUMP); anything else (a host function) goes through CALL-HOST
(NIL)."
  (if (and (typep callee 'lisp-function)
           (eq (instance-engine (cell-instance callee)) (run-engine run)))
      (progn (push-act run callee nil) :jump)
      (call-host run callee)))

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
        (let ((entry-p (act-entry-p act)))
          (retire-act act)
          (push-act run callee entry-p))
        :jump)
      (progn (call-extern run callee)
        (branch run act (1- (length (act-labels act)))))))
