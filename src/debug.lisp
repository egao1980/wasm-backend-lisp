(in-package #:wasm-backend-lisp)

;;; Slice 5b (#2): stops and their restarts, ATTEND (the slow path of the loop's
;;; one check: interrupt, fuel, breakpoints, stepping), breakpoints.

;;; Traps

(defun convert-values (values types)
  "VALUES (a list of Lisp values) as wasm values of TYPES, or wasm-value-error."
  (unless (and (listp values) (= (length values) (length types)))
    (error 'wasm-value-error
           :value values
           :message (format nil "arity mismatch: ~D value~:P, expected ~D"
                            (if (listp values) (length values) 0) (length types))))
  (mapcar #'to-wasm-value values types))

(defun use-value-action (run act node values)
  "The :use-value action for VALUES at NODE of ACT: the operand count NODE takes
and VALUES converted against its results (both from the protocol's typing).
Signals wasm-value-error here, in the handler's extent, when they do not fit."
  (let ((index (position act (run-frames run) :end (run-depth run))))
    (multiple-value-bind (results params)
        (type-instructions (list node)
                           :module (instance-module (act-instance act))
                           :locals (frame-local-types (act-frame (run-call run) act index)))
      (list :use-value (length params) (convert-values values results)))))

(defun signal-trap (run act node tag condition)
  "Signal the trap CONDITION at NODE of ACT with its restarts; they throw an
action to TAG, the EXECUTE running ACT."
  (flet ((mine (c) (or (null c) (eq c condition))))
    (restart-bind ((retry-instruction
                     (lambda () (throw tag (list :retry)))
                     :test-function #'mine
                     :report-function
                     (lambda (s) (write-string "Run the instruction again." s)))
                   (use-value
                     (lambda (values) (throw tag (use-value-action run act node values)))
                     :test-function
                     (lambda (c)
                       (and (mine c)
                            (not (typep condition '(or wasm-unreachable wasm-fuel-exhausted wasm-interrupted wasm-exception)))))
                     :report-function
                     (lambda (s) (write-string "Skip the instruction, VALUES its results." s))
                     :interactive-function
                     (lambda ()
                       (format *query-io* "Results (evaluated list): ")
                       (force-output *query-io*)
                       (list (eval (read *query-io*))))))
      (error condition))))

;;; Breaks and interrupts: stopped before NODE, in place

(defun stop-in-place (run condition)
  "Signal CONDITION (a break with SIGNAL, an interrupt with ERROR) before the next
instruction, with continue and the step restarts. Returning lets the instruction
run; the step restarts set the run's step mode."
  (let ((index (1- (run-depth run))))
    (setf (run-step run) nil)
    (macrolet ((stop (form)
                 `(restart-case ,form
                    (continue ()
                      :report "Go on."
                      nil)
                    (step-into ()
                      :report "Stop before the next instruction."
                      (setf (run-step run) :into))
                    (step-over ()
                      :report "Stop before the next instruction of this frame or a frame below."
                      (setf (run-step run) (cons :over index)))
                    (step-out ()
                      :report "Stop when this frame has returned."
                      (when (plusp index)
                        (setf (run-step run) (cons :out index)))))))
      (if (typep condition 'error)
          (stop (error condition))
          (stop (signal condition))))))

(defun step-due-p (run)
  (let ((step (run-step run))
        (top (1- (run-depth run))))
    (cond ((null step) nil)
          ((eq step :into) t)
          ((eq (car step) :over) (<= top (cdr step)))
          (t (< top (cdr step))))))

(defun same-instruction-p (a b)
  (or (eq a b)
      (and (typep a 'packed-view) (typep b 'packed-view)
           (eq (view-arm a) (view-arm b))
           (= (view-position a) (view-position b)))))

(defun breakpoint-at (breakpoints act label)
  "The breakpoint of BREAKPOINTS at LABEL of ACT, or NIL."
  (let ((cell (act-cell act)))
    (find-if (lambda (bp)
               (and (eq cell (breakpoint-function bp))
                    (let ((target (breakpoint-instruction bp)))
                      (if target
                          (if (and (typep target 'packed-view)
                                   (typep (label-rest label) 'compact-arm))
                              (and (eq (view-arm target) (label-rest label))
                                   (= (view-position target) (label-pos label))
                                   (setf (label-view label) target))
                              (same-instruction-p target (current-instruction act)))
                          (and (eq (label-kind label) :body)
                               (zerop (label-pos label))
                               (not (act-eval-p act)))))))
             breakpoints)))

(defun check-fuel (run)
  (let ((reserve (run-reserve run)))
    (when (and reserve (<= reserve 0))
      (trap 'wasm-fuel-exhausted))))

(defun attend (run act label)
  "The slow path before the next instruction, when the countdown ran out: an interrupt, fuel, a
breakpoint or a step stop, then the countdown reloaded: 1 while stepping or
while the engine has breakpoints, else up to +CHUNK+ (bounded by the fuel)."
  (let ((call (run-call run)))
    (when (atomic-protocol:atomic-flag-value (call-interrupt call))
      (atomic-protocol:atomic-flag-clear (call-interrupt call))
      (stop-in-place run (make-condition 'wasm-interrupted
                                         :call call
                                         :instance (act-instance act)
                                         :field (act-func act)
                                         :index (cell-idx (act-cell act))
                                         :instruction (current-instruction act)
                                         :path (label-path (act-labels act)))))
    (rearm run)
    (check-fuel run)
    (let* ((breakpoints (atomic-protocol:atomic-reference-value
                         (engine-breakpoint-list (run-engine run))))
           (bp (and breakpoints (breakpoint-at breakpoints act label))))
      (when (or bp (step-due-p run))
        (stop-in-place run (if bp
                               (make-condition 'wasm-breakpoint-reached :call call :breakpoint bp)
                               (make-condition 'wasm-stepped :call call)))
        (rearm run)
        (check-fuel run))
      (let ((chunk (if (or breakpoints (run-step run)) 1 +chunk+))
            (reserve (run-reserve run)))
        (when reserve
          (setf chunk (min chunk reserve)
                (run-reserve run) (- reserve chunk)))
        (setf (run-countdown run) chunk)))))

;;; Breakpoints

(defclass lisp-breakpoint (wasm-breakpoint)
  ()
  (:documentation "A breakpoint of a lisp-engine."))

(defun path-instruction (func path)
  "The node of FUNC at PATH ((:body 2), (:body 1 :else 0)), or NIL."
  (when (and (consp path) (eq :body (first path)))
    (let ((instructions (func-body func))
          (node nil)
          (rest (rest path)))
      (loop while rest
            do (let ((step (pop rest)))
                 (cond ((and (eq step :else) node rest)
                        (setf instructions (instruction-else node)
                              node nil))
                       ((and (integerp step) (< -1 step (length instructions)))
                        (setf node (nth step instructions)
                              instructions (instruction-body node)))
                       (t (return-from path-instruction nil)))))
      node)))

(defun body-has-node-p (instructions node)
  (dolist (x instructions nil)
    (when (or (same-instruction-p x node)
              (body-has-node-p (instruction-body x) node)
              (body-has-node-p (instruction-else x) node))
      (return t))))

(defun resolve-instruction (cell instruction)
  "The node of CELL's current body INSTRUCTION names (a node or a path), or
wasm-access-error."
  (let* ((func (cell-func cell))
         (node (if (listp instruction)
                   (path-instruction func instruction)
                   (and (body-has-node-p (func-body func) instruction) instruction))))
    (or node
        (error 'wasm-access-error :message (format nil "unknown instruction ~S" instruction)
                                  :object cell))))

(defmethod add-breakpoint ((cell lisp-function) &optional instruction)
  "A breakpoint before INSTRUCTION (a node or a path of CELL's current body), or
at CELL's entry when NIL."
  (let ((bp (make-instance 'lisp-breakpoint
                           :function cell
                           :instruction (and instruction (resolve-instruction cell instruction)))))
    (atomic-protocol:atomic-push bp (engine-breakpoint-list (instance-engine (cell-instance cell))))
    bp))

(defmethod remove-breakpoint ((bp lisp-breakpoint))
  "T when BP was set, NIL when it was removed already."
  (let ((list (engine-breakpoint-list (instance-engine (cell-instance (breakpoint-function bp))))))
    (loop
      (let ((old (atomic-protocol:atomic-reference-value list)))
        (unless (member bp old :test #'eq)
          (return nil))
        (when (atomic-protocol:atomic-reference-compare-and-set list old (remove bp old :test #'eq))
          (return t))))))
