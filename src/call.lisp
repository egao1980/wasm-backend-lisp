(in-package #:wasm-backend-lisp)

;;; Slice 5b (#2): running calls. One LISP-CALL per outermost call on a thread
;;; (a host callback of the same engine joins it), listed in the engine's call
;;; registry while it runs. Its run is plain data: readers from another thread
;;; are safe while the call is stopped; a read while it runs may be torn.

(defclass lisp-call (wasm-call)
  ((run :initarg :run :reader call-run)
   (thread :initarg :thread :reader call-thread)
   (interrupt :initform (atomic-protocol:make-atomic-flag) :reader call-interrupt)
   (finished :initform nil :accessor call-finished))
  (:documentation "A running call of a lisp-engine. INTERRUPT: set by
INTERRUPT-CALL from any thread, seen by the call's ATTEND."))

(defmethod call-engine ((call lisp-call))
  (run-engine (call-run call)))

(defmethod call-fuel ((call lisp-call))
  (let* ((run (call-run call))
         (reserve (run-reserve run)))
    (and reserve (+ reserve (max 0 (run-countdown run))))))

(defmethod (setf call-fuel) (fuel (call lisp-call))
  (let ((run (call-run call)))
    (check-type fuel (or null (integer 0)))
    (setf (run-reserve run) fuel
          (run-countdown run) 0)
    fuel))

(defmethod call-max-depth ((call lisp-call))
  (run-max-depth (call-run call)))

(defmethod (setf call-max-depth) (max-depth (call lisp-call))
  (check-type max-depth (integer 0))
  (setf (run-max-depth (call-run call)) max-depth))

(defmethod call-depth ((call lisp-call))
  (run-depth (call-run call)))

(defmethod interrupt-call ((call lisp-call))
  "Make CALL stop with wasm-interrupted before an instruction (at the latest
+CHUNK+ instructions on; inside a host function, once wasm runs again). T, or
NIL when CALL has finished."
  (unless (call-finished call)
    (atomic-protocol:atomic-flag-test-and-set (call-interrupt call))
    t))

(defun rearm (run)
  "Hand the countdown back to the reserve: the next instruction ATTENDs. Fuel
left stays the same."
  (when (run-reserve run)
    (incf (run-reserve run) (max 0 (run-countdown run))))
  (setf (run-countdown run) 0))

;;; Frame restarts: the owner EXECUTE of a frame catches the action

(defun owner-tag (run index)
  "The catch tag of the EXECUTE owning the frame at INDEX."
  (cdr (find-if (lambda (owner) (<= (car owner) index)) (run-owners run))))

(defun frame-action (run frame kind &optional values)
  "Throw the action KIND (:restart or :return with VALUES) for FRAME, a live frame
of RUN, to its owner."
  (unless (and (typep frame 'lisp-frame) (eq run (call-run (frame-call frame))))
    (error 'wasm-access-error :message "frame of another call" :object frame))
  (unless (frame-live-p frame)
    (error 'wasm-access-error :message "frame is not live" :object frame))
  (let ((index (frame-index frame)))
    (throw (owner-tag run index) (list kind index values))))

(defmacro with-frame-restarts ((run) &body body)
  "BODY with the restarts restart-frame and return-from-frame of RUN's frames."
  (let ((r (gensym "RUN")))
    `(let ((,r ,run))
       (restart-bind ((restart-frame
                        (lambda (frame) (frame-action ,r frame :restart))
                        :report-function
                        (lambda (s) (write-string "Run a frame again from its entry." s)))
                      (return-from-frame
                        (lambda (frame values) (frame-action ,r frame :return values))
                        :report-function
                        (lambda (s) (write-string "Return values from a frame." s))))
         ,@body))))

(defun restart-act (run index)
  "Run the frame at INDEX again from its entry: the arguments it entered with,
the body its cell holds now. Fuel is not refunded."
  (let* ((act (svref (run-frames run) index))
         (cell (act-cell act))
         (entry (current-compact-entry cell))
         (func (if entry (compact-entry-func entry) (cell-func cell)))
         (code (if entry (compact-entry-code entry) (func-body func)))
         (argstart (act-argstart act))
         (base (act-base act))
         (np (- base argstart))
         (template (if entry (compact-entry-locals entry) (cell-locals cell)))
         (locals (make-array (+ np (length template)))))
    (unwind-run run (1+ index) base)
    (replace locals (run-stack run) :start2 argstart :end2 base)
    (replace locals template :start1 np)
    (setf (act-locals act) locals
          (act-func act) func
          (act-nresults act) (cell-nresults cell)
          (act-labels act) (list (make-label :body code argstart
                                             (cell-nresults cell))))))

(defun return-act (run index values)
  "Return VALUES (wasm values) from the frame at INDEX."
  (let ((act (svref (run-frames run) index)))
    (unwind-run run (1+ index) (act-argstart act))
    (dolist (value values)
      (push-value run value))
    (setf (svref (run-frames run) index) nil
          (run-depth run) index)
    (unless (act-entry-p act)
      (advance (first (act-labels (top-act run)))))))

(defun apply-action (run action)
  "Carry out ACTION, thrown to the EXECUTE owning its frame by a restart or by a
throw caught below a host function (:catch)."
  (if (eq (first action) :catch)
      (apply #'catch-exception run (rest action))
      (destructuring-bind (kind &optional a b) action
        (ecase kind
          (:retry)
          (:use-value
           (decf (run-sp run) a)
           (dolist (value b)
             (push-value run value))
           (advance (first (act-labels (top-act run)))))
          (:restart (restart-act run a))
          (:return (return-act run a b)))))
  (rearm run))

;;; Calls from Lisp

(defun call-in-new-run (engine cell args fuel max-depth step on-start)
  (let* ((run (make-run engine
                        (or fuel (engine-fuel engine))
                        (or max-depth (engine-max-depth engine))))
         (call (make-instance 'lisp-call :run run
                                         :thread (concurrency-protocol:current-thread)))
         (calls (engine-call-list engine)))
    (setf (run-call run) call
          (run-step run) step)
    (atomic-protocol:atomic-push call calls)
    (unwind-protect
         (let ((*run* run)
               (*current-call* call)
               (*free-labels* nil)
               (*spare-acts* nil))
           (when on-start (funcall on-start call))
           (with-frame-restarts (run)
             (call-in-run run cell args)))
      (when (plusp (run-compact-dispatches run))
        (atomic-protocol:atomic-reference-update
         (engine-compact-count engine)
         (lambda (n) (+ n (run-compact-dispatches run)))))
      (setf (call-finished call) t)
      (atomic-protocol:atomic-reference-update
       calls (lambda (list) (remove call list :test #'eq :count 1))))))

(defmethod call-function ((cell lisp-function) args &key fuel max-depth on-start)
  "Call CELL. On a thread already running a call of the same engine, the call joins
it (its depth and fuel; FUEL and MAX-DEPTH ignored); else a new call starts."
  (let ((engine (instance-engine (cell-instance cell)))
        (run *run*))
    (cond ((and run (eq (run-engine run) engine))
           (when on-start (funcall on-start (run-call run)))
           (call-in-run run cell args))
          (t (call-in-new-run engine cell args fuel max-depth nil on-start)))))

(defmethod step-call ((cell lisp-function) args &key fuel max-depth on-start)
  "Call CELL stopping with wasm-stepped before its first instruction."
  (let ((engine (instance-engine (cell-instance cell)))
        (run *run*))
    (cond ((and run (eq (run-engine run) engine))
           (when on-start (funcall on-start (run-call run)))
           (setf (run-step run) :into)
           (rearm run)
           (call-in-run run cell args))
          (t (call-in-new-run engine cell args fuel max-depth :into on-start)))))
