(in-package #:wasm-backend-lisp)

;;; Slice 5b (#2): frames of a stopped call. A LISP-FRAME is a view of one
;;; activation, made on first CALL-FRAMES and cached in it, so it stays EQ while
;;; live (restart-frame resets the activation in place). Live: the activation is
;;; still at its index of the run.

(defclass lisp-frame (wasm-frame)
  ((call :initarg :call :reader frame-call)
   (act :initarg :act :reader frame-act)
   (index :initarg :index :reader frame-index))
  (:documentation "A frame of a lisp-call: the activation ACT at INDEX of the run."))

(defun act-frame (call act index)
  "The lisp-frame of ACT (at INDEX of CALL's run), made once."
  (or (act-view act)
      (setf (act-view act) (make-instance 'lisp-frame :call call :act act :index index))))

(defmethod frame-live-p ((frame lisp-frame))
  (let ((run (call-run (frame-call frame)))
        (index (frame-index frame)))
    (and (< index (run-depth run))
         (eq (svref (run-frames run) index) (frame-act frame)))))

(defun live-act (frame)
  "FRAME's activation, or wasm-access-error when FRAME is not live."
  (unless (frame-live-p frame)
    (error 'wasm-access-error :message "frame is not live" :object frame))
  (frame-act frame))

(defmethod call-frames ((call lisp-call) &key (start 0) end)
  (let* ((run (call-run call))
         (frames (loop for index from (1- (run-depth run)) downto 0
                       for act = (svref (run-frames run) index)
                       unless (act-eval-p act)
                         collect (act-frame call act index)))
         (n (length frames)))
    (subseq frames (min start n) (min (or end n) n))))

(defmethod frame-instance ((frame lisp-frame))
  (act-instance (live-act frame)))

(defmethod frame-function ((frame lisp-frame))
  (act-cell (live-act frame)))

(defmethod frame-func ((frame lisp-frame))
  (act-func (live-act frame)))

(defmethod frame-instruction ((frame lisp-frame))
  (car (label-rest (first (act-labels (live-act frame))))))

(defmethod frame-path ((frame lisp-frame))
  (label-path (act-labels (live-act frame))))

(defmethod frame-entry-p ((frame lisp-frame))
  (act-entry-p (live-act frame)))

(defmethod frame-locals ((frame lisp-frame))
  (coerce (act-locals (live-act frame)) 'list))

(defmethod frame-local ((frame lisp-frame) local)
  (svref (act-locals (live-act frame)) local))

(defmethod (setf frame-local) (value (frame lisp-frame) local)
  (setf (svref (act-locals (live-act frame)) local) value))

(defmethod frame-operands ((frame lisp-frame))
  "Bottom first: from the frame's base to the arguments of the frame above it, or
to the top of the stack."
  (let* ((act (live-act frame))
         (run (call-run (frame-call frame)))
         (index (frame-index frame))
         (end (if (< (1+ index) (run-depth run))
                  (act-argstart (svref (run-frames run) (1+ index)))
                  (run-sp run))))
    (coerce (subseq (run-stack run) (act-base act) end) 'list)))

;;; Eval in frame

(defmethod engine-eval-in-frame ((frame lisp-frame) instructions)
  "Run INSTRUCTIONS on top of FRAME's call, with FRAME's locals (the same vector):
an activation hidden from CALL-FRAMES. Calls count toward the call's depth and
fuel; a trap inside is a stop of the same call and unwinds the evaluation only."
  (let* ((act (live-act frame))
         (call (frame-call frame))
         (run (call-run call)))
    (unless (eq (call-thread call) (concurrency-protocol:current-thread))
      (error 'wasm-access-error :message "not the call's thread" :object frame))
    (let* ((nresults (length (type-instructions instructions
                                                :module (instance-module (act-instance act))
                                                :locals (frame-local-types frame))))
           (stop (run-depth run))
           (sp (run-sp run))
           (done nil))
      (when (>= stop (run-max-depth run))
        (error 'wasm-call-stack-exhausted :call call :instance (act-instance act)
                                          :field (act-func act) :index (cell-idx (act-cell act))))
      (unwind-protect
           (let ((eval-act (make-act (act-cell act) (act-instance act) (act-func act)
                                     (act-locals act) sp sp
                                     (list (make-label :body instructions sp nresults))
                                     t nresults)))
             (setf (act-eval-p eval-act) t)
             (when (= stop (length (run-frames run)))
               (setf (run-frames run) (grow-vector (run-frames run))))
             (setf (svref (run-frames run) stop) eval-act
                   (run-depth run) (1+ stop))
             (execute run stop)
             (prog1 (pop-values run nresults)
               (setf done t)))
        (unless done
          (unwind-run run stop sp))))))
