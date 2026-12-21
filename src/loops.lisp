(in-package #:wasm-backend-lisp)

;;; A hot loop is a bounded control-flow tree with one terminal backedge.
;;; Only the instruction list is shared. The runner takes the live activation
;;; and works within one countdown granted by ATTEND.

(defun empty-signature-p (act node)
  (multiple-value-bind (params results) (block-arity act node)
    (and (zerop params) (zerop results))))

(defun loop-header-p (run act label)
  ;; Loop label arity alone only tells us the number of parameters.
  (let* ((parent (second (act-labels act)))
         (node (and parent (car (label-rest parent)))))
    (and node (eq (instruction-op node) :loop)
         (eq (instruction-body node) (label-code label))
         (eq (label-rest label) (label-code label))
         (= (run-sp run) (label-height label))
         (empty-signature-p act node))))

(defun loop-context-p (unit act)
  ;; Even identical code can run in a different instance or recycled label.
  (and (< (loop-unit-max-local unit) (length (act-locals act)))
       (or (not (loop-unit-outer-p unit))
           (let ((outer (second (act-labels act))))
             (and (eq (label-kind outer) :block) (zerop (label-arity outer)))))
       (loop for node in (loop-unit-ifs unit) always (empty-signature-p act node))
       (loop for index in (loop-unit-memories unit)
             for memories = (instance-memories (act-instance act))
             always (and (< index (length memories))
                         (= 32 (lisp-memory-address-bits (aref memories index)))))))

(defun resume-loop-at (act pos)
  (let ((label (first (act-labels act))))
    (setf (label-pos label) pos
          (label-rest label) (nthcdr pos (label-code label)))
    (car (label-rest label))))

(defun resume-loop-arm (act pos arm height)
  "Rebuild one active arm with its parent still pointing at the IF."
  (let* ((node (resume-loop-at act pos))
         (code (if (eq arm :if) (instruction-body node) (instruction-else node))))
    (setf (act-labels act) (open-label arm code height 0 (act-labels act)))))

(defun loop-access-form (op data offset address value spill)
  "Guard an entire access before touching any bytes. On a miss leave the
instruction uncharged and let the interpreter signal with normal restarts."
  (let* ((word (member op '(:i32.load :i32.store)))
         (width (if word 4 1)))
    `(let ((ea (+ (ux ,address 32) ,offset)))
       (when (> (+ ea ,width) (length ,data))
         ,@spill
         (return-from batch))
       (decf left)
       ,(cond
          (value
           `(progn
              ,@(loop for k below width
                      collect `(setf (aref ,data (+ ea ,k))
                                     (ldb (byte 8 ,(* 8 k)) ,value)))))
          (word
           `(sx (logior ,@(loop for k below width
                                collect `(ash (aref ,data (+ ea ,k)) ,(* 8 k))))
                32))
          (t `(aref ,data ea))))))

;;; Temporary builder, discarded before COMPILE. All names are generated
;;; here, never taken from Wasm. Only checked integers enter the templates.
(defstruct loop-builder
  unit locals dirty data literals temps
  (remaining +loop-length+) (spill-budget 256))

(defun loop-local (builder index)
  (let ((unit (loop-builder-unit builder)))
    (setf (loop-unit-max-local unit) (max index (loop-unit-max-local unit))))
  (or (cdr (assoc index (loop-builder-locals builder)))
      (let ((name (gensym "LOCAL")))
        (push (cons index name) (loop-builder-locals builder))
        name)))

(defun loop-data (builder index)
  (or (cdr (assoc index (loop-builder-data builder)))
      (let ((name (gensym "DATA")))
        (push index (loop-unit-memories (loop-builder-unit builder)))
        (push (cons index name) (loop-builder-data builder))
        name)))

(defun loop-spill (builder stack arms pos)
  "Spill bottom first, preserving even operands below an active arm's floor."
  (when (minusp (decf (loop-builder-spill-budget builder)
                      (+ (length stack) (length arms))))
    (throw 'unsupported-loop nil))
  `(,@(reverse arms)
    (resume-loop-at act ,pos)
    ,@(loop for item in (reverse stack) collect `(push-value run ,item))
    (setf (run-isp run) (run-sp run))))

(defun lower-loop-body (builder code &optional floor arms)
  "Return ordered forms and maximum cost. Each arm must preserve the
incoming stack tail by identity. Charge straight runs together, splitting
before guards and at control edges so only executed instructions count."
  (let ((unit (loop-builder-unit builder))
        (stack floor) (forms nil) (pending 0) (cost 0))
    (labels ((decline () (throw 'unsupported-loop nil))
             (emit (form) (push form forms))
             (charge ()
               (when (plusp pending)
                 (emit `(decf left ,pending))
                 (setf pending 0)))
             (take ()
               (when (eq stack floor) (decline))
               (pop stack))
             (produce (form)
               ;; Copy reads immediately, including before a local.tee.
               (let ((name (gensym "OP")))
                 (push name (loop-builder-temps builder))
                 (emit `(setf ,name ,form))
                 (push name stack)))
             (arm (body pos kind)
               (let ((entry `(resume-loop-arm act ,pos ,kind
                                              (+ (run-sp run) ,(length stack)))))
                 (lower-loop-body builder body stack (cons entry arms))))
             (numeric (node)
               (let* ((decoded (or (decode-op node) (decline)))
                      (op (decoded-op decoded))
                      (arg (decoded-operand decoded)))
                 (case op
                   (:local.get (produce (loop-local builder arg)))
                   ((:local.set :local.tee)
                    (let ((value (take)) (name (loop-local builder arg)))
                      (pushnew arg (loop-builder-dirty builder))
                      (emit `(setf ,name ,value))
                      (when (eq op :local.tee) (push value stack))))
                   (:i32.const (push arg stack))
                   ((:f32.const :f64.const)
                    (let ((name (gensym "FLOAT"))
                          (kind (if (eq op :f32.const) :f32 :f64)))
                      (push `(,name (make-wasm-float ,kind ,arg))
                            (loop-builder-literals builder))
                      (push name stack)))
                   (otherwise
                    (let* ((b (take)) (a (take)))
                      (produce (binary-form op a b)))))))
             (memory (node op pos)
               (let* ((memarg (arg node))
                      (index (idx-n (memarg-memory memarg)))
                      (offset (memarg-offset memarg))
                      (spill (loop-spill builder stack arms pos))
                      (value (when (member op '(:i32.store :i32.store8)) (take)))
                      (address (take)))
                 (unless (and (typep index '(unsigned-byte 32))
                              (typep offset '(unsigned-byte 32)))
                   (decline))
                 (let ((form (loop-access-form op (loop-data builder index)
                                               offset address value spill)))
                   (if value (emit form) (produce form))))))
      (loop for (node . more) on code for pos from 0
            for op = (instruction-op node) do
              (when (minusp (decf (loop-builder-remaining builder))) (decline))
              (incf cost)
              (case op
                ((:i32.load :i32.store :i32.load8_u :i32.store8)
                 (charge)
                 (memory node op pos))
                (:if
                 (when (>= (length arms) 6) (decline))
                 (push node (loop-unit-ifs unit))
                 (incf pending)
                 (charge)
                 (let ((condition (take)))
                   (multiple-value-bind (yes a) (arm (instruction-body node) pos :if)
                     (multiple-value-bind (no b) (arm (instruction-else node) pos :else)
                       (incf cost (max a b))
                       (emit `(if (zerop ,condition) (progn ,@no) (progn ,@yes)))))))
                ((:br :br_if)
                 (let ((condition (when (eq op :br_if) (take)))
                       (depth (idx-n (arg node))))
                   (when (or arms stack) (decline))
                   (incf pending)
                   (charge)
                   (cond ((and (null more) (eql depth 0))
                          (emit '(incf done))
                          (when condition
                            (emit `(when (zerop ,condition)
                                     (end-label run act label)
                                     (return-from batch)))))
                         ((and more condition (eql depth 1))
                          (setf (loop-unit-outer-p unit) t)
                          (emit `(unless (zerop ,condition)
                                   (branch run act 1)
                                   (return-from batch))))
                         (t (decline)))))
                (:i32.eqz
                 (incf pending)
                 (produce `(bool (zerop ,(take)))))
                (otherwise
                 (incf pending)
                 (numeric node))))
      (unless (eq stack floor) (decline))
      (charge)
      (values (nreverse forms) cost))))

(defun loop-form (unit act)
  "The real stack and labels stay at the header until an exit. Flush dirty
locals and the exact remaining allowance once, even on a partial iteration."
  (catch 'unsupported-loop
    (let* ((builder (make-loop-builder :unit unit))
           (code (loop-unit-code unit)))
      (multiple-value-bind (body cost) (lower-loop-body builder code)
        (unless (loop-context-p unit act) (return-from loop-form nil))
        (setf (loop-unit-cost unit) cost)
        `(lambda (run act label left)
           (declare (ignorable label) (type fixnum left))
           (let* ((locals (act-locals act))
                  (done 0)
                  ,@(loop for (index . name) in (loop-builder-locals builder)
                          collect `(,name (svref locals ,index)))
                  ,@(loop for (index . name) in (loop-builder-data builder)
                          collect `(,name (lisp-memory-data (frame-memory act ,index))))
                  ,@(loop-builder-literals builder)
                  ,@(loop-builder-temps builder))
             (declare (ignorable locals) (type fixnum done)
                      ,@(loop for (index . name) in (loop-builder-data builder)
                              collect `(type octets ,name)))
             (block batch
               (loop while (>= left ,cost) do ,@body))
             ,@(loop for index in (loop-builder-dirty builder)
                     collect `(setf (svref locals ,index) ,(loop-local builder index)))
             (setf (run-countdown run) left)
             done))))))

(defun run-loop (state unit run act label allowance)
  (when (loop-header-p run act label)
    (let ((runner (generated-runner state unit act)))
      (when (and runner (>= allowance (loop-unit-cost unit))
                 (loop-context-p unit act))
        (let ((done (funcall runner run act label allowance)))
          (when (plusp done)
            (atomic-protocol:atomic-reference-update (tier-state-generated state) #'1+)
            (atomic-protocol:atomic-reference-update (tier-state-loop-runs state) #'1+)
            (atomic-protocol:atomic-reference-update
             (tier-state-loop-iterations state) (lambda (n) (+ n done))))
          ;; Even a partial iteration may have committed stores or moved PC.
          t)))))

(defun run-plan (state run act label allowance)
  (when (eq (label-plan label) :unknown)
    (setf (label-plan label)
          (unless (act-eval-p act) (plan-for state (label-code label)))))
  (let ((plan (label-plan label)))
    (when (and plan (not (act-eval-p act)))
      (or (and (plan-loop plan) (zerop (label-pos label))
               (eq (label-kind label) :loop)
               (run-loop state (plan-loop plan) run act label allowance))
          (and (plan-spans plan)
               (run-span state run act label allowance (plan-spans plan)))))))
