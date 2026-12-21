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
  unit act locals dirty data literals temps
  (local-budget 64)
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

(defun inline-i32-p (type)
  (and (typep type 'num-type) (eq (num-type-kind type) :i32)))

(defun inline-target (act index)
  "Resolve against the running instance, never an import or the caller itself.
The only supported signature variation is the number of i32 parameters."
  (let* ((instance (act-instance act))
         (funcs (instance-funcs instance))
         (cell (and (< index (length funcs)) (aref funcs index))))
    (when (and (typep cell 'lisp-function)
               (eq (cell-instance cell) instance)
               (= (idx-n (cell-idx cell)) index)
               (not (eq cell (act-cell act)))
               (<= 1 (cell-nparams cell) 2)
               (= (cell-nresults cell) 1)
               (every #'inline-i32-p (cell-params cell))
               (inline-i32-p (first (cell-results cell))))
      cell)))

(defun dependencies-current-p (unit act)
  ;; The function lock covers this check through the last operation in
  ;; the batch. A missing target can guard a cached rejection, too.
  (loop for (index func arity) in (loop-unit-dependencies unit)
        for cell = (inline-target act index)
        always (and (eq func (and cell (cell-func cell)))
                    (eql arity (and cell (cell-nparams cell))))))

(defun inline-locals (builder index path)
  "Check one edge and allocate its compile-time local mapping. Count repeated
sites separately against both budgets, even across mutually exclusive arms."
  (unless (and (typep index '(unsigned-byte 32)) (< (length path) 4))
    (throw 'unsupported-loop nil))
  (let* ((unit (loop-builder-unit builder))
         (cell (inline-target (loop-builder-act builder) index))
         (func (and cell (cell-func cell)))
         (arity (and cell (cell-nparams cell))))
    (pushnew (list index func arity) (loop-unit-dependencies unit) :key #'first)
    (unless (and cell (not (member cell path)))
      (throw 'unsupported-loop nil))
    (let ((size (+ arity (length (cell-locals cell)))))
      (unless (and (not (minusp (decf (loop-builder-local-budget builder) size)))
                   (every (lambda (slot) (inline-i32-p (cdr slot))) (func-locals func)))
        (throw 'unsupported-loop nil))
      (setf (loop-unit-extra-depth unit)
            (max (loop-unit-extra-depth unit) (1+ (length path))))
      (values cell (make-array size :initial-element 0)))))

(defun lower-loop-body (builder code &optional floor arms bindings path)
  "Return ordered forms and maximum cost. Each arm must preserve the
incoming stack tail by identity. Charge straight runs together, splitting
before guards and at control edges so only executed instructions count.
A non-NIL BINDINGS denotes a pure inline callee. It starts with an empty
virtual stack and maps local indices to immutable operand names or literals."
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
             (inline-call (node)
               (multiple-value-bind (cell locals)
                   (inline-locals builder (idx-n (arg node)) path)
                 (loop for i downfrom (1- (cell-nparams cell)) to 0
                       do (setf (svref locals i) (take)))
                 (multiple-value-bind (body extra result)
                     (lower-loop-body builder (func-body (cell-func cell))
                                      nil nil locals (cons cell path))
                   (incf cost extra)
                   (incf pending)
                   (charge)
                   (mapc #'emit body)
                   (emit '(incf calls))
                   (push result stack))))
             (numeric (node)
               (let* ((decoded (or (decode-op node) (decline)))
                      (op (decoded-op decoded))
                      (arg (decoded-operand decoded)))
                 (when bindings
                   (unless (case op
                             ((:local.get :local.set :local.tee) (< arg (length bindings)))
                             ((:i32.const :i32.add :i32.sub :i32.mul :i32.shl
                               :i32.and :i32.or :i32.xor) t))
                     (decline)))
                 (case op
                   (:local.get
                    (if bindings
                        (push (svref bindings arg) stack)
                        (produce (loop-local builder arg))))
                   ((:local.set :local.tee)
                    (let ((value (take)))
                      (if bindings
                          (setf (svref bindings arg) value)
                          (progn
                            (pushnew arg (loop-builder-dirty builder))
                            (emit `(setf ,(loop-local builder arg) ,value))))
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
              (when (or (and bindings (member op '(:i32.load :i32.store :i32.load8_u :i32.store8)))
                        (and (or bindings (not (loop-unit-loop-p unit))) (member op '(:if :br :br_if))))
                (decline))
              (case op
                (:call (inline-call node))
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
      (charge)
      (cond (bindings
             (unless (and stack (null (cdr stack))) (decline)))
            ((loop-unit-loop-p unit)
             (unless (eq stack floor) (decline)))
            (t
             (unless (= (length stack) (act-nresults (loop-builder-act builder))) (decline))
             (dolist (item (reverse stack)) (emit `(push-value run ,item)))
             (emit `(setf (label-pos label) ,(length code) (label-rest label) nil))
             (emit '(incf done))))
      (values (nreverse forms) cost (first stack)))))

(defun loop-form (unit act)
  "The real stack and labels stay at the header until an exit. Flush dirty
locals and the exact remaining allowance once, even on a partial iteration."
  (catch 'unsupported-loop
    (let* ((builder (make-loop-builder :unit unit :act act))
           (code (loop-unit-code unit)))
      (multiple-value-bind (body cost) (lower-loop-body builder code)
        (unless (loop-context-p unit act) (return-from loop-form (values nil :context)))
        (setf (loop-unit-cost unit) cost)
        `(lambda (run act label left)
           (declare (ignorable label) (type fixnum left))
           (let* ((locals (act-locals act))
                  (done 0) (calls 0)
                  ,@(loop for (index . name) in (loop-builder-locals builder)
                          collect `(,name (svref locals ,index)))
                  ,@(loop for (index . name) in (loop-builder-data builder)
                          collect `(,name (lisp-memory-data (frame-memory act ,index))))
                  ,@(loop-builder-literals builder)
                  ,@(loop-builder-temps builder))
             (declare (ignorable locals) (type fixnum done calls)
                      ,@(loop for (index . name) in (loop-builder-data builder)
                              collect `(type octets ,name)))
             (block batch
               ,(if (loop-unit-loop-p unit)
                    `(loop while (>= left ,cost) do ,@body)
                    `(progn ,@body)))
             ,@(loop for index in (loop-builder-dirty builder)
                     collect `(setf (svref locals ,index) ,(loop-local builder index)))
             (setf (run-countdown run) left)
             (values done calls)))))))

(defun candidate-header-p (candidate run act label)
  (if (candidate-loop-p candidate)
      (and (eq (label-kind label) :loop) (loop-header-p run act label))
      (and (eq (label-kind label) :body)
           (= (run-sp run) (act-base act))
           (eq (label-rest label) (label-code label)))))

(defun analyze-admission (state entry run act label)
  "A syntactic CALL or branch is only a hint. Verify a candidate-only
plan before spending a slot. Never keep a generated form in history."
  (let ((prior (cdr entry)))
    (when (and (loop-unit-p prior)
               (concurrency-protocol:with-lock ((instance-function-lock (act-instance act)))
                 (dependencies-current-p prior act)))
      (return-from analyze-admission (values nil prior))))
  (let ((plan (prepare-plan (car entry) (tier-state-compile-p state))))
    (cond ((or (null plan) (plan-spans plan)) plan)
          ((not (candidate-header-p (plan-candidate plan) run act label))
           (values nil :seen))
          (t
           (multiple-value-bind (form unit transient)
               (candidate-form (plan-candidate plan) act)
             (cond (form plan)
                   (transient (values nil :seen))
                   (t (values nil (and (loop-unit-dependencies unit) unit)))))))))

(defun plan-for (state run act label)
  (multiple-value-bind (plan entry index)
      (check-admission state (label-code label) (eq (label-kind label) :loop))
    (if entry
        (multiple-value-bind (new verdict) (analyze-admission state entry run act label)
          (finish-admission state entry index new verdict))
        plan)))

(defun run-unit (state plan run act label allowance)
  (let ((candidate (plan-candidate plan)))
    (when (candidate-header-p candidate run act label)
      (let ((unit (generated-runner state plan candidate act)) stale-p)
        (when unit
          (flet ((execute-unit ()
                   (when (and (loop-unit-runner unit)
                              (>= allowance (loop-unit-cost unit))
                              (<= (+ (run-depth run) (loop-unit-extra-depth unit))
                                  (run-max-depth run))
                              (loop-context-p unit act))
                     (funcall (loop-unit-runner unit) run act label allowance))))
            (multiple-value-bind (done calls)
                (if (loop-unit-dependencies unit)
                    (concurrency-protocol:with-lock ((instance-function-lock (act-instance act)))
                      (if (dependencies-current-p unit act)
                          (execute-unit)
                          (progn (setf stale-p t) nil)))
                    (execute-unit))
              (when stale-p (invalidate-unit state candidate unit))
              ;; NIL declines before execution. Zero may have committed stores,
              ;; inlined calls or moved the PC without completing an iteration.
              (when done
                (when (plusp calls)
                  (atomic-protocol:atomic-reference-update
                   (tier-state-inlined-calls state) (lambda (n) (+ n calls))))
                (when (plusp done)
                  (atomic-protocol:atomic-reference-update (tier-state-generated state) #'1+)
                  (when (loop-unit-loop-p unit)
                    (atomic-protocol:atomic-reference-update (tier-state-loop-runs state) #'1+)
                    (atomic-protocol:atomic-reference-update
                     (tier-state-loop-iterations state) (lambda (n) (+ n done)))))
                t))))))))

(defun run-plan (state run act label allowance)
  ;; One lookup per label, plus another at a loop backedge after a first
  ;; miss. Interior instruction dispatch is never evidence for admission.
  (when (or (eq (label-plan label) :unknown)
            (and (eq (label-plan label) :retry) (zerop (label-pos label))))
    (setf (label-plan label)
          (unless (act-eval-p act) (plan-for state run act label))))
  (let ((plan (label-plan label)))
    (when (and (plan-p plan) (not (act-eval-p act)))
      (when (zerop (label-pos label)) (note-reuse plan))
      (or (and (plan-candidate plan) (zerop (label-pos label))
               (run-unit state plan run act label allowance))
          (and (plan-spans plan)
               (run-span state run act label allowance plan))))))
