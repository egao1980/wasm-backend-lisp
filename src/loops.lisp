(in-package #:wasm-backend-lisp)

;;; A loop unit owns either a whole iteration or a structured region with
;;; lexical backedges. Only the instruction list is shared. The runner takes
;;; the live activation and works within one countdown granted by ATTEND.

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
       (loop for depth in (loop-unit-exits unit)
             for target = (nth depth (act-labels act))
             always (and target (member (label-kind target) '(:block :loop :if :else))
                         (zerop (label-arity target))))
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
  "Rebuild one active arm or loop with its parent still at the opener."
  (let* ((node (resume-loop-at act pos))
         (code (if (eq arm :else) (instruction-else node) (instruction-body node))))
    (setf (act-labels act) (open-label arm code height 0 (act-labels act)))))

(defun loop-access-form (op data offset address value spill)
  "Guard an entire access before touching any bytes. On a miss leave the
instruction uncharged and let the interpreter signal with normal restarts."
  (let ((width (ecase op
                 ((:i32.load :i32.store) 4)
                 ((:i32.load16_s :i32.load16_u :i32.store16) 2)
                 ((:i32.load8_u :i32.load8_s :i32.store8) 1))))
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
          (t
           (let ((bits `(logior ,@(loop for k below width
                                        collect `(ash (aref ,data (+ ea ,k)) ,(* 8 k))))))
             (if (member op '(:i32.load :i32.load8_s :i32.load16_s))
                 `(sx ,bits ,(* 8 width))
                 bits)))))))

;;; Temporary builder, discarded before COMPILE. All names are generated
;;; here, never taken from Wasm. Only checked integers enter the templates.
(defstruct loop-builder
  unit act profile locals dirty data literals temps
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

(defun dependencies-current-p (dependencies act)
  ;; The function lock covers this check through the last operation in
  ;; the batch. A missing target can guard a cached rejection, too.
  (loop for (index func arity) in dependencies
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

(defun region-comparison (op a b)
  (let ((operator (ecase op
                    (:i32.eq '=) (:i32.ne '/=)
                    ((:i32.lt_s :i32.lt_u) '<) ((:i32.gt_s :i32.gt_u) '>)
                    ((:i32.le_s :i32.le_u) '<=) ((:i32.ge_s :i32.ge_u) '>=))))
    (if (member op '(:i32.lt_u :i32.gt_u :i32.le_u :i32.ge_u))
        `(bool (,operator (ux ,a 32) (ux ,b 32)))
        `(bool (,operator ,a ,b)))))

(defun region-transfer (unit headers depth)
  ;; HEADERS are innermost first. The root is the only physical loop.
  (unless (typep depth '(integer 0 32)) (throw 'unsupported-loop nil))
  (let ((tag (nth depth headers)))
    (if tag
        `((incf edges) (incf done) (go ,tag))
        (let ((real (- depth (1- (length headers)))))
          (pushnew real (loop-unit-exits unit))
          `((when (eq (label-kind (nth ,real (act-labels act))) :loop)
              (incf edges))
            (branch run act ,real)
            (return-from batch))))))

(defun segment-guard (builder code arms pos)
  ;; Each segment ends with a child opener or at the end of this level.
  ;; A child checks its own allowance on every trip. Stop the lookahead
  ;; even for an input list larger than the lowering budget.
  (let ((cost (loop for node in code repeat +region-length+ count t
                    until (eq (instruction-op node) :loop))))
    `(when (< left ,cost)
       ,@(loop-spill builder nil arms pos)
       (return-from batch))))

(defun observe-branch (state run act node)
  "Called only for ordinary compiled-tier branch dispatch. Attribute child
observations to still warming parents, without retaining the activation."
  (let* ((depth (idx-n (arg node)))
         (taken (or (eq (instruction-op node) :br) (not (zerop (peek-value run))))))
    (loop for label in (act-labels act) for level below 8
          for plan = (label-plan label)
          for candidate = (and (plan-p plan) (plan-candidate plan))
          for profile = (and candidate (candidate-profile candidate))
          while (eq (label-kind label) :loop)
          when (and profile (integerp (atomic-protocol:atomic-reference-value
                                       (region-promotion candidate))))
          do (concurrency-protocol:with-lock ((tier-state-lock state))
               (when (and (owned-p state plan)
                          (integerp (atomic-protocol:atomic-reference-value
                                     (region-promotion candidate))))
                 (when (and taken (eql depth level) (< (edge-profile-backedges profile) 255))
                   (incf (edge-profile-backedges profile)))
                 (let ((site (assoc node (edge-profile-sites profile))))
                   (when (and (null site) (< (length (edge-profile-sites profile)) +region-length+))
                     (setf site (list node 0 0))
                     (push site (edge-profile-sites profile)))
                   (when site
                     (if taken
                         (when (< (second site) 255) (incf (second site)))
                         (when (< (third site) 255) (incf (third site)))))))))))

(defun lower-loop-body (builder code &optional floor arms bindings path headers)
  "Return ordered forms and maximum cost. Each arm must preserve the
incoming stack tail by identity. Charge straight runs together, splitting
before guards and at control edges so only executed instructions count.
A non-NIL BINDINGS denotes a pure inline callee. It starts with an empty
virtual stack and maps local indices to immutable operand names or literals."
  (let ((unit (loop-builder-unit builder))
        (stack floor) (forms nil) (cold nil) (pending 0) (cost 0))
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
             (transfer (node depth condition)
               (let* ((path (region-transfer unit headers depth))
                      (site (assoc node (edge-profile-sites (loop-builder-profile builder)))))
                 ;; Emit the common successor inline and send the other
                 ;; to a guarded continuation. Neither path is speculative.
                 (cond ((null condition) (mapc #'emit path))
                       ((and site (> (second site) (third site)))
                        (let ((skip (gensym "FALLTHROUGH")))
                          (emit `(when (zerop ,condition) (go ,skip)))
                          (mapc #'emit path)
                          (emit skip)))
                       (t
                        (let ((exit (gensym "TAKEN")))
                          (emit `(unless (zerop ,condition) (go ,exit)))
                          (push (cons exit path) cold))))))
             (child (node pos more)
               (when (or (null headers) stack (>= (length headers) 8)
                         (null (instruction-body node)))
                 (decline))
               (push node (loop-unit-ifs unit))
               (incf pending)
               (charge)
               (let ((entry `(resume-loop-arm act ,pos :loop (run-sp run))))
                 (mapc #'emit
                       (lower-loop-body builder (instruction-body node) nil
                                        (cons entry arms) nil nil
                                        (cons (gensym "CHILD") headers))))
               (when more (emit (segment-guard builder more arms (1+ pos)))))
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
                      (value (when (member op '(:i32.store :i32.store8 :i32.store16)) (take)))
                      (address (take)))
                 (unless (and (typep index '(unsigned-byte 32))
                              (typep offset '(unsigned-byte 32)))
                   (decline))
                 (let ((form (loop-access-form op (loop-data builder index)
                                               offset address value spill)))
                   (if value (emit form) (produce form))))))
      (when headers
        (emit (first headers))
        (emit (segment-guard builder code arms 0))
        (when arms (emit '(setf nested-p t))))
      (loop for (node . more) on code for pos from 0
            for op = (instruction-op node) do
              (when (minusp (decf (loop-builder-remaining builder))) (decline))
              (incf cost)
              (when (or (and headers (member op '(:call :if)))
                        (and (or bindings (not (loop-unit-loop-p unit))) (member op '(:if :br :br_if))))
                (decline))
              (case op
                (:call (inline-call node))
                (:loop (child node pos more))
                ((:i32.eq :i32.ne :i32.lt_s :i32.lt_u :i32.gt_s :i32.gt_u
                  :i32.le_s :i32.le_u :i32.ge_s :i32.ge_u)
                 (unless headers (decline))
                 (incf pending)
                 (let* ((b (take)) (a (take)))
                   (produce (region-comparison op a b))))
                ((:i32.load :i32.store :i32.load8_u :i32.store8 :i32.load8_s :i32.load16_s :i32.load16_u :i32.store16)
                 (when bindings (decline))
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
                   (when (or (and arms (null headers)) stack) (decline))
                   (incf pending)
                   (charge)
                   (cond (headers
                          (when (and more (null condition)) (decline))
                          (transfer node depth condition))
                         ((and (null more) (eql depth 0))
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
      (if headers
          (let ((exit (gensym "END")))
            ;; A balanced fallthrough closes only this lexical loop.
            (values
             (list `(tagbody
                      ,@(nreverse forms)
                      (incf done)
                      ,@(if arms
                            `((go ,exit))
                            '((end-label run act label) (return-from batch)))
                      ,@(loop for path in (nreverse cold) append path)
                      ,exit))
             cost))
          (values (nreverse forms) cost (first stack))))))

(defun loop-form (unit act &optional profile)
  "The real stack and labels stay at the header until an exit. Flush dirty
locals and the exact remaining allowance once, even on a partial iteration."
  (catch 'unsupported-loop
    (let* ((builder (make-loop-builder :unit unit :act act :profile profile
                                       :remaining (if profile +region-length+ +loop-length+)))
           (code (loop-unit-code unit)))
      (setf (loop-unit-region-p unit) (not (null profile)))
      (multiple-value-bind (body cost)
          (lower-loop-body builder code nil nil nil nil (and profile (list (gensym "ROOT"))))
        (unless (loop-context-p unit act) (return-from loop-form (values nil :context)))
        (setf (loop-unit-cost unit) (if profile 1 cost))
        `(lambda (run act label left)
           (declare (ignorable label) (type fixnum left))
           (let* ((locals (act-locals act))
                  (done 0) (calls 0)
                  ,@(when profile '((initial left) (edges 0) (nested-p nil)))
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
               ,(if (and (not profile) (loop-unit-loop-p unit))
                    `(loop while (>= left ,cost) do ,@body)
                    `(progn ,@body)))
             ,@(loop for index in (loop-builder-dirty builder)
                     collect `(setf (svref locals ,index) ,(loop-local builder index)))
             (setf (run-countdown run) left)
             ,(if profile
                  '(when (< left initial) (values done calls edges nested-p))
                  '(values done calls))))))))

(defun candidate-header-p (candidate run act label)
  (if (candidate-loop-p candidate)
      (and (eq (label-kind label) :loop) (loop-header-p run act label))
      (and (eq (label-kind label) :body)
           (= (run-sp run) (act-base act))
           (eq (label-rest label) (label-code label)))))

(defun analyze-admission (entry template prior run act label)
  ;; A syntactic CALL or branch is only a hint. Validate candidate-only
  ;; plans before spending a slot. A retired template already passed
  ;; this test. Actual promotion always lowers against current targets.
  (when template
    (let* ((plan (activate-plan entry template))
           (candidate (plan-candidate plan))
           (spans (plan-spans plan)))
      (cond ((or (null candidate) (and spans (not (candidate-profile candidate)))) plan)
            ((not (candidate-header-p candidate run act label))
             (values (and spans plan) :seen))
            ((eq prior :retired) plan)
            (t
             (multiple-value-bind (form unit transient) (candidate-form candidate act)
               (cond (form plan)
                     (spans
                      (unless (or transient (loop-unit-dependencies unit))
                        (setf (plan-candidate plan) nil))
                      plan)
                     (transient (values nil :seen))
                     (t (values nil (loop-unit-dependencies unit))))))))))

(defun admit-plan (state entry prior run act label)
  (let ((ticket (make-admission-ticket))
        (finished nil))
    (unless (reserve-admission state entry prior ticket)
      (return-from admit-plan (bypass-entry entry)))
    (unwind-protect
         (let ((template (or (plan-entry-template entry)
                             (prepare-plan (plan-entry-code entry)
                                           (plan-entry-context entry)
                                           (tier-state-compile-p state)))))
           (multiple-value-bind (plan rejection)
               (analyze-admission entry template prior run act label)
             (prog1 (finish-admission state entry prior ticket template plan rejection)
               (setf finished t))))
      (unless finished
        (concurrency-protocol:with-lock ((tier-state-lock state))
          (when (eq ticket (plan-entry-decision entry))
            (publish-decision entry prior)))))))

(defun plan-for (state run act label)
  (let* ((code (label-code label))
         (kind (label-kind label))
         (context (if (eq kind :body) (act-nresults act) kind))
         (stripes (tier-state-stripes state))
         (stripe (svref stripes (mod (sxhash (car code)) (length stripes)))))
    (multiple-value-bind (result prior) (probe-plan stripe context code)
      (cond ((eq result :missing)
             (remember-observation state stripe context code)
             (and (eq context :loop) :retry))
            ((not (plan-entry-p result)) result)
            ((and (consp prior)
                  (concurrency-protocol:with-lock ((instance-function-lock (act-instance act)))
                    (dependencies-current-p prior act)))
             (bypass-entry result prior))
            (t (admit-plan state result prior run act label))))))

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
            (multiple-value-bind (done calls edges nested-p)
                (if (loop-unit-dependencies unit)
                    (concurrency-protocol:with-lock ((instance-function-lock (act-instance act)))
                      (if (dependencies-current-p (loop-unit-dependencies unit) act)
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
                (when edges
                  (atomic-protocol:atomic-reference-update (tier-state-region-runs state) #'1+)
                  (atomic-protocol:atomic-reference-update
                   (tier-state-region-backedges state) (lambda (n) (+ n edges)))
                  (when nested-p
                    (atomic-protocol:atomic-reference-update (tier-state-nested-region-runs state) #'1+)))
                (when (or edges (plusp done))
                  (atomic-protocol:atomic-reference-update (tier-state-generated state) #'1+)
                  (when (and (plusp done) (loop-unit-loop-p unit))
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
      ;; Only compiled plans have a candidate. An ordinary branch cannot
      ;; be part of a span, so its exact outcome is now observable.
      (when (plan-candidate plan)
        (when (and (zerop (label-pos label))
                   (run-unit state plan run act label allowance))
          (return-from run-plan t))
        (let ((node (car (label-rest label))))
          (when (member (instruction-op node) '(:br :br_if))
            (observe-branch state run act node))))
      (and (plan-spans plan)
           (run-span state run act label allowance plan)))))
