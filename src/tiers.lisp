(in-package #:wasm-backend-lisp)

;;; Plans hold spans and a possible whole loop or straight-line caller,
;;; keyed by original instruction list identity. The latter two share the
;;; lowerer and dependency guards. Spans stop before memory, control flow
;;; or traps. All use the interpreter's bit-exact float operations.

(defconstant +plan-length+ 256)
(defconstant +span-length+ 32)
(defstruct (decoded (:constructor decoded (op handler operand)))
  op handler operand)

(defstruct region
  ;; Under the tier lock, credit for a completed negative countdown.
  (visit-target 8)
  ;; A countdown, :BUSY, NIL (declined or retired), a guarded rejection
  ;; (runnerless loop unit) or a published translation.
  (promotion (atomic-protocol:make-atomic-reference :value 8)))

(defstruct (span-state (:include region)) spec)

(defconstant +loop-length+ 64)

(defconstant +region-length+ 192) ; below +PLAN-LENGTH+, so the tail is complete

(defstruct edge-profile
  ;; Sites contain only original instruction identities and saturated counts.
  (backedges 0) sites)

(defun region-instruction-p (node)
  ;; Keep the old loop builder's fast path, including calls and IF arms.
  (case (instruction-op node)
    ((:br :br_if) (not (member (idx-n (arg node)) '(0 1))))
    ((:loop :i32.load8_s :i32.load16_s :i32.load16_u :i32.store16
      :i32.eq :i32.ne :i32.lt_s :i32.lt_u :i32.gt_s :i32.gt_u
      :i32.le_s :i32.le_u :i32.ge_s :i32.ge_u) t)))

(defstruct (candidate (:include region))
  code loop-p profile size)

(defstruct loop-unit
  ;; Publish a fresh unit with its guards, never change a running version.
  code loop-p runner cost (max-local -1) memories ifs outer-p
  dependencies (extra-depth 0) region-p exits)

(defstruct resident
  index
  (score (atomic-protocol:make-atomic-reference :value 1)))

(defstruct (translation (:include resident))
  region runner)

;; Immutable decode results. Neither structures nor their contents
;; point to a live region, a lowered unit or its inline dependencies.
(defstruct span-spec ops tail max-local)
(defstruct plan-template spans size profile-p)

(defstruct plan-entry
  stripe context code template
  ;; Only the stripe lock protects the admission countdown. Decisions
  ;; are a live plan, NIL (rejected), a dependency list or a keyword.
  (wait 0) (decision :seen))

(defstruct admission-ticket)

(defstruct (plan (:include resident))
  owner spans candidate
  ;; A published directory and its pages never change. Only promotion
  ;; state inside each page is mutable, and only within this residency.
  (span-states (atomic-protocol:make-atomic-reference :value nil)))

(defun decode-op (node)
  "Only nontrapping operations. Each handler takes RUN, ACT and its
resolved operand. A binary handler accepts the original node."
  (let ((op (instruction-op node))
        (arg (first (instruction-args node))))
    (case op
      ((:local.get :local.set :local.tee)
       (let ((index (idx-n arg)))
         (when (typep index '(unsigned-byte 32))
           (decoded op
                    (ecase op
                      (:local.get (lambda (run act i)
                                    (push-value run (svref (act-locals act) i))))
                      (:local.set (lambda (run act i)
                                    (setf (svref (act-locals act) i) (pop-value run))))
                      (:local.tee (lambda (run act i)
                                    (setf (svref (act-locals act) i) (peek-value run)))))
                    index))))
      (:i32.const
       (when (typep arg '(signed-byte 32))
         (decoded op (lambda (run act value)
                       (declare (ignore act))
                       (push-value run value))
                  arg)))
      ((:f32.const :f64.const)
       (let ((single (eq op :f32.const)))
         (when (typep arg (if single '(unsigned-byte 32) '(unsigned-byte 64)))
           (decoded op (if single
                           (lambda (run act bits)
                             (declare (ignore act))
                             (push-value run (make-wasm-float :f32 bits)))
                           (lambda (run act bits)
                             (declare (ignore act))
                             (push-value run (make-wasm-float :f64 bits))))
                    arg))))
      ((:f32.add :f32.sub :f32.mul :f64.add :f64.sub :f64.mul
        :i32.add :i32.sub :i32.mul :i32.and :i32.or :i32.xor :i32.shl)
       (decoded op (op-handler op) node)))))

(defun count-candidate-nodes (code)
  ;; Bound both recursion and the combined walk of all nested bodies.
  (let ((size 0))
    (labels ((visit (body depth)
               (when (> depth 8) (return-from count-candidate-nodes +region-length+))
               (dolist (node body)
                 (when (>= (incf size) +region-length+)
                   (return-from count-candidate-nodes +region-length+))
                 (case (instruction-op node)
                   (:loop (visit (instruction-body node) (1+ depth)))
                   (:if (visit (instruction-body node) (1+ depth))
                        (visit (instruction-else node) (1+ depth)))))))
      (visit code 1)
      size)))

(defun prepare-plan (code context compile-p)
  "Inspect only the bounded prefix. Interior positions and unsupported
instructions have no entry, so even partial execution resumes precisely."
  (let* ((size (loop for tail on code repeat +plan-length+ count t))
         (plan (make-array size :initial-element nil))
         (start 0)
         (ops nil)
         (max-local -1))
    (flet ((finish (end tail)
             ;; Avoid dispatch overhead on very short fragments between slow
             ;; instructions. A whole three-op body can still be worthwhile.
             (when (or (>= (- end start) 4)
                       (and (zerop start) (null tail) (= end 3)))
               (setf (svref plan start)
                     (make-span-spec :ops (coerce (nreverse ops) 'simple-vector)
                                     :tail tail :max-local max-local)))
             (setf ops nil max-local -1 start end)))
      (loop for tail on code for pos below size
            for op = (decode-op (car tail)) do
              (if op
                  (progn
                    (push op ops)
                    (when (member (decoded-op op) '(:local.get :local.set :local.tee))
                      (setf max-local (max max-local (decoded-operand op))))
                    (when (or (= (1+ pos) size) (= (- (1+ pos) start) +span-length+))
                      (finish (1+ pos) (cdr tail))))
                  (progn
                    (finish pos tail)
                    (setf start (1+ pos))))))
    (let* ((spans (and (some #'identity plan) plan))
           (loop-p (eq context :loop))
           (candidate-p
             (and compile-p (<= 1 size +region-length+)
                  (if loop-p
                      (member (instruction-op (nth (1- size) code)) '(:br :br_if))
                      (and (integerp context) (<= size +loop-length+)
                           (find :call code :key #'instruction-op))))))
      (when (or spans candidate-p)
        (make-plan-template
         :spans spans
         :size (and candidate-p (count-candidate-nodes code))
         :profile-p (and candidate-p loop-p
                         (or (> size +loop-length+)
                             (some #'region-instruction-p code))))))))

(defun activate-plan (entry template)
  ;; A live frame may keep this residency after eviction. Only immutable
  ;; data can be shared with the next one.
  (let ((size (plan-template-size template)))
    (make-plan :owner entry
               :spans (plan-template-spans template)
               :candidate (when size
                            (make-candidate
                             :code (plan-entry-code entry)
                             :size size :loop-p (eq :loop (plan-entry-context entry))
                             :profile (when (plan-template-profile-p template)
                                        (make-edge-profile)))))))

(defun note-reuse (entry)
  ;; Approximate under contention. A late hit only touches the old version.
  (let* ((score (resident-score entry))
         (n (atomic-protocol:atomic-reference-value score)))
    (when (< n 31)
      (atomic-protocol:atomic-reference-compare-and-set score n (1+ n)))))

(defun sample-victim (cache probes)
  ;; Spread the sample across nonadjacent slots. The stride and the two
  ;; sample sizes are odd, so every slot gets a turn as the first one
  ;; in these power-of-two caches. Age just that slot to avoid erasing
  ;; evidence of reuse faster when sampling more candidates.
  (let ((slots (residency-slots cache))
        (i (residency-cursor cache))
        (least 32)
        victim)
    (dotimes (j probes)
      (let* ((entry (svref slots i))
             (score (resident-score entry))
             (n (atomic-protocol:atomic-reference-value score)))
        (when (< n least) (setf least n victim entry))
        (when (zerop j)
          (atomic-protocol:atomic-reference-compare-and-set score n (ash n -1)))
        (setf i (mod (+ i 13) (length slots)))))
    (setf (residency-cursor cache) i)
    victim))

(defun install-resident (state cache entry sample-size)
  "Under the tier lock, consume a free slot or replace one sampled victim."
  (let* ((slots (residency-slots cache))
         (free (residency-free cache))
         (probes (if free 1 sample-size))
         (old (unless free (sample-victim cache probes)))
         (index (or free (resident-index old))))
    (if free
        (progn
          (setf (residency-free cache) (svref slots free))
          (incf (residency-count cache)))
        (setf (resident-index old) nil))
    (setf (resident-index entry) index
          (svref slots index) entry)
    (incf (tier-state-replacement-decisions state))
    (incf (tier-state-replacement-probes state) probes)
    (setf (tier-state-max-replacement-probes state)
          (max probes (tier-state-max-replacement-probes state)))
    old))

(defun release-resident (cache entry)
  ;; Independent removal only. A displaced slot is already in use.
  (let ((index (resident-index entry)))
    (setf (svref (residency-slots cache) index) (residency-free cache)
          (residency-free cache) index
          (resident-index entry) nil)
    (decf (residency-count cache))))

(defun forget-region (state region capacity-p)
  "Detach any translation from the unit cache and retire the promotion slot."
  (let* ((slot (region-promotion region))
         (entry (atomic-protocol:atomic-reference-value slot)))
    (atomic-protocol:atomic-reference-swap slot nil)
    (when (translation-p entry)
      (release-resident (tier-state-unit-cache state) entry)
      (when capacity-p (incf (tier-state-compilation-evictions state))))))

(defun publish-decision (entry decision &optional (delay 9))
  ;; Every change holds the tier lock then one stripe. Readers can
  ;; therefore use either lock, including ownership checks by compilers.
  (concurrency-protocol:with-lock ((plan-stripe-lock (plan-entry-stripe entry)))
    (when (eq decision :retired) (setf (plan-entry-wait entry) delay))
    (setf (plan-entry-decision entry) decision)))

(defun remove-plan (state plan capacity-p &optional (decision :retired))
  (when (plan-candidate plan)
    (forget-region state (plan-candidate plan) capacity-p))
  (let ((pages (atomic-protocol:atomic-reference-swap (plan-span-states plan) nil)))
    (when pages
      (loop for page across pages when page do
        (loop for region across page when region do
          (forget-region state region capacity-p)))))
  (when capacity-p (incf (tier-state-plan-evictions state)))
  ;; A recurring scan can repeatedly displace hot plans. Require more
  ;; visits to return after sustained turnover. The bounded countdown
  ;; still lets a loop warm up at its backedge within a single call.
  (let ((n (tier-state-plan-evictions state)))
    (publish-decision (plan-owner plan) decision
                      (cond ((>= n (* 32 +plan-limit+)) 1023)
                            ((>= n (* 2 +plan-limit+)) 127)
                            (t 9)))))

(defun install-plan (state plan)
  (let ((old (install-resident state (tier-state-plan-cache state) plan 5)))
    (when old (remove-plan state old t))
    (publish-decision (plan-owner plan) plan)))

(defun install-translation (state region runner)
  ;; Sample more candidates in the smaller cache of generated units.
  (let* ((entry (make-translation :region region :runner runner))
         (old (install-resident state (tier-state-unit-cache state) entry 7)))
    (when old
      (atomic-protocol:atomic-reference-swap (region-promotion (translation-region old)) 8)
      (incf (tier-state-compilation-evictions state)))
    (atomic-protocol:atomic-reference-swap (region-promotion region) entry)))

(defun find-plan-entry (stripe context code)
  ;; Under the stripe lock. Body result counts are integers, other
  ;; contexts are label keywords. No list traversal or composite key.
  (let ((table (gethash context (plan-stripe-tables stripe))))
    (and table (gethash code table))))

(defun unlink-inactive-entry (entry)
  ;; The deterministic ring is global to this engine. Skip active
  ;; owners (at most +PLAN-LIMIT+), regardless of stripe distribution.
  (unless (plan-p (plan-entry-decision entry))
    (let* ((stripe (plan-entry-stripe entry))
           (tables (plan-stripe-tables stripe))
           (context (plan-entry-context entry)))
      (concurrency-protocol:with-lock ((plan-stripe-lock stripe))
        (let ((table (gethash context tables)))
          (remhash (plan-entry-code entry) table)
          (when (zerop (hash-table-count table)) (remhash context tables))
          (setf (plan-entry-decision entry) :expired))))))

(defun remember-observation (state stripe context code)
  ;; First sighting always bypasses, even if another reader won the race.
  (concurrency-protocol:with-lock ((tier-state-lock state))
    (unless (concurrency-protocol:with-lock ((plan-stripe-lock stripe))
              (find-plan-entry stripe context code))
      (loop with slots = (tier-state-index state)
            for i = (tier-state-cursor state)
            for old = (svref slots i) do
              (setf (tier-state-cursor state) (mod (1+ i) (length slots)))
              (when (or (null old) (unlink-inactive-entry old))
                (let* ((tables (plan-stripe-tables stripe))
                       (entry (make-plan-entry
                               :code code :stripe stripe :context context
                               :wait (if (null (residency-free (tier-state-plan-cache state))) 8 0))))
                  (unless old (incf (tier-state-index-count state)))
                  (concurrency-protocol:with-lock ((plan-stripe-lock stripe))
                    (let ((table (or (gethash context tables)
                                     (setf (gethash context tables)
                                           (make-hash-table :test #'eq)))))
                      (setf (gethash code table) entry (svref slots i) entry)))
                  (return)))))))

(defun probe-plan (*probe-stripe* *probe-context* *probe-code*)
  ;; Bind lookup inputs for the synchronous lock callback. Its body
  ;; now has no captured variables, avoiding a heap closure per label.
  ;; Nested calls and unwinds automatically restore the outer bindings.
  (declare (special *probe-stripe* *probe-context* *probe-code*))
  ;; Only cold observations, reactivation and guarded negatives need
  ;; more work. An existing loop may retry at its next backedge.
  (concurrency-protocol:with-lock ((plan-stripe-lock *probe-stripe*))
    (let* ((entry (find-plan-entry *probe-stripe* *probe-context* *probe-code*))
           (decision (and entry (plan-entry-decision entry))))
      (cond ((plan-p decision)
             (incf (plan-stripe-hits *probe-stripe*))
             decision)
            ((null entry)
             (incf (plan-stripe-bypasses *probe-stripe*))
             :missing)
            ((null decision)
             (incf (plan-stripe-skips *probe-stripe*))
             (incf (plan-stripe-bypasses *probe-stripe*))
             nil)
            ((or (plusp (plan-entry-wait entry)) (admission-ticket-p decision))
             (when (plusp (plan-entry-wait entry)) (decf (plan-entry-wait entry)))
             (incf (plan-stripe-bypasses *probe-stripe*))
             (and (eq *probe-context* :loop) :retry))
            (t (values entry decision))))))

(defun bypass-entry (entry &optional guard)
  (let ((stripe (plan-entry-stripe entry)))
    (concurrency-protocol:with-lock ((plan-stripe-lock stripe))
      (when (and guard (eq guard (plan-entry-decision entry)))
        (incf (plan-stripe-skips stripe)))
      (incf (plan-stripe-bypasses stripe))))
  nil)

(defun reserve-admission (state entry prior ticket)
  (concurrency-protocol:with-lock ((tier-state-lock state))
    (when (eq prior (plan-entry-decision entry))
      (unless (plan-entry-template entry) (incf (tier-state-preparations state)))
      (publish-decision entry ticket))))

(defun finish-admission (state entry prior ticket template plan rejection)
  ;; An evicted ticket can never publish over a later observation.
  (concurrency-protocol:with-lock ((tier-state-lock state))
    (if (eq ticket (plan-entry-decision entry))
        (progn
          (setf (plan-entry-template entry) template)
          (if plan
              (prog1 (install-plan state plan)
                (when (eq prior :retired) (incf (tier-state-restores state))))
              (progn (publish-decision entry rejection) (bypass-entry entry))))
        (bypass-entry entry))))

(defun binary-form (op a b)
  (ecase op
    ((:f32.add :f64.add) `(f-add ,a ,b))
    ((:f32.sub :f64.sub) `(f-sub ,a ,b))
    ((:f32.mul :f64.mul) `(f-mul ,a ,b))
    (:i32.add `(sx (+ ,a ,b) 32))
    (:i32.sub `(sx (- ,a ,b) 32))
    (:i32.mul `(sx (* ,a ,b) 32))
    (:i32.and `(logand ,a ,b))
    (:i32.or  `(logior ,a ,b))
    (:i32.xor `(logxor ,a ,b))
    (:i32.shl `(sx (ash ,a (mod ,b 32)) 32))))

(defun span-form (ops)
  "Only checked integers from DECODE-OP enter the templates. Bind reads
and writes in instruction order, including reads before a local changes.
The virtual stack contains lexical names or integers. Consume any inputs
from the real stack and push surviving outputs using normal stack growth."
  (let (stack bindings)
    (labels ((bind-value (form)
               (let ((name (gensym)))
                 (push (list name form) bindings)
                 name))
             (take ()
               (if stack (pop stack) (bind-value '(pop-value run)))))
      (loop for entry across ops
            for op = (decoded-op entry)
            for arg = (decoded-operand entry) do
              (case op
                (:local.get (push (bind-value `(svref locals ,arg)) stack))
                ((:local.set :local.tee)
                 (let ((value (take)))
                   (bind-value `(setf (svref locals ,arg) ,value))
                   (when (eq op :local.tee) (push value stack))))
                (:i32.const (push arg stack))
                ((:f32.const :f64.const)
                 (let ((kind (if (eq op :f32.const) :f32 :f64)))
                   (push (bind-value `(make-wasm-float ,kind ,arg)) stack)))
                (otherwise
                 (let* ((b (take)) (a (take)))
                   (push (bind-value (binary-form op a b)) stack))))))
    (setf bindings (nreverse bindings))
    `(lambda (run act)
       (declare (ignorable run))
       (let* ((locals (act-locals act)) ,@bindings)
         (declare (ignorable locals ,@(mapcar #'first bindings)))
         ,@(loop for value in (reverse stack) collect `(push-value run ,value))))))

(defun owned-p (state plan)
  (declare (ignore state))
  (eq plan (plan-entry-decision (plan-owner plan))))

(defconstant +span-page-size+ 16)

(defun add-span-state (root pages i j spec)
  ;; Called under the tier lock. Copy only the directory and the affected
  ;; page of pointers. All existing promotion state keeps its identity.
  (let* ((new (if pages (copy-seq pages)
                  (make-array (ceiling +plan-length+ +span-page-size+) :initial-element nil)))
         (old (svref new i))
         (page (if old (copy-seq old) (make-array +span-page-size+ :initial-element nil)))
         (region (make-span-state :spec spec)))
    (setf (svref page j) region (svref new i) page)
    (atomic-protocol:atomic-reference-swap root new)
    region))

(defun span-promotion-state (state plan pos spec)
  ;; A compiled hit needs only one snapshot. First use must recheck
  ;; membership and the latest page after acquiring the tier lock.
  (multiple-value-bind (i j) (floor pos +span-page-size+)
    (let ((root (plan-span-states plan)))
      (flet ((lookup (pages)
               (let ((page (and pages (svref pages i))))
                 (and page (svref page j)))))
        (or (lookup (atomic-protocol:atomic-reference-value root))
            (concurrency-protocol:with-lock ((tier-state-lock state))
              (when (owned-p state plan)
                (let ((pages (atomic-protocol:atomic-reference-value root)))
                  (or (lookup pages) (add-span-state root pages i j spec))))))))))

(defun promotion-delay (plan region)
  ;; Spans warming alongside a candidate will go idle if it compiles.
  ;; Do not compile those fragments earlier than the enclosing body.
  (let* ((candidate (plan-candidate plan))
         (size (if candidate (candidate-size candidate) (length (span-spec-ops (span-state-spec region))))))
    (* 2 (max 0 (- size 24)))))

(defun reserve-promotion (state plan region initial-p)
  ;; A full cache can keep cycling through the same short phases. After
  ;; eight and sixteen capacity evictions, require more evidence. Cap
  ;; the delay so a later hot loop can still compile in one invocation.
  (concurrency-protocol:with-lock ((tier-state-lock state))
    (when (owned-p state plan)
      ;; A sequence of one-shot calls is insufficient evidence of a hot
      ;; loop. Writers also hold this lock and skip the busy ticket, so
      ;; the compiler sees a frozen profile until publication.
      (when (and (candidate-p region) (candidate-profile region)
                 (< (edge-profile-backedges (candidate-profile region)) 4))
        (atomic-protocol:atomic-reference-swap (region-promotion region) 8)
        (return-from reserve-promotion nil))
      (let* ((fast-p (plusp (tier-state-fast-promotions state)))
             (evictions (tier-state-compilation-evictions state))
             (base (cond (fast-p 8)
                         ((< evictions 8) 384)
                         ((< evictions 16) 1536)
                         (t 6144)))
             (delay (promotion-delay plan region))
             (target (+ base delay))
             (observed (if initial-p 8 (region-visit-target region))))
        ;; Recheck pressure after a wait, crediting all earlier visits.
        (cond ((< observed target)
               (when (and initial-p (plusp delay))
                 (atomic-protocol:atomic-reference-update
                  (tier-state-compilation-deferrals state) #'1+))
               (setf (region-visit-target region) target)
               (atomic-protocol:atomic-reference-swap (region-promotion region)
                                                      (- observed target))
               nil)
              ((= (tier-state-compiling state) +compilation-limit+)
               (atomic-protocol:atomic-reference-swap (region-promotion region) 8)
               nil)
              (t
               (when fast-p (decf (tier-state-fast-promotions state)))
               (incf (tier-state-compiling state))))))))

(defun log-unit (level message unit act &rest fields)
  "Log MESSAGE about generated UNIT (NIL: a span) of the function ACT runs. Call it
with no lock held: a log backend is the application's code."
  (let ((idx (cell-idx (act-cell act))))
    (stack-log:log-record level "WASM-BACKEND-LISP" message
                          (list* :function (idx-value idx) :name (idx-name idx)
                                 :unit (cond ((or (null unit) (not (loop-unit-loop-p unit))) :span)
                                             ((loop-unit-region-p unit) :region)
                                             (t :loop))
                                 fields))))

(defun candidate-form (candidate act)
  (let ((unit (make-loop-unit :code (candidate-code candidate)
                              :loop-p (candidate-loop-p candidate))))
    (multiple-value-bind (form transient)
        (concurrency-protocol:with-lock ((instance-function-lock (act-instance act)))
          (loop-form unit act (candidate-profile candidate)))
      (unless (or form transient)
        (log-unit :debug "declined" unit act))
      (values form unit transient))))

(defun decline-promotion (state plan region unit transient)
  ;; Keep decoded spans even if the candidate fails. Without spans, move
  ;; the rejection into the index instead of retaining an empty plan.
  (let ((guard (and unit (loop-unit-dependencies unit) unit)))
    (cond (transient (atomic-protocol:atomic-reference-swap (region-promotion region) 8))
          ((plan-spans plan)
           (atomic-protocol:atomic-reference-swap (region-promotion region) guard))
          (t
           (release-resident (tier-state-plan-cache state) plan)
           (remove-plan state plan nil (and guard (loop-unit-dependencies guard)))))))

(defun region-key (form unit act)
  "Detach the validated lambda, preserving all sharing of lexical names
and GO tags. A dotted pair identifies a fresh name and cannot occur in
the original template. Reject unknown literals or quoted objects."
  (when (and unit (loop-unit-loop-p unit) (null (loop-unit-dependencies unit)))
    (let ((names (make-hash-table :test #'eq)))
      (labels ((canonical (x)
                 (cond ((consp x)
                        (unless (and (listp (cdr x)) (not (eq (car x) 'quote)))
                          (return-from region-key nil))
                        (cons (canonical (car x)) (canonical (cdr x))))
                       ((integerp x) x)
                       ((symbolp x)
                        (if (symbol-package x)
                            x
                            (or (gethash x names)
                                (setf (gethash x names)
                                      (cons :name (hash-table-count names))))))
                       (t (return-from region-key nil)))))
        ;; LOOP-CONTEXT-P already checked empty signatures, memory32 and
        ;; the zero-arity outer block for ordinary whole-loop exits.
        (list :loop-v1 (loop-unit-region-p unit) (loop-unit-cost unit)
              (loop-unit-outer-p unit)
              (loop for depth in (loop-unit-exits unit)
                    for label = (nth depth (act-labels act))
                    collect (list depth (label-kind label) (label-arity label)))
              (canonical form))))))

(defun cached-function (cache key)
  (concurrency-protocol:with-lock ((region-cache-lock cache))
    (cdr (assoc key (region-cache-entries cache) :test #'equal))))

(defun remember-function (cache key function state)
  ;; Do not hold this lock while lowering, compiling or installing. Two
  ;; engines can compile the same miss. Only the first inserts into FIFO.
  (concurrency-protocol:with-lock ((region-cache-lock cache))
    (unless (assoc key (region-cache-entries cache) :test #'equal)
      (let ((tail (list (cons key function))))
        (if (region-cache-tail cache)
            (setf (cdr (region-cache-tail cache)) tail)
            (setf (region-cache-entries cache) tail))
        (setf (region-cache-tail cache) tail)
        (if (< (region-cache-size cache) (region-cache-capacity cache))
            (incf (region-cache-size cache))
            (progn
              (pop (region-cache-entries cache))
              (atomic-protocol:atomic-reference-update
               (tier-state-cache-evictions state) #'1+)))))))

(defun compile-form (form)
  "Values: the function of the generated lambda FORM, NIL when it does not compile,
and what the compiler wrote."
  (let* ((function nil)
         (diagnostics
           (with-output-to-string (*error-output*)
             (handler-case
                 (multiple-value-bind (compiled warnings failure) (cl:compile nil form)
                   (declare (ignore warnings))
                   (unless failure (setf function compiled)))
               (program-error (c) (princ c *error-output*))))))
    (values function diagnostics)))

(defun region-function (state form unit act)
  (let* ((cache (tier-state-region-cache state))
         (key (and cache (region-key form unit act))))
    (when key
      (let ((hit (cached-function cache key)))
        (when hit
          (log-unit :debug "reused from the region cache" unit act)
          (return-from region-function (values hit t)))
        (atomic-protocol:atomic-reference-update (tier-state-cache-misses state) #'1+)))
    (let ((start (get-internal-real-time)))
      (multiple-value-bind (function diagnostics) (compile-form form)
        (cond (function
               (atomic-protocol:atomic-reference-update (tier-state-compilations state) #'1+)
               (when (and unit (loop-unit-loop-p unit))
                 (atomic-protocol:atomic-reference-update (tier-state-loop-compilations state) #'1+))
               (when (and unit (loop-unit-region-p unit))
                 (atomic-protocol:atomic-reference-update (tier-state-region-compilations state) #'1+))
               (when key (remember-function cache key function state))
               (log-unit :debug "compiled" unit act
                         :ms (/ (* 1000.0 (- (get-internal-real-time) start))
                                internal-time-units-per-second))
               function)
              (t
               (log-unit :warn "generated code does not compile, the interpreter runs it" unit act
                         :diagnostics diagnostics)
               nil))))))

(defun promote-region (state plan region act initial-p ticket)
  "Lower and compile outside the tier lock. If compilation unwinds,
clear only our own ticket. Retirement permanently ends plan ownership."
  (when (reserve-promotion state plan region initial-p)
    (unwind-protect
         (multiple-value-bind (form unit transient)
             (if (candidate-p region)
                 (candidate-form region act)
                 (span-form (span-spec-ops (span-state-spec region))))
           (multiple-value-bind (function hit)
               (when form (region-function state form unit act))
             (concurrency-protocol:with-lock ((tier-state-lock state))
               (when (and (owned-p state plan)
                          (eq ticket (atomic-protocol:atomic-reference-value
                                      (region-promotion region))))
                 (if function
                     (let ((runner (or unit function)))
                       (when unit (setf (loop-unit-runner unit) function))
                       (install-translation state region runner)
                       (when hit
                         (atomic-protocol:atomic-reference-update
                          (tier-state-cache-hits state) #'1+))
                       runner)
                     (progn (decline-promotion state plan region unit transient) nil))))))
      (concurrency-protocol:with-lock ((tier-state-lock state))
        (decf (tier-state-compiling state))
        (atomic-protocol:atomic-reference-compare-and-set (region-promotion region) ticket 8)))))

(defun invalidate-unit (state candidate unit)
  ;; Drop only the version whose dependencies failed. The function lock has
  ;; already been released. Eviction and another compilation can race here.
  (concurrency-protocol:with-lock ((tier-state-lock state))
    (let* ((slot (region-promotion candidate))
           (entry (atomic-protocol:atomic-reference-value slot)))
      (when (eq unit (if (translation-p entry) (translation-runner entry) entry))
        (forget-region state candidate nil)
        (atomic-protocol:atomic-reference-swap slot 8)))))

(defun generated-runner (state plan region act)
  (let* ((slot (region-promotion region))
         (value (atomic-protocol:atomic-reference-value slot)))
    (cond ((translation-p value)
           (note-reuse value)
           (translation-runner value))
          ((loop-unit-p value) value)
          ((integerp value)
           (let* ((next (- value (signum value)))
                  (ticket (and (zerop next) (list :busy))))
             (when (and (atomic-protocol:atomic-reference-compare-and-set
                         slot value (or ticket next))
                        ticket)
               (promote-region state plan region act (plusp value) ticket)))))))

(defun run-span (state run act label allowance plan)
  "Consume a complete block or leave all interpreter state untouched.
The next loop iteration refreshes ISP before any stop or trapping op."
  (let* ((spans (plan-spans plan))
         (pos (label-pos label))
         (spec (and (< pos (length spans)) (svref spans pos))))
    (when (and spec (< (span-spec-max-local spec) (length (act-locals act)))
               (<= (length (span-spec-ops spec)) allowance))
      (let* ((ops (span-spec-ops spec))
             (region (and (tier-state-compile-p state)
                          (span-promotion-state state plan pos spec)))
             (runner (and region (generated-runner state plan region act))))
        (if runner
            (funcall runner run act)
            (loop for entry across ops do
              (funcall (decoded-handler entry) run act (decoded-operand entry))))
        (decf (run-countdown run) (length ops))
        (incf (label-pos label) (length ops))
        (setf (label-rest label) (span-spec-tail spec))
        (atomic-protocol:atomic-reference-update
         (if runner (tier-state-generated state) (tier-state-prepared state)) #'1+)
        t))))
