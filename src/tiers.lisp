(in-package #:wasm-backend-lisp)

;;; Plans hold spans and a possible whole loop or straight-line caller,
;;; keyed by original instruction list identity. The latter two share the
;;; lowerer and dependency guards. Spans stop before memory, control flow
;;; or traps. All use the interpreter's bit-exact float operations.

(defconstant +plan-length+ 256)
(defconstant +plan-limit+ 128)
(defconstant +span-length+ 32)
(defconstant +compilation-limit+ 64)

(defstruct (decoded (:constructor decoded (op handler operand)))
  op handler operand)

(defstruct region
  ;; Remaining visits, NIL while compiling or declined, then a function or loop unit.
  (promotion (atomic-protocol:make-atomic-reference :value 8)))

(defstruct (span (:include region))
  ops tail max-local)

(defconstant +loop-length+ 64)

(defstruct (candidate (:include region))
  code loop-p)

(defstruct loop-unit
  ;; Publish a fresh unit with its guards, never change a running version.
  code loop-p runner cost (max-local -1) memories ifs outer-p
  dependencies (extra-depth 0))

(defstruct plan spans candidate)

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

(defun prepare-plan (code compile-p)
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
                     (make-span :ops (coerce (nreverse ops) 'simple-vector)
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
    (let ((spans (and (some #'identity plan) plan))
          (candidate
            (when (and compile-p (<= 1 size +loop-length+))
              (let ((loop-p (member (instruction-op (nth (1- size) code)) '(:br :br_if))))
                (when (or loop-p (find :call code :key #'instruction-op))
                  (make-candidate :code code :loop-p (not (null loop-p))))))))
      (when (or spans candidate)
        (make-plan :spans spans :candidate candidate)))))

(defun plan-for (state code)
  "Retain up to +PLAN-LIMIT+ lists for the engine lifetime. Once full,
existing plans stay usable and misses fall through to the interpreter."
  (concurrency-protocol:with-lock ((tier-state-lock state))
    (let ((plans (tier-state-plans state)))
      (multiple-value-bind (plan found) (gethash code plans)
        (cond (found plan)
              ((< (hash-table-count plans) +plan-limit+)
               (setf (gethash code plans) (prepare-plan code (tier-state-compile-p state)))))))))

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

(defun promote-region (state region act)
  "Reserve one attempt per eligible hot region. Compile outside the lock.
A rejected compilation retains the ordinary path. Never catch Wasm errors."
  (let* ((unit (when (candidate-p region)
                 (make-loop-unit :code (candidate-code region)
                                 :loop-p (candidate-loop-p region))))
         (form (if unit
                   (concurrency-protocol:with-lock ((instance-function-lock (act-instance act)))
                     (loop-form unit act))
                   (span-form (span-ops region)))))
    ;; A declined callee may later be replaced with eligible code. Cache
    ;; the failed analysis until its dependencies change, without compiling.
    (when (and unit (not form) (loop-unit-dependencies unit))
      (atomic-protocol:atomic-reference-swap (region-promotion region) unit))
    (when (and form
               (concurrency-protocol:with-lock ((tier-state-lock state))
                 (when (< (tier-state-attempts state) +compilation-limit+)
                   (incf (tier-state-attempts state)))))
      (multiple-value-bind (function warnings failure)
          (handler-case (cl:compile nil form)
            (program-error () nil))
        (declare (ignore warnings))
        (when (and function (not failure))
          (atomic-protocol:atomic-reference-update (tier-state-compilations state) #'1+)
          (when (and unit (loop-unit-loop-p unit))
            (atomic-protocol:atomic-reference-update (tier-state-loop-compilations state) #'1+))
          (when unit (setf (loop-unit-runner unit) function))
          (atomic-protocol:atomic-reference-swap (region-promotion region) (or unit function))
          (or unit function))))))

(defun generated-runner (state region act)
  (let* ((slot (region-promotion region))
         (value (atomic-protocol:atomic-reference-value slot)))
    (cond ((or (functionp value) (loop-unit-p value)) value)
          ((and value
                (atomic-protocol:atomic-reference-compare-and-set
                 slot value (and (> value 1) (1- value)))
                (= value 1))
           (promote-region state region act)))))

(defun run-span (state run act label allowance spans)
  "Consume a complete block or leave all interpreter state untouched.
The next loop iteration refreshes ISP before any stop or trapping op."
  (let* ((pos (label-pos label))
         (span (and (< pos (length spans)) (svref spans pos))))
    (when (and span (< (span-max-local span) (length (act-locals act)))
               (<= (length (span-ops span)) allowance))
      (let* ((ops (span-ops span))
             (runner (and (tier-state-compile-p state) (generated-runner state span act))))
        (if runner
            (funcall runner run act)
            (loop for entry across ops do
              (funcall (decoded-handler entry) run act (decoded-operand entry))))
        (decf (run-countdown run) (length ops))
        (incf (label-pos label) (length ops))
        (setf (label-rest label) (span-tail span))
        (atomic-protocol:atomic-reference-update
         (if runner (tier-state-generated state) (tier-state-prepared state)) #'1+)
        t))))
