(in-package #:wasm-backend-lisp)

;;; A plan indexes disjoint straight-line spans in an original instruction
;;; list. Reuse it only while the label has the identical instruction list.
;;; Redefinition gives new calls a new list. Calls, memory, imports, trapping
;;; operations and control flow always dispatch at their actual PC.
;;; Compiled float operations use the same bit-exact functions as the interpreter.

(defconstant +plan-length+ 256)
(defconstant +plan-limit+ 128)
(defconstant +span-length+ 32)
(defconstant +compilation-limit+ 64)

(defstruct (decoded (:constructor decoded (op handler operand)))
  op handler operand)

(defstruct span
  ops tail max-local
  ;; Remaining visits before promotion, then NIL while compiling or if
  ;; declined, or the generated function. Never used for public accounting.
  (promotion (atomic-protocol:make-atomic-reference :value 8)))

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

(defun prepare-plan (code)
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
    (and (some #'identity plan) plan)))

(defun plan-for (state code)
  "Retain up to +PLAN-LIMIT+ lists for the engine lifetime. Once full,
existing plans stay usable and misses fall through to the interpreter."
  (concurrency-protocol:with-lock ((tier-state-lock state))
    (let ((plans (tier-state-plans state)))
      (multiple-value-bind (plan found) (gethash code plans)
        (cond (found plan)
              ((< (hash-table-count plans) +plan-limit+)
               (setf (gethash code plans) (prepare-plan code))))))))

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

(defun promote-span (state span)
  "At most one attempt per span. Reserve under the lock, compile outside it.
A rejected compilation retains the prepared path. Never catch Wasm errors."
  (when (concurrency-protocol:with-lock ((tier-state-lock state))
          (when (< (tier-state-attempts state) +compilation-limit+)
            (incf (tier-state-attempts state))))
    (let ((form (span-form (span-ops span))))
      (multiple-value-bind (function warnings failure)
          (handler-case (cl:compile nil form)
            (program-error () nil))
        (declare (ignore warnings))
        (when (and function (not failure))
          (atomic-protocol:atomic-reference-update (tier-state-compilations state) #'1+)
          (atomic-protocol:atomic-reference-swap (span-promotion span) function)
          function)))))

(defun generated-runner (state span)
  (let* ((slot (span-promotion span))
         (value (atomic-protocol:atomic-reference-value slot)))
    (cond ((functionp value) value)
          ((and value
                (atomic-protocol:atomic-reference-compare-and-set
                 slot value (and (> value 1) (1- value)))
                (= value 1))
           (promote-span state span)))))

(defun run-span (state run act label allowance)
  "Consume a complete block or leave all interpreter state untouched.
The next loop iteration refreshes ISP before any stop or trapping op."
  (when (eq (label-plan label) :unknown)
    (setf (label-plan label)
          (unless (act-eval-p act) (plan-for state (label-code label)))))
  (let* ((plan (label-plan label))
         (pos (label-pos label))
         (span (and plan (< pos (length plan)) (svref plan pos))))
    (when (and span (< (span-max-local span) (length (act-locals act)))
               (<= (length (span-ops span)) allowance))
      (let* ((ops (span-ops span))
             (runner (and (tier-state-compile-p state) (generated-runner state span))))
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
