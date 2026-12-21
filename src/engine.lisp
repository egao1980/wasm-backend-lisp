(in-package #:wasm-backend-lisp)

;;; Slice 4b: the interpreter (cl-stack docs/capabilities/wasm.md, "Slice 4b").

(defconstant +plan-limit+ 128)
(defconstant +compilation-limit+ 64)

(defstruct (residency (:constructor %make-residency (slots)))
  ;; Each slot holds either a resident or the next free index (NIL at end).
  slots (free 0) (count 0) (cursor 0))

(defun make-residency (capacity)
  (let ((slots (make-array capacity :initial-element nil)))
    (dotimes (i (1- capacity)) (setf (svref slots i) (1+ i)))
    (%make-residency slots)))

(defclass region-cache ()
  ((capacity :initarg :capacity :initform 128 :reader region-cache-capacity)
   (lock :initform (concurrency-protocol:make-lock) :reader region-cache-lock)
   (entries :initform nil :accessor region-cache-entries)
   (tail :initform nil :accessor region-cache-tail)
   (size :initform 0 :accessor region-cache-size))
  (:documentation "Explicit FIFO of reusable generated loops for compiled engines.
:CAPACITY is a positive integer (default 128). Entries survive local eviction
and may be kept in an idle saved image."))

(defmethod initialize-instance :after ((cache region-cache) &key)
  (check-type (slot-value cache 'capacity) (integer 1 *)))

(defun region-cache-occupancy (cache)
  (if cache
      (concurrency-protocol:with-lock ((region-cache-lock cache))
        (region-cache-size cache))
      0))

(defstruct plan-stripe
  (lock (concurrency-protocol:make-lock))
  (tables (make-hash-table :test #'eql))
  (hits 0) (skips 0) (bypasses 0))

(defstruct tier-state
  "Optional, private to one engine. The lock protects membership and promotion
reservations. Counters and published code use atomic references, including when
several threads run the same body. None of this state is part of a snapshot."
  compile-p region-cache
  (replacement-decisions 0)
  (replacement-probes 0)
  (max-replacement-probes 0)
  (lock (concurrency-protocol:make-lock))
  (plan-cache (make-residency +plan-limit+))
  (unit-cache (make-residency +compilation-limit+))
  (stripes (coerce (loop repeat 16 collect (make-plan-stripe)) 'simple-vector))
  (index (make-array 1024 :initial-element nil))
  (index-count 0)
  (preparations 0)
  (restores 0)
  (cursor 0)
  (fast-promotions +compilation-limit+)
  (compiling 0)
  (plan-evictions 0)
  (compilation-evictions 0)
  (cache-hits (atomic-protocol:make-atomic-reference :value 0))
  (cache-misses (atomic-protocol:make-atomic-reference :value 0))
  (cache-evictions (atomic-protocol:make-atomic-reference :value 0))
  (compilation-deferrals (atomic-protocol:make-atomic-reference :value 0))
  (prepared (atomic-protocol:make-atomic-reference :value 0))
  (generated (atomic-protocol:make-atomic-reference :value 0))
  (compilations (atomic-protocol:make-atomic-reference :value 0))
  (loop-compilations (atomic-protocol:make-atomic-reference :value 0))
  (loop-runs (atomic-protocol:make-atomic-reference :value 0))
  (inlined-calls (atomic-protocol:make-atomic-reference :value 0))
  (region-compilations (atomic-protocol:make-atomic-reference :value 0))
  (region-runs (atomic-protocol:make-atomic-reference :value 0))
  (region-backedges (atomic-protocol:make-atomic-reference :value 0))
  (nested-region-runs (atomic-protocol:make-atomic-reference :value 0))
  (loop-iterations (atomic-protocol:make-atomic-reference :value 0)))

(defun index-counts (state)
  (let ((hits 0) (skips 0) (bypasses 0))
    (when state
      (loop for stripe across (tier-state-stripes state) do
        (concurrency-protocol:with-lock ((plan-stripe-lock stripe))
          (incf hits (plan-stripe-hits stripe))
          (incf skips (plan-stripe-skips stripe))
          (incf bypasses (plan-stripe-bypasses stripe)))))
    (values hits skips bypasses)))

(defclass lisp-engine (wasm-engine)
  ((calls :initform (atomic-protocol:make-atomic-reference :value '()) :reader engine-call-list)
   (breakpoints :initform (atomic-protocol:make-atomic-reference :value '())
                :reader engine-breakpoint-list)
   (execution-tier :initarg :execution-tier :initform :interpreter :reader execution-tier)
   (compact-count :initform nil :reader engine-compact-count)
   (tier-state :initform nil :reader engine-tier-state)
   (max-array-length :initarg :max-array-length :initform (expt 2 26)
                     :accessor engine-max-array-length
                     :documentation "The longest array array.new and array.new_default
allocate; a longer one traps (wasm-exhaustion, \"out of memory\")."))
  (:documentation "The wasm-protocol engine of this system: an interpreter for
WebAssembly 3.0 (SIMD, relaxed SIMD and garbage collection included), with its
own frame stack and a live debugger (slice 5b). Initargs :max-depth and :fuel as
wasm-engine, :max-array-length (default 2^26 elements) bounds array.new. CALLS
and BREAKPOINTS are atomic references to lists (atomic-protocol): other threads
read them. :execution-tier selects :interpreter (default), :predecoded
(reuse prepared blocks), :compiled (also compile hot numeric blocks),
or :compact (dispatch by packed position).
:region-cache optionally shares generated loop functions in :compiled."))

(defmethod initialize-instance :after ((engine lisp-engine) &key region-cache)
  (check-type region-cache (or null region-cache))
  (let ((tier (execution-tier engine)))
    (unless (member tier '(:interpreter :predecoded :compiled :compact))
      (error 'type-error :datum tier :expected-type '(member :interpreter :predecoded :compiled :compact)))
    (when (eq tier :compact)
      (setf (slot-value engine 'compact-count)
            (atomic-protocol:make-atomic-reference :value 0)))
    (when (member tier '(:predecoded :compiled))
      (setf (slot-value engine 'tier-state)
            (make-tier-state :compile-p (eq tier :compiled)
                             :region-cache (and (eq tier :compiled) region-cache))))))

(defun execution-statistics (engine)
  "Fresh plist of diagnostic counts for this Lisp engine. PREDECODED-RUNS
and COMPILED-RUNS count completed spans. The latter also includes whole
straight-line bodies and LOOP-RUNS, one per batch with at least one
complete iteration. REGION-RUNS and COMPILED-RUNS also count partial
region batches with executed instructions. REGION-BACKEDGES counts taken
backedges and NESTED-REGION-RUNS counts entries executing child loop code. LOOP-ITERATIONS counts those iterations. INLINED-CALLS
counts actual inline calls, including nested sites and calls preceding a
partial exit. COMPILATIONS includes LOOP-COMPILATIONS. CACHED-PLANS and CACHED-COMPILATIONS
measure current occupancy. Evictions count capacity removals, bypasses count
declined plan lookups. Replacement decisions include free slots. Probes
count inspected candidates, including the winner and any aging work.
REGION-CACHE-ENTRIES is shared occupancy. Each engine
counts its own installed hits, missed lookups, capacity replacements and
promotions deferred for estimated cost. Reuse does not count as compilation.
PLAN-INDEX-ENTRIES includes cold observations and rejections. Hits and
skips count direct positive and negative probes, preparations count full
analyses (including failures), restores count reinstalled decoded plans.
COMPACT-DISPATCHES counts direct compact instructions, published at outer
call exit, including nonlocal exits. Other counters are cumulative. All stay zero in the interpreter."
  (let ((state (engine-tier-state engine)))
    (flet ((count-of (reader)
             (if state (atomic-protocol:atomic-reference-value (funcall reader state)) 0)))
      (multiple-value-bind (plans units plan-evictions unit-evictions entries preparations restores
                            decisions probes peak)
          (if state
              (concurrency-protocol:with-lock ((tier-state-lock state))
                (values (residency-count (tier-state-plan-cache state))
                        (residency-count (tier-state-unit-cache state))
                        (tier-state-plan-evictions state)
                        (tier-state-compilation-evictions state)
                        (tier-state-index-count state)
                        (tier-state-preparations state)
                        (tier-state-restores state)
                        (tier-state-replacement-decisions state)
                        (tier-state-replacement-probes state)
                        (tier-state-max-replacement-probes state)))
              (values 0 0 0 0 0 0 0 0 0 0))
        (multiple-value-bind (hits skips bypasses) (index-counts state)
          (list :compact-dispatches (if (engine-compact-count engine)
                                        (atomic-protocol:atomic-reference-value
                                         (engine-compact-count engine))
                                        0)
                :cached-plans plans
                :cached-compilations units
                :replacement-decisions decisions
                :replacement-probes probes
                :max-replacement-probes peak
                :plan-evictions plan-evictions
                :compilation-evictions unit-evictions
                :plan-bypasses bypasses
                :plan-index-entries entries
                :plan-index-hits hits
                :plan-index-skips skips
                :plan-preparations preparations
                :plan-restores restores
                :immutable-plan-reuses restores
                :region-cache-entries (region-cache-occupancy (and state (tier-state-region-cache state)))
                :region-cache-hits (count-of #'tier-state-cache-hits)
                :region-cache-misses (count-of #'tier-state-cache-misses)
                :region-cache-evictions (count-of #'tier-state-cache-evictions)
                :compilation-deferrals (count-of #'tier-state-compilation-deferrals)
                :predecoded-runs (count-of #'tier-state-prepared)
                :compiled-runs (count-of #'tier-state-generated)
                :compilations (count-of #'tier-state-compilations)
                :loop-compilations (count-of #'tier-state-loop-compilations)
                :loop-runs (count-of #'tier-state-loop-runs)
                :inlined-calls (count-of #'tier-state-inlined-calls)
                :region-compilations (count-of #'tier-state-region-compilations)
                :region-runs (count-of #'tier-state-region-runs)
                :region-backedges (count-of #'tier-state-region-backedges)
                :nested-region-runs (count-of #'tier-state-nested-region-runs)
                :loop-iterations (count-of #'tier-state-loop-iterations)))))))

(defmethod engine-capabilities ((engine lisp-engine))
  "Fuel, the debugger (#2) and snapshots (#3)."
  (list :fuel :live-frames :step :interrupt :redefine :snapshot))

(defmethod engine-calls ((engine lisp-engine))
  (atomic-protocol:atomic-reference-value (engine-call-list engine)))

(defmethod engine-breakpoints ((engine lisp-engine))
  (atomic-protocol:atomic-reference-value (engine-breakpoint-list engine)))
