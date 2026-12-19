(in-package #:wasm-backend-lisp/tests)

;;; Slice 5b (#2): helpers of the debugger tests (tests/debug-*.lisp). Public
;;; interface only: wasm-protocol, LISP-ENGINE, Rove, and concurrency-protocol
;;; for threads. Every recording happens inside the stop's handler, while the
;;; frames are live; assertions run afterwards, outside it.

(defun stop-frames (c)
  "The frames of the call stopped by C, innermost first."
  (call-frames (wasm-stop-call c)))

(defun top-frame (c)
  "The innermost frame of the call stopped by C."
  (first (stop-frames c)))

(defun frame-name (frame)
  "The $name of the func FRAME runs."
  (func-name (frame-func frame)))

(defun frame-where (frame)
  "(func-name op path) of FRAME; op NIL at the end of a body."
  (list (frame-name frame)
        (let ((node (frame-instruction frame)))
          (and node (instruction-op node)))
        (frame-path frame)))

(defun frame-named (c name)
  "The first frame (innermost first) of C's call running the func $NAME."
  (find name (stop-frames c) :key #'frame-name :test #'equal))

(defun export-func (instance name)
  "The func node $NAME of INSTANCE's current module."
  (func-named (instance-module instance) name))

(defun run-stopping (thunk on-stop &key (type 'wasm-stop))
  "Call THUNK. Each stop of TYPE calls ON-STOP with the condition inside the
handler, the frames live. ON-STOP may invoke a restart; when it returns, the
stop goes on (an error unwinds to here, a break goes on). Returns THUNK's value,
or the error that ended it (one ON-STOP signalled too)."
  (handler-case
      (handler-bind ((wasm-stop (lambda (c)
                                  (when (typep c type)
                                    (funcall on-stop c)))))
        (funcall thunk))
    (error (c) c)))

(defun first-time (function)
  "A stop handler calling FUNCTION on the first stop only; later stops are declined."
  (let ((done nil))
    (lambda (c)
      (unless done
        (setf done t)
        (funcall function c)))))

(defun step-trace (thunk actions &key (limit 100))
  "Run THUNK answering each wasm-break: record (kind func-name op path) of the
innermost frame, KIND :step for wasm-stepped and :break for
wasm-breakpoint-reached, then take the next of ACTIONS (:into :over :out
:continue; none left: :continue). More than LIMIT stops is an error. Returns
(values stops result), RESULT THUNK's value or the error that ended the run."
  (let ((stops '())
        (count 0))
    (let ((result
            (handler-case
                (handler-bind ((wasm-break
                                 (lambda (c)
                                   (when (> (incf count) limit)
                                     (error "more than ~D stops" limit))
                                   (push (cons (if (typep c 'wasm-breakpoint-reached) :break :step)
                                               (frame-where (top-frame c)))
                                         stops)
                                   (ecase (or (pop actions) :continue)
                                     (:into (step-into c))
                                     (:over (step-over c))
                                     (:out (step-out c))
                                     (:continue (continue c))))))
                  (funcall thunk))
              (error (c) c))))
      (values (reverse stops) result))))

(defun steps (kind &rest entries)
  "Expected stops: each ENTRY (name op path) with KIND in front."
  (mapcar (lambda (entry) (cons kind entry)) entries))

(defun access-error-p (c prefix)
  "C is a wasm-access-error whose message starts with PREFIX."
  (and (typep c 'wasm-access-error)
       (starts-with prefix (wasm-access-error-message c))))

;;; Threads (concurrency-protocol), always bounded

(defun spawn (function)
  (concurrency-protocol:make-thread function :name "wasm-backend-lisp debug test"))

(defun join (thread &key (timeout 60))
  "THREAD's value; :TIMEOUT when it runs past TIMEOUT seconds, (:FAILED cause)
when it ended with an error."
  (handler-case (concurrency-protocol:join-thread thread :timeout timeout)
    (concurrency-protocol:join-timeout () :timeout)
    (concurrency-protocol:thread-failed (c)
      (list :failed (concurrency-protocol:thread-failed-cause c)))))

(defun wait-until (predicate &key (timeout 10))
  "PREDICATE's first true value, polled every 10 ms; NIL after TIMEOUT seconds."
  (loop with deadline = (+ (get-internal-real-time) (* timeout internal-time-units-per-second))
        do (let ((value (funcall predicate)))
             (when value
               (return value)))
           (when (> (get-internal-real-time) deadline)
             (return nil))
           (sleep 0.01)))

(defun in-thread (function &key (timeout 30))
  "FUNCTION's value, called in a new thread (errors returned as conditions)."
  (join (spawn (lambda () (handler-case (funcall function) (error (c) c))))
        :timeout timeout))

;;; The chain: outer -> host cb -> mid -> inner -> leaf, leaf trapping
;;; (integer divide by zero) in an else arm inside a block while $d is 0.

(defparameter *chain-wat*
  "(module
     (import `h` `cb` (func $cb (param i32) (result i32)))
     (global $d (export `d`) (mut i32) (i32.const 0))
     (global $entries (export `entries`) (mut i32) (i32.const 0))
     (func $leaf (export `leaf`) (param $x i32) (result i32) (local $t i32)
       (global.set $entries (i32.add (global.get $entries) (i32.const 1)))
       (local.set $x (i32.mul (local.get $x) (i32.const 2)))
       (local.set $t (i32.const 7))
       (block (result i32)
         (if (result i32) (i32.eqz (local.get $t))
           (then (i32.const -1))
           (else (i32.div_s (local.get $x) (global.get $d))))))
     (func $inner (export `inner`) (param $n i32) (result i32)
       (i32.add (i32.const 10) (call $leaf (local.get $n))))
     (func $mid (export `mid`) (param $n i32) (result i32)
       (i32.add (i32.const 1000) (call $inner (local.get $n))))
     (func $outer (export `outer`) (param $n i32) (result i32)
       (i32.add (i32.const 100000) (call $cb (local.get $n)))))")

(defparameter *leaf-trap-path* '(:body 10 2 :else 2)
  "Where leaf traps: the i32.div_s of the else arm of the if inside the block.")

(defstruct chain-host
  "What the chain's host function saw: CALLS, UNWINDS (non-local exits through
it) and CURRENT (*current-call* inside it, first call)."
  (calls 0) (unwinds 0) (current nil))

(defun chain-instance (&key (engine (engine)))
  "A fresh chain instance on ENGINE and its chain-host record. outer(10) with $d
2 returns 101020: leaf doubles its argument (20) and divides by $d."
  (let ((record (make-chain-host))
        (instance nil))
    (setf instance
          (inst *chain-wat*
                :engine engine
                :imports `(("h" . (("cb" . ,(host '(:i32) '(:i32)
                                                (lambda (x)
                                                  (when (= 1 (incf (chain-host-calls record)))
                                                    (setf (chain-host-current record) *current-call*))
                                                  (let ((done nil))
                                                    (unwind-protect
                                                         (multiple-value-prog1
                                                             (values (first (invoke instance "mid" (list x))))
                                                           (setf done t))
                                                      (unless done
                                                        (incf (chain-host-unwinds record))))))
                                                :name "cb")))))))
    (values instance record)))

;;; The stepping module: main(3) = sq(3) + 1 = 10.

(defparameter *step-wat*
  "(module
     (func $sq (export `sq`) (param $x i32) (result i32)
       (i32.mul (local.get $x) (local.get $x)))
     (func $main (export `main`) (param $n i32) (result i32)
       (block (result i32) (call $sq (local.get $n)))
       (i32.const 1)
       (i32.add)))")

(defun step-entries ()
  "Every instruction main(3) runs, in order: (name op path)."
  '(("main" :block (:body 0))
    ("main" :local.get (:body 0 0))
    ("main" :call (:body 0 1))
    ("sq" :local.get (:body 0))
    ("sq" :local.get (:body 1))
    ("sq" :i32.mul (:body 2))
    ("main" :i32.const (:body 1))
    ("main" :i32.add (:body 2))))
