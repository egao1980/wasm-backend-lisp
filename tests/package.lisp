(defpackage #:wasm-backend-lisp/tests
  (:use #:cl #:rove #:wasm-protocol #:wasm-protocol/conformance)
  (:import-from #:wasm-backend-lisp #:lisp-engine))

(in-package #:wasm-backend-lisp/tests)

;;; Slice 4b: helpers. Everything here goes through the public interface of
;;; wasm-protocol (and its conformance system) and the one export of
;;; wasm-backend-lisp, LISP-ENGINE.

(defun w (string)
  "WAT text from STRING, each backquote turned into a double quote."
  (substitute #\" #\` string))

(defun starts-with (prefix string)
  (and (stringp string)
       (<= (length prefix) (length string))
       (string= prefix string :end2 (length prefix))))

(defun module-of (text)
  (read-wat (w text)))

(defun engine (&rest initargs)
  "A fresh interpreter; INITARGS go to MAKE-INSTANCE (:max-depth, :fuel)."
  (apply #'make-instance 'lisp-engine initargs))

(defun inst (text &key (engine (engine)) imports)
  "Instantiate the module TEXT (backquotes as double quotes) on ENGINE, validated."
  (instantiate engine (module-of text) :imports imports))

(defun condition-of (thunk)
  "The ERROR THUNK signals, or NIL when it returns."
  (handler-case (progn (funcall thunk) nil)
    (error (c) c)))

(defmacro caught (form)
  "The error FORM signals, or NIL. Inside a test's HANDLER-BIND the HANDLER-BIND
must be inside CAUGHT, so that its handler runs first."
  `(condition-of (lambda () ,form)))

(defmacro value-or-condition (form)
  `(handler-case ,form (error (c) c)))

(defun f32 (bits) (make-wasm-float :f32 bits))

(defun f64 (bits) (make-wasm-float :f64 bits))

(defun host (params results function &key name)
  "A host function of type [PARAMS] -> [RESULTS] (val-type keywords)."
  (make-host-function (list params results) function :name name))

(defun values-equal (expected actual)
  "Two lists of wasm values, pairwise WASM-VALUE-EQUAL (floats by kind and bits)."
  (and (listp actual)
       (= (length expected) (length actual))
       (every #'wasm-value-equal expected actual)))

(defun func-named (module name)
  "The func node of MODULE whose $name is NAME."
  (find name (module-funcs module) :key #'func-name :test #'equal))

(defun func-index (module name)
  "The index of the function $NAME in MODULE's function index space (imports first)."
  (+ (count :func (module-imports module) :key #'import-kind)
     (position name (module-funcs module) :key #'func-name :test #'equal)))

(defun instruction-at (func path)
  "The instruction node of FUNC at PATH, a trap path such as (:body 2) or
(:body 1 :else 0)."
  (assert (eq :body (first path)))
  (let ((instructions (func-body func))
        (node nil))
    (loop with rest = (rest path)
          while rest
          do (if (eq (first rest) :else)
                 (setf instructions (instruction-else node)
                       rest (rest rest))
                 (setf node (nth (first rest) instructions)
                       instructions (and node (instruction-body node))
                       rest (rest rest))))
    node))

(defun octets (&rest octets)
  (coerce octets '(simple-array (unsigned-byte 8) (*))))

(defun trap-where (c)
  "(field-name index-value index-name op path) of the trap C, for reports."
  (list (let ((field (wasm-trap-field c))) (and (typep field 'func) (func-name field)))
        (and (wasm-trap-index c) (idx-value (wasm-trap-index c)))
        (and (wasm-trap-index c) (idx-name (wasm-trap-index c)))
        (and (wasm-trap-instruction c) (instruction-op (wasm-trap-instruction c)))
        (wasm-trap-path c)))
