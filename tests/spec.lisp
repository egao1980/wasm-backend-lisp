(in-package #:wasm-backend-lisp/tests)

;;; Slice 4b: wasm-protocol/conformance over the frozen WebAssembly 2.0 spec suite
;;; (tag wg-2.0, no SIMD), one test per file. Every command of every kind must
;;; pass: module, register, invoke, assert_return, assert_trap,
;;; assert_exhaustion, assert_unlinkable (and assert_malformed / assert_invalid,
;;; which the protocol decides). Each file prints "<file>: <kind> N of M".

(defparameter *spec-skips* '()
  "(file-name reason) for files that need a feature outside 2.0 without SIMD.
Empty for wg-2.0: no file is skipped.")

(defparameter *spec-fuel* 100000000
  "Fuel of every spec call: a guard that turns an endless loop of a broken
interpreter into a failure. No spec call needs this much; running out is a
failure (fuel exhaustion never matches an assertion).")

(defun spec-files ()
  (remove-if (lambda (path) (assoc (pathname-name path) *spec-skips* :test #'string=))
             (spec-fixture-files)))

(defun kind-word (kind)
  (substitute #\_ #\- (string-downcase (symbol-name kind))))

(defun shorten (string &optional (length 240))
  (if (> (length string) length)
      (concatenate 'string (subseq string 0 length) "...")
      string))

(defun failure-count (report)
  (length (wast-report-failures report)))

(defun failure-text (report)
  "The first ten failures of REPORT, one per line."
  (format nil "~{~%  line ~A ~A: ~A~}"
          (loop for f in (wast-report-failures report)
                repeat 10
                append (list (wast-failure-line f) (kind-word (wast-failure-kind f))
                             (shorten (wast-failure-reason f))))))

(defun check-spec-file (path)
  (let* ((report (run-wast path (engine :fuel *spec-fuel*)))
         (name (wast-report-name report)))
    (dolist (kind (wast-report-kinds report))
      (format t "~&~A: ~A ~D of ~D~%" name (kind-word kind)
              (wast-report-passed report kind) (wast-report-total report kind)))
    (finish-output)
    (ok (wast-report-kinds report) (format nil "~A: the script has commands" name))
    (dolist (kind (wast-report-kinds report))
      (ok (= (wast-report-passed report kind) (wast-report-total report kind))
          (format nil "~A: ~A ~D of ~D" name (kind-word kind)
                  (wast-report-passed report kind) (wast-report-total report kind))))
    (ok (zerop (failure-count report))
        (format nil "~A: ~D failure~:P~A" name (failure-count report) (failure-text report)))))

(deftest-parametrize spec-suite
    ((path) :ids (mapcar #'pathname-name (spec-files)) :rows (spec-files))
  (check-spec-file path))

(defun spec-3-files ()
  "The frozen wg-3.0 files shipped so far (wasm-protocol#4, one slice at a time);
NIL while the protocol has no :wg-3.0 suite."
  (ignore-errors (spec-fixture-files :suite :wg-3.0)))

(deftest spec-3-suite-present
  ;; Slice 1 (#7): multi-memory/ (41) and memory64/ (25); slice 6 (#12): GC, 175;
  ;; wasm-protocol 0.16.0 (#44): the whole wg-3.0 core suite, 258.
  (ok (= 258 (length (spec-3-files))) (format nil "~D wg-3.0 files" (length (spec-3-files)))))

(deftest-parametrize spec-3-suite
    ((path) :ids (mapcar (lambda (p) (enough-namestring p (spec-fixture-directory :suite :wg-3.0)))
                         (spec-3-files))
     :rows (spec-3-files))
  (check-spec-file path))
