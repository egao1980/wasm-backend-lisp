(in-package #:wasm-backend-lisp/tests)

;;; Slice 6 (#3): helpers of the snapshot tests (tests/snapshot-*.lisp). Public
;;; interface only: wasm-protocol, LISP-ENGINE, Rove, and process-protocol (with
;;; process-backend-uiop) to run the external tools.

(defparameter *page* 65536
  "Octets per WebAssembly page.")

(defun snapshot-octets (instance)
  "INSTANCE saved with snapshot-instance and written as a .wasm octet vector."
  (write-wasm (snapshot-instance instance)))

(defun reload (instance &key imports (engine (engine)))
  "INSTANCE saved as .wasm (snapshot-instance, write-wasm), read back with
read-wasm and instantiated on ENGINE (a fresh lisp-engine) with IMPORTS."
  (instantiate engine (read-wasm (snapshot-octets instance)) :imports imports))

(defun func-space-index (instance extern)
  "The first index of EXTERN in INSTANCE's function space (imports first), or NIL."
  (loop for k from 0
        for each = (instance-extern instance :func k)
        while each
        when (eq each extern)
          return k))

(defun null-ref-p (value)
  (or (null value) (eq :null value)))

(defun same-value-p (a instance-a b instance-b)
  "A (a value in INSTANCE-A) and B (in INSTANCE-B) are the same wasm value: null
refs both null, numbers by wasm-value-equal (floats by kind and bits), functions
by their index in their instance's function space."
  (cond ((or (null-ref-p a) (null-ref-p b))
         (and (null-ref-p a) (null-ref-p b)))
        ((or (integerp a) (wasm-float-p a))
         (and (or (integerp b) (wasm-float-p b)) (wasm-value-equal a b)))
        (t
         (let ((index-a (func-space-index instance-a a))
               (index-b (func-space-index instance-b b)))
           (and index-a (eql index-a index-b))))))

(defun externs-of (instance kind)
  "INSTANCE's externs of KIND (:global :memory :table) in index order, imports first."
  (loop for k from 0
        for each = (instance-extern instance kind k)
        while each
        collect each))

(defun state-differences (a b)
  "Where instances A and B differ in state, as a list (NIL: the same): counts of
globals, memories and tables; each global's value (:global k value-a value-b);
each memory's size and octets (:memory k ...: the first differing address);
each table's size and entries (:table k element value-a value-b)."
  (let ((differences '()))
    (flet ((note (&rest what) (push what differences)))
      (let ((globals-a (externs-of a :global))
            (globals-b (externs-of b :global)))
        (if (/= (length globals-a) (length globals-b))
            (note :globals (length globals-a) (length globals-b))
            (loop for k from 0
                  for ga in globals-a
                  for gb in globals-b
                  for va = (global-value ga)
                  for vb = (global-value gb)
                  unless (same-value-p va a vb b)
                    do (note :global k va vb))))
      (let ((memories-a (externs-of a :memory))
            (memories-b (externs-of b :memory)))
        (if (/= (length memories-a) (length memories-b))
            (note :memories (length memories-a) (length memories-b))
            (loop for k from 0
                  for ma in memories-a
                  for mb in memories-b
                  do (if (/= (memory-size ma) (memory-size mb))
                         (note :memory k :size (memory-size ma) (memory-size mb))
                         (let* ((length (* *page* (memory-size ma)))
                                (octets-a (memory-read ma 0 length))
                                (octets-b (memory-read mb 0 length))
                                (at (mismatch octets-a octets-b)))
                           (when at
                             (note :memory k :octet at
                                   (and (< at (length octets-a)) (aref octets-a at))
                                   (and (< at (length octets-b)) (aref octets-b at)))))))))
      (let ((tables-a (externs-of a :table))
            (tables-b (externs-of b :table)))
        (if (/= (length tables-a) (length tables-b))
            (note :tables (length tables-a) (length tables-b))
            (loop for k from 0
                  for ta in tables-a
                  for tb in tables-b
                  do (if (/= (table-size ta) (table-size tb))
                         (note :table k :size (table-size ta) (table-size tb))
                         (dotimes (e (table-size ta))
                           (let ((va (table-ref ta e))
                                 (vb (table-ref tb e)))
                             (unless (same-value-p va a vb b)
                               (note :table k e va vb)))))))))
    (nreverse differences)))

(defun octets-at (instance address length &key (memory "mem"))
  "LENGTH octets of INSTANCE's exported memory MEMORY at ADDRESS, as a list."
  (coerce (memory-read (instance-export instance memory) address length) 'list))

(defun trap-kind (thunk)
  "The class name of the condition THUNK signals (NIL when it returns)."
  (let ((c (condition-of thunk)))
    (and c (class-name (class-of c)))))

;;; External tools, through process-protocol

(defun split-path (string)
  (loop with start = 0
        for end = (position #\: string :start start)
        collect (subseq string start end)
        while end
        do (setf start (1+ end))))

(defun find-program (name)
  "The absolute file name of the program NAME on PATH (then /opt/homebrew/bin and
/usr/local/bin), or NIL."
  (let ((path (or (stack-process:environment-variable "PATH") "")))
    (loop for directory in (append (split-path path) '("/opt/homebrew/bin" "/usr/local/bin"))
          when (plusp (length directory))
            do (dolist (file (list name (concatenate 'string name ".exe")))
                 (let ((found (probe-file (concatenate 'string directory "/" file))))
                   (when (and found (pathname-name found))
                     (return-from find-program (namestring found))))))))

(defmacro with-program ((variable name) &body body)
  "Run BODY with VARIABLE the program NAME's file name; skip when it is missing."
  `(let ((,variable (find-program ,name)))
     (if ,variable
         (progn ,@body)
         (skip (format nil "~A not found on PATH: skipped" ,name)))))

(defun run-program (command)
  "(values exit-code stdout stderr) of COMMAND, a list of strings; bounded at 300 s."
  (stack-process:run command :output :string :error-output :string :timeout 300))

(defun out-file (name)
  "The file tests/out/NAME of this repository (git-ignored), its directory made."
  (let ((file (asdf:system-relative-pathname "wasm-backend-lisp"
                                             (concatenate 'string "tests/out/" name))))
    (ensure-directories-exist file)
    file))

(defun save-snapshot (instance name)
  "Write INSTANCE's snapshot to tests/out/NAME; its native file name."
  (let ((file (out-file name)))
    (write-wasm (snapshot-instance instance) :stream file)
    (uiop:native-namestring file)))

(defun output-words (string)
  "The whitespace-separated words of STRING's last non-empty line."
  (let* ((lines (remove "" (mapcar (lambda (line) (string-trim '(#\Space #\Tab #\Return) line))
                                   (split-lines string))
                        :test #'string=))
         (line (or (car (last lines)) "")))
    (loop with start = 0
          for space = (position #\Space line :start start)
          for word = (subseq line start space)
          when (plusp (length word))
            collect word
          while space
          do (setf start (1+ space)))))

(defun split-lines (string)
  (loop with start = 0
        for end = (position #\Newline string :start start)
        collect (subseq string start end)
        while end
        do (setf start (1+ end))))
