(defpackage #:wasm-backend-lisp
  (:use #:cl #:wasm-protocol)
  (:export #:lisp-engine #:engine-max-array-length #:execution-statistics))

(in-package #:wasm-backend-lisp)
