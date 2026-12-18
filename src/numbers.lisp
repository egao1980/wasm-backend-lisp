(in-package #:wasm-backend-lisp)

;;; Numbers. Integers are signed Lisp integers, wrapped to their width. Floats are
;;; wasm-float bit patterns; no host float is ever computed with: special values
;;; are decided on the bits, finite ones as exact rationals rounded by the
;;; protocol's WASM-FLOAT (nearest-even, overflow to infinity, a negative rational
;;; that underflows to -0). So no host float trap can happen on any Lisp.

(declaim (inline sx ux bool))

(defun sx (n bits)
  "N modulo 2^BITS as a signed integer."
  (let ((u (ldb (byte bits 0) n)))
    (if (logbitp (1- bits) u) (- u (ash 1 bits)) u)))

(defun ux (n bits)
  "N modulo 2^BITS as an unsigned integer."
  (ldb (byte bits 0) n))

(defun bool (x)
  (if x 1 0))

;;; Integers

(defun int-div-s (a b w)
  (cond ((zerop b) (trap 'wasm-integer-divide-by-zero))
        ((and (= b -1) (= a (- (ash 1 (1- w))))) (trap 'wasm-integer-overflow))
        (t (values (truncate a b)))))

(defun int-div-u (a b w)
  (if (zerop b)
      (trap 'wasm-integer-divide-by-zero)
      (sx (truncate (ux a w) (ux b w)) w)))

(defun int-rem-s (a b)
  (if (zerop b)
      (trap 'wasm-integer-divide-by-zero)
      (rem a b)))

(defun int-rem-u (a b w)
  (if (zerop b)
      (trap 'wasm-integer-divide-by-zero)
      (sx (rem (ux a w) (ux b w)) w)))

(defun int-rotl (a k w)
  (let ((u (ux a w))
        (k (mod k w)))
    (sx (logior (ash u k) (ash u (- k w))) w)))

(defun int-clz (a w)
  (- w (integer-length (ux a w))))

(defun int-ctz (a w)
  (let ((u (ux a w)))
    (if (zerop u) w (1- (integer-length (logand u (- u)))))))

;;; Float bits

(defun float-shape (kind)
  "Values: fraction bits and exponent bits of KIND."
  (if (eq kind :f32) (values 23 8) (values 52 11)))

(defun sign-mask (kind)
  (if (eq kind :f32) #x80000000 #x8000000000000000))

(defun quiet-mask (kind)
  (if (eq kind :f32) #x400000 #x8000000000000))

(defun inf-bits (kind)
  (if (eq kind :f32) #x7F800000 #x7FF0000000000000))

(defun fzero (kind negative)
  (make-wasm-float kind (if negative (sign-mask kind) 0)))

(defun finf (kind negative)
  (make-wasm-float kind (logior (inf-bits kind) (if negative (sign-mask kind) 0))))

(defun canonical-nan (kind)
  (make-wasm-float kind (logior (inf-bits kind) (quiet-mask kind))))

(defun quieted (f)
  (let ((kind (wasm-float-kind f)))
    (make-wasm-float kind (logior (wasm-float-bits f) (quiet-mask kind)))))

(defun fnegative-p (f)
  (logtest (wasm-float-bits f) (sign-mask (wasm-float-kind f))))

(defun fdecode (f)
  "Values: class (:nan :inf :zero :finite), negative-p, magnitude (a rational)."
  (let ((kind (wasm-float-kind f))
        (bits (wasm-float-bits f)))
    (multiple-value-bind (mb eb) (float-shape kind)
      (let* ((negative (logbitp (+ mb eb) bits))
             (e (ldb (byte eb mb) bits))
             (m (ldb (byte mb 0) bits))
             (bias (1- (ash 1 (1- eb)))))
        (cond ((= e (1- (ash 1 eb))) (values (if (zerop m) :inf :nan) negative 0))
              ((zerop e)
               (if (zerop m)
                   (values :zero negative 0)
                   (values :finite negative (* m (expt 2 (- 1 bias mb))))))
              (t (values :finite negative (* (logior m (ash 1 mb)) (expt 2 (- e bias mb))))))))))

(defun fresult (kind negative magnitude)
  "The KIND float nearest to the signed MAGNITUDE (a rational)."
  (if (zerop magnitude)
      (fzero kind negative)
      (wasm-float kind (if negative (- magnitude) magnitude))))

(defun nan-result (kind &rest operands)
  "The locked NaN rule: the first NaN operand quieted, else the canonical NaN."
  (let ((nan (find-if #'wasm-float-nan-p operands)))
    (if nan (quieted nan) (canonical-nan kind))))

;;; Float arithmetic

(defun f-add (a b)
  (let ((kind (wasm-float-kind a)))
    (multiple-value-bind (ca na ra) (fdecode a)
      (multiple-value-bind (cb nb rb) (fdecode b)
        (cond ((or (eq ca :nan) (eq cb :nan)) (nan-result kind a b))
              ((and (eq ca :inf) (eq cb :inf)) (if (eq na nb) a (canonical-nan kind)))
              ((eq ca :inf) a)
              ((eq cb :inf) b)
              (t (let ((s (+ (if na (- ra) ra) (if nb (- rb) rb))))
                   (if (zerop s)
                       (fzero kind (and na nb))
                       (wasm-float kind s)))))))))

(defun f-neg (a)
  (make-wasm-float (wasm-float-kind a) (logxor (wasm-float-bits a) (sign-mask (wasm-float-kind a)))))

(defun f-abs (a)
  (make-wasm-float (wasm-float-kind a) (logand (wasm-float-bits a) (1- (sign-mask (wasm-float-kind a))))))

(defun f-copysign (a b)
  (let ((sign (sign-mask (wasm-float-kind a))))
    (make-wasm-float (wasm-float-kind a)
                     (logior (logand (wasm-float-bits a) (1- sign))
                             (logand (wasm-float-bits b) sign)))))

(defun f-sub (a b)
  (if (or (wasm-float-nan-p a) (wasm-float-nan-p b))
      (nan-result (wasm-float-kind a) a b)
      (f-add a (f-neg b))))

(defun f-mul (a b)
  (let ((kind (wasm-float-kind a)))
    (multiple-value-bind (ca na ra) (fdecode a)
      (multiple-value-bind (cb nb rb) (fdecode b)
        (let ((negative (not (eq na nb))))
          (cond ((or (eq ca :nan) (eq cb :nan)) (nan-result kind a b))
                ((or (and (eq ca :inf) (eq cb :zero)) (and (eq ca :zero) (eq cb :inf)))
                 (canonical-nan kind))
                ((or (eq ca :inf) (eq cb :inf)) (finf kind negative))
                (t (fresult kind negative (* ra rb)))))))))

(defun f-div (a b)
  (let ((kind (wasm-float-kind a)))
    (multiple-value-bind (ca na ra) (fdecode a)
      (multiple-value-bind (cb nb rb) (fdecode b)
        (let ((negative (not (eq na nb))))
          (cond ((or (eq ca :nan) (eq cb :nan)) (nan-result kind a b))
                ((or (and (eq ca :inf) (eq cb :inf)) (and (eq ca :zero) (eq cb :zero)))
                 (canonical-nan kind))
                ((eq ca :inf) (finf kind negative))
                ((eq cb :inf) (fzero kind negative))
                ((eq cb :zero) (finf kind negative))
                (t (fresult kind negative (/ ra rb)))))))))

(defun rational-sqrt (kind r)
  "The KIND float nearest to the square root of the positive rational R: the
integer square root of R scaled far past the precision, with a half for a
remainder (no rounding boundary lies strictly between two scaled integers)."
  (let* ((p (if (eq kind :f32) 24 53))
         (d (1- (integer-length (denominator r))))
         (k (ceiling d 2))
         (n (ash (numerator r) (- (* 2 k) d)))
         (want (+ (* 2 p) 8))
         (len (integer-length n)))
    (when (< len want)
      (let ((extra (ceiling (- want len) 2)))
        (setf n (ash n (* 2 extra))
              k (+ k extra))))
    (let* ((s (isqrt n))
           (v (if (= (* s s) n) s (+ s 1/2))))
      (wasm-float kind (/ v (ash 1 k))))))

(defun f-sqrt (a)
  (let ((kind (wasm-float-kind a)))
    (multiple-value-bind (ca na ra) (fdecode a)
      (cond ((eq ca :nan) (nan-result kind a))
            ((eq ca :zero) a)
            (na (canonical-nan kind))
            ((eq ca :inf) a)
            (t (rational-sqrt kind ra))))))

(defun f-integral (a function)
  "A rounded to an integral value by FUNCTION (ceiling, floor, truncate, round)."
  (let ((kind (wasm-float-kind a)))
    (multiple-value-bind (ca na ra) (fdecode a)
      (case ca
        (:nan (nan-result kind a))
        ((:inf :zero) a)
        (t (let ((n (values (funcall function (if na (- ra) ra)))))
             (if (zerop n) (fzero kind na) (wasm-float kind n))))))))

(defparameter *infinity-key* (expt 2 2000)
  "Stands for infinity when comparing magnitudes (larger than any finite f64).")

(defun f-keys (a b)
  "Values: rationals ordered as A and B, and T; NIL when either is a NaN."
  (flet ((key (f)
           (multiple-value-bind (c negative r) (fdecode f)
             (case c
               (:nan (return-from f-keys nil))
               (:inf (if negative (- *infinity-key*) *infinity-key*))
               (t (if negative (- r) r))))))
    (values (key a) (key b) t)))

(defun f-compare (a b test)
  (multiple-value-bind (x y ordered) (f-keys a b)
    (bool (and ordered (funcall test x y)))))

(defun f-ne (a b)
  (multiple-value-bind (x y ordered) (f-keys a b)
    (bool (or (not ordered) (/= x y)))))

(defun f-min (a b)
  (multiple-value-bind (x y ordered) (f-keys a b)
    (cond ((not ordered) (nan-result (wasm-float-kind a) a b))
          ((and (zerop x) (zerop y)) (if (fnegative-p a) a b))
          ((<= x y) a)
          (t b))))

(defun f-max (a b)
  (multiple-value-bind (x y ordered) (f-keys a b)
    (cond ((not ordered) (nan-result (wasm-float-kind a) a b))
          ((and (zerop x) (zerop y)) (if (fnegative-p a) b a))
          ((>= x y) a)
          (t b))))

;;; Conversions

(defun f-to-int (a signed width saturate)
  "trunc (SATURATE NIL: traps) or trunc_sat of A to a WIDTH-bit integer."
  (multiple-value-bind (c negative r) (fdecode a)
    (let ((lo (if signed (- (ash 1 (1- width))) 0))
          (hi (if signed (1- (ash 1 (1- width))) (1- (ash 1 width)))))
      (sx (case c
            (:nan (if saturate 0 (trap 'wasm-invalid-conversion)))
            (:inf (if saturate (if negative lo hi) (trap 'wasm-integer-overflow)))
            (t (let ((n (values (truncate (if negative (- r) r)))))
                 (cond ((< n lo) (if saturate lo (trap 'wasm-integer-overflow)))
                       ((> n hi) (if saturate hi (trap 'wasm-integer-overflow)))
                       (t n)))))
          width))))

(defun int-to-float (kind a signed width)
  (wasm-float kind (if signed a (ux a width))))

(defun f-promote (a)
  (multiple-value-bind (c negative r) (fdecode a)
    (case c
      (:nan (make-wasm-float :f64 (logior (if negative (sign-mask :f64) 0)
                                          (inf-bits :f64) (quiet-mask :f64)
                                          (ash (ldb (byte 23 0) (wasm-float-bits a)) 29))))
      (:inf (finf :f64 negative))
      (t (fresult :f64 negative r)))))

(defun f-demote (a)
  (multiple-value-bind (c negative r) (fdecode a)
    (case c
      (:nan (make-wasm-float :f32 (logior (if negative (sign-mask :f32) 0)
                                          (inf-bits :f32) (quiet-mask :f32)
                                          (ash (ldb (byte 52 0) (wasm-float-bits a)) -29))))
      (:inf (finf :f32 negative))
      (t (fresult :f32 negative r)))))
