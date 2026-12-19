(in-package #:wasm-backend-lisp)

;;; WebAssembly 3.0 slice 5 (#11): SIMD. A v128 is one unsigned integer below
;;; 2^128, lane 0 in the low bits. Every instruction is plain lane arithmetic
;;; on it (ldb / dpb per lane); float lanes go through the scalar helpers of
;;; numbers.lisp, so NaN bits and rounding are the scalar ops'. Relaxed SIMD
;;; gives the spec's deterministic-profile results (alternative 0). Only new
;;; entries in *OPS*: the non-SIMD path is untouched.

(defconstant +v128-ones+ (1- (ash 1 128)))

(defun vlanes (v w &optional signed)
  "The W-bit lanes of V, lane 0 first, unsigned or SIGNED."
  (loop for shift from 0 below 128 by w
        for u = (ldb (byte w shift) v)
        collect (if signed (sx u w) u)))

(defun vpack (w lanes)
  "The v128 of LANES (integers, each taken modulo 2^W), lane 0 first; missing
lanes are 0."
  (let ((v 0))
    (loop for lane in lanes
          for shift from 0 below 128 by w
          do (setf v (dpb lane (byte w shift) v)))
    v))

(defun float-kind-width (kind)
  (if (eq kind :f32) 32 64))

(defun flanes (v kind)
  "The float lanes of V as wasm-floats of KIND."
  (mapcar (lambda (bits) (make-wasm-float kind bits))
          (vlanes v (float-kind-width kind))))

(defun fpack (kind floats)
  (vpack (float-kind-width kind) (mapcar #'wasm-float-bits floats)))

(defun sat (n lo hi)
  (max lo (min hi n)))

(defun smin (w) (- (ash 1 (1- w))))
(defun smax (w) (1- (ash 1 (1- w))))
(defun umax (w) (1- (ash 1 w)))

(defun mask (flag)
  "All ones (as -1) for a true FLAG, else 0."
  (if flag -1 0))

(defun vbool (x)
  "The lane mask of a scalar comparison result (1 or 0)."
  (if (eql x 1) -1 0))

(defun simd-op (name)
  (intern (string-upcase name) :keyword))

(defun set-op (name handler)
  (setf (gethash (simd-op name) *ops*) handler))

(defun ternary (function)
  (lambda (run frame node)
    (declare (ignore frame node))
    (let* ((c (pop-value run))
           (b (pop-value run))
           (a (pop-value run)))
      (push-value run (funcall function a b c)))
    nil))

(defun lanewise (w signed function)
  "A binary v128 function applying FUNCTION to W-bit lane pairs."
  (lambda (a b)
    (vpack w (mapcar function (vlanes a w signed) (vlanes b w signed)))))

(defun lanewise-1 (w signed function)
  (lambda (a)
    (vpack w (mapcar function (vlanes a w signed)))))

(defun flanewise (kind function)
  (lambda (a b)
    (fpack kind (mapcar function (flanes a kind) (flanes b kind)))))

(defun flanewise-1 (kind function)
  (lambda (a)
    (fpack kind (mapcar function (flanes a kind)))))

;;; Constants, bitwise

(defop :v128.const (run frame node)
  (push-value run (arg node))
  nil)

(set-op "v128.not" (unary (lambda (a) (logxor a +v128-ones+))))
(set-op "v128.and" (binary #'logand))
(set-op "v128.andnot" (binary (lambda (a b) (logand a (logxor b +v128-ones+)))))
(set-op "v128.or" (binary #'logior))
(set-op "v128.xor" (binary #'logxor))

(defun bitselect (a b c)
  (logior (logand a c) (logand b (logxor c +v128-ones+))))

(set-op "v128.bitselect" (ternary #'bitselect))
(set-op "v128.any_true" (unary (lambda (a) (bool (/= a 0)))))
;; Deterministic profile: the mask as it is, i.e. bitselect.
(dolist (shape '("i8x16" "i16x8" "i32x4" "i64x2"))
  (set-op (format nil "~A.relaxed_laneselect" shape) (ternary #'bitselect)))

;;; Shuffles

(defun swizzle (a s)
  (let ((bytes (vlanes a 8)))
    (vpack 8 (mapcar (lambda (j) (if (< j 16) (nth j bytes) 0)) (vlanes s 8)))))

(set-op "i8x16.swizzle" (binary #'swizzle))
;; Deterministic profile: an index out of range gives 0, as swizzle.
(set-op "i8x16.relaxed_swizzle" (binary #'swizzle))

(defop :i8x16.shuffle (run frame node)
  (let* ((b (pop-value run))
         (a (pop-value run))
         (bytes (append (vlanes a 8) (vlanes b 8))))
    (push-value run (vpack 8 (mapcar (lambda (j) (nth j bytes)) (arg node))))
    nil))

;;; Splat, extract, replace

(defun register-lane-access (shape w float)
  (let ((kind (and float (if (= w 32) :f32 :f64))))
    (flet ((bits (x) (if float (wasm-float-bits x) x)))
      (set-op (format nil "~A.splat" shape)
              (unary (lambda (x) (vpack w (make-list (floor 128 w) :initial-element (bits x))))))
      (set-op (format nil "~A.replace_lane" shape)
              (lambda (run frame node)
                (declare (ignore frame))
                (let* ((x (pop-value run))
                       (v (pop-value run)))
                  (push-value run (dpb (bits x) (byte w (* w (arg node))) v)))
                nil))
      (flet ((extract (name convert)
               (set-op (format nil "~A.~A" shape name)
                       (lambda (run frame node)
                         (declare (ignore frame))
                         (push-value run (funcall convert (ldb (byte w (* w (arg node)))
                                                               (pop-value run))))
                         nil))))
        (cond (float (extract "extract_lane" (lambda (u) (make-wasm-float kind u))))
              ((< w 32)
               (extract "extract_lane_s" (lambda (u) (sx u w)))
               (extract "extract_lane_u" #'identity))
              (t (extract "extract_lane" (lambda (u) (sx u w)))))))))

(register-lane-access "i8x16" 8 nil)
(register-lane-access "i16x8" 16 nil)
(register-lane-access "i32x4" 32 nil)
(register-lane-access "i64x2" 64 nil)
(register-lane-access "f32x4" 32 t)
(register-lane-access "f64x2" 64 t)

;;; Integer lanes

(defun register-simd-int-ops (shape w)
  (let ((lo (smin w)) (hi (smax w)) (uhi (umax w)) (n (floor 128 w)))
    (flet ((bin (name signed function)
             (set-op (format nil "~A.~A" shape name) (binary (lanewise w signed function))))
           (un (name signed function)
             (set-op (format nil "~A.~A" shape name) (unary (lanewise-1 w signed function)))))
      (bin "add" nil #'+)
      (bin "sub" nil #'-)
      (bin "mul" nil #'*)
      (bin "add_sat_s" t (lambda (a b) (sat (+ a b) lo hi)))
      (bin "add_sat_u" nil (lambda (a b) (sat (+ a b) 0 uhi)))
      (bin "sub_sat_s" t (lambda (a b) (sat (- a b) lo hi)))
      (bin "sub_sat_u" nil (lambda (a b) (sat (- a b) 0 uhi)))
      (bin "min_s" t #'min)
      (bin "min_u" nil #'min)
      (bin "max_s" t #'max)
      (bin "max_u" nil #'max)
      (bin "avgr_u" nil (lambda (a b) (ash (+ a b 1) -1)))
      (bin "eq" nil (lambda (a b) (mask (= a b))))
      (bin "ne" nil (lambda (a b) (mask (/= a b))))
      (bin "lt_s" t (lambda (a b) (mask (< a b))))
      (bin "lt_u" nil (lambda (a b) (mask (< a b))))
      (bin "gt_s" t (lambda (a b) (mask (> a b))))
      (bin "gt_u" nil (lambda (a b) (mask (> a b))))
      (bin "le_s" t (lambda (a b) (mask (<= a b))))
      (bin "le_u" nil (lambda (a b) (mask (<= a b))))
      (bin "ge_s" t (lambda (a b) (mask (>= a b))))
      (bin "ge_u" nil (lambda (a b) (mask (>= a b))))
      (un "abs" t #'abs)
      (un "neg" nil #'-)
      (un "popcnt" nil #'logcount)
      (set-op (format nil "~A.all_true" shape)
              (unary (lambda (a) (bool (notany #'zerop (vlanes a w))))))
      (set-op (format nil "~A.bitmask" shape)
              (unary (lambda (a)
                       (loop for lane in (vlanes a w)
                             for i from 0
                             sum (if (logbitp (1- w) lane) (ash 1 i) 0)))))
      (flet ((shift (name function)
               (set-op (format nil "~A.~A" shape name)
                       (binary (lambda (v k)
                                 (let ((k (mod k w)))
                                   (funcall (lanewise-1 w (string= name "shr_s")
                                                        (lambda (x) (funcall function x k)))
                                            v)))))))
        (shift "shl" #'ash)
        (shift "shr_s" (lambda (x k) (ash x (- k))))
        (shift "shr_u" (lambda (x k) (ash x (- k)))))
      (when (= w 16)
        (flet ((q15 (a b)
                 (sat (ash (+ (* a b) #x4000) -15) lo hi)))
          (bin "q15mulr_sat_s" t #'q15)
          ;; Deterministic profile: the saturating result.
          (bin "relaxed_q15mulr_s" t #'q15)))
      n)))

(register-simd-int-ops "i8x16" 8)
(register-simd-int-ops "i16x8" 16)
(register-simd-int-ops "i32x4" 32)
(register-simd-int-ops "i64x2" 64)

;;; Narrow, extend, extmul, pairwise, dot

(defun shape-name (w)
  (ecase w (8 "i8x16") (16 "i16x8") (32 "i32x4") (64 "i64x2")))

(defun half (lanes high)
  (let ((n (floor (length lanes) 2)))
    (if high (nthcdr n lanes) (subseq lanes 0 n))))

(dolist (w '(8 16))
  (let ((w w) (from (* 2 w)))
    (dolist (signed '(t nil))
      (let ((signed signed))
        (set-op (format nil "~A.narrow_~A_~:[u~;s~]" (shape-name w) (shape-name from) signed)
                (binary (lambda (a b)
                          (vpack w (mapcar (lambda (x)
                                             (if signed
                                                 (sat x (smin w) (smax w))
                                                 (sat x 0 (umax w))))
                                           (append (vlanes a from t) (vlanes b from t)))))))))))

(dolist (w '(16 32 64))
  (let* ((w w) (from (floor w 2)) (to-shape (shape-name w)) (from-shape (shape-name from)))
    (dolist (signed '(t nil))
      (let ((signed signed) (su (if signed "s" "u")))
        (dolist (high '(nil t))
          (let ((high high) (part (if high "high" "low")))
            (set-op (format nil "~A.extend_~A_~A_~A" to-shape part from-shape su)
                    (unary (lambda (a) (vpack w (half (vlanes a from signed) high)))))
            (set-op (format nil "~A.extmul_~A_~A_~A" to-shape part from-shape su)
                    (binary (lambda (a b)
                              (vpack w (mapcar #'* (half (vlanes a from signed) high)
                                               (half (vlanes b from signed) high))))))))
        (set-op (format nil "~A.extadd_pairwise_~A_~A" to-shape from-shape su)
                (unary (lambda (a)
                         (vpack w (loop for (x y) on (vlanes a from signed) by #'cddr
                                        collect (+ x y))))))))))

(defun pair-sums (products)
  (loop for (x y) on products by #'cddr collect (+ x y)))

(set-op "i32x4.dot_i16x8_s"
        (binary (lambda (a b)
                  (vpack 32 (pair-sums (mapcar #'* (vlanes a 16 t) (vlanes b 16 t)))))))

;; Deterministic profile: the wrapping dot product, both operands signed.
(defun relaxed-dot-i16 (a b)
  "The i16 lanes (signed, wrapped) of the relaxed i8x16 dot product."
  (mapcar (lambda (x) (sx x 16)) (pair-sums (mapcar #'* (vlanes a 8 t) (vlanes b 8 t)))))

(set-op "i16x8.relaxed_dot_i8x16_i7x16_s"
        (binary (lambda (a b) (vpack 16 (relaxed-dot-i16 a b)))))

(set-op "i32x4.relaxed_dot_i8x16_i7x16_add_s"
        (ternary (lambda (a b c)
                   (vpack 32 (mapcar #'+ (pair-sums (relaxed-dot-i16 a b)) (vlanes c 32))))))

;;; Float lanes

(defun f-pmin (a b)
  (if (eql 1 (f-compare b a #'<)) b a))

(defun f-pmax (a b)
  (if (eql 1 (f-compare a b #'<)) b a))

(defun f-madd (a b c)
  "Deterministic profile of relaxed_madd: unfused, the product rounded first."
  (f-add (f-mul a b) c))

(dolist (kind '(:f32 :f64))
  (let* ((kind kind) (shape (if (eq kind :f32) "f32x4" "f64x2")))
    (flet ((bin (name function)
             (set-op (format nil "~A.~A" shape name) (binary (flanewise kind function))))
           (un (name function)
             (set-op (format nil "~A.~A" shape name) (unary (flanewise-1 kind function))))
           (cmp (name function)
             (set-op (format nil "~A.~A" shape name)
                     (binary (lambda (a b)
                               (vpack (float-kind-width kind)
                                      (mapcar (lambda (x y) (vbool (funcall function x y)))
                                              (flanes a kind) (flanes b kind))))))))
      (bin "add" #'f-add)
      (bin "sub" #'f-sub)
      (bin "mul" #'f-mul)
      (bin "div" #'f-div)
      (bin "min" #'f-min)
      (bin "max" #'f-max)
      (bin "pmin" #'f-pmin)
      (bin "pmax" #'f-pmax)
      ;; Deterministic profile: min and max.
      (bin "relaxed_min" #'f-min)
      (bin "relaxed_max" #'f-max)
      (un "abs" #'f-abs)
      (un "neg" #'f-neg)
      (un "sqrt" #'f-sqrt)
      (un "ceil" (lambda (a) (f-integral a #'ceiling)))
      (un "floor" (lambda (a) (f-integral a #'floor)))
      (un "trunc" (lambda (a) (f-integral a #'truncate)))
      (un "nearest" (lambda (a) (f-integral a #'round)))
      (cmp "eq" (lambda (a b) (f-compare a b #'=)))
      (cmp "ne" #'f-ne)
      (cmp "lt" (lambda (a b) (f-compare a b #'<)))
      (cmp "gt" (lambda (a b) (f-compare a b #'>)))
      (cmp "le" (lambda (a b) (f-compare a b #'<=)))
      (cmp "ge" (lambda (a b) (f-compare a b #'>=)))
      (set-op (format nil "~A.relaxed_madd" shape)
              (ternary (lambda (a b c)
                         (fpack kind (mapcar #'f-madd (flanes a kind) (flanes b kind)
                                             (flanes c kind))))))
      (set-op (format nil "~A.relaxed_nmadd" shape)
              (ternary (lambda (a b c)
                         (fpack kind (mapcar (lambda (x y z) (f-madd (f-neg x) y z))
                                             (flanes a kind) (flanes b kind)
                                             (flanes c kind)))))))))

;;; Conversions

(set-op "f32x4.demote_f64x2_zero"
        (unary (lambda (a) (fpack :f32 (mapcar #'f-demote (flanes a :f64))))))

(set-op "f64x2.promote_low_f32x4"
        (unary (lambda (a) (fpack :f64 (mapcar #'f-promote (half (flanes a :f32) nil))))))

(dolist (signed '(t nil))
  (let ((signed signed) (su (if signed "s" "u")))
    (flet ((trunc-f32 (a)
             (vpack 32 (mapcar (lambda (f) (f-to-int f signed 32 t)) (flanes a :f32))))
           (trunc-f64 (a)
             (vpack 32 (mapcar (lambda (f) (f-to-int f signed 32 t)) (flanes a :f64)))))
      (set-op (format nil "i32x4.trunc_sat_f32x4_~A" su) (unary #'trunc-f32))
      (set-op (format nil "i32x4.trunc_sat_f64x2_~A_zero" su) (unary #'trunc-f64))
      ;; Deterministic profile: the saturating conversions.
      (set-op (format nil "i32x4.relaxed_trunc_f32x4_~A" su) (unary #'trunc-f32))
      (set-op (format nil "i32x4.relaxed_trunc_f64x2_~A_zero" su) (unary #'trunc-f64)))
    (set-op (format nil "f32x4.convert_i32x4_~A" su)
            (unary (lambda (a)
                     (fpack :f32 (mapcar (lambda (x) (int-to-float :f32 x signed 32))
                                         (vlanes a 32 signed))))))
    (set-op (format nil "f64x2.convert_low_i32x4_~A" su)
            (unary (lambda (a)
                     (fpack :f64 (mapcar (lambda (x) (int-to-float :f64 x signed 32))
                                         (half (vlanes a 32 signed) nil))))))))

;;; Memory

(defun simd-address (run frame memarg width)
  "Values: the memory data and the effective address of a WIDTH-octet access at
the popped address."
  (let* ((memory (frame-memory frame (memarg-memory memarg)))
         (data (lisp-memory-data memory)))
    (values data (effective-address data memarg (pop-value run) width
                                    (lisp-memory-address-bits memory)))))

(defun read-le (data ea width)
  (declare (type octets data))
  (let ((u 0))
    (dotimes (k width u)
      (setf u (logior u (ash (aref data (+ ea k)) (* 8 k)))))))

(defun write-le (data ea width bits)
  (declare (type octets data))
  (dotimes (k width)
    (setf (aref data (+ ea k)) (ldb (byte 8 (* 8 k)) bits))))

(defun simd-load-handler (width convert)
  "A load of WIDTH octets whose little-endian value CONVERT turns into a v128."
  (lambda (run frame node)
    (multiple-value-bind (data ea) (simd-address run frame (arg node) width)
      (push-value run (funcall convert (read-le data ea width))))
    nil))

(set-op "v128.load" (simd-load-handler 16 #'identity))
(set-op "v128.load32_zero" (simd-load-handler 4 #'identity))
(set-op "v128.load64_zero" (simd-load-handler 8 #'identity))

(dolist (w '(8 16 32 64))
  (let ((w w))
    (set-op (format nil "v128.load~D_splat" w)
            (simd-load-handler (floor w 8)
                               (lambda (u) (vpack w (make-list (floor 128 w) :initial-element u)))))))

(dolist (w '(8 16 32))
  (let ((w w))
    (dolist (signed '(t nil))
      (let ((signed signed))
        (set-op (format nil "v128.load~Dx~D_~:[u~;s~]" w (floor 64 w) signed)
                (simd-load-handler 8 (lambda (u)
                                       (vpack (* 2 w) (subseq (vlanes u w signed) 0 (floor 64 w))))))))))

(defop :v128.store (run frame node)
  (let ((v (pop-value run)))
    (multiple-value-bind (data ea) (simd-address run frame (arg node) 16)
      (write-le data ea 16 v)))
  nil)

(dolist (w '(8 16 32 64))
  (let ((w w) (width (floor w 8)))
    (set-op (format nil "v128.load~D_lane" w)
            (lambda (run frame node)
              (destructuring-bind (memarg lane) (instruction-args node)
                (let ((v (pop-value run)))
                  (multiple-value-bind (data ea) (simd-address run frame memarg width)
                    (push-value run (dpb (read-le data ea width) (byte w (* w lane)) v)))))
              nil))
    (set-op (format nil "v128.store~D_lane" w)
            (lambda (run frame node)
              (destructuring-bind (memarg lane) (instruction-args node)
                (let ((v (pop-value run)))
                  (multiple-value-bind (data ea) (simd-address run frame memarg width)
                    (write-le data ea width (ldb (byte w (* w lane)) v)))))
              nil))))
