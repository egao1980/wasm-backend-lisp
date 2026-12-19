(in-package #:wasm-backend-lisp/tests)

;;; WebAssembly 3.0 slice 5 (wasm-backend-lisp#11): SIMD in the interpreter.
;;; A v128 crosses the protocol as one unsigned integer, lane 0 in the low bits.

(defun i32x4 (&rest lanes)
  "The v128 of four i32 LANES (lane 0 first), as the protocol gives it."
  (loop for lane in lanes
        for shift from 0 by 32
        sum (ash (ldb (byte 32 0) lane) shift)))

(defparameter *simd-wat*
  "(module
     (memory 1)
     (global $g (export `g`) (mut v128) (v128.const i32x4 1 2 3 4))
     (func (export `add`) (param v128 v128) (result v128) (i32x4.add (local.get 0) (local.get 1)))
     (func (export `lane`) (param v128) (result i32) (i32x4.extract_lane 2 (local.get 0)))
     (func (export `splat`) (param i32) (result v128) (i32x4.splat (local.get 0)))
     (func (export `bump`)
       (global.set $g (i32x4.add (global.get $g) (v128.const i32x4 10 10 10 10))))
     (func (export `store-load`) (param v128) (result v128)
       (v128.store offset=16 (i32.const 0) (local.get 0))
       (v128.load (i32.const 16)))
     (func (export `shuffle`) (param v128 v128) (result v128)
       (i8x16.shuffle 16 17 18 19 0 1 2 3 20 21 22 23 4 5 6 7 (local.get 0) (local.get 1)))
     (func (export `fneg`) (param v128) (result v128) (f32x4.neg (local.get 0)))
     (func (export `sum`) (param i32) (result i32)
       (local $acc v128)
       (loop $l
         (local.set $acc (i32x4.add (local.get $acc) (i32x4.splat (local.get 0))))
         (local.set 0 (i32.sub (local.get 0) (i32.const 1)))
         (br_if $l (local.get 0)))
       (i32.add (i32x4.extract_lane 0 (local.get $acc)) (i32x4.extract_lane 3 (local.get $acc)))))")

(deftest simd-run
  (let ((i (inst *simd-wat*)))
    (ok (equal (list (i32x4 2 4 6 8)) (invoke i "add" (list (i32x4 1 2 3 4) (i32x4 1 2 3 4)))) "i32x4.add")
    (ok (equal (list (i32x4 0 0 0 0)) (invoke i "add" (list (i32x4 -1 -1 -1 -1) (i32x4 1 1 1 1))))
        "lanes wrap, no carry into the next lane")
    (ok (equal '(3) (invoke i "lane" (list (i32x4 1 2 3 4)))) "extract_lane 2")
    (ok (equal (list (i32x4 -5 -5 -5 -5)) (invoke i "splat" '(-5))) "splat, unsigned out")
    (ok (equal (list (i32x4 9 8 7 6)) (invoke i "store-load" (list (i32x4 9 8 7 6)))) "v128.store, v128.load")
    (ok (equal (list (i32x4 5 1 6 2)) (invoke i "shuffle" (list (i32x4 1 2 3 4) (i32x4 5 6 7 8))))
        "i8x16.shuffle picks bytes from both operands")
    (ok (equal (list (i32x4 #x80000000 #xBF800000 #x7FC00000 #x7F800001))
               (invoke i "fneg" (list (i32x4 0 #x3F800000 #xFFC00000 #xFF800001))))
        "f32x4.neg flips the sign bit only, NaN payloads kept")
    (ok (equal '(20) (invoke i "sum" '(4))) "a v128 local in a loop: 4+3+2+1, twice")
    (ok (equal (list (i32x4 -1 -1 -1 -1)) (invoke i "add" (list -1 0))) "a negative v128 in is taken modulo 2^128")
    (ok (typep (caught (invoke i "add" (list (expt 2 128) 0))) 'wasm-value-error) "out of range")))

(deftest simd-global-and-snapshot
  (let ((i (inst *simd-wat*)))
    (invoke i "bump" '())
    (ok (eql (i32x4 11 12 13 14) (global-value (instance-export i "g"))) "a v128 global")
    (let ((again (inst (write-wat (snapshot-instance i)))))
      (ok (eql (i32x4 11 12 13 14) (global-value (instance-export again "g")))
          "a v128 global survives a snapshot (text)")
      (ok (equal (list (i32x4 2 4 6 8)) (invoke again "add" (list (i32x4 1 2 3 4) (i32x4 1 2 3 4))))))
    (let ((again (reload i)))
      (ok (eql (i32x4 11 12 13 14) (global-value (instance-export again "g")))
          "a v128 global survives a snapshot (binary)"))))
