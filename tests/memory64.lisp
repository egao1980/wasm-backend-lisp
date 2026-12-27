(in-package #:wasm-backend-lisp/tests)

;;; WebAssembly 3.0 slice 1 (#7, wasm-protocol#30): several memories, 64-bit
;;; memories and tables in the interpreter; snapshots of them run elsewhere.

(defparameter *mem64-wat*
  "(module
     (memory $a (export `a`) 1)
     (memory $b (export `b`) i64 1 4)
     (table $t (export `t`) i64 2 funcref)
     (type $v2i (func (result i32)))
     (elem (table $t) (i64.const 1) func $nine)
     (func $nine (result i32) (i32.const 9))
     (func (export `st`) (param i64 i64) (i64.store $b (local.get 0) (local.get 1)))
     (func (export `ld`) (param i64) (result i64) (i64.load $b (local.get 0)))
     (func (export `ld-a`) (param i32) (result i32) (i32.load8_u $a (local.get 0)))
     (func (export `size`) (result i64) (memory.size $b))
     (func (export `grow`) (param i64) (result i64) (memory.grow $b (local.get 0)))
     (func (export `copy`) (param i32 i64 i32) (memory.copy $a $b (local.get 0) (local.get 1) (local.get 2)))
     (func (export `tsize`) (result i64) (table.size $t))
     (func (export `via`) (param i64) (result i32) (call_indirect $t (type $v2i) (local.get 0))))")

(deftest memory64-loads-and-stores
  (let ((i (inst *mem64-wat*)))
    (invoke i "st" '(8 42))
    (ok (equal '(42) (invoke i "ld" '(8))))
    (invoke i "st" '(16 -1))
    (ok (equal '(-1) (invoke i "ld" '(16))) "i64 results stay signed")
    (ok (equalp (octets 42 0 0 0) (memory-read (instance-export i "b") 8 4)))
    (ok (equalp (octets 0) (memory-read (instance-export i "a") 8 1)) "memory $a untouched")))

(deftest memory64-size-and-grow
  (let ((i (inst *mem64-wat*)))
    (ok (equal '(1) (invoke i "size" '())))
    (ok (equal '(1) (invoke i "grow" '(1))))
    (ok (equal '(2) (invoke i "size" '())))
    (ok (equal '(-1) (invoke i "grow" '(3))) "past the maximum: -1")
    (ok (= 2 (memory-size (instance-export i "b"))))
    (ok (eq :i64 (limits-address-type (memory-limits (extern-type (instance-export i "b"))))))
    (ok (eq :i32 (limits-address-type (memory-limits (extern-type (instance-export i "a"))))))))

(deftest memory64-out-of-bounds
  (let ((i (inst *mem64-wat*)))
    (ok (typep (caught (invoke i "ld" (list (expt 2 32)))) 'wasm-trap)
        "an address past 4 GiB traps, it does not wrap")
    (ok (typep (caught (invoke i "ld" '(-1))) 'wasm-trap)
        "address 2^64-1 traps")))

(deftest memory-copy-between-memories
  (let ((i (inst *mem64-wat*)))
    (invoke i "st" '(100 #x0807060504030201))
    (invoke i "copy" '(10 100 8))
    (ok (equal '(1) (invoke i "ld-a" '(10))))
    (ok (equal '(8) (invoke i "ld-a" '(17))))
    (ok (typep (caught (invoke i "copy" '(0 65535 2))) 'wasm-trap) "source past the end")))

(deftest table64-indices
  (let ((i (inst *mem64-wat*)))
    (ok (equal '(2) (invoke i "tsize" '())))
    (ok (equal '(9) (invoke i "via" '(1))))
    (ok (typep (caught (invoke i "via" (list (expt 2 32)))) 'wasm-trap))
    (ok (eq :i64 (limits-address-type (table-limits (extern-type (instance-export i "t"))))))))

(deftest impossible-minimum
  "A minimum the host cannot allocate is a wasm-exhaustion naming the field (#61)."
  (flet ((exhausted (text)
           (let ((c (caught (inst text))))
             (list (typep c 'wasm-exhaustion)
                   (and (typep c 'wasm-trap)
                        (wasm-trap-instance c)
                        (null (wasm-stop-call c))
                        (let ((index (wasm-trap-index c)))
                          (list (idx-value index) (idx-name index))))
                   (and c (search "out of memory" (princ-to-string c)) t)))))
    (ok (equal '(t (0 nil) t) (exhausted "(module (memory i64 200000000000000))")))
    (ok (equal '(t (1 "big") t)
               (exhausted "(module (memory 1) (memory $big i64 200000000000000))")))
    (ok (equal '(t (1 "big") t)
               (exhausted "(module (table 1 funcref) (table $big i64 5000000000000000000 funcref))")))
    ;; Below ARRAY-DIMENSION-LIMIT on a 64-bit Lisp, above any heap.
    (ok (equal '(t (0 nil) t) (exhausted "(module (memory i64 200000000))")))
    (ok (equal '(t (0 nil) t) (exhausted "(module (table i64 20000000000000 funcref))")))
    (ok (equal '(t (0 nil) t) (exhausted "(module (table i64 1000000000000 funcref))")))))

(defun memory64-session ()
  (let ((i (inst *mem64-wat*)))
    (invoke i "grow" '(1))
    (invoke i "st" (list 70000 #x2a))
    (memory-write (instance-export i "a") 5 (octets 7))
    i))

(deftest memory64-snapshot-reloads
  (let* ((session (memory64-session))
         (loaded (value-or-condition (reload session))))
    (ok (typep loaded 'wasm-instance) (format nil "reloads: ~A" loaded))
    (when (typep loaded 'wasm-instance)
      (ok (null (state-differences session loaded)) "same globals, memories and tables")
      (ok (equal '(2) (invoke loaded "size" '())))
      (ok (equal '(#x2a) (invoke loaded "ld" '(70000))))
      (ok (equal '(7) (invoke loaded "ld-a" '(5))))
      (ok (equal '(9) (invoke loaded "via" '(1)))))))

(deftest memory64-snapshot-validates
  (with-program (wasm-tools "wasm-tools")
    (let ((file (value-or-condition (save-snapshot (memory64-session) "memory64.wasm"))))
      (ok (stringp file) (format nil "saved: ~A" file))
      (when (stringp file)
        (multiple-value-bind (code out err) (run-program (list wasm-tools "validate" file))
          (ok (eql 0 code) (format nil "wasm-tools validate exits 0 (~A~A)" out err)))))))

(defparameter *memory64-node-script*
  "const fs = require('fs');
// Independent empty table64 and memory64. Never probe the snapshot itself.
const probe = new Uint8Array([0,97,115,109,1,0,0,0,4,4,1,112,4,0,5,3,1,4,0]);
if (!WebAssembly.validate(probe)) process.exit(77);
WebAssembly.instantiate(fs.readFileSync(process.argv[1])).then(({instance}) => {
  const e = instance.exports;
  console.log([e.size(), e.ld(70000n), e['ld-a'](5), e.via(1n)].join(' '));
}).catch((error) => { console.error(String(error)); process.exit(1); });")

(deftest memory64-snapshot-runs-under-node
  (with-program (node "node")
    (let ((file (value-or-condition (save-snapshot (memory64-session) "memory64-node.wasm"))))
      (ok (stringp file) (format nil "saved: ~A" file))
      (when (stringp file)
        (multiple-value-bind (code out err) (run-program (list node "-e" *memory64-node-script* file))
          (if (eql 77 code)
              (skip "Node lacks table64 or memory64 support")
              (progn
                (ok (eql 0 code) (format nil "node exits 0 (~A)" err))
                (ok (equal '("2" "42" "7" "9") (output-words out))
                    (format nil "node sees the session's state: ~S" out)))))))))

(defparameter *memory64-wasmtime-script*
  "import sys, wasmtime
config = wasmtime.Config()
config.wasm_memory64 = True
config.wasm_multi_memory = True
engine = wasmtime.Engine(config)
store = wasmtime.Store(engine)
module = wasmtime.Module.from_file(engine, sys.argv[1])
e = wasmtime.Instance(store, module, []).exports(store)
print(' '.join(str(x) for x in [e['size'](store), e['ld'](store, 70000), e['ld-a'](store, 5), e['via'](store, 1)]))")

(deftest memory64-snapshot-runs-under-wasmtime
  (with-program (uv "uv")
    (let ((file (value-or-condition (save-snapshot (memory64-session) "memory64-wasmtime.wasm"))))
      (ok (stringp file) (format nil "saved: ~A" file))
      (when (stringp file)
        (multiple-value-bind (code out err)
            (run-program (list uv "run" "--quiet" "--with" "wasmtime" "python" "-I" "-c"
                               *memory64-wasmtime-script* file))
          (if (and (not (eql 0 code)) (search "No module named" err))
              (skip (format nil "wasmtime not installable through uv: ~A" err))
              (progn
                (ok (eql 0 code) (format nil "wasmtime exits 0 (~A)" err))
                (ok (equal '("2" "42" "7" "9") (output-words out))
                    (format nil "wasmtime sees the session's state: ~S" out)))))))))
