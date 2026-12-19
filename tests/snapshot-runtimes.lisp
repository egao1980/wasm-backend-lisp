(in-package #:wasm-backend-lisp/tests)

;;; Slice 6 (#3): the saved file is a standard module. wasm-tools validates it;
;;; Node and Wasmtime (Python, through uv) load it and see the session's state.
;;; Each tool is found on PATH and run with process-protocol; a missing tool
;;; skips its test. Files go to tests/out/ (git-ignored).

(defparameter *runtime-wat*
  "(module
     (type $v2i (func (result i32)))
     (global $n (export `n`) (mut i32) (i32.const 0))
     (memory $mem (export `mem`) 1 4)
     (table $t (export `tab`) 4 funcref)
     (elem declare func $seven)
     (func $seven (result i32) (i32.const 7))
     (func (export `bump`) (result i32)
       (global.set $n (i32.add (global.get $n) (i32.const 1)))
       (i32.store (i32.const 16) (global.get $n))
       (global.get $n))
     (func (export `grow`) (param i32) (result i32) (memory.grow (local.get 0)))
     (func (export `set`) (param i32) (table.set $t (local.get 0) (ref.func $seven)))
     (func (export `via`) (param i32) (result i32) (call_indirect (type $v2i) (local.get 0))))")

(defun runtime-session ()
  "A *runtime-wat* instance (no imports) after a session: bump twice, memory
grown to 2 pages and octet 70000 set from Lisp, table element 2 set to $seven,
$seven redefined to return 77."
  (let ((i (inst *runtime-wat*)))
    (invoke i "bump" '())
    (invoke i "bump" '())
    (invoke i "grow" '(1))
    (memory-write (instance-export i "mem") 70000 (octets 90))
    (invoke i "set" '(2))
    (redefine-fields i (w "(func $seven (result i32) (i32.const 77))"))
    i))

(defparameter *runtime-expected* '("2" "2" "90" "2" "3" "77")
  "What a runtime prints for the saved session: global n, octets 16 and 70000,
memory pages, then bump() and via(2).")

(defun lisp-observation (instance)
  "*runtime-expected*'s observations on INSTANCE, as strings."
  (mapcar #'princ-to-string
          (list (global-value (instance-export instance "n"))
                (first (octets-at instance 16 1))
                (first (octets-at instance 70000 1))
                (memory-size (instance-export instance "mem"))
                (first (invoke instance "bump" '()))
                (first (invoke instance "via" '(2))))))

(defun saved-runtime-session (name)
  "The runtime session saved to tests/out/NAME: its file name, or the error."
  (value-or-condition (save-snapshot (runtime-session) name)))

(deftest snapshot-runtime-session-in-lisp
  (let ((loaded (value-or-condition (reload (runtime-session)))))
    (ok (typep loaded 'wasm-instance))
    (when (typep loaded 'wasm-instance)
      (ok (equal *runtime-expected* (lisp-observation loaded))
          "the interpreter sees what the runtimes must see"))))

(deftest snapshot-wasm-tools-validate
  (with-program (wasm-tools "wasm-tools")
    (let ((file (saved-runtime-session "runtime-wasm-tools.wasm")))
      (ok (stringp file) (format nil "saved: ~A" file))
      (when (stringp file)
        (multiple-value-bind (code out err) (run-program (list wasm-tools "validate" file))
          (ok (eql 0 code) (format nil "wasm-tools validate exits 0 (~A~A)" out err))))
      (let ((session (session)))
        (let ((big (value-or-condition (save-snapshot session "session-wasm-tools.wasm"))))
          (ok (stringp big) (format nil "the full session saved: ~A" big))
          (when (stringp big)
            (multiple-value-bind (code out err) (run-program (list wasm-tools "validate" big))
              (ok (eql 0 code)
                  (format nil "the full session (imports, redefinitions, segments) validates (~A~A)"
                          out err)))))))))

(defparameter *node-script*
  "const fs = require('fs');
WebAssembly.instantiate(fs.readFileSync(process.argv[1])).then(({instance}) => {
  const e = instance.exports;
  const octets = new Uint8Array(e.mem.buffer);
  const seen = [e.n.value, octets[16], octets[70000], e.mem.buffer.byteLength / 65536];
  seen.push(e.bump(), e.via(2));
  console.log(seen.join(' '));
}).catch((error) => { console.error(String(error)); process.exit(1); });")

(deftest snapshot-runs-under-node
  (with-program (node "node")
    (let ((file (saved-runtime-session "runtime-node.wasm")))
      (ok (stringp file) (format nil "saved: ~A" file))
      (when (stringp file)
        (multiple-value-bind (code out err) (run-program (list node "-e" *node-script* file))
          (ok (eql 0 code) (format nil "node exits 0 (~A)" err))
          (ok (equal *runtime-expected* (output-words out))
              (format nil "node sees the session's state: ~S" out)))))))

(defparameter *wasmtime-script*
  "import sys, wasmtime
store = wasmtime.Store()
module = wasmtime.Module.from_file(store.engine, sys.argv[1])
instance = wasmtime.Instance(store, module, [])
e = instance.exports(store)
mem = e['mem']
seen = [e['n'].value(store), mem.read(store, 16, 17)[0], mem.read(store, 70000, 70001)[0], mem.size(store)]
seen += [e['bump'](store), e['via'](store, 2)]
print(' '.join(str(x) for x in seen))")

(deftest snapshot-runs-under-wasmtime
  (with-program (uv "uv")
    (let ((file (saved-runtime-session "runtime-wasmtime.wasm")))
      (ok (stringp file) (format nil "saved: ~A" file))
      (when (stringp file)
        (multiple-value-bind (code out err)
            (run-program (list uv "run" "--quiet" "--with" "wasmtime" "python" "-I" "-c"
                               *wasmtime-script* file))
          (if (and (not (eql 0 code)) (search "No module named" err))
              (skip (format nil "wasmtime not installable through uv: ~A" err))
              (progn
                (ok (eql 0 code) (format nil "wasmtime exits 0 (~A)" err))
                (ok (equal *runtime-expected* (output-words out))
                    (format nil "wasmtime sees the session's state: ~S" out)))))))))
