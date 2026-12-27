# wasm-backend-lisp

A WebAssembly interpreter written in Common Lisp. It runs modules read with [wasm-protocol](https://github.com/egao1980/wasm-protocol), in your Lisp image, with no native library and no helper process.

It keeps the WebAssembly call stack as plain Lisp data. So when a call fails, it stops right there with the stack intact: you can look at the frames and their locals, redefine the broken function, and restart the call. The way you would in a Lisp debugger.

## Why it exists

Fast WebAssembly runtimes exist. They unwind the stack on an error and give you a message. I want a trap to stop with the stack still live, so the code can be fixed and the call carried on, the way a Lisp image does it. And I want to save the whole session as a standard `.wasm` file when I'm done.

There are three pieces:

| Repo | What it is |
|------|------------|
| [wasm-protocol](https://github.com/egao1980/wasm-protocol) | Modules as Lisp data: WAT and `.wasm` in and out, validation, the engine and debugger interface. |
| **wasm-backend-lisp** (this one) | The interpreter. |
| [repl-backend-wasm](https://github.com/egao1980/repl-backend-wasm) | A REPL where you type annotated WAT: definitions add to a live module, bare instructions run. |

The goal behind all three is [cl-stack-micro](https://github.com/egao1980/cl-stack-micro#wat-mode), an LLM harness. In its WAT mode the model's replies are WAT, run in that REPL on this interpreter.

## Status

Alpha. Most of the code is written by AI agents (Claude) under my direction, and I review and steer.

What runs:

- WebAssembly 3.0 core, all of it. The whole official spec suite (`wg-3.0`, 258 files) passes: multiple memories, 64-bit memories and tables, tail calls, typed function references, exceptions, SIMD and relaxed SIMD, garbage collection, extended constant expressions.
- The 2.0 suite (`wg-2.0`, 90 files) passes too, minus the commands whose meaning 3.0 changed.

GC objects (structs, arrays, `i31`) are plain Lisp objects, owned by the Lisp garbage collector. Casts and linking use wasm-protocol's type identity, so two modules that define the same types can share objects.

It is slow next to a JIT. On SBCL a recursive `fac(20)` takes about 8 µs, and a loop of a million iterations about 0.15 s. Floats are computed on bit patterns, so results are the same on SBCL, CCL, ECL and ABCL, NaN payloads included.

## Install

Published to the cl-stack registry. Name it in your system's `:depends-on` and run `cl-repo sync` in the project; `cl-repo install wasm-backend-lisp` pulls it outside a project. It brings `wasm-protocol` with it.

```lisp
(asdf:load-system "wasm-backend-lisp")
```

Create a `wasm-backend-lisp:lisp-engine` and use wasm-protocol (nickname `stack-wasm`) to invoke, inspect and change the running module. The backend also exports `engine-max-array-length` and `execution-statistics`.

## Execution tiers and the REPL

Choose an execution tier when creating the engine. The default remains `:interpreter`. In 0.22.0 the compact tier runs code directly from wasm-protocol 0.21.0.

| Tier | What it does |
|---|---|
| `:interpreter` | Dispatches one instruction at a time. A good starting point for one-off calls and code dominated by imports. |
| `:predecoded` | Reuses resolved handlers and operands for straight-line groups of local and numeric instructions. |
| `:compiled` | Starts with prepared groups and calls Common Lisp `compile` after repeated use. Generated loops can complete many iterations between interrupt polls. Compilation time is part of the first call that reaches the threshold. |
| `:compact` | Reads each operation and its operands by position. Runs until a branch, poll or end of the sequence. Keeps exact frame paths and fuel charges. |

### Compact code

```lisp
(let* ((engine (make-instance 'wasm-backend-lisp:lisp-engine :execution-tier :compact))
       (module (wasm-backend-lisp:compact-module (stack-wasm:read-wasm #p"app.wasm" :compact t)))
       (instance (stack-wasm:instantiate engine module)))
  (values instance (wasm-backend-lisp:execution-statistics engine)))
```

Use both steps for a binary. The reader produces 16-bit tags, operands and block signatures. `compact-module` creates lightweight function wrappers for the debugger and shares the original arrays. Validation checks the same code by position. Each instance keeps its own mutable state. A live edit installs new code in the edited instance while active calls retain their previous bodies. Global initializers and segment expressions keep their ordinary representation.

Ordinary WAT and existing modules remain valid inputs to `compact-module`. If you give an ordinary module directly to a compact engine, the instance keeps a reference to the original tree. Explicit inspection and debugger stops still expose ordinary instructions. See the [loading and validation measurements](https://github.com/egao1980/cl-stack-demos/tree/main/harness/wasm#shared-compact-code).

The compact tier runs stretches of locals, constants, i32 arithmetic, comparisons and untaken `br_if` in one loop, and opens directly nested blocks (the usual shape of a `br_table`) in one step. Fuel charges and stop locations stay exact.

The counter `:compact-dispatches` records instructions handled directly, excluding interpreter fallbacks, and is published on return from the outermost call. A stopped frame keeps its old definition. New calls through a saved export see the replacement. See the [live edit and benchmarks](https://github.com/egao1980/cl-stack-demos/tree/main/harness/wasm#compact-instructions-and-direct-dispatch).

### Compiled calls

```lisp
(let* ((engine (make-instance 'wasm-backend-lisp:lisp-engine :execution-tier :compiled))
       (app (stack-wasm:instantiate
             engine (stack-wasm:read-wat
                     "(module (func $bump (export \"bump\") (param i32) (result i32)
                                local.get 0 i32.const 1 i32.add))")))
       (saved (stack-wasm:instance-export app "bump")))
  (dotimes (i 100) (assert (equal '(4) (stack-wasm:invoke app saved '(3)))))
  (stack-wasm:redefine-fields app
    "(func $bump (param i32) (result i32) local.get 0 i32.const 20 i32.add)")
  (values (stack-wasm:invoke app saved '(3))
          (wasm-backend-lisp:execution-statistics engine)))
;; The saved export now returns (23).
```

Prepared code uses the original instruction list as its key. An active frame finishes its current body. Future calls use the replacement, even through a saved export. Stepping and breakpoints run at the original instruction positions. A group executes only when its entire length fits before the next interrupt poll and fuel boundary. Otherwise the interpreter advances one instruction at a time. Frame edits, traps, restarts and snapshots use the same live Wasm state.

Generated arithmetic handles local reads and writes, i32 constants, add, subtract, multiply, bitwise AND/OR/XOR and left shift, plus f32/f64 constants, add, subtract and multiply. Float results use the same bit-exact arithmetic as the interpreter.

Whole loops must have an empty signature and a balanced operand stack. The original loop compiler accepts up to 64 instructions and six nested conditionals. It supports `if`/`else`, `i32.eqz`, a backedge (`br 0` or `br_if 0`), an exit to an enclosing block and checked memory32 accesses (`i32.load`, `i32.store`, `i32.load8_u`, `i32.store8`).

The region compiler handles larger loops, multiple conditional exits, signed and unsigned comparisons, halfword accesses and nested loops. During warmup the engine counts branches back to the loop header and records both outcomes at each conditional branch. Promotion requires at least four observed backedges in addition to normal warmup. Generated Common Lisp puts the more frequent path inline and checks the condition every time. Later inputs can take either path. The engine uses instruction counts for these decisions and checks fuel and interrupt budgets inside nested loops.

Regions are limited to 192 instructions and eight levels. Child loops need an empty operand stack relative to the region and balanced joins. Unsupported shapes and memory64 accesses fall back to existing execution paths. The same bounded engine cache holds regions and simpler compiled code.

Inspect `execution-statistics` before and after a workload. `:region-compilations` counts successful compilations, `:region-runs` counts executed batches, `:region-backedges` counts taken branches back to loop headers and `:nested-region-runs` counts batches that executed nested control flow together. The [executable Brotli benchmark](https://github.com/egao1980/cl-stack-demos/tree/main/harness/wasm#profile-guided-regions) compares first calls and repeated decodes, checks all output bytes and compares fuel stops with the interpreter. On two 64 KiB outputs the first compiled decode took longer than in 0.14.0, while repeated decodes were substantially faster.

Hot loops and straight-line callers can inline small same-instance Wasm helpers that take one or two i32 arguments, use i32 locals and return one i32. Expansion is limited to four call levels and shares the instruction budget across sites. Recursive, indirect, host and cross-instance calls use normal dispatch. The engine checks available call depth and fuel before executing generated code.

For a batch containing calls, the engine checks each target and its nested dependencies under the same per-instance lock used to install new functions. The lock covers the bounded batch and is released before the next poll or debugger stop. A changed target sends execution back to ordinary dispatch before any effects from that batch. A replacement can compile again after warmup. Alternating between instances with different definitions can reduce reuse because a region caches one variant. Live edits remain visible even when the cache is full.

Read `:inlined-calls` from `execution-statistics` to count calls actually executed inline, including nested calls. Compare the counter before and after your workload. See the [running caller and direct-call benchmarks](https://github.com/egao1980/cl-stack-demos/tree/main/harness/wasm#guarded-direct-calls).

Each iteration reserves enough fuel and time before the next poll for the longest path, then charges only the executed path. If the budget is short, normal dispatch handles the next instruction. On a failed bounds check the engine restores the exact instruction, operands, labels and locals for the debugger. Earlier stores remain committed. You can grow memory and retry just the faulting instruction.

Use `execution-statistics` to check whether a loop compiled. `:loop-compilations` counts generated loops, `:loop-runs` counts entries that completed at least one iteration, and `:loop-iterations` counts completed iterations. The aggregate compilation and execution counts include loop units and entries.

To see why a loop did not compile, set [log-protocol](https://github.com/egao1980/log-protocol)'s level to `:debug`:

```lisp
(stack-log:set-level :debug)
```

Each compilation logs one line, `compiled` or `reused from the region cache`, with the function index and name, the unit (`:span`, `:loop` or `:region`) and, when compiled, the milliseconds it took. A loop the compiler does not support logs `declined`. Generated code that fails to compile is a bug in this backend: that is a warning, with the compiler's messages in the line, and the interpreter runs the code.

### Reusing compiled regions

Keep a cache alive across engine lifetimes to reuse generated loops. The same cache works after reparsing the Wasm. Each engine still owns its plans, debugger state and runtime checks.

```lisp
(defparameter *regions* (make-instance 'wasm-backend-lisp:region-cache :capacity 128))

(defun make-wasm-engine ()
  (make-instance 'wasm-backend-lisp:lisp-engine
                 :execution-tier :compiled :region-cache *regions*))
```

The optional cache holds up to 128 entries by default and accepts any positive integer capacity. It evicts the oldest entry first. A hit requires an exact match of the generated loop and its context after normalizing temporary names. The engine still warms up and checks the candidate. It installs the saved function with fresh local guards. Straight-line spans and code with live call dependencies stay local. Supplying no cache or NIL leaves persistent reuse off.

In `execution-statistics`, `:region-cache-entries` reports shared occupancy. `:region-cache-hits`, `:region-cache-misses` and `:region-cache-evictions` report installations from cache, failed lookups and replacements by this engine. Hits do not increment `:compilations`. Reuse mainly helps repeated compilation costs. Match the input mix and engine lifetime to the application when benchmarking.

The [Brotli demo](https://github.com/egao1980/cl-stack-demos/tree/main/harness/wasm#persistent-regions) measures first and repeated calls in fresh engines and after restoring a trusted SBCL core. Persistence between processes uses the host's saved image. The backend neither writes native code to disk automatically nor loads cache files.

### Adaptive caches

The compiled tier estimates cost by body size. Each instruction above 24 adds two eligible visits to the base threshold. Spans in a candidate use its size so they wait while the enclosing loop warms up. `:compilation-deferrals` counts initial promotion attempts delayed for size.

Each opt-in engine indexes up to 1,024 instruction sequences, including known misses, with at most 128 active plans and 64 active generated units. The index uses instruction list identity and context. Repeated entries can find a plan or skip an unsuitable sequence directly. Inside a plan the instruction position selects the prepared group. Each engine has its own index. A fresh parse starts a new sequence even if the optional region cache can reuse generated code.

An evicted plan can keep its decoded operations, operands and position vector in the index. Restoring it shares this immutable data. Each active version owns its mutable promotion and profiling state, so a paused frame can still refer to an earlier version. Compiled span state is created on demand. Dependencies are checked again before generated code runs.

New plans normally need a second visit. An evicted plan skips nine visits before it becomes eligible again. After 256 plan evictions, newly retired entries skip 127 visits. After 4,096 they skip 1,023. This limits repeated admission when execution cycles through more plans than the cache can hold. Loop backedges count as visits.

In `execution-statistics`, `:plan-index-hits` counts direct positive lookups and `:plan-index-skips` counts known negative lookups. `:plan-restores` counts reactivations using saved decoding. `:plan-preparations` counts full analyses including rejections. `:plan-index-entries` reports current occupancy. See the [mixed Brotli comparison](https://github.com/egao1980/cl-stack-demos/tree/main/harness/wasm#indexed-execution-plans).

An installation takes a free slot directly. When full, the engine checks five candidates for a plan or seven for a generated unit, with a stride of 13 slots. The first lowest score wins. It halves the first candidate's score and rotates the starting slot. This gives every slot a turn without scanning or aging the full cache. The bound applies to selecting a slot. Detaching a plan still retires its dependent generated units.

Inspect `:replacement-decisions`, `:replacement-probes` and `:max-replacement-probes` to see the number of selections, total slots checked and maximum slots checked per selection. The counters include both caches and count a free slot as one probe. `:immutable-plan-reuses` counts restorations that share the retained decoding.

The initial promotion budget allows up to 64 fast attempts after eight eligible visits. Later attempts start at 384 eligible visits. Since 0.15.1 the threshold rises to 1,536 after eight capacity evictions of compiled units and 6,144 after sixteen. These thresholds apply to new countdowns for the rest of the engine's lifetime. They reduce repeated compilation when the working set exceeds the cache. A new hot loop can still compile during a single invocation. Time, garbage collection and hash table iteration order do not decide what gets compiled.

Use `execution-statistics` to distinguish current occupancy from total work. `:cached-plans` and `:cached-compilations` show what is resident now. `:plan-evictions` and `:compilation-evictions` count capacity removals. `:plan-bypasses` includes lookups that skip admission. The cumulative `:compilations` count can exceed 64.

Plans inspect the first 256 positions of an instruction list. Groups contain 4–32 instructions, or three instructions for a complete body. The cache lives with the engine. Counters report completed prepared groups (`:predecoded-runs`), generated groups (`:compiled-runs`) and successful compilations (`:compilations`). They count groups, so a single Wasm invocation can account for many runs. Short or unsupported code can show zero. See the [execution contract](EXECUTION-TIERS.md) and the [runnable tier comparison](https://github.com/egao1980/cl-stack-demos/tree/main/harness/wasm#compare-execution-tiers-at-the-repl). See the [large module and Brotli benchmarks](https://github.com/egao1980/cl-stack-demos/tree/main/harness/wasm#adaptive-compilation).

## A first example

Make an engine, instantiate a module on it, and call an exported function with Lisp values. Results come back as a list.

```lisp
(defvar *e* (make-instance 'wasm-backend-lisp:lisp-engine))

(defvar *i* (stack-wasm:instantiate *e* (stack-wasm:read-wat "(module
  (func $fac (export \"fac\") (param $n i64) (result i64)
    (if (result i64) (i64.eqz (local.get $n))
      (then (i64.const 1))
      (else (i64.mul (local.get $n)
                     (call $fac (i64.sub (local.get $n) (i64.const 1))))))))")))

(stack-wasm:invoke *i* "fac" '(20))   ; => (2432902008176640000)
```

A call can be bounded. Fuel is a budget of instructions; `:max-depth` limits how deep calls nest. Running out of either signals a Lisp condition you can handle. Deep recursion never overflows the Lisp stack.

```lisp
(stack-wasm:invoke *i* "fac" '(20) :fuel 10)
;; signals WASM-FUEL-EXHAUSTED: "fuel exhausted: func 0 $fac, if (body 2)"

(stack-wasm:invoke *i* "fac" '(100000) :max-depth 1000)
;; signals WASM-CALL-STACK-EXHAUSTED: "call stack exhausted: func 0 $fac, call (body 2 else 4)"
```

GC arrays are bounded too: `array.new` longer than the engine's `:max-array-length` (default 2^26 elements) traps with "out of memory" (a `wasm-exhaustion`) instead of filling the Lisp heap. The same limit holds for the initializers of globals, tables and element segments. A memory or table whose minimum size the host cannot allocate gives a `wasm-exhaustion` too, naming the field. In `redefine-fields` both are refused with a `wasm-access-error`, and the instance stays as it was. Values you pass in from Lisp (arguments, globals, tables, struct and array fields) are checked against their exact struct or array type and signal `wasm-value-error` when they do not fit.

## Catch a trap and fix it

A trap is WebAssembly's runtime error: divide by zero, a read past the end of memory. Here it is a Lisp condition, signalled before anything unwinds. A `handler-bind` handler sees the live call, and can pick a restart: a named way to carry on.

This handler prints where the call stopped, redefines `$avg` so it handles zero, and restarts the frame. The call finishes with the new code:

```lisp
(defvar *avg* (stack-wasm:instantiate *e* (stack-wasm:read-wat "(module
  (func $avg (export \"avg\") (param $sum i32) (param $n i32) (result i32)
    (i32.div_s (local.get $sum) (local.get $n))))")))

(handler-bind ((stack-wasm:wasm-trap
                 (lambda (c)
                   (let ((frame (first (stack-wasm:call-frames (stack-wasm:wasm-stop-call c)))))
                     (format t "trap:     ~a~%" c)
                     (format t "where:    ~a~%" (stack-wasm:frame-description frame))
                     (format t "locals:   ~s~%" (stack-wasm:frame-locals frame))
                     (format t "restarts: ~s~%" (mapcar #'restart-name (compute-restarts c)))
                     (stack-wasm:redefine-fields (stack-wasm:frame-instance frame)
                       "(func $avg (param $sum i32) (param $n i32) (result i32)
                          (if (result i32) (i32.eqz (local.get $n))
                            (then (i32.const 0))
                            (else (i32.div_s (local.get $sum) (local.get $n)))))")
                     (stack-wasm:restart-frame frame)))))
  (stack-wasm:invoke *avg* "avg" '(10 0)))
```

```
trap:     integer divide by zero: func 0 $avg, i32.div_s (body 2)
where:    func 0 $avg, i32.div_s (body 2)
locals:   (10 0)
restarts: (WASM-PROTOCOL:RETRY-INSTRUCTION USE-VALUE WASM-PROTOCOL:RESTART-FRAME
           WASM-PROTOCOL:RETURN-FROM-FRAME ABORT ABORT)
=> (0)
```

The redefinition stays: `(stack-wasm:invoke *avg* "avg" '(10 2))` now gives `(5)`, and `'(10 0)` gives `(0)`.

A smaller fix is `use-value`, which makes the trapped instruction return what you give it:

```lisp
(handler-bind ((stack-wasm:wasm-integer-divide-by-zero
                 (lambda (c) (declare (ignore c)) (use-value '(-1)))))
  (stack-wasm:invoke (stack-wasm:instantiate *e* (stack-wasm:read-wat "(module
  (func (export \"div\") (param i32 i32) (result i32)
    (i32.div_s (local.get 0) (local.get 1))))"))
                     "div" '(7 0)))
;; => (-1)
```

## Call Lisp from WebAssembly

A module imports functions by module and name. `make-host-function` wraps a Lisp function with its WebAssembly type; it returns its results as multiple values.

```lisp
(let* ((log (stack-wasm:make-host-function '((:i32) ())
              (lambda (x) (format t "wasm says ~d~%" x) (values))))
       (inst (stack-wasm:instantiate *e* (stack-wasm:read-wat "(module
  (import \"host\" \"log\" (func $log (param i32)))
  (func (export \"count\") (param $n i32)
    (loop $again
      (call $log (local.get $n))
      (local.set $n (i32.sub (local.get $n) (i32.const 1)))
      (br_if $again (local.get $n)))))")
              :imports `(("host" . (("log" . ,log)))))))
  (stack-wasm:invoke inst "count" '(3)))
```

```
wasm says 3
wasm says 2
wasm says 1
=> NIL
```

## Step through a call

`:step t` stops before each instruction with a `wasm-stepped` condition. A handler looks at the frame and picks `step-into`, `step-over`, `step-out` or `continue`:

```lisp
(let ((inst (stack-wasm:instantiate *e* (stack-wasm:read-wat "(module
  (func $sq (param $x i32) (result i32)
    (i32.mul (local.get $x) (local.get $x)))
  (func (export \"main\") (param $n i32) (result i32)
    (i32.add (call $sq (local.get $n)) (i32.const 1))))"))))
  (handler-bind ((stack-wasm:wasm-stepped
                   (lambda (c)
                     (let ((frame (first (stack-wasm:call-frames (stack-wasm:wasm-stop-call c)))))
                       (format t "~a  stack ~s~%" (stack-wasm:frame-description frame)
                               (stack-wasm:frame-operands frame))
                       (invoke-restart 'stack-wasm:step-into)))))
    (stack-wasm:invoke inst "main" '(3) :step t)))
```

```
func 1, local.get (body 0)  stack NIL
func 1, call (body 1)  stack (3)
func 0 $sq, local.get (body 0)  stack NIL
func 0 $sq, local.get (body 1)  stack (3)
func 0 $sq, i32.mul (body 2)  stack (3 3)
func 1, i32.const (body 2)  stack (9)
func 1, i32.add (body 3)  stack (9 1)
=> (10)
```

Breakpoints (`add-breakpoint`) and `interrupt-call`, which stops a call running on another thread, end up in the same kind of stop.

## Save an instance as `.wasm`

A snapshot turns an idle instance into a plain module that holds its current state: globals at their values, memory as data. `write-wasm` saves it, and any runtime can load it.

```lisp
(let ((inst (stack-wasm:instantiate *e* (stack-wasm:read-wat "(module
  (global $count (mut i32) (i32.const 0))
  (func (export \"bump\") (result i32)
    (global.set $count (i32.add (global.get $count) (i32.const 1)))
    (global.get $count)))"))))
  (stack-wasm:invoke inst "bump" '())
  (stack-wasm:invoke inst "bump" '())
  (stack-wasm:write-wasm (stack-wasm:snapshot-instance inst) :stream #p"counter.wasm"))

(stack-wasm:invoke (stack-wasm:instantiate (make-instance 'wasm-backend-lisp:lisp-engine)
                                           (stack-wasm:read-wasm #p"counter.wasm"))
                   "bump" '())
;; => (3)
```

The saved `$count` starts at 2. Node gives the same: `exports.bump()` returns `3`, and `wasm-tools validate counter.wasm` passes.

## WebAssembly 3.0 features

The 3.0 features listed under Status run like everything else. Here an exception thrown two calls down is caught with `try_table`, and a tail call (`return_call`) adds up a million numbers in one frame:

```lisp
(let ((inst (stack-wasm:instantiate *e* (stack-wasm:read-wat "(module
  (tag $too-big (param i32))
  (func $check (param $x i32) (result i32)
    (if (i32.gt_s (local.get $x) (i32.const 100))
      (then (throw $too-big (local.get $x))))
    (local.get $x))
  (func (export \"safe\") (param $x i32) (result i32)
    (block $caught (result i32)
      (try_table (result i32) (catch $too-big $caught)
        (call $check (local.get $x)))
      (return))
    (i32.const 100)
    (i32.sub))
  (func $sum (export \"sum\") (param $n i64) (param $acc i64) (result i64)
    (if (result i64) (i64.eqz (local.get $n))
      (then (local.get $acc))
      (else (return_call $sum (i64.sub (local.get $n) (i64.const 1))
                              (i64.add (local.get $acc) (local.get $n)))))))"))))
  (list (stack-wasm:invoke inst "safe" '(5))
        (stack-wasm:invoke inst "safe" '(500))
        (stack-wasm:invoke inst "sum" '(1000000 0))))
;; => ((5) (400) (500000500000))
```

An exception nobody catches reaches Lisp as a `wasm-exception` condition.

## Reference

The engine API is [wasm-protocol](https://github.com/egao1980/wasm-protocol#reference)'s; its README lists the functions, conditions and restarts. The full contract is the brief, [cl-stack `docs/capabilities/wasm.md`](https://github.com/egao1980/cl-stack/blob/main/docs/capabilities/wasm.md).

| | |
|---|---|
| Class | `lisp-engine`, initargs `:fuel` and `:max-depth` (defaults for every call), `:max-array-length` (`engine-max-array-length`). |
| Capabilities | `:fuel`, `:live-frames`, `:step`, `:interrupt`, `:redefine`, `:snapshot`. |
| Restarts at a stop | `retry-instruction`, `use-value`, `restart-frame`, `return-from-frame`; also `continue` and `step-into` / `step-over` / `step-out` at a step or breakpoint. |
| Stack | Its own frame stack: WebAssembly calls do not grow the Lisp stack. |
| Threads | `call-frames` of a stopped call can be read from any thread; `interrupt-call` stops a call from another one. `invoke … :on-start` gives you that call before its first instruction. Memories and tables have no lock: grow or write one from the call's own host functions, or while the call is stopped. From another thread while the call runs, stores can be lost, in every tier. |

## Tests

```bash
cl-repo test
```

runs `wasm-backend-lisp/tests`: the `wg-2.0` suite and the `wg-3.0` files for the features above, traps, numbers, the debugger and snapshots.

Demos: [cl-stack-demos `harness/wasm`](https://github.com/egao1980/cl-stack-demos/tree/main/harness/wasm) (the debugger, stepping, interrupts, saving a session that Node and Wasmtime load) and [`harness/micro`](https://github.com/egao1980/cl-stack-demos/tree/main/harness/micro) (the cl-stack-micro WAT mode).

## Interpreter benchmark

Run [benchmark.lisp](benchmark.lisp) with SBCL from the checkout to measure the local backend. Run the same script by absolute path from a project pinned to an older backend to compare releases. The script prints the loaded version, checks the return bits, and reports the median CPU time of five warmed samples and the bytes allocated in that sample.

```bash
cl-repo run -- sbcl --no-userinit --no-sysinit --script benchmark.lisp
```

One run on Apple Silicon with SBCL 2.6.11 and wasm-protocol 0.18.0 gave these results. The two versions ran in separate processes. Startup and module instantiation are outside the timed region.

| Workload | 0.10.0 ms | 0.10.1 ms | Speedup | Allocated MB before → after |
|---|---:|---:|---:|---:|
| 150,000 Lisp calls to an identity export | 69.90 | 51.34 | 1.36× | 496.5 → 141.5 |
| 500,000 Wasm calls inside a loop | 105.54 | 92.52 | 1.14× | 119.9 → <0.1 |
| 1,000,000 conditional blocks | 188.29 | 151.54 | 1.24× | 95.9 → <0.1 |
| 100,000 f32 multiply and add pairs | 68.91 | 37.26 | 1.85× | 51.2 → 12.8 |
| 100,000 f64 multiply and add pairs | 93.57 | 48.40 | 1.93× | 107.2 → 57.5 |

The interpreter grows small initial stacks on demand and reuses block records and unobserved activations within the current call. The lazily allocated cache holds up to two frames per local count from 0 to 63 and two more for larger functions. It reuses a local vector only when its length matches, resetting parameters and locals on entry. Evaluation frames that borrow locals stay outside the cache. Debugger-visible activations retain their identity. Float addition and multiplication use integer significands and round once, keeping the same bit-level behavior across Lisps. Whole applications also pay for memory copies, host callbacks, and module loading, so their speedups will vary.

Width-specific integer handlers reduce temporary large integers, especially on 64-bit shifts. See the [CPython and Brotli allocation measurements](https://github.com/egao1980/cl-stack-demos/tree/main/harness/wasm#allocation-by-phase) for per-phase results and reproduction commands.

## License

MIT
