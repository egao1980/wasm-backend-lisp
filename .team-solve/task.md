---
system: wasm-backend-lisp
test-system: wasm-backend-lisp/tests
brief: ../lane-cl-stack-wasm-3/docs/capabilities/wasm.md
---

# WebAssembly 3.0, slice 1 in the interpreter (wasm-backend-lisp#7)

Make `lisp-engine` run the brief's section "WebAssembly 3.0, slice 1:
multiple memories, 64-bit memories and tables" against wasm-protocol 0.8.0
(published; bump the `:depends-on` version):

- Any number of memories; every memory instruction uses its memory index
  (loads, stores, `memory.size/grow/fill/copy/init`, `data.drop` as before).
- 64-bit memories and tables: addresses, sizes and offsets are unsigned 64-bit;
  effective address = address + offset without wrapping, past the end traps;
  i64 memories grow up to their maximum or 2^48 pages (the backend may refuse
  growth it cannot allocate: `memory.grow` returns -1); `memory.size` /
  `table.size` / `table.grow` give i64 results for i64 ones; `call_indirect`,
  `table.*` take i64 indices on i64 tables; `extern-type` keeps the address type.
- Data and element segment offsets of i64 memories and tables.
- Debugger, redefinition and snapshots keep working; a snapshot of an instance
  with an i64 memory saves and reloads, and runs under Node and Wasmtime.

Acceptance: `tests/spec.lisp` (`spec-3-suite`: every command of the 66 wg-3.0
files passes; the 2.0 suite with the 15 superseded commands skipped by the
runner) and `tests/memory64.lisp`. Every existing test stays green. The
benchmark (recursive fac(20) per call, a 10^6-iteration loop) must not get
measurably slower.

Do not edit `tests/`, this file or the brief. Version 0.4.0 in the .asd,
README status line. Lisp files: lisp-mcp edits only (mcp__lisp-code__*),
live image through mcp__lisp-image__* with a connection named after your step;
disconnect it (kill) when you finish.
