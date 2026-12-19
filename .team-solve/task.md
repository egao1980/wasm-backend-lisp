---
system: wasm-backend-lisp
test-system: wasm-backend-lisp/tests
brief: ../lane-cl-stack-wasm-3/docs/capabilities/wasm.md
---

# WebAssembly 3.0, slice 6 in the interpreter (wasm-backend-lisp#12)

Make `lisp-engine` run the brief's section "WebAssembly 3.0, slice 6: garbage
collection" against wasm-protocol 0.14.0 (bump the `:depends-on` version;
system version 0.9.0). Type identity, casts and linking use the protocol's
canonical type identity (brief section "Canonical type identity"): no private
type registry in the backend:

- Types: struct, array and func types in rec groups, `sub` / `sub final`;
  canonical type identity by rec group (two modules defining the same group get
  the same types for import matching and casts); import matching with the full
  subtyping.
- Values: structs and arrays are Lisp structure instances that include the
  protocol's `gc-struct` / `gc-array` (`gc-struct-type` gives the instance's own
  `type-def`; `gc-struct-field`, `gc-array-length`, `gc-array-element` and their
  `setf`s; packed fields read as unsigned stored bits; `setf` of an immutable
  field signals `wasm-access-error`); i31refs are the protocol's `i31`; a host
  object through `any.convert_extern` stays the same Lisp object, and
  `extern.convert_any` of a GC object is that object. All of them in params,
  results, locals, globals, tables, blocks and host calls, compared with `EQ`
  (`ref.eq`; i31 by value).
- Instructions: `struct.new[_default]`, `struct.get[_s|_u]`, `struct.set`,
  `array.new[_default|_fixed|_data|_elem]`, `array.get[_s|_u]`, `array.set`,
  `array.len`, `array.fill`, `array.copy`, `array.init_data`,
  `array.init_elem`, `ref.i31`, `i31.get_s|_u`, `ref.eq`, `ref.test`,
  `ref.cast`, `br_on_cast`, `br_on_cast_fail`, `any.convert_extern`,
  `extern.convert_any`; GC instructions in constant expressions.
- Traps: `wasm-cast-failure` ("cast failure"), `wasm-array-out-of-bounds`
  ("out of bounds array access"), `wasm-null-reference` with "null structure
  reference", "null array reference", "null i31 reference"; `array.new_data` /
  `array.init_data` past a segment trap as `memory.init` does ("out of bounds
  memory access").
- Debugger, redefinition and snapshots keep working: a GC trap stops with its
  frame in place; a redefined function using `struct.get` runs; a mutable
  global holding a tree of structs snapshots and reloads (the protocol builds
  the constant expressions from `gc-struct-type` / `gc-struct-field`).

Acceptance: `tests/spec.lisp` (`spec-3-suite`: every command of the 175 wg-3.0
files passes) and `tests/gc.lisp`. Every existing test stays green. The
benchmark (recursive fac(20) per call, a 10^6-iteration loop: non-GC code)
must not get measurably slower.
