---
system: wasm-backend-lisp
test-system: wasm-backend-lisp/tests
brief: EXECUTION-TIERS.md
---

# Execution tiers, wasm-backend-lisp issue 26

Implement the sealed execution tiers brief in this backend, version 0.11.0. The full existing debugger, REPL and deterministic behavior are required. Benchmarking, demo, queue, PR, CI and release are handled separately by the coordinator. Only implementation files in src/ and the main system definition are in scope for the solver. Tests are already registered.

The workspace root is the parent directory. This item is claimed as wasm-tiers. All commands through scripts/run_cmd.sh. Use only lisp-mcp source and edit tools to read or edit Lisp and ASD. Use lisp-image for live testing, a named image for this task only, no per-change cold test runs. Do not leave compiler output under tests/. Public interfaces only across systems. Follow .lisp-workspace/AGENTS.md. No repository changes outside this task.
