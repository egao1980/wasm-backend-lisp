---
system: wasm-backend-lisp
test-system: wasm-backend-lisp/tests
brief: EXECUTION-TIERS.md
---

# Whole loops, wasm-backend-lisp issue 28

Extend the existing execution tiers per the Whole-loop compilation section of the sealed brief in this backend, version 0.12.0. Make real whole-loop code generation fast for the integer, conditional, float and memory loops, including the previous benchmark in ../cl-stack-demos/harness/wasm/tiers.lisp. Preserve all existing tier tests and counters. The full existing debugger, REPL and deterministic behavior are required. Benchmarking, demo, queue, PR, CI and release are handled separately by the coordinator. Only implementation files in src/ and the main system definition are in scope for the solver. Tests are already registered.

The workspace root is the parent directory. This item is claimed as whole-loops-28. All commands through scripts/run_cmd.sh. Use only lisp-mcp source and edit tools to read or edit Lisp and ASD. Use lisp-image for live testing, a named image for this task only, no per-change cold test runs. Do not leave compiler output under tests/. Public interfaces only across systems. Follow .lisp-workspace/AGENTS.md. No repository changes outside this task.
