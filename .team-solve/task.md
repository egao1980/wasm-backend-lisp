---
system: wasm-backend-lisp
test-system: wasm-backend-lisp/tests
brief: EXECUTION-TIERS.md
---

# Guarded direct calls and inlining, wasm-backend-lisp issue 30

Implement the Guarded direct calls section of the sealed execution tiers brief, version 0.13.0. Existing tests and the new inline-calls tests are registered. Preserve deterministic and dynamic behavior and optimize steady-state direct calls. Only change implementation files in src/ and the main system definition. The coordinator handles benchmarking, demo, queue, CI and publication.

This item is claimed as wasm-calls-8e3b. The workspace root is the parent directory. Follow .lisp-workspace/AGENTS.md. Commands through scripts/run_cmd.sh. Use only lisp-mcp source and edit tools for Lisp and ASD. Use lisp-image for live testing with a named image for this task only. No per-change cold runs. Do not leave compiler output under tests/. Public interfaces only across systems. No repository changes outside this task.
