---
system: wasm-backend-lisp
test-system: wasm-backend-lisp/tests
brief: EXECUTION-TIERS.md
---

# Profile-guided regions, wasm-backend-lisp issue 35

Implement the Profile-guided control-flow regions section of EXECUTION-TIERS.md for 0.15.0. All tests are registered. Limit edits to src/ and the main system definition. The coordinator handles release, benchmarks, demo, queue and CI.

Claimed as regions-a5e1. The workspace root is the parent directory. Follow .lisp-workspace/AGENTS.md. Commands through scripts/run_cmd.sh. Use only lisp-mcp source and edit tools for Lisp and ASD. Use lisp-image for live testing in a named image for this task only. No per-change cold runs. Do not leave compiler output under tests/. Public interfaces only across systems. No changes outside this task.
