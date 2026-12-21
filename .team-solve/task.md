---
system: wasm-backend-lisp
test-system: wasm-backend-lisp/tests
brief: EXECUTION-TIERS.md
---

# Indexed persistent execution plans, wasm-backend-lisp issue 41

Implement the Indexed persistent execution plans section of EXECUTION-TIERS.md for 0.17.0. All tests are registered. Limit edits to src/ and the main system definition including the version bump. The coordinator handles release, benchmarks, demo, queue and CI.

Claimed as plan-index-a4e8. The workspace root is the parent directory. Follow .lisp-workspace/AGENTS.md. Commands through scripts/run_cmd.sh. Use only lisp-mcp source and edit tools for Lisp and ASD. Use lisp-image for live testing in a named image for this task only. No per-change cold runs. Do not leave compiler output under tests/. Public interfaces only across systems. No changes outside this task.
