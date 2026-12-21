---
system: wasm-backend-lisp
test-system: wasm-backend-lisp/tests
brief: EXECUTION-TIERS.md
---

# Persistent regions and compilation cost, wasm-backend-lisp issue 39

Implement the Persistent regions and compilation cost section of EXECUTION-TIERS.md for 0.16.0. All tests are registered and the new class name is exported. Limit edits to src/ and the main system definition including the version bump. The coordinator handles release, benchmarks, demo, queue and CI.

Claimed as persist-c480. The workspace root is the parent directory. Follow .lisp-workspace/AGENTS.md. Commands through scripts/run_cmd.sh. Use only lisp-mcp source and edit tools for Lisp and ASD. Use lisp-image for live testing in a named image for this task only. No per-change cold runs. Do not leave compiler output under tests/. Public interfaces only across systems. No changes outside this task.
