---
system: wasm-backend-lisp
test-system: wasm-backend-lisp/tests
brief: EXECUTION-TIERS.md
---

# Adaptive compilation and cache management, wasm-backend-lisp issue 31

Implement the Adaptive compilation and cache residency section of the sealed execution tiers brief in 0.14.0. It supersedes the historical lifetime attempt bound. Preserve all previous features. Optimize for larger applications and long-lived REPL sessions. Only change implementation files in src/ and the main system definition. Tests are registered. Coordinator handles demo, benchmarks, queue, CI and publishing.

Claimed as adaptive-8a76. Workspace root is the parent directory. Follow .lisp-workspace/AGENTS.md. All commands through scripts/run_cmd.sh. Use only lisp-mcp source and edit tools for Lisp and ASD. Use lisp-image for live testing in a named image for this task only. No per-change cold runs. Do not leave compiler output under tests/. Public interfaces only across systems. No repository changes outside this task.
