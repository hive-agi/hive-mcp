---
name: repl-and-ports
description: One REPL per worktree, always passing its port, and never touching the operator's shared nREPL on 7910. Use before any evaluation, test run or JVM start.
primer: Run code cider spawn in your worktree, then always pass port= to clojure_eval; no port means 7910, the shared runtime, which is forbidden
memory:
  id: seed-hive-repl-and-ports
  type: convention
  tags: [repl, nrepl, port-7910, shared-runtime, testing]
  maps-to: ["20261001125121-30d59e56", "20260930194828-6f6694be"]
---

# REPL and ports

## The rule

**Port 7910 is the operator's running hive (the shared runtime).** Do not
evaluate on it, stop it, signal it, restart it or hot-evict it. Every agent
on this machine depends on it; breaking it stops the whole swarm.

`clojure_eval` without a `port` falls back to 7910. So:

1. Start your own REPL in your worktree: `code command="cider spawn" project_dir=<worktree> session_name=<name>`.
   It answers the port (and writes `.nrepl-port`).
2. Pass that port on EVERY `clojure_eval` call.
3. Reload changed namespaces in that REPL instead of starting new JVMs.
4. At the end, kill your own session (`code cider kill` with its name), and only that one.

If the shared runtime is slow or unresponsive, report it and wait. Do not
restart it.

## Running tests

- In your REPL: `(require 'my.ns-test :reload) (clojure.test/run-tests 'my.ns-test)`.
- One JVM at a time, capped: `clojure -J-Xmx3g -M:test ...`. Several uncapped test JVMs OOM-killed the shared runtime twice (2026-10-01), and every headless ling died with it.
- Scope test runs to the namespaces you touched, then run the repo gates before pushing (skill git-and-shipping).

## When cider spawn does not settle

Check `code cider sessions`. The fallback is a plain nREPL you start yourself
in the worktree on a free port (`clojure -M:dev -m nrepl.cmdline --port N`,
wrapped in `timeout`), then `clojure_eval port=N`.
