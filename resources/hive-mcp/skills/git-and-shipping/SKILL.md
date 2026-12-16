---
name: git-and-shipping
description: Worktrees, commits, pull requests and landing through the hive git tool, and the gates a change passes before it ships. Use before branching, committing, pushing or opening a PR.
primer: Work in your own worktree, git via the git tool (directory=worktree), run the repo CI gates before pushing, PR into staging, never push main or force-push
memory:
  id: seed-hive-git-and-shipping
  type: convention
  tags: [git, worktree, shipping, pull-request, ci-gates]
  maps-to: ["20261001001747-1ec7ab0e", "20261004021512-2dabcb86", "20261206233613-31f79bbd", "20261003173240-0fd798e6"]
---

# Git and shipping

## Worktree per task

Each task gets its own worktree on its own branch, cut from the repo's base
branch (usually `staging`; check: some repos gate on staging, some on main).
Never edit the shared checkout another agent or the operator works in.

- Create: `git worktree add -b feat/<slug> <workspace>/.worktrees/<repo>-<slug> origin/staging` (or `carto worktree-enter`).
- Remove after the branch merged: non-forced `git worktree remove`; delete the branch only once the worktree is gone. Remove only on positive evidence (merged, clean, idle).
- You own the build output in it (`target/`, `node_modules/`); delete it when done.

## Commit and push

Use the `git` tool with `directory=<worktree>`: `git status`, `git diff`,
`git commit files=[...] message=...`, `git push set_upstream=true`. It runs on
plain git with no editor. Commit after each green step so a crash loses little.

Commit messages: imperative subject, the card tag (`[CARD-NAME]`), no AI
attribution and no session URLs (a guard checks).

## Before you push

1. Tests of the namespaces you touched, green in your REPL.
2. The repo gates. In hive-mcp: `hive-mcp.kernel.census-gate-test`,
   `hive-mcp.contract-coverage-test`, `hive-mcp.tools.m25-contract-coverage-test`,
   `hive-mcp.kernel.hive-agent-census-test`. A new namespace must be classified
   in `resources/hive-mcp/kernel.edn`; a new public defn needs an `m/=>`.
3. Lint the changed files (`analysis lint`).

## Pull requests and landing

- Open the PR into `staging` (not main). A ling opens it and stops; it never merges.
- A ling's branch is a proposal. The coordinator reviews the diff adversarially (green ling tests missed real bugs in 4 of 6 branches on 2026-10-03), then lands it with `git ship land`, which gates on green CI on the exact sha.
- Never push to main, never force-push a shared branch, never merge your own PR unless the operator said so.
- Promotion staging -> main promotes the GATED sha.
