---
name: guards
description: What a hive guard refusal or warning means, how to read its rule id, where the rule lives and what to do instead. Use when a tool call is refused or warned by the hive guard.
primer: A guard refusal is an instruction - run the call it names instead; never switch to another tool to get around it
memory:
  id: seed-hive-guards
  type: convention
  tags: [guard, hive-guard, rules]
  maps-to: ["20261003154328-5d7ef39e", "20261206233737-45846153"]
---

# Guards

The hive guard judges each tool call before it runs (for hook harnesses such
as Claude Code and dirge, and for lings). A verdict is **deny** (the call is
refused), **warn** (it runs, with advice) or **context** (extra instruction).
Every answer names its rule (`Rule: :guard/<id>`) and, for rules held in
memory, the entry that states it (`Stated by: <memory id>`).

## How to act on one

1. A refusal is an instruction, not a hint. Run the call it names under "Run instead".
2. Never switch tools to get the same effect (native Bash for hive bash, a
   REPL `slurp` for a refused `cat`): guards treat equivalent tools alike, and
   a bypass is a rule violation in itself (20261003154328-5d7ef39e).
3. If a rule is wrong for your case, say so to the coordinator or operator.
   Only the operator grants a waiver (`guard waiver`, at most 60 minutes).

## Where rules live

- **Shipped rules**: EDN files in hive-guard, `resources/hive_guard/rules/*.edn`.
  This skill explains them; the EDN file is the source of truth for what they match.
- **Memory rules**: entries tagged `guard-rule` (e.g. the carto-first and
  card-as-brief rules). `memory get id=<Stated by id>` shows the reasoning.

## Shipped rules by id

| Rule id | File | What it protects |
|---|---|---|
| `:guard/no-shared-hive-runtime-mutation` | `hive_runtime.edn` | The operator's shared hive runtime (nREPL 7910): no eval, stop, signal or evict. See skill repl-and-ports. |
| `:guard/no-closed-source-in-open-repo` | `closed_source.edn` | Closed-source code must not be written into an open repository. |
| `:guard/agent-md-index-only` | `md_index.edn` | Agent markdown memory (MEMORY.md) holds pointers only; content goes to hive memory. |
| `:guard/no-shell-write-to-agent-md` | `md_index.edn` | No shell writes into agent markdown memory files. |
| `:guard/orphan-background-no-timeout` | `shell_effects.edn` | A background shell command needs a `timeout` wrap, or it can orphan. |
| `:guard/long-shell-must-be-async` | `shell_effects.edn` | A long shell command runs async, not blocking the call. |
| `:guard/spawn-model-policy` | `spawn_model.edn` | Spawns follow the configured model and route policy. |
| `:guard/wip-worktree-cap` | `wip_cap.edn` | Caps how many work-in-progress worktrees an agent holds. |

Ling hygiene rules (`:guard/ling-no-shell-file-read`, `:guard/ling-no-raw-clojure-edit`,
`:guard/ling-shell-leading-cd`, `:guard/ling-shell-git-covered`, file
`ling_hygiene.edn`) are being added by card 20261215214746-18aaabc2: a ling reads
files with `fs`, edits Clojure with the carto form tools, does not start a shell
command with `cd X &&`, and uses the `git` tool for what it covers.

## Memory rules you will meet most

- `:guard/carto-first-*`: source reads and searches go through carto, not shell `grep`/`cat`/`find`/`git log -S` (skill carto-editing).
- Brief, hand-off and notes files, spawns without a card, a card moved to inreview without a `REPORT:` line: warned (skill kanban-and-memory).
- `:guard/build-output-owner-*`: you own the build output of a worktree you create; delete it when done.
