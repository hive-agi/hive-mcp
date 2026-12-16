# AGENTS.md

Instructions for coding agents (Claude Code, Codex, Gemini CLI, Cursor, a hive
ling, or any other) working in this repository. Follows the
[AGENTS.md](https://agents.md) convention: one plain markdown file at the repo
root, no tool-specific dialect. `CLAUDE.md` is a one-line pointer to this file.

hive-mcp is an **MCP host**: a JVM runtime that addons mount into. It gives a
coding agent persistent memory, a knowledge graph, a kanban board and a swarm,
and it is itself a harness for the agents it spawns (lings). The long form of
everything here is in [`CONTRIBUTING.md`](CONTRIBUTING.md); this file is the
short version an agent needs before it touches anything.

## Read first

1. `CONTRIBUTING.md`: checkout, test tiers, addon rules, commits, releases.
2. `resources/hive-mcp/skills/`: hive's own operating knowledge as Agent
   Skills. Start with `hive-getting-started`, then `tools-tour`,
   `carto-editing`, `repl-and-ports`, `git-and-shipping`, `kanban-and-memory`,
   `swarm-and-lings`, `guards`, and the generated `hive`.
   (`hive-getting-started` lands with hive-mcp#875, feat/seed-pack-spec.)
   A fresh clone has these files; a running hive also has them as memory once
   `memory seed` has imported the pack.
3. `docs.hive-mcp.com/llms.txt`: an index of every doc page next to its
   canonical markdown, for an agent that needs the guides.

## The port 7910 rule: never touch the shared runtime

Port **7910** is the operator-managed hive-mcp nREPL: the live host that MCP
clients (through bb-mcp) are talking to. It is off limits to agent shutdown,
signals, port eviction, replacement and broad process cleanup. Never evaluate
on it, stop it or restart it.

- If you need a REPL, start your own on a free port in your worktree
  (`bb repl`, or `clojure -M:dev-repl`) and stop only that process.
- If the shared runtime is unresponsive, report the failure and wait for the
  operator. A refused connection or an expired poll is not permission to act
  on the shared process.
- A test that needs a live host uses a worktree, a verified-unused port
  distinct from 7910, and isolated state.

## Setup, build and test

```bash
git clone https://github.com/hive-agi/hive-mcp.git && cd hive-mcp
clojure -P -M:test-unit            # pre-fetch dependencies
bin/clj-test -M:test-unit          # the suite CI gates on
bin/clj-test -M:test-unit -n hive-mcp.batch-test   # ONE namespace (focused)
```

- **Use `bin/clj-test`**, not a raw `clojure`, on any machine that also runs a
  hive-mcp server: it ranks the test JVM's OOM score so the host is not the
  process the kernel kills. `bb test` goes through it too.
- One namespace, not the whole suite: `-n <ns>` names a namespace (`-v` a test,
  `-r` a regex). The runner loads every namespace it selects, so keep the
  selection narrow.
- `test/` is the addon-free tree CI runs from the committed `deps.edn` alone.
  Suites that need the swarm addon live in `test-swarm/` and run only where
  the addon is on the classpath, through `local.deps.edn`:
  `clj -Sdeps "$(cat local.deps.edn)" -M:test:test-swarm`.
  `local.deps.edn` is **untracked and optional** (gitignored): your personal
  overlay of `:local/root` siblings and unpublished overrides. A fresh clone
  has none, and nothing else needs one; never commit one, and never move its
  contents into `deps.edn`.
- Gates before a PR:

  ```bash
  clj-kondo --lint src test test-swarm --config-dir .clj-kondo --fail-level error
  bin/clj-test -M:test-unit
  bb dev/foss_compliance.clj hive-mcp
  ```

- One-off script: `clojure -M -e '(load-file "dev/your_script.clj")'`. Not
  `-M:dev` for a one-shot: Clojure loads `dev/user.clj` automatically, and it
  requires `hive-mcp.server.core`, so the whole server closure compiles before
  your script runs. Its `(go)` starts the Integrant system, which binds the
  ports a running server already holds; in a REPL, call it only with an
  isolated profile on free ports, never next to the shared runtime.
- `bb skill:gen` regenerates `resources/hive-mcp/skills/hive/SKILL.md`; a test
  fails when the committed copy is stale.

## Code style and contracts

- Clojure, house layering: pure decisions apart from boundary adapters, ports
  for seams, composition at one root.
- Every public `defn` in hive-mcp carries an `m/=>` malli contract; the contract
  coverage gates fail without one.
- A new namespace must be classified in `resources/hive-mcp/kernel.edn`
  (the kernel census gate).
- An addon depends on the contract (`hive-addon.protocol/IAddon`), never on
  the host: no `:require` of a `hive-mcp.*` namespace. `dev/foss_compliance.clj`
  checks it.
- Conventional Commits (`feat:`, `fix:`, `docs:`, `test:`, `build:`, `chore:`);
  the subject says what changed, the body says why. Stage explicit paths,
  never `git add -A`. No AI attribution trailers.
- `VERSION`, the newest git tag and the latest Clojars release must agree.

## Where skills live

hive's operating knowledge is authored as **Agent Skills** (the open standard
at agentskills.io: a directory with a `SKILL.md` carrying `name` and
`description` front matter).

| Direction | Path |
|---|---|
| Authored in this repo (the seed pack) | `resources/hive-mcp/skills/<name>/SKILL.md`, indexed by `resources/hive-mcp/seed-pack.edn` |
| Imported into hive memory | `memory seed` (idempotent; never overwrites an operator-edited entry) |
| Installed for a person's agents | `~/.claude/skills/<name>/SKILL.md` (Claude Code), and, after hive-mcp-cli#5, also `~/.agents/skills/<name>/SKILL.md` (the cross-client path) |

`~/.agents/skills` is the interoperable user-level location: Codex scans
`$HOME/.agents/skills`, Gemini CLI reads it as an alias of `~/.gemini/skills`,
and Cursor loads it alongside `~/.cursor/skills`. Today the `hive` CLI
(`hive guide --install`, `hive addon skill --install`) writes
`~/.claude/skills` only; after hive-mcp-cli#5 it writes both roots, and never
overwrites a skill it did not write (a per-root `.hive-skills.json` manifest;
`--force` overrides).

Editing a skill: change the `SKILL.md` under `resources/hive-mcp/skills/`, bump
`:pack/version` in `resources/hive-mcp/seed-pack.edn` when a body changes, and
run `bin/clj-test -M:test-unit -n hive-mcp.memory.seed-test`.

## Where the docs live

- The **wiki** (`github.com/hive-agi/hive-mcp/wiki`, checked out in the fleet
  as `hive-mcp-wiki-github`) is the source of the documentation.
- **docs.hive-mcp.com** is that wiki rendered as a static site, including
  `llms.txt`. The renderer lives in `k8s-agi/contexts/home-lab/hive-docs`
  (`build/build.clj`, `./regen.sh`); do not hand-edit its `site/` output.
- `docs/` in this repo holds ADRs and design plans for the code, not the site.

## For LLMs

`llms.txt` (the [llmstxt.org](https://llmstxt.org) format) for this project is
published with the docs site at `https://docs.hive-mcp.com/llms.txt`, generated
from the wiki. This file (AGENTS.md) is the repo-local entry point; the live
index is for an agent reading the hosted docs.
