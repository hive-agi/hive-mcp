---
name: tools-tour
description: The hive tools an agent uses every day, which one answers which question, and how knowledge moves between skills and memory. Use when starting a new session, when unsure which hive tool to call, or when memory is empty or unreachable.
metadata:
  hive-primer: "Start with workflow catchup; read with fs/carto, edit Clojure with carto, eval on your own REPL port, git via the git tool, track work in kanban+memory"
---

# Hive tools tour

Hive is one MCP server with a few consolidated tools. Each takes a `command`
(`memory add`, `kanban list`, `carto read-form`). `command="help"` on any tool
lists its verbs; `<verb> help` lists one verb's params.

## Which tool answers which question

| Question | Tool |
|---|---|
| What happened, what is open, which conventions apply | `workflow catchup` (session start), `workflow wrap` (session end) |
| What does this machine resolve to (backends, providers, tiers) | `config doctor`; see the `hive` skill |
| Read a file, find files, search text | `fs read` (offset/limit), `fs glob`, `fs grep` |
| Read, search or edit Clojure | `carto` (skill carto-editing). Lings: `read_form`, `write_form`, `insert_form`, `delete_form`, `ns_edit`, `carto_search` |
| Evaluate, run tests | your own REPL: `code cider spawn`, then `clojure_eval` with `port` (skill repl-and-ports) |
| Git, pull requests, landing | the `git` tool (skill git-and-shipping) |
| Track a task | `project kanban ...` (skill kanban-and-memory) |
| Remember something | `memory add` linked to a hub (below) |
| Share entries with another person, or open what they sent | `memory share ...` (skill memory-sharing) |
| Run other agents | `swarm`, `ling-wave` (skill swarm-and-lings) |
| Why was my call refused | the guard reason names a rule id (skill guards) |

Shell (`bash`) is for what no tool covers. A guard refuses `cat`, `grep`,
`find` and `git log -S` over a repository and names the tool to use instead.

## Memory is the shared brain; skills are its shipped seed

Everything durable goes to hive memory + KG, never a local markdown file
(`MEMORY.md` holds at most pointers). Memory is read by catchup, search, the
KG and every other agent.

This skill pack is the part of that memory hive ships with. `memory seed`
imports it: one entry per skill, all linked to the hub `seed-hive-memory-map`.
It is idempotent; an entry you edit keeps your text and is reported as
`diverged` on the next seed instead of being overwritten. When memory is down
(for example Milvus unreachable), readers such as the ling primer fall back to
these files, so the guidance is never empty.

### Add your own knowledge

1. `memory search query="<topic>"` first; edit an existing entry rather than adding a near-copy.
2. `memory add type=convention|decision|knowledge|note content="# Title\n..." tags=[...] kg_refines=["<hub id>"]`.
   Pick the hub from `memory query tags=["memory-map"]` (the seed hub is `seed-hive-memory-map`).
3. Write for a reader with no context: the rule, why, how to apply, and the evidence (ids, dates).
4. A hub is a `knowledge` entry tagged `memory-map` that lists one entry per line with its id.
5. When a fact changed, add the new entry with `kg_supersedes=["<old id>"]`; `kg_refines` says that both are still true.

How to search, which relation to use and what to check before you believe an
entry: skill kanban-and-memory, "Long-term memory".

### Turn a team's memory back into a skill

1. Pick a hub and walk it: `memory kg traverse start_node=<hub> direction=incoming relations=["refines"] max_depth=2`.
2. Write one `<name>/SKILL.md` per area in the Agent Skills format
   (agentskills.io/specification): front matter with only `name` (equal to
   the directory name), `description` (what it does AND when to use it) and,
   if you want a primer line, `metadata: {hive-primer: "..."}` (string
   values only); then a short markdown body (under 500 lines) that states the
   rules and names the memory ids it summarizes.
3. List it in a `seed-pack.edn` beside the skills, with its memory entry
   (`:skill/memory {:id :type :tags :maps-to}`), and ship it; `memory seed`
   on another machine imports it into that store.

## Bootstrap

1. `workflow catchup`.
2. `config doctor`; fix what it lists or tell the operator.
3. `memory seed dry_run=true` on a new store, then `memory seed`.
4. Work. End with `workflow wrap`.
