---
name: hive-getting-started
description: A first hour with hive for a person and their AI agent who have never used it. Explains what hive is in five lines, the first three commands to run (workflow catchup, memory search and add, kanban), and which skill to read next. Use when someone is new to hive, asks "what is hive" or "where do I start", opens a fresh hive session, or when an agent sees hive tools for the first time.
license: LicenseRef-MITNC-1.1
metadata:
  hive-primer: "New to hive: run workflow catchup, search memory before guessing, keep each task on a kanban card"
---

# Getting started with hive

## What hive is

1. Hive is an MCP server: your agent (Claude Code, Codex, Cursor, ...) talks to it through a few tools.
2. It remembers. Decisions, conventions and findings go into a shared **memory** with a knowledge graph, so the next session (or another agent) starts where you stopped.
3. It tracks work on a **kanban** board; each card is the brief for one task.
4. It reads and edits code structurally (**carto**), runs its own REPLs, and drives git.
5. It can run helper agents (**lings**) in parallel, and **guards** stop risky calls and say what to run instead.

Every tool takes a `command`. When unsure, call the tool with `command="help"`;
`<command> help` lists one command's parameters.

## Your first three commands

### 1. `workflow catchup`: start every session here

```
project command="workflow catchup" directory="<your project dir>"
```

It answers what happened recently, which cards are open, and the rules
(axioms, conventions) that apply to this project. Read it before you act.
At the end of a session, `project command="workflow wrap"` saves what you did.

### 2. `memory search` before guessing, `memory add` what you learn

```
memory command="search" query="how do we release this project"
memory command="add" type="decision" content="# Use staging as PR base\nWhy: ..." tags=["release"]
```

- Search first: someone may already have written the answer down.
- Add what the next person needs: the rule, why, how to apply it, and evidence.
- Types: `decision` (what was chosen and why), `convention` (how we work),
  `knowledge` (how something works), `note` (short-lived).
- Keep durable knowledge here, not in local markdown files: other agents and
  sessions cannot see a file on your disk.

### 3. `kanban`: one card per task

```
project command="kanban list" status="todo"
project command="kanban create" title="Fix login timeout" description="Why, steps, done when ..."
project command="kanban get" task_id="<id>"
project command="kanban update" task_id="<id>" new_status="inprogress"
```

The card's description is the brief. Move it to `inprogress` when you start
and to `inreview` when the work is ready, with a line naming the memory that
reports the result.

## A first session, end to end

1. `project command="workflow catchup"`.
2. Pick or create a card; `kanban get` it and move it to `inprogress`.
3. `memory search` the topic; read what is already known.
4. Do the work.
5. `memory add` what you learned; move the card to `inreview`.
6. `project command="workflow wrap"`.

## When a call is refused

A refusal from the hive guard is an instruction, not an error. It names a
rule and the exact call to run instead ("Run instead: ..."). Run that call.
Do not reach for another tool to get around it.

## Where to go next

| You want to | Read skill |
|---|---|
| Know which tool answers which question | `tools-tour` |
| Set up or check this machine | `tools-tour` (Bootstrap), then run `project command="config doctor"`; for more, `memory command="search" query="config doctor setup"` |
| Work with cards and memory in depth | `kanban-and-memory` |
| Read how-tos that other hives published, or send yours to a friend | `memory-sharing` |
| Read or edit Clojure code | `carto-editing` |
| Run code or tests in a REPL | `repl-and-ports` |
| Branch, commit, open a pull request | `git-and-shipping` |
| Run helper agents | `swarm-and-lings` |
| Understand a guard refusal | `guards` |

On a new memory store, `memory seed dry_run=true` then `memory seed` imports
these skills into memory so every agent finds them by search.
