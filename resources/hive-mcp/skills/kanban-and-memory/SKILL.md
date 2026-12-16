---
name: kanban-and-memory
description: The card is the brief, the card's workspace holds what you learn mid-task, and one memory holds the report. Use when starting, working on or finishing any task, and whenever you are about to write a notes or brief file.
primer: Read your card (project kanban get), put mid-task facts as workspace claims (memory workspace put), report in one memory, then move the card to inreview
memory:
  id: seed-hive-kanban-and-memory
  type: convention
  tags: [kanban, memory, workspace, card-as-brief, catchup-priority]
  maps-to: ["20261206144111-43326db0", "20261206173451-62594c96", "20260926230424-491ea060"]
---

# Kanban and memory

## The card is the brief

Every delegated task has one kanban card before work starts. Its description
is the brief: why, requires, steps, deliverable, time box. Read it with
`project command="kanban get" task_id=<id>`. A brief never lives in a `.md`
file; guards warn on brief, hand-off and notes files.

- List: `project kanban list status=todo` (`claimed_by=me` for your own).
- Claim and move: `project kanban update task_id=<id> new_status=inprogress`.
- Finish: `new_status=inreview append_description="REPORT: <memory id>"`.
- A ling creates no cards; it names follow-up work in its report.

## Working memory: the card's workspace

What you learn mid-task (a decision and why, a measured fact, a dead end, the
branch and sha in flight, the next step) goes in the card's workspace:

- `memory command="workspace activate" workspace=<card id>` once, after `kanban get`.
- `memory command="workspace put" workspace=<card id> key=<slug> claim="..."` per fact.
- Before the report: `workspace settle` the claims that held, `workspace abandon` the ones that did not. Settling folds them into one long-term memory for the card.
- After a context loss, `workspace activate` is the recovery step.

No NOTES.md, PROGRESS.md, plan.md or one memory per step. If a workspace verb
answers `no-store`, keep one `memory add type=note duration=short tags=[card:<id>]`
and `memory edit` it.

## Long-term memory

- `memory add` is async by default; pass `async=false` when you need the id now. `memory edit` is synchronous.
- Types: `convention` (how we work), `decision` (what was chosen and why), `knowledge` (how something works), `note` (short-lived), `plan`. `axiom` is only a nomination a human reviews.
- Link it: `kg_refines=[<hub id>]` on add, or `memory kg edge`. Hubs: `memory query tags=["memory-map"]`.
- Read: `memory search query=...` (semantic), `memory query tags=[...]` (structured), `memory get id=...`, `kg traverse start_node=<hub> max_depth=2`.
- Hand-off between sessions: one memory tagged `resume-state`.
