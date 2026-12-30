---
name: kanban-and-memory
description: The card is the brief, the card's workspace holds what you learn mid-task, and one memory holds the report. Use when starting, working on or finishing any task, and whenever you are about to write a notes or brief file.
metadata:
  hive-primer: "Read your card (project kanban get), put mid-task facts as workspace claims (memory workspace put), report in one memory, then move the card to inreview"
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
- Hand-off between sessions: one memory tagged `resume-state`.

Write:

- Search first and edit the entry that exists; do not add a near copy.
- One subject per entry, answer first, below about 20 KB. The end of a very long entry is not embedded, so search cannot find it. The limit is that of your embedding model: a small one stops at 2048 tokens.
- A fact changed: add the new entry with `kg_supersedes=[<old id>]` in the same call, and start the old title with `OUTDATED since <date>, see <new id>`.
- `tags` replaces the whole set; use `memory tags` with `add_tags` and `remove_tags`.
- Several writes to one entry go one after the other with `async=false`; two queued writes can lose one.

Link, with the relation that is true:

- `kg_supersedes`, new to old: the old entry is no longer true. With `memory-search.hide-superseded` on (default off) search leaves the old entry out; an edge in the wrong direction then leaves out the correction. With it off search ignores the edge, so the `OUTDATED` title matters.
- `kg_refines`: both are true, the new one adds or narrows. It also hangs an entry under a hub (`kg_refines=[<hub id>]`; hubs: `memory query tags=["memory-map"]`), so it never means "outdated".
- `kg_depends_on`, `kg_implements`: what the entry rests on. When the base is superseded, check the entry too.
- `memory kg edge relation=contradicts`: both cannot be true.
- `co-accessed` edges are made by the machine and only say that two entries came up together. Confidence does not tell who made an edge.

Read:

- Known tag, type or date: `memory query tags=[...]`. Unknown words: `memory search query=...`, short and concrete. Known id: `memory get id=...`. Around a hub: `memory kg traverse start_node=<hub> direction=incoming relations=["refines"] max_depth=2`.
- One project: `scope=<project id>`. `directory=<repo>` adds its parents and global. `scope=all` also brings ingested texts; leave them out with `exclude_tags=["ingestion","ingestion-document","ingestion-chunk","carto","rss"]`. Your list replaces the default one.
- An entry says what was true when it was written. For a state ("is X released?"), compare dates, look for a newer entry with `memory kg traverse start_node=<id> direction=incoming relations=["supersedes"] max_depth=1`, and check the thing itself when that is cheap.
- An error, or a count of 0 with dropped hits, does not mean that nothing is known.
