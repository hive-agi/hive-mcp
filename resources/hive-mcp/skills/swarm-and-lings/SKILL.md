---
name: swarm-and-lings
description: How a coordinator spawns, steers, collects and reviews lings, and what a ling must do. Use before spawning, when a spawn behaves unexpectedly, or when you are a ling starting a card.
metadata:
  hive-primer: "As a ling, work only your card in your worktree, ask request_turns early, report in one memory; coordinators spawn with kanban_task_id and review before land"
---

# Swarm and lings

A **ling** is a subagent hive runs for a coordinator. Its backend, provider
and model are decided by config; `config doctor` (skill `hive`) shows what a
spawn resolves to on this machine, and `agent spawn` with `dry_run` answers it
without starting anything.

## Coordinator

1. Write the card first; the card is the brief (skill kanban-and-memory).
2. Spawn on it: `swarm command="agent spawn" kanban_task_id=<card> task="<short pointer>"`.
   The task text names the card, the worktree, the shared-runtime guard (port 7910) and the deliverable. It never says "read <path>.md".
   Several at once: `ling-wave dispatch` or `swarm batch-spawn`.
3. Steer a live ling with `olympus-say` or `swarm dispatch`; watch it with `olympus`.
4. Collect by run id (`agent collect`, `ling-wave collect`), not from chat: report bodies get truncated, so the deliverable is a memory id or a branch.
5. Review every ling branch adversarially before landing; then land it yourself (skill git-and-shipping).
6. Name a ling `lead-<something>` and give it the `hive-lead` preset when its card needs splitting: the guard lets only `lead-*` ids convert their plan into cards. When another ling shouts a plan id, convert it with `kanban plan-to-kanban`.

## Ling

- Read the card, `workspace activate` on it, work only that card.
- Your own worktree, your own REPL (skill repl-and-ports). Never port 7910.
- Turns and minutes are a lease: when you can see you need more, call `request_turns` (`turns`, `minutes`, `reason`, `progress`) early, with what is done and what is left.
- Past the lease bound that request is a plea to your supervisor. Keep working; the answer arrives on a later turn.
- `borrow_from=parent`, or a sibling's agent id, moves turns from that ling's lease to yours.
- Talk to another agent with `swarm inbox send to=<agent id>`; agree interfaces early.
- Kill your REPL session at the end. Report in one memory; card to inreview with `REPORT: <id>`.

## Splitting work (a ling as lead)

When the work is more than one step, or more than the lease covers, and you
hold `swarm` and `project`:

1. Write the steps as a `type=plan` memory, in EDN.
2. Convert it: `project command="kanban plan-to-kanban" plan_id=<memory id>`. Refused, because your id is not `lead-*`? Shout the plan id up and let your supervisor convert it. `kanban create` stays the coordinator's.
3. Spawn one helper ling per card, with `kanban_task_id` and `parent=<your id>`: at most 6 live children, depth 3.
4. Collect every child before you end or park.

The full protocol is `preset get name=hive-lead`.

## Answering a plea

Your lings' open pleas arrive in a PLEAS block on your hive tool answers, with
the reply command. A parent ling answers its children; an unanswered plea
climbs to the next ancestor.

`swarm command="ss reply" to=<ask id> message=<answer>`, where the answer is
`grant <n> [<m>m]` (turns, minutes), `yes`, `no`, `kill`, `split [n]` (n turns to
hand the work out), `escalate <model>`, `respawn` or `defer <id>`.

## Machine limits

At most one capped test JVM per ling (`-J-Xmx3g`); uncapped JVMs from several
lings OOM-killed the shared runtime and every headless ling with it.
