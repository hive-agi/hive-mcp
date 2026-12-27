# Legacy evidence at the card-triple switch-on

The switch `[:services :kanban :card-triple-guards]` stays OFF on this
branch. This is the plan for what happens to evidence written before it goes
ON.

## What stops counting

The guards, once on, accept evidence only with a **server-signed writer
record**:

- card tags: `content :evidence-by` {tag: token}, signed for (card id, tag) by
  `evidence-seal` (domain `hive-mcp/card-evidence/v1`);
- memory entries: a `hive-evidence-writer:v1:` tag, signed for (id, project,
  content, check/sha/stamp tags, writer record) in domain
  `hive-mcp/memory-evidence/v1`.

Every record written before this branch (plain maps such as
`{:writer "reviewer" :verified? true}` or a bare name string) fails the
signature check: `evidence-writers` / `verified-writer` answer nil, so the
evidence is reported as `:unverified-writers` and no done move passes on it.
`:creator` was not written before this branch either, so a card created
earlier has no creator on record: under ruling 1 only the operator can then
remove or weaken its `:establishes` (a verified ling creator cannot, since it
is not on record).

## This plan holds for EVERY switch-on

Not only the first flip. While the guards are off, everything that is claimed,
released or attested writes **no record the guards trust**:

- `claim/strip-claim` and `claim/apply-claim` write no `:holders` entry, so a
  card claimed, released or taken over with the guards off has no holder on
  record;
- `attest/record-writer` and the signed `:creator` of a create are written
  only with the guards on, and `memory add` mints the signed
  `hive-evidence-writer` tag only then; with the guards off every claim,
  release and attestation therefore leaves no signed writer and no holder.

So the inventory and the re-attest steps below are required on **every**
switch-on: also after the guards were switched off for a while and turned back
on. Evidence signed while the guards were on earlier stays valid (the
signature does not depend on the switch); evidence and claims made while they
were off count as legacy, exactly like evidence from before this branch.

## What that means for the board

- A **done** card whose `:establishes` rests on legacy evidence reads as
  `:no-evidence`. Any open card with `:requires ["<that card>"]` is then
  blocked (`:no-evidence`), and moving it into doing is refused.
- Cards with `:requires [{:check .. :sha ..}]` whose memory evidence is legacy
  read as `:not-established`.
- The refusal message already names the remedy (`re-attest through a verified
  kanban update`).

## Plan before every flip

1. **Inventory** (read-only): count done cards with `:establishes` and no
   verifiable `:evidence-by`, and memory entries with `check:`/`sha:` tags and
   no valid `hive-evidence-writer` tag. Name the open `:requires` dependents of
   the first set. Include cards whose signed holder record predates the last
   switch-off: they stay readable when complete, but a holder read while the
   guards were off was never recorded.
2. **Quarantine window**: announce the flip date; nothing is rewritten
   silently.
3. **Re-attest** the cards that matter: a verified reviewer ling (never a
   holder of the card, `permits? :attest-close`) sends `kanban update
   add_tags=[evidence:<check>@<sha>]`, which signs the record in the same
   commit. For a memory entry, re-add it (or a replacement) as a verified
   caller so `memory add` mints a signed tag.
4. **Dependents first**: for each open card blocked by a legacy done
   prerequisite, either re-attest the prerequisite or edit the dependent's
   `requires` (operator or the card's creator).
5. **Card recreate**: cards whose `:establishes` must stay editable by a ling
   creator need re-creating under the new branch (this signs `:creator`), or
   the operator performs the edit.
6. **Flip** the switch; re-run the inventory; the remaining legacy-evidence
   items are read-only history (done cards nobody requires) and cost nothing.

## What not to do

- Do not auto-sign legacy records at switch-on: the writer identity and
  lineage were never authenticated for them, and signing them would assert a
  fact the server cannot stand behind.
- Do not relax `verified-writer?` / `evidence-writers` to accept unsigned
  records: a record planted while the guards were OFF counted after the switch
  is exactly the hole this branch closes.
