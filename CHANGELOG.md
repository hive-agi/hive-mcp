# Changelog

Notable changes to hive-mcp. Format follows
[Keep a Changelog](https://keepachangelog.com/en/1.1.0/); versioning follows
[Semantic Versioning](https://semver.org/spec/v2.0.0.html).

This file starts at 1.0.0, which absorbs the work that accumulated on
`staging/v0.22.0`. Earlier history is in the git log and the release tags.

## What the version number promises

From 1.0.0 the public seam does not move without a major bump. The seam is
three things:

1. **The MCP tool surface**: the tool root names, their `command` vocabulary
   and the shape of a tool's arguments. Adding a root, a command or an optional
   argument is minor. Removing or renaming one, or making an optional argument
   required, is major.
2. **The addon manifest format** and the `IAddon` contract in
   `io.github.hive-agi/hive-addon`, which reached 1.0.0 alongside this release.
   An addon that mounts against hive-mcp 1.x keeps mounting across 1.x.
3. **The ports in `io.github.hive-agi/hive-spi`**, also 1.0.0. A host cannot
   promise stability over ports that publish no promise of their own, which is
   why those two went first.

What is deliberately NOT promised: anything under an implementation namespace
that the tool surface does not expose, the wire format of internal events, and
the on-disk layout of the stores.

One thing the artifact does promise that is easy to miss: hive-mcp 1.x ships
the datalog backends (datahike, datalevin, datascript) as dependencies. Work is
under way to move them behind ports into sibling libraries
([DEVINCULATE-DATALOG]); when they leave the default tree, that is a major
bump, not a quiet minor, because a consumer's storage would change under it.

## [Unreleased]

### Added

- `config doctor` asks every active addon for its health. An addon that is
  `:degraded` or `:down` is a problem (`addon-degraded`) with the reason the
  addon gives, and one that does not answer within 3 seconds is
  `addon-silent`. The report has them under `:addons`.
- `config doctor` names a port of `[:transports]` that nothing can serve
  (`port-no-adapter`): no adapter of its chain is registered, or only ones that
  need an editor while none runs.
- `services.mcp-http.oauth` in config.edn turns the HTTP endpoint `/mcp` into an
  OAuth resource server (MCP authorization, 2026-07-28): it accepts access
  tokens the named issuer signed (RS256) for this endpoint, checks issuer,
  audience, expiry, scopes and roles, and publishes its metadata under
  `/.well-known/oauth-protected-resource`. Absent, nothing changes. Present, the
  shared `HIVE_MCP_HTTP_TOKEN` is no longer accepted, and a map that is not
  valid keeps the endpoint closed.
- The brief of an agent spawned on a card lists the images attached to the
  card: path, role and caption. (kanban 20261211164053-171d4df3)
- `kanban release` (`task_id`, `expected_owner`) clears a card's claim, and
  `kanban transfer` (plus `new_owner`) hands it over in one commit. Both leave
  the status alone, read the holder under the per-card lock and refuse, naming
  the present holder, when it is not the expected one. Releasing a card nobody
  holds answers `released: false`. The lock is per process.
  (kanban 20261222205215-401020e5)
- `memory-search.query-template` in config.edn: the template the query of the
  `memory search` command is shaped with before it is embedded. Absent or
  `:raw` sends the query as given, as before; `:qwen3-retrieval-v1` puts the
  retrieval instruction in front of it when the collection's model is a Qwen3
  embedding model. Stored documents and every other search are untouched. An
  unknown name is refused by `config set`, and logged and ignored on load.
- `memory-search.hide-superseded` in config.edn, off by default. When true, the
  `memory search` command leaves out an entry that a newer entry supersedes
  (edge `:supersedes`), as long as the newer one is live and in the caller's
  scope, and fills up to the limit. The answer's `superseded` says how many were
  left out, or that the graph did not answer and nothing was, and names under
  `newer-not-shown` each newest entry that is not among the results;
  `include_superseded=true` shows them. `memory get` and `memory query` do not
  change.
- The shipped skills kanban-and-memory and tools-tour say how to write, link
  and read memory: one subject per entry, which relation means what, how to
  record a fact that changed, and what to check before believing an entry.
- New shipped skill memory-sharing: how to find, open, approve, share and publish
  memory hubs with the hive-share addon, and what an agent leaves to the human.
- The answer of `hivemind ask` carries `human-surface?`: true when the answer
  came from a popup on a human surface.

### Changed

- The `by` in the answer of `hivemind ask` names the responder: the request
  caller for `hivemind respond`, `client:<id>` for a WebSocket client.
- Tier 3 escalation and the executor's approval prompt take an approval only
  from an answer with `human-surface?` true.

- The embedding-space id no longer depends on `embeddings.query-template`: a
  query template changes no stored vector. Ids of stamped collections stay.

- Release 1.20.5: VERSION bump so the release-inputs version gate passes for
  the staging to main promotion that carries main's sync merge.
- The catchup drain's floor-lane compaction left core. `drain-projection`
  now consults `hive-spi.projection.ports` (hive-spi 1.4.17) and sends a floor
  entry WHOLE when no projection is installed; the prompting addon installs
  one. `hive-mcp.channel.axiom-projection` (compaction and the unused
  LLMLingua-2 tags) is removed from core.

### Fixed

- `config set` logs the key with the type and size of the value, never the value.
  A value under a key that does not name a secret used to be logged as it is.
- Open async `hivemind ask` calls run on a lane of their own (64 slots). They
  used to take the eight slots every other async call shares, so eight open
  questions stopped all of them. The ack of an async call that finds no free
  slot now carries `:waits-behind {:lane :running :queued}`.
- Resuming a run by hand (`agent spawn` with `resume.run_id`) ends the wait
  that run was parked on, names it under `superseded-awaiters` and hands over
  the dispatches it kept. The awaiter used to wake later and start a second
  successor. A dispatch to a ling resumed under its own name is delivered.
- `hivemind ask help` lists `timeout_ms` and its default.
- While the guard addon was remounted, the `:guard/decide` hook was taken away
  before the new guard was up, and each call that arrived in between ran
  unjudged. The hook now stays registered until the next mount replaces it
  (`addons.core/kept-hook-keys`), so the previous guard answers during a remount
  and after one that failed. A server that had a guard and finds none refuses
  the call, names the way back and counts it
  (`server.routes.middleware/guard-floor`); only the `hot` commands that read or
  reload addons still run. A server that never had a guard behaves as before.
  Ejecting the guard addon therefore no longer switches the guard off: its last
  guard judges until the process ends.
- `memory tags`, `promote`, `demote`, `duration` and the tier promotion write
  an entry back under the same per-entry lock as `memory edit`, and so do
  `feedback` and the access counter. Two of them on one entry at the same time
  no longer lose one change. A tier promotion counts from the duration the entry
  has when it is written, not from the one the scan saw.
- The same tools announce their write. A catchup block that waits for a tag to
  go was still served from the cache for up to 10 minutes after the tag was
  removed. An update event names the removed tags under `:tags-removed`. A write
  the store refused is answered as an error and is not announced.
- `memory promote`, `demote`, `duration` and `expire` took the failure of a store
  that could not read for the entry itself and went on to write or delete. They
  now answer that the read failed and change nothing, and so do `review`,
  `log_access`, `feedback` and `helpfulness`.
- A write whose answer was lost is read back once: when the entry shows the
  change, the tool reports it as saved. Otherwise the answer says "not
  confirmed" with the reason the store gave, for the tags of a duplicate `add`
  too, which was reported as stored.
- `memory expire` removed the KG edges first and reported a deletion the store
  had refused. The edges now go only after the store confirmed the deletion. An
  entry that is gone when read again counts as deleted, and edges the graph did
  not remove are named under `kg_edges_error`.
- `memory add` whose duplicate lookup failed says that it wrote nothing. It took
  the failure for an existing entry.
- A catchup block that is moved out of the answer to stay under the byte budget
  keeps its `ask` line in the answer. The block of emerged memories was moved
  out in 123 of 152 sessions, and 31 of those still named what was waiting.
- `session wrap` takes only the memories and KG edges that its own session and
  the lings below it wrote. Two sessions of one project shared one list, so the
  first wrap took what the other had written. The rest now waits for the session
  that wrote it, a write that lands during a wrap is no longer lost, and the
  limit of 200 edges counts after the filter. A ling counts at any depth, also
  after it was killed, and so does a live one below a killed one. Lings that
  Emacs started count too, and so do the writes a ling's process makes under
  `<slave-id>:<instance>`. When two sessions used one ling name, each gets what
  was written while the name was its own, and a row that does not say when it
  was written goes to the present holder. The server remembers the last 10000
  spawns for this (`hive.spawn-journal.capacity`), in memory only: a restart
  forgets them.
- `session wrap agent_id=<name>`, when no agent has that name, also takes what
  the calling session wrote: a write is recorded under the caller, not under
  the name. Before, such a wrap missed its own memories.
- `session wrap` and `session complete` refuse an `agent_id` that is neither the
  caller nor a ling below it, and say who asked for whom. Before, they took the
  work of any session they were given. Once that session and every session above
  it have ended, any caller may still wrap it, so a dead session can be closed.
  That it ended must be measurable: a session whose process cannot be checked
  counts as running, and so does every ling while the registry cannot be read.
  The bare `coordinator` role
  names no session, so a ling spawned under it can be closed once it, and every
  ling above it, has ended. A caller without an id of its own is not checked: it
  is taken at its word. A refused `session complete` makes no commit.
- What one `session wrap` has counted, the next one does not count again: not
  after a wrap under a free name, and not in the coordinator's wrap after a ling
  wrapped itself. Git commits name no agent, so they still show up in both.
- A `session wrap` that stores no summary gives back the memories it had taken,
  and the next wrap finds them. Before, they were lost when the synthesis or the
  store failed. A harvest that breaks now answers an error, not "no activity",
  and `wrap gather` only shows what is waiting without taking it, also while a
  wrap runs. A native wrap that stores the summaries of some projects gives back
  the memories of the others.
- The `:repl` chain found no adapter, because nothing in hive-mcp loaded
  the namespace that registers them. Boot now loads the adapters of every
  shipped port before the chains are bound (`transport.adapters`); a namespace
  that does not load costs its own port only and is named in the log.
- The launcher's supervisor (`bin/hive-mcp`) starts the server again after a
  native crash (exit 134 or 139), as it does after an OOM death, and within
  the same restart budget. (kanban 20261123192927-04283564)
- The wake of a parked run asks the extension `:await/wake-gate`, when an addon
  registers one, whether it may start its successor now. A wake that has to wait
  spends no attempt, says under `waiting` in `await list` what it waits for, and
  asks again until it may go.
- Resuming a run by hand also ends a wake of that run that waits for a place,
  rests between two attempts or has given up. When an attempt is under way at
  that moment and fails, no other follows. Each of them used to start a second
  successor later, or to stay in `await list` for good.
- The successor of a parked run takes over the kanban card that run holds, also
  when the host restarted meanwhile. A spawn that only carries a successor's name
  does not, and a second attempt of one wake does not take the card from the ling
  of the first while that one is at work.
- A run that somebody resumes by hand is reserved on disk before the ling starts.
  Its wake waits until the spawn answered, and a host that stops in between starts
  no second successor when it is up again. `agent spawn` with `resume.run_id` is
  refused while a wake or another resume by hand is starting a ling for that run.
- `await cancel` during a wake attempt also stops the ling of that attempt: it is
  not started any more, or is ended when it was. `await list status=cancelled`
  says so under `resume`, and names a ling that could not be ended.
- A wake survives an interrupt of the thread that saves it, and a save that fails.
  Both used to lose the wake ("await: resume crashed" in the log).
- A wake counts as done only when the spawn says it started a ling. One refused
  under heap pressure, for want of a place or because no backend serves the
  provider was taken for a started ling, and the parked run was never continued.
  It is retried now.
- Inbox mail stays pending when its block does not fit a tool answer. An
  oversized message is identified by sequence with instructions to recover
  it whole using `swarm inbox read inbox=… seq=…`. Send receipts point to
  `swarm inbox status inbox=… seq=…`, which reports this host's attachment
  evidence, not whether the client displayed the answer.
- A project scan (every `workflow catchup` of a stale tree runs one) replaced
  the cached project tree with the projects below its own root. Until the next
  scan, every parent project outside that root lost its children: `memory
  query`, a card's workspace and the hivemind messages of child projects were
  filtered as if the children did not exist. The cached tree is now built from
  the whole project index and dropped by every write to it.
  (kanban 20261225210646-6196fc73)
- A ling with a limited grant could spawn an unrestricted child by naming
  another agent as `parent`. The child's grant, `max_depth` and `may_spawn`
  now follow the agent that asked for the spawn (`:slave/spawned-by`), at spawn
  and at every tool call; `parent` only routes shouts. A ling whose grant or
  spawner cannot be read is refused with the reason and can still use
  `hivemind ask`. Coordinators are unaffected. Spawns that do not go through
  `agent spawn` (`agent dag start`, `swarm spawn`) take the same decision. A
  ling's name may no longer contain `:` or start with `coordinator`. A client
  that sets its own agent id (`BB_MCP_AGENT_ID`, `BB_MCP_CLIENT_ID`) and has no
  registry row can still call tools but can no longer spawn. Keeping the grant
  of a ling across a host restart needs hive-agent 1.0.67 or later (its boot
  snapshot stores the new fields) and a restart, not a hot reload; with an older
  one a restored ling is read as before.
  (kanban 20261222210523-7aaf290e)
- `git stage`/`commit`/`batch-commit` when the Emacs bridge is down or racing.
  A fast "bridge entrypoints failed to load" (a load race) is retried once on
  the editor before the op fails over to the git CLI; a slow one, an open
  circuit or a missing vessel go straight to the CLI. Every bridge error now
  says whether the bridge is retryable, down or timed out, names the next
  step, and no longer tells the caller to use plain git. `stage` never answers
  a bare nil: paths the editor left unstaged are staged on the CLI and the
  answer names them. An explicit `files` path removed from the worktree but
  tracked in git is staged as a deletion instead of `:magit/path-not-found`.
  (frictions 20261110132904-06e01a4f 20261110133549-604564c6
  20261110133832-0c081375 20261110123738-56bf2ca2 20261110132809-56c88df0)
- `git stage`/`commit` never touch a path the caller did not name (review
  20261111112014-721856fa). Paths are literal (`--literal-pathspecs` on every
  git run), so `pages/[id].tsx` or `*.txt` no longer match other files, and
  they resolve against the repository root, so an absolute path or a `./`
  path from a subdirectory names the right file. A path that exists on disk
  is never staged as a deletion; a dangling symlink is a link, not a deleted
  file; a deleted directory stages with `rm -r`. The index is snapshotted
  before staging and put back on any refusal, and a stage that changed an
  entry the caller did not name is refused (`:magit/scope-violation`).
  `stage` reads its answer back from the index: a path that names nothing,
  an ignored path, or a path with no change is reported as such, never as
  "Staged". Bridge errors claim a retry only when one ran, and call a bridge
  that failed twice "down"; a bridge seen down is skipped for 30 s instead of
  costing each op the full handshake budget.
- `git push` goes to `<remote>/<current-branch>` with an explicit refspec, never to
  a differently named upstream (a worktree cut from `origin/staging`);
  `set_upstream=true` re-points tracking at `<remote>/<current-branch>`.
- `git push|pull|fetch` run on the git CLI and never need Emacs; every other `git`
  verb fails over to the git CLI when the Emacs bridge does not load, no vessel is
  registered (tmux coordinators), or, for reads and staging, emacsclient times out.
  A commit that timed out in the editor is not re-run. Fetching every remote
  tolerates one unreachable remote.

## [1.9.1] - 2026-10-02

### Changed

- **Many agents catching up on one project share the work.** Catchup now
  caches the kanban summary, addon status (carto status) and its
  context-store refs per project. A burst of concurrent catchups computes
  each one once, and later callers get the cached value. This was 2-3.5 s
  per agent for each of the kanban summary and the carto status. A
  kanban-tagged memory write clears the kanban entry at once. Catchup
  blocks opt in through an optional `:block/cache` key.

### Fixed

- **Spawned lings start again.** Tool schemas sent to the model provider
  now use only legal property keys. Under 1.9.0, carto params ending in
  `?` made every new ling fail with a 400 error.
- **`agent spawn` accepts `grant` as a JSON string.** Before, it crashed
  with a ClassCastException. Anything other than a JSON object is refused
  with a message.

## [1.9.0] - 2026-10-02

### Added

- **A coordinator can limit what a spawned child may do.** `agent spawn`
  takes a `grant` naming the tools, commands and scopes the child may use. A
  child can only be given a subset of what its parent holds; a request wider
  than the parent is refused whole, never silently trimmed. With no `grant`,
  the child inherits its parent's. Calls the grant does not permit are refused
  at dispatch, and asking upward (`hivemind ask`) always stays open.
- **Spawned children carry a signed credential.** Each child receives a
  credential at spawn, and the server verifies it on every request. This
  release runs in observe mode: a missing or invalid credential is recorded,
  not refused, so lings spawned before the upgrade keep working.
- **Memory attribution carries the session id.** Memory, knowledge-graph and
  other writes are tagged with the verified caller, or the session id when
  none is verified (`agent-session:<id>`, plus `agent-verified` when the
  credential checked out). The existing `agent:<role>` tag is kept, so
  current queries keep working.

### Fixed

- **Clients connected through bb-mcp see the full command list.** Commands
  and parameters that addons add to a tool are now advertised to external
  clients as well, not only to the server's own tool table.
- **A refused ling no longer waits on a cycle it cannot leave.** Before a
  ling is parked waiting for a claim, the server checks whether that wait would
  close a deadlock and refuses it up front instead.

## [1.8.1] - 2026-10-01

### Fixed

- **A coordinator session answers as its own id.** `session whoami`,
  `hivemind shout` and `hivemind ask` resolve a blank agent id, or the bare
  `coordinator` role, to the caller id the transport stamped on the request
  (`coordinator:<session>`). Two coordinator sessions on one server no longer
  share the name `coordinator`. A ling keeps its own id, and a caller with no
  session stamp keeps the role.

## [1.8.0] - 2026-09-30

### Added

- **The default ling spawn mode is operator config.** A ling spawned without
  `spawn_mode` (`agent spawn`, forge strikes, the orchestrator) uses
  `[:ling :default-spawn-mode]` from `config.edn`, else the
  `HIVE_LING_DEFAULT_SPAWN_MODE` env var, else `:headless`. Any registered mode
  is accepted (`:claude` restores the previous behaviour); an unregistered one
  is refused at spawn. Forge keeps its own `[:forge :spawn-mode]` override.

### Changed

- **Lings default to headless.** The shipped default spawn mode was `:claude`
  (a Claude Code TUI in a terminal addon); it is now `:headless`, whose backend
  the headless registry resolves. Set `[:ling :default-spawn-mode] :claude` to
  keep terminal lings.
- **Breaking for addons: the MCP root refuses a tool it cannot describe.**
  Every tool registered at the root (`register-tool!`, and every tool the
  server assembles) must satisfy `hive-addon.tool-contract/RootToolDef`:
  non-blank `:name` and `:description`, and an `:inputSchema` of type
  `"object"` with at least one property. A client without source access can
  only operate a tool through its schema. A violating tool throws
  `{:type :hive-addon/root-tool-contract}` and is not registered, so an addon
  contributing one fails to mount. Addons check themselves with
  `hive-addon.tool-contract.test/deftest-root-tools` or the
  `hive-addon.tool-contract.check` CLI. A dormant addon's surface must declare
  each tool's `:inputSchema`. Requires hive-addon 1.1.0.

## [1.7.0] - 2026-09-27

### Added

- **Sealed memory (with the hive-knowledge addon).** Memories, kanban tasks
  and session wraps can be encrypted at rest. The addon wraps every memory
  store slot in switchable seal layers:
  - a **work** tier, transparent while its keyring is unlocked, which refuses
    writes while locked;
  - a **vault** tier, opened only with an operator's consent and a stated
    reason;
  - per-session **enclaves**.

  Search and the KG keep working over sealed entries. The `memory` tool gains
  these commands: `seal-status`, `seal-mode`, `seal`, `unseal`, `work-init`,
  `work-unlock`, `work-lock`, `work-install`, `work-uninstall`,
  `work-seal-existing`, `rekey`, the `enclave-*` commands and the
  `work-handoff-*` commands. They are additive; existing arguments are
  unchanged.

  The work tier is opt-in: `memory seal-mode action=set layers="work=on"`
  for the running process, or `:services.seal.work-enabled? true` in
  `config.edn` to keep it on across restarts. Ids, type, tags and timestamps
  stay plaintext, embeddings are computed from plaintext, and KG edges are
  not sealed.

### Fixed

- **An open KG-slot breaker no longer floods the log.** Each read blocked by
  an open circuit breaker logged an ERROR; it now logs at DEBUG. The breaker
  opening is still logged once as an ERROR.
- **`transcript` reads hive-agent's Datalevin stores.** `list`, `query`,
  `tail` and `since` read the per-agent stores hive-agent writes.
- **`transcript tail` and `since` accept `n` and `turn` as strings.**

### Known issues

- **`migrate-kanban` bypasses sealing.** It writes to Qdrant through the raw
  client (`hive-mcp.tools.migrate.kanban.qdrant/QdrantEntryWriter`), so rows
  it migrates are stored in plaintext even when the work tier is on.

## [1.6.4] - 2026-09-26

### Added

- **Claims are acquired all-or-nothing and negotiated.** A ling acquiring a
  file set either gets every file or none; a file held by a live foreign ling
  is refused under the claim lock instead of being stolen. On refusal the
  ling parks on the wait queue and the holder receives a yield request
  (deduplicated), so contention is resolved by asking, not by overwriting.

### Fixed

- **Claims are released with their task, and the waiter is woken directly.**
  The wake-up is a directed message from the releasing ling to the waiting
  one, and a parked ling is dequeued when it is woken. Previously the
  message was stored under the waiter's own key and never reached it.
- **Concurrent shouts no longer lose messages.** `shout!*` appended with a
  read-then-write pair; two senders could overwrite each other. It now uses
  a single atomic swap.
- **An uncorrelated conversation respond is delivered, not dropped.** An
  answer that arrives before its ask is registered reaches the asker.

### Changed

- Third-party dependencies upgraded at patch level; hive-agi internal
  coordinates synced.

## [1.6.3] - 2026-09-25

### Added

- **The MCP caller id is in the request context.** `wrap-handler-context`
  binds the transport's `_caller_id` as `:caller-id` and
  `ctx/current-caller-id` reads it, so code below a tool handler can tell two
  plain sessions apart. The async pool conveys the binding.

### Changed

- **Delivery fanout runs on the IO executor.** Per-channel presence checks and
  writes moved off `clojure.core/future` onto virtual threads, so a timed-out
  `deliver!` parks instead of pinning a platform thread. hive-weave 0.4.0.

### Fixed

- **A saturated async pool refuses instead of stalling the request.** The
  `mcp-async` pool no longer runs `CallerRunsPolicy`; past capacity the caller
  gets a fast, retryable error, and the registry row and journalled submission
  are closed rather than left dangling.
- **`hive-mcp-foss` connects on a fresh machine.** The launcher writes only to
  stderr (stdout is the JSON-RPC channel), pre-creates the lsp-sidecar's bind
  mount sources as the user so Docker cannot make `~/.gitconfig` a root-owned
  directory, and merges `local.deps.edn` over `starter.deps.edn`.
- **An unbuildable classpath degrades the LSP sidecar scan instead of failing
  it.** On a classpath lookup failure the dump retries with the project's own
  source paths and marks the result `:degraded :classpath-unavailable`.

## [1.6.2] - 2026-09-21

### Added

- **`agent spawn` takes `sandbox`.** An optional boolean that rides from the
  tool call through the ling's opts to the headless backend's ctx unchanged.
  The host does not interpret it: hive-agent resolves it against its own
  default (`[:services :agent :sandbox]`), so an omitted flag leaves the key
  out and an explicit `false` survives as an opt-out. A new optional argument,
  so minor.

### Changed

- **Event effects and handlers read the swarm store through a facade, not
  `datascript.core`.** `hive-mcp.swarm.datascript` gained `transact!`,
  `current-db`, `q`, `q-db`, `pull`, `listen!` and `unlisten!`. Writes,
  snapshots and listeners go through `hive-spi.swarm.protocol/ISwarmDb`, so
  they follow whatever store the swarm slot holds and honour the test-conn
  isolation seam; the query legs still call datascript on the db value the port
  hands back, because `ISwarmDb` carries no query method yet. Four kernel
  namespaces (`events.effects.coeffect`, `events.effects.infrastructure`,
  `events.effects.notification`, `events.handlers.claim`) no longer name a
  store vendor, and their `kernel.edn` waivers are gone. `datascript.core` now
  enters the swarm path in exactly one namespace, the one `kernel.edn` already
  names its owner.
- **Telemetry health, the Olympus tool and the Olympus state bridge read the
  swarm store through the same facade.** `telemetry.health` persists and queries
  health events, `tools.olympus` pulls and upserts the Olympus singleton, and
  `transport.olympus.state-bridge` registers its tx listener, all without
  naming `datascript.core` or reaching for a raw connection. The three are
  prerequisites for the telemetry and elisp extractions, which cannot move a
  namespace that holds a store vendor by hand. Requirers of `datascript.core`
  under `src/` drop from 12 to 6, and what remains is the KG store
  (`graph.datascript`, `knowledge-graph.connection`,
  `knowledge-graph.store.datascript`), `agora.dialogue`, the private project
  tree store, and the swarm facade itself.
- **The test tree is two trees.** `test/` loads and runs from the committed
  `deps.edn` alone, with no hive-agent and no hive-datascript on the classpath;
  it is what CI runs. The 53 suites that exercise the swarm addon moved to
  `test-swarm/` and run through `-M:test:test-swarm` with the addon supplied by
  `local.deps.edn`, or sandboxed with `bin/test-sandboxed.sh --swarm`. The
  runner requires every namespace its regex selects before any var-level
  filter runs and does not catch a throwing fixture, so a single addon-coupled
  suite under `test/` used to abort the whole public run.
- **Project identity is kernel code: `hive-mcp.project.scope`.** The scope
  hierarchy (`visible-scopes`, `infer-scope-from-path`, the alias registry)
  and `get-current-project-id` read `.hive-project.edn` files and nothing
  else, but they lived in `hive-mcp.knowledge-graph.scope` and
  `hive-mcp.tools.memory.scope`, two namespaces that leave with hive-memory.
  So the kernel reached into a slice it is meant to outlive to learn which
  project it was in. The code moved to `hive-mcp.project.scope`; hivemind,
  the swarm registry and sync, catchup and the route identity layer require
  it directly, and the swarm memory-scope adapter no longer needs a degrade
  path for it. The two old names stay as facades that call through the kernel
  var on every invocation, so a reload or a redef of the kernel reaches a
  caller that still spells the old name. Fifteen kernel census waivers are
  retired (90 to 75 of the baseline 100).
- **Two more swarm-side host calls go through hive-spi ports.** Agora
  dialogue events reach UI clients through `IFrontendPush/emit!`, and the
  hive-mcp messaging adapter's `emit!` now covers the websocket as well as
  the channel socket, each transport guarded on its own. Swarm dispatch reads
  file staleness through `IDiscStaleness` and no longer requires
  `hive-mcp.knowledge-graph.disc`, which retires one more census waiver
  (75 to 74). With no host adapter installed both degrade to the port's
  noop: no push, no staleness warning, no throw.
- **The kanban board is a port the kernel resolves, not a namespace it
  requires.** `IKanbanRead` (list/get) and `IKanbanWrite` (transition/create)
  live in `hive-mcp.spi.kanban` with a registry in
  `hive-mcp.spi.kanban.registry`; `hive-mcp.tools.kanban.port` registers
  core's provider over the existing kanban domain, and the scheduler, the
  plan-to-kanban pipeline and `memory_kanban/query` reach the board through
  the registry on every call, so an addon that owns the board replaces the
  provider without the callers changing. Catchup no longer gathers the board
  itself: contributors register a block with `hive-mcp.spi.catchup-registry`
  and catchup composes whatever is registered, keyed by `:block/id`, which is
  how `hive-mcp.tools.kanban.catchup-block` supplies the `:kanban` summary.
  Two kernel census waivers are retired (61 to 59 of the baseline 100). The
  port and the block registry are HOST-LOCAL for now; they belong in
  hive-contracts and hive-spi, which have not released them, and the kernel
  does not depend on an unreleased coordinate.

### Fixed

- **The swarm host adapters no longer pin the kernel to namespaces that are
  leaving it.** Four adapters statically required hive-memory, hive-workflows,
  hive-observability and hive-agent extraction targets, which the kernel census
  gate counts as unwaived kernel edges. They now resolve those host functions
  by symbol on the call, and answer what the port's Noop answers once the
  namespace is gone.

## [1.6.0] - 2026-09-16

Three threads: the dispatch tree stopped freezing handler values, the channel
grew a real response budget, and a wrap finally knows which session it belongs
to. Minor rather than patch: commands were added to the tool surface and
nothing in the promised seam was removed or renamed.

### Fixed

- **A hot reload could not rewire a tool handler.** The dispatch tree stored
  the handler's VALUE, so every table held the closure compiled at load time
  and a reload changed nothing the router could see. Handlers are now stored
  as vars and the walker derefs at call time; 55 tables were converted, and a
  ratchet test keeps a referenced handler from regressing to a bare value.
  `dispatch.handler/handler?` is the one definition of what is invocable, and
  it admits a var.
- **The same defect in the event registries.** `reg-fx` / `reg-cofx` /
  `reg-event` guarded by `defonce` or a gate atom captured the pre-reload
  closure and never re-ran. Registration is unconditional wherever the
  registry is key-addressed, which is every site touched here; a gate is
  correct only where registration ACCUMULATES. `hive.events/stale-registrations`
  names whatever is left pointing at replaced code.
- `async-result/drain!` destroyed results enqueued while it was running.
- One coordinator window is one audience, and one global cursor, so a session
  touching several repos no longer reads a global shout once per project.
- A project-scoped reader could not match its own directed `:to`.
- `extensions`: the hive-addon listener seam is armed at `install!`, not on the
  first facade call, so an addon that registers before the facade is touched is
  no longer invisible.
- `saa.core-seed` installs instead of trusting `require` to do the work.
- `swarm`: the signature rule was dead in the stored path, and stale spans
  fenced a file forever.
- Sweepers never release an owner the sweep cannot name.
- `kernel.edn` claims `dispatch`, `hot` and `session`; four namespaces were
  unowned and five kernel edges unwaived.
- `init` logs boot-boundary failures through `rescue-log` instead of
  swallowing them.

### Added

- **Session identity and HCR ownership.** `crystal/session-id` was the calendar
  date, so every concurrent session on a box shared one tag and the first wrap
  to run destroyed the others' unharvested records. `session.identity` is the
  pure algebra (a SessionRef resolved against a world snapshot, plus the
  ownership rules); `session.current` is the thin impure adapter. A coordinator
  owns its descendants, a ling owns only itself, and a row with no session id
  belongs to nobody and is never cleared.
- **Channel response budget.** The budget covers the whole response rather than
  each block in isolation, reports what the drain WITHHELD rather than only
  what it saved, and sends pool memories as pointers instead of bodies. The
  normative split is exported as LLMLingua-2 control tags, and the dictionary
  declines what it cannot honestly compress.
- Directed ling-to-ling delivery over A2A envelopes, with broadcasts metered
  and a directed exchange threaded across turns.
- `registry`: an opt-in compact projection of the advertised tool schemas.
- `cli`: a bare subcommand dispatches to the one root that can own it.
- Prompt caching on the OpenAI-compat wire, tool results included, and a
  provider may buy the 1h cache.
- `swarm`: claim a span of a file rather than the whole file.

### Changed

- Dictionary encoding moved out of `channel.core` into `hive-prompt`.
- Every memory type is classified as a Context Codec commitment.
- The dev REPL alias (`bb repl`, `clj -M:dev-repl`) binds an OS-assigned port
  and can no longer land on the serving nREPL port; `bb serve` is the explicit
  act of booting the server.

## [1.5.0] - 2026-09-14

A belt wave of four reviewed cards, plus one regression the review caught and
one the review missed and CI caught. Minor rather than patch to stay consistent
with every prior release; nothing in the promised seam moved, so 1.4.1 would
have been defensible too.

### Fixed

- `kanban list :created_after` / `:updated_after` compared timestamps
  lexicographically, so a threshold spelled in UTC mis-selected against an
  entry stored at an offset: `2026-08-21T16:55-03:00` is 19:55Z, but `16` vs
  `19` reads as earlier. Both sides now parse to `java.time.Instant`.
- The same change then broke every query it was meant to fix.
  `OffsetDateTime/parse` demands `-03:00`, and kanban stores a **colonless**
  offset (`2026-04-26T00:00:00-0300`). Unparseable became nil, nil made the
  predicate false, and the filters silently matched nothing, a quieter failure
  than the bug being fixed. A colonless-offset parse arm was added. When
  touching a timestamp predicate here, feed it both offset spellings.

### Added

- `recall.canary/skip-regressions` and `with-regressions`: a probe that ran on
  the previous tick and skips on this one is now a `:recall/probe-went-dark`
  fault, and it keeps faulting on every later dark tick instead of going quiet
  after one. `verdict` gained `:ran-labels` to carry the comparison.
- `tools.catchup.bucket-types`: one definition of the seven memory types that
  can land in a catchup bucket. `bundle-cache/bundle-types` now aliases it
  rather than restating the literal set, and a test asserts the two are
  `identical?`, not merely equal.

### Changed

- The SAA orchestrator test exercises the `IObservationScorer` port and the
  `:es/score` extension layering, instead of `requiring-resolve`-ing a
  `hive-claude` symbol that was severed from src and left the test asserting
  `(= observations observations)`.
- Timestamp parsing in `tools.kanban.filters` goes through `rescue` instead of
  three nested `(catch Exception _ ...)`.

## [1.4.0] - 2026-09-14

Released as a minor by decision, although it removes tool roots and commands
and makes model configuration required, which the promise above classes as
major. Read **Removed** and **Configuration now required** before upgrading.

### Removed

- Drones. The only worker model is the agentic ling; cheap parallel work is a
  ling-wave (hive-agent) on a configured model. Gone: the `:drone` agent type
  and `hive-mcp.agent.drone*`, the `agent.core` delegation facade,
  `agent.routing`, `agent.config` task-models, `agent.task-classifier`,
  `agent.cost` and `tools.cost`, `IAgent/upgrade!`.
- The `wave` tool root (dispatch, dispatch-validated, status, review, approve,
  auto-approve, reject), `swarm wave`, and the DSL verbs `w!`, `w?`, `wy`, `wn`.
- The `diff` tools (propose / review / approve / apply).
- Agora debates: `debate`, `debate-status`, `continue`, `staged`,
  `stage-status`, `list type=debate`. Ling `dialogue`, `dispatch`, `consensus`,
  `list`, `join` and `history` stay.
- Change-plan / change-item / wave DataScript storage, the Olympus waves view
  and `GET /api/waves`, drone NATS subjects and callbacks, Prometheus drone
  metrics, the drone presets and `wave-coordinator`.
- Forge drone mode: `spawn_mode drone` is refused with
  `:execution/unsupported-mode`.

### Configuration now required

hive-mcp chooses no model in code. Missing values fail loudly naming the key:

- `agent-defaults.<type>` for every agent type spawned without a model
  (e.g. `hive config set agent-defaults.ling '{:provider :venice :model "<id>"}'`).
- `llm-providers.<provider>.default-model` for a provider used without an
  explicit model.
- `embeddings.<provider>.model` (Ollama, and OpenRouter when its key is set).
- `services.forge.budget-tier-models` when `services.forge.budget-routing` is on.

Removed keys (`agent-defaults.drone`, `services.drone`, `models.task-models`,
`models.routing`) are no longer re-written into `config.edn` by the defaults.

### Changed

- `hive-mcp.agent.drone.error-summary` is now `hive-mcp.agent.error-summary`.

### Fixed

- An addon tool can no longer silently shadow a host tool of the same name.
  Which contribution holds a name is now decided by one pure namespace,
  `hive-mcp.addons.tool-claims`, in registration order:

  1. An addon that both PROVIDES a name and lists it in `excluded-tools`
     CLAIMS it, over a core tool of that name and over every other addon.
  2. An `excluded-tools` entry with no provider refuses other addons' tool of
     that name, and never removes a core tool.
  3. Otherwise a core tool of that name wins and the addon's is refused as
     `:shadows-core`. The legacy supertool form is preserved: a `:native`
     addon's `:consolidated` tool still stands in for a `:consolidated` core
     root of the same name.
  4. Otherwise the first provider holds it; later ones are `:duplicate`.

  Registration order is read from a monotonic counter stamped at
  `register-addon!`, not from the registry map's hash order, so the
  first-wins rules are deterministic across restarts.

  Every refused tool is reported rather than dropped in silence:
  `hive-mcp.addons.core/resolve-addon-tools` returns `:installed`,
  `:refused` (each with a reason and the holder) and `:claims`.
  `active-addon-tools` returns just `:installed`, as before.

  A claim also DROPS the host's own tool of that name when the surface is
  built, in `build-server-spec` and `refresh-tools!`. Previously both were
  concatenated, so a claimed name appeared twice and which one answered
  depended on fold order.

### Changed

- `hive-mcp.tools.registry/core-tools` is now public: the host's own tool
  defs (channel tools + domain roots), independent of the caller's role, so a
  name the child-ling set leaves out still counts as a core name when addon
  tools are resolved against it.

## [1.1.2]

A patch release. The tool surface, the manifest format and the ports are
where 1.1.1 left them. Every entry is a fix or a repository-layout change a
consumer does not see; the one behaviour change is a default on `swarm spawn`.

### Fixed

- `kanban list` silently truncated. The store window was hard-coded (100 for
  a bare list, 500 once a status or a post-filter narrowed it) and the
  caller's `limit` only cut the page, so `status=todo` answered 500 of 722
  cards and no `limit` recovered the rest. Catchup's bucket counts had the
  same shape at 200, so the header reported the window as the count. The
  list pipeline is now a pure planner (`kanban.list.plan`) over malli value
  objects (`kanban.list.schema`) and an `IBoardSource` port
  (`kanban.list.source`); the store window is the whole scoped board, one
  constant that list, stats and catchup share, and the handler namespace no
  longer freezes the query functions in `def` aliases.
- The dag-wave scheduler ignored `:depends-on`. `get-kanban-task` resolved
  cards through the vector slot, which answers nil for a kanban-slot card, so
  every dependency counted as done and every remaining todo dispatched in
  wave 1. It reads through the kanban facade now, and a card present only in
  the kanban slot counts as NOT done until its id is in the completed set.
- An addon that contributed a verb to a consolidated tool root got routing
  but no schema slot for its own arguments, and the MCP layer forwards only
  declared params, so `swarm ling-wave dispatch` could never carry
  `providers`. `build-merged-tool` is now applied to every consolidated
  tool-def on each rebuild of the tool table. A core `command` enum is
  extended only when the core declares one, and a colliding property unions
  into `anyOf` instead of the addon retyping the core's.
- The NATS client reconnected at most 5 times, so one nats-server restart
  closed the host connection for the life of the process and every
  NATS-backed feature degraded silently. `:max-reconnects` defaults to -1.
- A ling's deliberate `swarm hivemind shout` vanished into the progress
  digest, which keeps the last `:progress` row per agent. The hivemind path
  marks its data `:deliberate?`, the marker rides the local and backbone
  paths, and the digest never folds such a row.
- The first hivemind read under a new project-id replayed the whole global
  shout history from timestamp 0. Global shouts are judged against, and
  advance, one `[reader "global"]` cursor whatever project the read names;
  project shouts keep their per-project cursor.

### Changed

- A ling that spawns without passing `parent` records itself as the spawn's
  parent, so a grandchild's shouts stop at the ling instead of reaching the
  coordinator. A coordinator-lane caller keeps the spawn root-level, and an
  explicit `parent` still wins.
- The swarm root resolves its subdomain schemas through the shared
  `lazy-resolve-schema-props`, which now accepts a `tools` vector, instead of
  its own copies of the merge.
- The repository root is down to what a checkout needs. The presets moved from
  `presets/` to `resources/presets/`, so they ship in the jar and the image; the
  file fallback (`presets.dir`, `HIVE_MCP_PRESETS_DIR`) defaults to that path.
  The shared test-support namespaces (`hive-mcp.knowledge-graph.store.fixtures`,
  `.harness`, `hive-mcp.recall.golden`) moved from `testing/` to `src/` under the
  same names, so consumers such as hive-knowledge see no change. The observability
  stack configs moved from `config/` to `docker/observability/`, and the test
  sandbox template to `dev/`.
- One test tree. The backend-coupled suites moved from `test-backends/` into
  `test/` under the namespace prefix `hive-mcp.backends`; the default runners
  exclude that prefix by namespace regex and the `:test-backends` alias selects
  exactly it, so `clj -Sdeps "$(cat local.deps.edn)" -M:test:test-backends`
  still runs them and nothing else.

### Removed

- `python/` (the hive-tools Claude Agent SDK wrappers, never published and
  referenced by nothing), `modules/clj-kondo-mcp` (a stale copy of the
  clj-kondo-mcp repository), `recipes/` and the MELPA check (the elisp lives
  in hive-emacs, which validates it), `seeds/` (its ten conventions now live in
  hive memory), `k8s/ollama-embed` (a nomic-embed-text deployment nothing
  referenced), and the root-level `test-int/`, `PLAN.md`, `leak.jfc` and
  `fp-arg-order-convention.md`.

## [1.1.1]

A patch release. The tool surface, the manifest format and the ports are
where 1.1.0 left them; one existing optional argument gained a second reader,
and two defaults that were quietly costing a core or a model load are gone.

### Fixed

- A `git` or `magit` batch-commit operation whose `files` was a
  space-separated string staged nothing and then committed whatever the index
  already held under that operation's message. `files` now normalizes to
  `:all` or a vector of paths (a list, a single path, or a whitespace-separated
  string), and a commit that names paths stages them and verifies the
  restricted index first: a path absent from the working tree, an empty
  `git diff --cached --name-only` for those paths, or any unreadable verdict
  fails the operation instead of falling through to the commit. The `files`
  schema property is spliced from one definition in `tools.core` into both
  tool-defs, so `git` and `magit` cannot disagree about whether a list is
  accepted.
- The lsp-sidecar image and `analyze.sh` run git non-interactively
  (`GIT_TERMINAL_PROMPT=0`, SSH in batch mode with a bounded connect timeout),
  so an uncached or private `:git/url` dependency met during `clojure -Spath`
  fails fast instead of blocking the sidecar on a credential, host-key or
  passphrase prompt.

### Changed

- The `remote` argument, which `fetch` already honoured, now also names the
  remote `push` pushes the current branch to. Absent or blank it contributes
  nothing, and the elisp emitted for a push is byte-identical to before.
- Datalevin-backed slots are opened with `{:background-sampling? false}`. The
  sampler picked a random attribute every 10 s and rescanned it whenever a
  carto scan moved its count by 5%, pinning a core for the length of the
  scan; the query planner samples lazily on first use, so queries are
  unaffected.
- Every legacy Ollama embedding default (config merge, server init,
  `ollama-config`) named `nomic-embed-text`, which configured the memory
  collection with a 768-dimension model at boot and loaded nomic into Ollama
  next to the `qwen3-embedding:4b` lane that actually serves memory. The
  defaults now name `qwen3-embedding:4b`, and the Ollama model table carries
  its 2560 dimensions. A deployment that relied on the old implicit default
  keeps it by setting `embeddings.ollama.model` explicitly.
- The presets gain the v2 axes (carto-first, commit-hygiene, cppb-stratified,
  ddd-ports, gitops-safety, malli-first, memory-crystallize, ocp-data,
  repl-first, subtask-worker, trifecta), each stating one discipline, with
  `ROLES-v2.md` naming the bundles.

## [1.1.0]

The first release after the seam froze. Nothing here moves the tool surface,
the manifest format or the ports; three of the changes are hosts behaving
correctly where a stub or an addon had been standing in for them.

### Fixed

- `multi` on an unextended host now sorts waves and reports cycles instead of
  flattening every op into wave 1. Without the batch addon, `assign-waves`
  fell back to one flat wave, so a dependency chain succeeded at its root and
  errored every dependent op with "dependencies failed", and `detect-cycles`
  fell back to `[]`, so a real cycle validated. Both fall back to
  `hive.events.multi` (Kahn's algorithm, a cycle-reporting validator), which
  the plan namespace already required. A registered extension still wins.
  This survived a green suite because every multi test installed a stub that
  registered the correct implementation; the new tests force every `:bx/*`
  lookup to miss, which is the shape production has.
- On that same unextended host, a `$ref:` the host cannot parse (no `:bx/a`
  extension) is classified as a broken ref and the op is skipped, instead of
  the literal `"$ref:..."` string reaching the handler as a value. The flat
  wave had hidden this: every dependent op failed on its dependencies before
  the classifier could be reached.
- `memory migrate-scoped` puts the tag into the store query instead of
  enumerating a whole project and filtering in Clojure, and refuses a
  migration that resolves zero targets, naming the tag, the project and the
  query, where it used to report `{:migrated 0}` as success.
- The addon loader registers an init answer's `:metadata :extensions` only
  when it is a `{keyword fn}` map, and mirrors that on teardown. An addon
  that reported something else there (a language tier's set of file
  extensions) tripped the registry assert after its own side effects had
  landed, and the teardown then walked the value as map entries; the same
  assert was aborting the tool-registry refresh after a hot reload, leaving
  MCP verbs on pre-reload handlers. A non-map is now logged and skipped.

### Changed

- `io.github.hive-agi/hive-hot` resolves from Clojars (0.1.7) instead of a
  `:git/tag` coordinate. Same version; the last hive-agi library in `:deps`
  that was not an `:mvn/version`.
- The starter notes state what `hive-tmux` needs before it can mount (tmux,
  Python 3, libtmux on the interpreter libpython-clj binds) and why its pin is
  0.1.1.

## [1.0.0]

1.0.0 is not a feature release. It is the release where the seam stops moving,
and the work below is what had to be true first: the committed tree boots and
tests on a clean checkout, the shipped container binds every port it announces,
the host no longer calls its own deprecated vars, and the two libraries the
contract rests on (hive-spi, hive-addon) publish 1.0.0 promises of their own.

Two large refactors stay open on purpose, because neither changes the seam:
[MQ-ADOPT] (internal addon-loader cutover) and [DEVINCULATE-DATALOG] (moving
the datalog drivers behind ports). Shipping 1.0 says the contract is stable,
not that the roadmap is empty.

### Changed

- `io.github.hive-agi/hive-spi` 0.2.1 to **1.0.0** and
  `io.github.hive-agi/hive-addon` 0.3.12 to **1.0.0**. Both gained a CHANGELOG
  and a versioning statement saying what a major, minor and patch mean for an
  implementor; neither changed a contract to get there. This pin is the
  substance of hive-mcp's own promise, not a routine bump: a host cannot
  promise stability over ports that publish none.
- `clj-kondo` over `src`: 129 warnings to 67, 0 errors. Twenty-six files
  carried a require or a refer nothing used. `tools/registry.clj` is the
  opposite case and now states it: its twelve legacy consolidated requires are
  loaded for their registration side effect, excluded by name in an ns-level
  linter config rather than by switching the linter off, so a genuinely dead
  require there still reports.

### Removed

Deprecations the host itself still called, resolved per site rather than left
standing. A deprecation a host keeps calling never lands: callers feel no
pressure to move and the var cannot be removed without breaking the host.

- `hive-mcp.crystal.hooks/harvest-all`, `/harvest-session-progress`,
  `/harvest-completed-tasks`, `/harvest-git-commits` and `/crystallize-session`.
  These were backward-compat delegates from the harvest decomposition. Callers
  use `hive-mcp.crystal.harvest.collect/*` and
  `hive-mcp.crystal.synthesis/synthesize` directly, which is what the
  deprecation notices said to do. `crystal.hooks` now holds only event handlers
  and hook registration, as its own docstring claimed.
- `hive-mcp.knowledge-graph.connection.writer/drain-writer!` and its re-export
  on `connection`. It was a one-line alias for `flush-pending!`; the six call
  sites now call `flush-pending!`.
- `hive-mcp.agent.hive-agent-bridge` and
  `hive-mcp.agent.drone.backend.hive-agent`, deprecated since 0.16.0. The
  bridge dispatches through the `:ag/run` extension key, which no addon in the
  ecosystem registers any more (hive-agent contributes `:ag/context`,
  `:ag/tools`, `:ag/loop-factory`, `:ag/loop-backend`, `:ag/llm-router`), so
  the backend could only ever answer "hive-agent is not available on
  classpath". Nothing in `src` required either namespace: `ext-router` lists
  only `:sdk-drone` and `:agentic-loop`. Selecting `:hive-agent` now falls to
  the `resolve-backend` default, which names the registered backends.

### Added

- `dev/foss_compliance.clj`: measures every public hive-agi repository against
  the packaging, mount-contract, host-coupling, version, CI, licence, README
  and dependency checks. It enumerates the org from the GitHub API rather than
  from a curated list.
- `dev/addon_boot_probe.clj`: constructs every addon manifest on the classpath
  and asserts the result satisfies `IAddon`, reporting the cause when it does
  not.
- `CONTRIBUTING.md`, including the four rules an addon must follow to be
  mountable by any host.
- CI job `boot`: loads the server closure from the committed `deps.edn`, both
  bare core and starter overlay. The existing `deps` job runs `clojure -P`,
  which resolves a tree without ever compiling against it, and every
  workstation hides the difference behind a gitignored `local.deps.edn`. This
  job is the only check in the repo that runs without those overrides.
- `:coverage` alias (cloverage), composing with `:test-unit` so the measured
  suite is the CI suite. Scope it with `--ns-regex`: instrumenting all 428 unit
  namespaces in one JVM is a multi-gigabyte run. First measurement, the
  `hive-mcp.addons.*` slice: 70.15% forms, 79.97% lines.

### Fixed

- Every desktop launch (`-M:dev:nrepl`) died with `BindException: Address
  already in use` on port 7910 as soon as the embedded nREPL actually started
  (0b61a5e). `dev/user.clj` booted the system before `nrepl.cmdline` ran, so
  the `:hive/nrepl` component bound 7910 first and the alias's second nREPL
  had nothing left to bind. The `:nrepl` alias now runs
  `hive-mcp.server.core`, the container's main, and the embedded server is
  the only nREPL: it resolves refactor-nrepl beside CIDER when present and
  writes `.nrepl-port`. `bin/hive-mcp-foss` passes `HIVE_NREPL_PORT` through
  `HIVE_MCP_NREPL_PORT` instead of appending `--port`.
- The container built and then died on boot. `hive-mcp.events.registry`
  delegates to `hive.events.router/get-event`, `get-interceptors` and
  `append-interceptor!`, none of which existed in a published hive-events jar
  (0.5.8 and 0.5.9 ship a byte-identical `router.cljc` defining none of them).
  Fixed by publishing hive-events 0.5.10 and pinning it.
- The unit gate aborted at load on a clean checkout: the store-contract runners
  require `hive-test.memory.store-contract`, which no published hive-test
  carried. Fixed by publishing hive-test 0.3.19 and raising the three pins from
  0.3.15.
- The k8s-headless container booted clean and opened three of its five ports.
  A2A (7912) and WebSocket MCP (7920) were decided by a config store other
  than the one the system handed the component: Integrant merged the
  profile's `:enabled true`, printed it, and the start function then asked
  `config/get-service-value`, which defaults to false and has no `config.edn`
  to read in a container. Both statuses were derived from the request rather
  than the result, so neither could report it. nREPL (7910) died on a
  `NullPointerException` in `nrepl.server/default-handler`: CIDER lists its
  middleware by symbol, those namespaces are not loaded in the container, and
  one nil in the middleware vector loses the whole server. Ports now measured
  bound and the container reports healthy.
- `StdioBridge` and `NoopMcpBridge` declared `IAddon` while omitting
  `excluded-tools` and `hooks`. Both threw `AbstractMethodError`, which the
  host's `rescue` at the call sites turned into "this addon contributes
  nothing" with no error surfaced anywhere: a bridge addon's hooks were never
  registered and its tool exclusions never applied.
- Nine namespaces called `clojure.string/*` or `taoensso.timbre/*` fully
  qualified without requiring them, resolving only by load-order luck.
- `hive-mcp.tools.kanban.events/edit-fx` was defined twice, byte-identically.
- Namespaces defining `reset!` or `run!` now declare the `:refer-clojure
  :exclude`, so the shadowing is intentional in the source instead of a warning
  on every boot.
- `hive-mcp.addons.terminal` is now a re-export of `hive-addon.terminal`
  rather than the definition site of `ITerminalAddon`. Defining a companion
  protocol in the host left vessel addons with no contract to depend on, so
  they had to reify a host namespace to implement it. Historical qualified
  names still resolve.

## [0.22.0] - 2026-09-01

### Added

- FOSS starter pack: `starter.deps.edn`, merged over `deps.edn` by
  `bin/hive-mcp-foss` (`HIVE_STARTER=0` opts out). `deps.edn` itself stays free
  of backend coordinates.
- Addons can be injected after boot, and a late contribution reaches the
  advertised tool surface without a restart.
- The catchup bundle is cached across sessions, with invalidation driven by
  write events.
- Shared test fixtures ship in the jar so consumers can load them.
- Declared addon config is hydrated at start time, and `:runtime/ports` is
  injected at `init-addon!` rather than only at manifest discovery.
- Per-call `timeout_ms` on the Emacs-backed git tools.

### Fixed

- A knowledge-graph cluster is defined by live member count, not by a live
  ratio.
- `get-entries-projected` receives the projection map it actually reads.
- Memory supertool subdomain schema params are folded in correctly.
- The pass secret store is resolved the way `pass` itself finds it.

### Changed

- The Docker image runs the server from source; there is no uber task.

[Unreleased]: https://github.com/hive-agi/hive-mcp/compare/v1.1.2...HEAD
[1.1.2]: https://github.com/hive-agi/hive-mcp/compare/v1.1.1...v1.1.2
[1.1.1]: https://github.com/hive-agi/hive-mcp/compare/v1.1.0...v1.1.1
[1.1.0]: https://github.com/hive-agi/hive-mcp/compare/v1.0.0...v1.1.0
[1.0.0]: https://github.com/hive-agi/hive-mcp/compare/v0.22.0...v1.0.0
[0.22.0]: https://github.com/hive-agi/hive-mcp/compare/v0.21.1...v0.22.0
