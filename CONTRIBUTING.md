# Contributing to hive-mcp

## Getting a working checkout

```bash
git clone https://github.com/hive-agi/hive-mcp.git && cd hive-mcp
clojure -P -M:test-unit          # pre-fetch dependencies
clojure -M:test-unit             # the suite CI gates on
```

On a machine that also runs a hive-mcp server, start test JVMs through
`bin/clj-test` (same arguments as `clojure`, e.g. `bin/clj-test -M:test-unit`)
or `bin/test-sandboxed.sh`. Both raise the JVM's `oom_score_adj` to 800 and give
it its own systemd scope, so if the host runs out of memory the test JVM is
killed and the server is not. A plain `clojure -M:test*` runs at the caller's
adj (usually 0, the same as the server). No deps.edn alias can change that.
`bb test` goes through `bin/clj-test`.

`bin/hive-mcp-foss` boots the host with the FOSS starter pack merged
(see [`starter.deps.edn`](starter.deps.edn)). `HIVE_STARTER=0` boots the bare
core instead.

Personal or unpublished dependency overrides belong in an untracked
`local.deps.edn`, never in `deps.edn`. The committed `deps.edn` must resolve
from a fresh clone with nothing else on the machine.

### Running one namespace instead of the whole suite

Run one namespace when you are working on one, instead of the full unit tier:

```bash
bin/clj-test -M:test-unit -n hive-mcp.batch-test
```

`-n` names a namespace (repeat it to run several), `-v` names a single test
(`hive-mcp.batch-test/run-operations-happy-path`), and `-r` takes a regex over
namespace names. Any of them replaces the default set of namespaces, so the run
is just what you named — not the whole suite. With none of them,
`clojure -M:test-unit` runs the same suite CI runs.

The runner loads every namespace it selects before it filters, so keep the
selection narrow: `-n one-test` loads only `one-test`. `:test-focus` is an
older spelling of the same focused run and still works
(`-M:test-unit:test-focus -n ...`), but it is no longer needed.

### Running one-off scripts

Use `clojure -M -e '(load-file "dev/your_script.clj")'`.

Do **not** use `-M:dev` for a one-shot. Clojure loads `user.clj` automatically
and `dev/user.clj` auto-starts the Integrant system, which binds ports a
running server already holds.

## Checks before you open a PR

```bash
clj-kondo --lint src test test-swarm --config-dir .clj-kondo --fail-level error
clojure -M:test-unit
bb dev/foss_compliance.clj hive-mcp        # packaging, versions, licence, deps
```

`test/` is the addon-free tree: it loads and runs green from the committed
`deps.edn` alone, without the swarm addon. Suites that exercise the addon
(hive-agent, hive-datascript) live in `test-swarm/`. The `:test-swarm` alias
pins the released addon:

```bash
clojure -M:test:test-swarm
```

To run it against a local checkout of the addon, put your overlay in front:
`clj -Sdeps "$(cat local.deps.edn)" -M:test:test-swarm`.

The suites write a swarm ledger and a signing key below the home directory. On
a machine that also runs a Hive, give the run a home of its own: set
`XDG_STATE_HOME` to an empty directory and put `-J-Duser.home=<that directory>`
before the aliases.

A new test that needs a swarm store or a live ling belongs in `test-swarm/`.
The runner requires every namespace its `-r` regex selects before any
var-level filter (`-e :integration`) runs, and it does not catch a throwing
fixture. So one namespace under `test/` that cannot load without the addon, or
whose fixture reaches the swarm, aborts the whole CI run instead of failing
one suite. A suite that passes on both classpaths stays in `test/`: check by
running it addon-free before moving it.

## Writing an addon

hive-mcp gains capabilities by mounting addons (`IAddon`). An addon is an
ordinary library that any host can load. Four rules make that true, and each
one is checked by `dev/foss_compliance.clj`:

1. **Depend on the contract, never on the host.** Implement
   `hive-addon.protocol/IAddon` from `io.github.hive-agi/hive-addon`. Never
   `:require` a `hive-mcp.*` namespace and never name one in a `reify`.

   `reify` resolves its protocol symbol at compile time, so reifying a host
   namespace makes your namespace unloadable unless the host happens to have
   loaded it already. A guard like `(when (try-resolve 'hive-mcp.../IAddon) ...)`
   does not help: the compile has already failed by the time it could run.

   Reaching a host service at runtime is fine, and is the intended seam:
   quote the symbol and hand it to `requiring-resolve`, then degrade with a
   logged reason when it does not resolve.

2. **Ship the manifest.** The host discovers addons only through
   `META-INF/hive-addons/<name>.edn` on the classpath. Put it under
   `resources/`, and list every real root in `version.edn`:

   ```clojure
   :src-dirs ["src" "resources"]
   ```

   `hive-build` compiles source roots and copies resource roots verbatim. A
   root you do not declare is not in the jar, and an addon whose manifest is
   not in the jar is invisible to every consumer, silently.

3. **The constructor returns an IAddon.** `:addon/init-fn` must be a
   `(config -> IAddon)` with no side effects: no registration, no
   `initialize!` call. The host drives the lifecycle.

4. **A leaf addon mounts into its host addon, not into hive-mcp.** If your
   addon extends another addon's capability, declare it there. hive-mcp never
   names a leaf.

Prove it the way CI does, with the addon on the classpath and hive-mcp absent:

```bash
clojure -M -e '(load-file "dev/addon_boot_probe.clj")(addon-boot-probe/-main)'
```

Every discovered manifest should report `active`.

## Commits

Conventional Commits (`feat:`, `fix:`, `docs:`, `test:`, `build:`, `chore:`).
The subject says what changed; the body says why it was wrong before.

Stage explicit paths. Never `git add -A`: other sessions may hold unrelated
work in the same checkout.

Do not add AI attribution trailers.

## Releases

`VERSION`, the newest git tag and the latest Clojars release must agree.
`release.yml` bumps the patch, tags, and deploys on a push to `main` that
touches the library; it must run the suite before it deploys.
