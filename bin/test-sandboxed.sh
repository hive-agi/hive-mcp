#!/usr/bin/env bash
# ============================================================================
# bin/test-sandboxed.sh — run the hive-mcp test suite in a FULLY ISOLATED JVM
# ----------------------------------------------------------------------------
# Cold `clojure -M:test` on the live-server host has killed the running
# production hive-mcp server TWICE (2026-06-29). Root cause: Clojure namespace
# load + un-fixtured test bodies boot real services against SHARED stores/ports:
#   Killer #1  konserve(0.9.340) file-lock contention on the shared datahike
#              KG store (~/.local/share/hive-mcp/datahike) => live writer dies.
#   Killer #2  a second file store / service booted against a live resource
#              (the CWD-relative swarm datahike store data/swarm/datahike, or
#               nrepl 7910 / nats / milvus / qdrant).
#
# This wrapper runs the EXISTING runner (:test => cognitect.test-runner) inside
# a throwaway sandbox where HOME + every XDG root + the JVM's user.home + the
# config.edn + every store path resolve INTO a mktemp -d dir, and every live
# service is disabled or redirected to a closed loopback port. The live server,
# its stores, and real infra are never touched.
#
# Usage:
#   bin/test-sandboxed.sh                                  # whole suite (sandboxed)
#   bin/test-sandboxed.sh --focus hive-mcp.knowledge-graph.edges-test
#   bin/test-sandboxed.sh -n hive-mcp.knowledge-graph.edges-test   # native flag
#   bin/test-sandboxed.sh -r 'knowledge-graph.*'          # namespace regex
#   bin/test-sandboxed.sh --keep-sandbox --focus <ns>     # don't delete sandbox
#   bin/test-sandboxed.sh --swarm                          # the test-swarm/ suites
#   bin/test-sandboxed.sh --swarm --focus hive-mcp.swarm.sync-test
#   bin/test-sandboxed.sh --help
#
# --swarm runs the swarm-coupled suites under test-swarm/ (:test:test-swarm).
# They need the swarm addon (hive-agent, hive-datascript), which the committed
# deps.edn never names, so --swarm reads it from the untracked local.deps.edn
# and refuses to run without that file. Without --swarm the classpath is the
# public one and only test/ is selected.
#
# Any arg other than --focus/--keep-sandbox/--swarm/--help is passed THROUGH verbatim to
# cognitect.test-runner (-n/--namespace, -r/--namespace-regex, -v/--var,
# -i/--include, -e/--exclude, -d/--dir ...). --focus <ns> is sugar for -n <ns>.
# A -n/-r selector REPLACES the whole-suite regex; it no longer adds to it.
#
# Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
# SPDX-License-Identifier: LicenseRef-MITNC-1.1
# ============================================================================
set -euo pipefail

SCRIPT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
PROJECT_DIR="$(cd "$SCRIPT_DIR/.." && pwd)"
TEMPLATE="$PROJECT_DIR/dev/test-sandbox.config.edn"

die() { echo "test-sandboxed: FATAL: $*" >&2; exit 2; }

usage() { sed -n '2,40p' "${BASH_SOURCE[0]}" | sed 's/^# \{0,1\}//'; exit 0; }

# ── Capture the REAL environment BEFORE we clobber it ───────────────────────
REAL_HOME="${HOME:?HOME must be set}"
REAL_XDG_RUNTIME_DIR="${XDG_RUNTIME_DIR:-/run/user/$(id -u)}"   # reaches the user manager
REAL_KG_STORE="$REAL_HOME/.local/share/hive-mcp/datahike"   # the live KG store
TMPROOT="${TMPDIR:-/tmp}"; TMPROOT="${TMPROOT%/}"

[[ -f "$TEMPLATE" ]] || die "missing sandbox config template: $TEMPLATE"
command -v clojure >/dev/null 2>&1 || die "clojure CLI not found on PATH"

# ── Argument parsing: --focus => -n, else pass through ──────────────────────
KEEP_SANDBOX=0
SELECTS_NS=0
SWARM=0
RUNNER_ARGS=()
while [[ $# -gt 0 ]]; do
  case "$1" in
    --help|-h)      usage ;;
    --keep-sandbox) KEEP_SANDBOX=1; shift ;;
    --swarm)        SWARM=1; shift ;;
    --focus)        SELECTS_NS=1; RUNNER_ARGS+=("-n" "${2:?--focus requires a namespace}"); shift 2 ;;
    --focus=*)      SELECTS_NS=1; RUNNER_ARGS+=("-n" "${1#*=}"); shift ;;
    -n|--namespace|-r|--namespace-regex)
                    SELECTS_NS=1; RUNNER_ARGS+=("$1" "${2:?$1 requires a value}"); shift 2 ;;
    --namespace=*|--namespace-regex=*)
                    SELECTS_NS=1; RUNNER_ARGS+=("$1"); shift ;;
    *)              RUNNER_ARGS+=("$1"); shift ;;
  esac
done

# The CLI APPENDS these args after the :test alias's :main-opts, and the
# runner UNIONS namespace selectors, so a bare `-n x` still ran the alias's
# whole-suite `-r`. A namespace selector therefore swaps in an alias whose
# :main-opts carry no -r (the last alias's :main-opts win).
#
# --swarm composes :test-swarm (its path, and -d test-swarm) and takes the addon
# from local.deps.edn. The CLI reads ONE -Sdeps map, so when a selector also
# needs the :sbx-focus alias the two are merged as EDN (bb), never as text: a
# local.deps.edn that already has :aliases would otherwise get a duplicate key.
ALIASES=":test"
FOCUS_ALIAS='{:main-opts ["-m" "cognitect.test-runner"]}'
SDEPS_EDN=""
if [[ "$SWARM" -eq 1 ]]; then
  # local.deps.edn is untracked, so a git worktree usually has none; fall back to
  # the MAIN checkout's copy (git-common-dir's parent). Its relative :local/root
  # coords ("../sibling") are written against the main checkout, and from a
  # worktree they would resolve to <worktrees>/<sibling> and fail at "Error
  # building classpath" with zero tests run. So every relative root is made
  # absolute against the first base where it exists (the main checkout, then this
  # checkout; never a sibling of a worktree, which may be another session's
  # checkout), and a root that exists under neither is refused here, by name.
  MAIN_DIR="$PROJECT_DIR"
  COMMON_DIR="$(git -C "$PROJECT_DIR" rev-parse --path-format=absolute --git-common-dir 2>/dev/null || true)"
  [[ -n "$COMMON_DIR" ]] && MAIN_DIR="$(dirname "$COMMON_DIR")"
  LOCAL_DEPS="$PROJECT_DIR/local.deps.edn"
  [[ -f "$LOCAL_DEPS" ]] || LOCAL_DEPS="$MAIN_DIR/local.deps.edn"
  [[ -f "$LOCAL_DEPS" ]] || die "--swarm needs $PROJECT_DIR/local.deps.edn (or $MAIN_DIR/local.deps.edn) to supply the swarm addon (hive-agent, hive-datascript)"
  command -v bb >/dev/null 2>&1 || die "--swarm needs bb to resolve the :local/root coords of $LOCAL_DEPS"
  ALIASES=":test:test-swarm"
  FOCUS_ALIAS='{:main-opts ["-m" "cognitect.test-runner" "-d" "test-swarm"]}'
  SDEPS_EDN="$(bb -e '
(let [[f & bases] *command-line-args*
      missing (atom [])
      fix (fn [root]
            (let [p (java.io.File. root)]
              (if (.isAbsolute p)
                root
                (if-let [hit (some (fn [b] (let [c (.getCanonicalFile (java.io.File. b root))]
                                             (when (.exists c) (str c))))
                                   bases)]
                  hit
                  (do (swap! missing conj root) root)))))
      walk (fn walk [x]
             (cond (map? x) (into {} (map (fn [[k v]]
                                            [k (if (and (= k :local/root) (string? v)) (fix v) (walk v))]))
                                  x)
                   (vector? x) (mapv walk x)
                   :else x))
      out (walk (clojure.edn/read-string (slurp f)))]
  (if (seq @missing)
    (do (binding [*out* *err*]
          (println "test-sandboxed: FATAL:" f "names :local/root dirs that exist under none of" (vec bases) ":" @missing))
        (System/exit 2))
    (prn out)))' "$LOCAL_DEPS" "$MAIN_DIR" "$PROJECT_DIR")" || exit 2
fi
if [[ "$SELECTS_NS" -eq 1 ]]; then
  ALIASES="$ALIASES:sbx-focus"
  if [[ -n "$SDEPS_EDN" ]]; then
    SDEPS_EDN="$(bb -e '(let [[d a] *command-line-args*] (prn (assoc-in (clojure.edn/read-string d) [:aliases :sbx-focus] (clojure.edn/read-string a))))' "$SDEPS_EDN" "$FOCUS_ALIAS")"
  else
    SDEPS_EDN="{:aliases {:sbx-focus $FOCUS_ALIAS}}"
  fi
fi
SDEPS=()
[[ -n "$SDEPS_EDN" ]] && SDEPS=(-Sdeps "$SDEPS_EDN")

# A -n namespace that lives in the OTHER tree is not an error to the runner: it
# scans only its own -d dir, finds nothing, runs zero tests and exits 0. That
# green is a lie, so refuse it here and say which spelling reaches the suite.
TREE="test"; OTHER="test-swarm"; OTHER_HINT="add --swarm"
if [[ "$SWARM" -eq 1 ]]; then TREE="test-swarm"; OTHER="test"; OTHER_HINT="drop --swarm"; fi
ns_file_in() {  # ns_file_in <namespace> <tree>
  local rel="${1//./\/}"; rel="${rel//-/_}"
  [[ -f "$PROJECT_DIR/$2/$rel.clj" || -f "$PROJECT_DIR/$2/$rel.cljc" ]]
}
for ((i = 0; i < ${#RUNNER_ARGS[@]}; i++)); do
  case "${RUNNER_ARGS[i]}" in
    -n|--namespace) NS="${RUNNER_ARGS[i+1]:-}" ;;
    --namespace=*)  NS="${RUNNER_ARGS[i]#*=}" ;;
    *)              NS="" ;;
  esac
  if [[ -n "$NS" ]] && ! ns_file_in "$NS" "$TREE" && ns_file_in "$NS" "$OTHER"; then
    die "$NS lives under $OTHER/, which this run does not scan; $OTHER_HINT"
  fi
done

# ── Create the sandbox root (the ONLY path this script ever deletes) ────────
SBX="$(mktemp -d "$TMPROOT/hive-mcp-test-sbx.XXXXXXXX")"

# ── Guardrails: prove the sandbox is a throwaway temp dir, not a real path ──
[[ -n "$SBX" && -d "$SBX" ]]                 || die "sandbox root not created"
[[ "$SBX" == "$TMPROOT/hive-mcp-test-sbx."* ]] || die "sandbox root has an unexpected path: $SBX"
[[ "$SBX" != "$REAL_HOME" ]]                 || die "sandbox root == real HOME ($REAL_HOME)"
[[ "$SBX" != "$PROJECT_DIR" ]]               || die "sandbox root == project dir"

# ── Cleanup: delete ONLY our mktemp dir, never a real path (NOTE: no exec) ──
# shellcheck disable=SC2317,SC2329  # reached via `trap`, not inline; SC can't see it
cleanup() {
  if [[ "$KEEP_SANDBOX" -eq 0 && -n "${SBX:-}" && -d "$SBX" \
        && "$SBX" == "$TMPROOT/hive-mcp-test-sbx."* && "$SBX" != "$REAL_HOME" ]]; then
    rm -rf "$SBX"
  else
    echo "test-sandboxed: kept sandbox at $SBX" >&2
  fi
}
trap cleanup EXIT INT TERM

# ── Build the sandbox filesystem tree ───────────────────────────────────────
mkdir -p "$SBX/.config/hive-mcp" "$SBX/.local/share" "$SBX/.cache" "$SBX/run" "$SBX/state" "$SBX/tmp"
chmod 700 "$SBX/run"   # XDG_RUNTIME_DIR must be 0700

# Share the user's IMMUTABLE dependency caches (jars/git deps/tools) so HOME=$SBX
# does NOT trigger a full re-download. These are read-only caches, NOT app state:
# app state (config.edn, KG/swarm stores, carto sentinel) lives under .config /
# .local/share / .state which are REAL sandbox dirs, never symlinked out.
for c in .m2 .gitlibs .clojure; do
  if [[ -e "$REAL_HOME/$c" && ! -e "$SBX/$c" ]]; then
    ln -s "$REAL_HOME/$c" "$SBX/$c"
  fi
done

# ── Render the sandbox config from the auditable template ───────────────────
SBX_CONFIG="$SBX/.config/hive-mcp/config.edn"
sed "s#__SANDBOX__#$SBX#g" "$TEMPLATE" > "$SBX_CONFIG"
chmod 600 "$SBX_CONFIG"

# ── Environment isolation ───────────────────────────────────────────────────
# HOME + XDG => sandbox (redirects any HOME/XDG-relative lookup + child procs).
export HOME="$SBX"
export XDG_CONFIG_HOME="$SBX/.config"
export XDG_DATA_HOME="$SBX/.local/share"
export XDG_CACHE_HOME="$SBX/.cache"
export XDG_RUNTIME_DIR="$SBX/run"
# Keep the Clojure toolchain pointed at the REAL caches (fast, no re-resolve).
export GITLIBS="$REAL_HOME/.gitlibs"
export CLJ_CONFIG="$REAL_HOME/.clojure"
# KG store overrides (belt-and-suspenders on top of the config + JVM prop).
export HIVE_KG_DB_PATH="$SBX/state/kg-datahike"   # if datahike ever opens: sandbox
export HIVE_KG_DH_BACKEND="memory"                # if datahike ever opens: no file lock
export HIVE_KG_BACKEND="datascript"               # env-level backend hint
export HIVE_PROFILE="test-sandbox"                # in case a boot path reads it

# ── Refuse to run if the KG path could resolve to the LIVE store ────────────
[[ "$HIVE_KG_DB_PATH" != "$REAL_KG_STORE" ]] || die "HIVE_KG_DB_PATH resolves to the LIVE store"
[[ "$HIVE_KG_DB_PATH" == "$SBX/"* ]]         || die "HIVE_KG_DB_PATH is not inside the sandbox"
[[ "$HOME" != "$REAL_HOME" ]]                || die "HOME failed to redirect off the real home"

# ── JVM options: user.home redirect + KG datascript + heap cap ──────────────
# -Duser.home is the LOAD-BEARING redirect: hive-mcp.config.io/config-path and
# knowledge-graph.store.datahike-config both build paths from
# (System/getProperty "user.home"), which -D overrides regardless of HOME env.
JVM_OPTS=(
  -J-Duser.home="$SBX"
  -J-Djava.io.tmpdir="$SBX/tmp"         # redirect Files/createTempDirectory (swarm tests) into the sandbox, not real /tmp
  -J-Dhive.kg.backend=datascript        # top-priority backend force (see connection/detect-backend)
  -J-Xmx2g                              # heap cap: datascript unit tests need little
  -J-XX:+ExitOnOutOfMemoryError         # a runaway test dies fast, never thrashes the box
)

# ── Audit: echo the resolved isolation env ──────────────────────────────────
cat >&2 <<AUDIT
test-sandboxed: ISOLATION ENV -------------------------------------------------
  sandbox root      : $SBX
  HOME              : $HOME        (real was: $REAL_HOME)
  XDG_CONFIG_HOME   : $XDG_CONFIG_HOME
  XDG_DATA_HOME     : $XDG_DATA_HOME
  XDG_CACHE_HOME    : $XDG_CACHE_HOME
  XDG_RUNTIME_DIR   : $XDG_RUNTIME_DIR
  config.edn        : $SBX_CONFIG   (real ~/.config/hive-mcp/config.edn untouched)
  user.home (JVM)   : $SBX   (via -Duser.home)
  KG backend        : datascript (-Dhive.kg.backend + HIVE_KG_BACKEND)
  HIVE_KG_DB_PATH   : $HIVE_KG_DB_PATH
  HIVE_KG_DH_BACKEND: $HIVE_KG_DH_BACKEND
  GITLIBS (shared)  : $GITLIBS
  CLJ_CONFIG(shared): $CLJ_CONFIG
  live store guard  : NOT $REAL_KG_STORE
  runner            : clojure -M$ALIASES  (cognitect.test-runner)
  classpath         : $([[ "$SWARM" -eq 1 ]] && echo "deps.edn + local.deps.edn (swarm addon)" || echo "deps.edn only (public)")
  runner args       : ${RUNNER_ARGS[*]:-<none: whole suite>}
-------------------------------------------------------------------------------
AUDIT

# ── OOM standing: the test JVM dies before the server ──────────────────────
# Kernel OOM killer: raise this shell's oom_score_adj (inherited by the JVM)
# so it takes a runaway test JVM before hive-mcp. Raising needs no privilege.
# HIVE_TEST_OOM_SCORE_ADJ=0 restores the default.
# systemd-oomd: a suite started from inside hive-mcp (its bash tool, a
# headless ling) would otherwise sit in the server's ManagedOOMPreference=avoid
# scope, shielded, and oomd would at last kill that whole scope, server
# included. So the JVM moves into its OWN user scope, a sibling of the
# server's, with ManagedOOMPreference=none (HIVE_TEST_OOMD_PREFERENCE;
# avoid|omit|none, "off" = stay in the caller's cgroup). When the scope cannot
# be had the JVM runs bare, as before. See bin/oom-policy.sh.
# shellcheck source=bin/oom-policy.sh
source "$SCRIPT_DIR/oom-policy.sh"
oom_adj_set "${HIVE_TEST_OOM_SCORE_ADJ:-800}"
TEST_OOMD_PREF="${HIVE_TEST_OOMD_PREFERENCE:-none}"
export OOM_BUS_XDG_RUNTIME_DIR="$REAL_XDG_RUNTIME_DIR"   # XDG_RUNTIME_DIR now points into the sandbox

# ── Run (NOT exec — so the EXIT trap fires and the sandbox is cleaned up) ────
cd "$PROJECT_DIR"
TEST_CMD=(clojure "${JVM_OPTS[@]}" ${SDEPS[@]+"${SDEPS[@]}"} "-M$ALIASES" ${RUNNER_ARGS[@]+"${RUNNER_ARGS[@]}"})
set +e
if [[ "$TEST_OOMD_PREF" == "off" ]]; then
  "${TEST_CMD[@]}"
else
  oom_run_scoped hive-mcp-test "$TEST_OOMD_PREF" "${TEST_CMD[@]}"
fi
rc=$?
set -e
echo "test-sandboxed: runner exited rc=$rc" >&2
exit "$rc"
