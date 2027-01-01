#!/usr/bin/env bash
# ============================================================================
# bin/test-count-floor.sh — judge a cognitect.test-runner log by its COUNT
# ----------------------------------------------------------------------------
# cognitect.test-runner exits 1 both for ordinary test failures and for a
# namespace that fails to LOAD. A load abort can drop dozens of namespaces
# from the run while the printed summary still looks like a normal result, so
# the exit code alone cannot tell "N tests ran, some red" from "most of the
# suite never ran" (kanban 20260729123146-335b876e, principle
# 20260712010941-19acb93b: check the test COUNT, not the exit code).
#
# This script reads a saved runner log and the runner's exit code and decides:
#
#   exit 0  the summary line is present, failures+errors are 0, and the run
#           met the committed floor of tests and assertions
#   exit 2  LOAD ABORT: a compile/load error is in the log, or there is no
#           "Ran N tests" summary at all
#   exit 3  COUNT BELOW FLOOR: fewer tests or assertions than committed
#   exit 1  ordinary test failures/errors (or the runner exited non-zero
#           with a clean summary)
#
# A green runner exit with 0 tests, or with a shrunken suite, is therefore
# impossible to report as success.
#
# Usage:
#   clojure -M:test-unit 2>&1 | tee test.log; rc=${PIPESTATUS[0]}
#   bin/test-count-floor.sh test.log "$rc"
#
# The floor lives in the two shell vars below on purpose: raising it is a
# one-line reviewed change. Raise it when the suite grows;
# lowering it needs a reason in the commit message.
# ============================================================================
set -euo pipefail

# Floor measured on GitHub Actions CI run 39700157964 (staging 8bddcfe7,
# 2026-10-22): "Ran 13805 tests containing 53607 assertions." The floor sits
# slightly below that so deleting a handful of dead tests does not need a
# floor change, while losing a whole namespace chunk does trip it.
MIN_TESTS="${MIN_TESTS:-13000}"
MIN_ASSERTIONS="${MIN_ASSERTIONS:-50000}"

log="${1:?usage: test-count-floor.sh <runner-log> [runner-exit-code]}"
rc="${2:-0}"

[ -r "$log" ] || { echo "test-count-floor: cannot read $log" >&2; exit 2; }

# A namespace that does not compile is reported by the runner as an
# exception from load/require before (or instead of) the summary. A line the
# code under test logged at INFO or below is not such a report: a soft lookup
# of an optional library logs "Could not locate ..." and carries on.
logged='^[0-9]{4}-[0-9]{2}-[0-9]{2}T[^ ]+ [^ ]+ (TRACE|DEBUG|INFO) \['
aborts="$(grep -Env "$logged" "$log" \
  | grep -E 'Syntax error (compiling|macroexpanding)|CompilerException|Could not locate .* on classpath|Execution error .* at clojure\.lang\.Compiler' \
  || true)"
if [ -n "$aborts" ]; then
  echo "test-count-floor: LOAD ABORT — a namespace failed to compile or load:" >&2
  sed -n '1,10p' <<<"$aborts" >&2
  exit 2
fi

summary="$(grep -E '^Ran [0-9]+ tests containing [0-9]+ assertions\.' "$log" | tail -1 || true)"
if [ -z "$summary" ]; then
  echo "test-count-floor: LOAD ABORT — no 'Ran N tests containing M assertions.' line (runner exit $rc)" >&2
  exit 2
fi

tests="$(echo "$summary" | awk '{print $2}')"
assertions="$(echo "$summary" | awk '{print $5}')"
result="$(grep -E '^[0-9]+ failures, [0-9]+ errors\.' "$log" | tail -1 || true)"
failures="$(echo "$result" | awk '{print $1}')"
errors="$(echo "$result" | awk '{print $3}')"

echo "test-count-floor: ran $tests tests / $assertions assertions (floor $MIN_TESTS / $MIN_ASSERTIONS); ${failures:-?} failures, ${errors:-?} errors; runner exit $rc"

# A run that asserted nothing is never green, whatever floor the env sets.
if [ "$tests" -le 0 ] || [ "$assertions" -le 0 ]; then
  echo "test-count-floor: EMPTY RUN — the runner ran no tests or no assertions" >&2
  exit 3
fi

if [ "$tests" -lt "$MIN_TESTS" ] || [ "$assertions" -lt "$MIN_ASSERTIONS" ]; then
  echo "test-count-floor: COUNT BELOW FLOOR — part of the suite did not run" >&2
  exit 3
fi

if [ "${failures:-1}" != "0" ] || [ "${errors:-1}" != "0" ] || [ "$rc" != "0" ]; then
  exit 1
fi

exit 0
