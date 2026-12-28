#!/usr/bin/env bash
# bin/deps-download.sh — `clojure -P` that waits out a Maven repository
# refusing for load (HTTP 429 or 5xx).
#
#   bin/deps-download.sh -M:mcp        # runs clojure -P -M:mcp
#
# The resolver inside the CLI already retries a 429 for about 30s; CI was
# refused for longer than that. This makes 4 attempts, with pauses of 30, 60
# and 120 seconds. Artifacts already fetched stay in ~/.m2, so each attempt
# asks for less. Any other failure, a missing artifact first of all, ends at
# once with the CLI's own output and exit code.
set -uo pipefail

pauses=(30 60 120)
attempts=$((${#pauses[@]} + 1))
log="$(mktemp)"; trap 'rm -f "$log"' EXIT

for ((try = 1; ; try++)); do
  clojure -P "$@" 2>&1 | tee "$log"
  rc=${PIPESTATUS[0]}
  [ "$rc" -ne 0 ] || exit 0

  # The CLI words a refusal "status code: 429" or "HTTP 429 for <url>".
  refusal="$(grep -E 'status code: (429|5[0-9]{2})|HTTP (429|5[0-9]{2}) for ' "$log" | tail -1)"
  if [ -z "$refusal" ] || grep -q 'Could not find artifact' "$log"; then
    exit "$rc"
  fi

  [[ "$refusal" =~ (status\ code:|HTTP)\ ([0-9]{3}) ]]
  code="${BASH_REMATCH[2]}"
  who="The Maven repository"
  [[ "$refusal" != *repo1.maven.org* ]] || who="Maven Central"

  if ((try == attempts)); then
    echo "$who refused with $code" >&2
    exit "$rc"
  fi
  pause="${pauses[try - 1]}"
  echo "$who refused with $code; attempt $((try + 1)) of $attempts in ${pause}s" >&2
  sleep "$pause"
done
