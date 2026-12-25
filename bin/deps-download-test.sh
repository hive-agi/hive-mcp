#!/usr/bin/env bash
# bin/deps-download-test.sh — proves bin/deps-download.sh with a stub
# `clojure` and a stub `sleep` on PATH: no JVM, no network, no waiting.
#
#   bin/deps-download-test.sh      # one line per case, exits 1 on failure
set -uo pipefail
SCRIPT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
tmp="$(mktemp -d)"; trap 'rm -rf "$tmp"' EXIT
mkdir "$tmp/bin"

# Call N of the stub answers like the Nth word of $ANSWERS (the last word
# repeats): "ok" succeeds, anything else prints $tmp/<word> and exits 1.
cat > "$tmp/bin/clojure" <<'STUB'
#!/usr/bin/env bash
printf '<%s>' "$@" >> "$STUB_DIR/calls"; echo >> "$STUB_DIR/calls"
read -ra answers <<< "$ANSWERS"
n=$(wc -l < "$STUB_DIR/calls")
[ "$n" -le "${#answers[@]}" ] || n=${#answers[@]}
answer="${answers[n-1]}"
[ "$answer" = ok ] && exit 0
cat "$STUB_DIR/$answer" >&2
exit 1
STUB
cat > "$tmp/bin/sleep" <<'STUB'
#!/usr/bin/env bash
echo "$1" >> "$STUB_DIR/sleeps"
STUB
chmod +x "$tmp/bin/clojure" "$tmp/bin/sleep"

# The words of the CLI. 429 is from CI job 158241168021.
smile=com.fasterxml.jackson.dataformat:jackson-dataformat-smile
transfer() { # transfer <code> <reason> <repo> <url>
  echo "Error building classpath. Failed to read artifact descriptor for $smile:jar:2.21.1"
  echo "Caused by: org.eclipse.aether.transfer.ArtifactTransferException: Could not transfer artifact $smile:pom:2.21.1 from/to $3 ($4): status code: $1, reason phrase: $2 ($1)"
}
central=https://repo1.maven.org/maven2/
transfer 429 "Too Many Requests" central "$central"                > "$tmp/429"
transfer 503 "Service Unavailable" central "$central"              > "$tmp/503"
transfer 403 "Forbidden" central "$central"                        > "$tmp/403"
transfer 429 "Too Many Requests" clojars https://repo.clojars.org/ > "$tmp/clojars429"
echo "Error building classpath. HTTP 429 for ${central}org/clojure/clojure/1.12.5/clojure-1.12.5.pom" > "$tmp/http429"
echo "Error building classpath. Could not find artifact io.github.hive-agi:hive-nope:jar:9.9.9 in central ($central)" > "$tmp/missing"
cat "$tmp/429" "$tmp/missing" > "$tmp/missing+429"
echo 'Error building classpath. Could not find artifact io.github.hive-agi:hive-nope:jar:4.2.429 in central' > "$tmp/missing-v429"

pass=0; fail=0
# case_ <name> <answers> <want-exit> <want-calls> <want-sleeps> <want-last-line>
case_() {
  local name="$1" got out
  rm -f "$tmp/calls" "$tmp/sleeps"; touch "$tmp/calls" "$tmp/sleeps"
  out="$(STUB_DIR="$tmp" ANSWERS="$2" PATH="$tmp/bin:$PATH" \
         "$SCRIPT_DIR/deps-download.sh" -Sdeps '{:deps {a/b {}}}' -M:mcp 2>&1)"
  got="exit $? calls $(wc -l < "$tmp/calls") sleeps $(paste -sd, "$tmp/sleeps") last $(tail -1 <<< "$out")"
  local want="exit $3 calls $4 sleeps $5 last $6"
  if [[ "$got" == "$want" ]]; then pass=$((pass + 1)); echo "ok   $name"
  else fail=$((fail + 1)); printf 'FAIL %s\n  want %s\n  got  %s\n' "$name" "$want" "$got"; fi
}

case_ "no refusal: one call"             ok            0 1 ""        ""
case_ "429 once ends green"              "429 ok"      0 2 30        "Maven Central refused with 429; attempt 2 of 4 in 30s"
case_ "429 three times ends green"       "429 429 429 ok" 0 4 30,60,120 "Maven Central refused with 429; attempt 4 of 4 in 120s"
case_ "429 every time ends red"          429           1 4 30,60,120 "Maven Central refused with 429"
case_ "other wording of 429"             http429       1 4 30,60,120 "Maven Central refused with 429"
case_ "503 every time ends red"          503           1 4 30,60,120 "Maven Central refused with 503"
case_ "Clojars is not called Central"    clojars429    1 4 30,60,120 "The Maven repository refused with 429"
case_ "missing artifact: red at once"    missing       1 1 "" "$(cat "$tmp/missing")"
case_ "missing beside a 429: red at once" missing+429  1 1 "" "$(cat "$tmp/missing")"
case_ "429 in a version is no refusal"   missing-v429  1 1 "" "$(cat "$tmp/missing-v429")"
case_ "403 is no refusal for load"       403           1 1 "" "$(tail -1 "$tmp/403")"
case_ "429, then missing: red on that try" "429 missing" 1 2 30 "$(cat "$tmp/missing")"

if [[ "$(sort -u "$tmp/calls")" == '<-P><-Sdeps><{:deps {a/b {}}}><-M:mcp>' ]]; then
  pass=$((pass + 1)); echo "ok   arguments reach clojure -P unchanged"
else fail=$((fail + 1)); echo "FAIL arguments: $(cat "$tmp/calls")"; fi

echo "deps-download-test: $pass passed, $fail failed"
[[ "$fail" == 0 ]]
