#!/usr/bin/env bash
# The only supported codegen entrypoint of the OOM-RECOVER spec module.
#
# Regenerates the DomainSpec from proto/hive/recover/v1/recover.proto, rules on
# it (hive-domain verify) and fails when the committed generated files drifted
# (hive-domain check). Nothing it emits is edited by hand.
#
# hive-domain with the behaviour options is PR 49, not released yet: until
# hive-domain 0.3.0 the generator comes from a checkout given on the command
# line (HIVE_DOMAIN_ROOT, default the pinned reference worktree at 9a54dfc).
set -euo pipefail
cd "$(dirname "$0")/.."

HIVE_DOMAIN_ROOT=${HIVE_DOMAIN_ROOT:-../../../hive-domain-ref-pr49}
SDEPS="{:deps {io.github.hive-agi/hive-domain {:local/root \"$HIVE_DOMAIN_ROOT\"}}}"

VERSION=$(tr -d '[:space:]' < VERSION)
case "$(cat domain-gen.edn)" in
  *":domain-version \"$VERSION\""*) ;;
  *) echo "VERSION=$VERSION differs from domain-gen.edn :domain-version" >&2; exit 1 ;;
esac

clojure -Sdeps "$SDEPS" -M:domain gen
clojure -Sdeps "$SDEPS" -M:domain verify
clojure -Sdeps "$SDEPS" -M:domain check

echo "recover spec verified: v$VERSION"
