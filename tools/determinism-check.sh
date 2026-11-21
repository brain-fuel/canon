#!/bin/sh
# Builds canon-replay at -O0, -O1 and -O2, each in a work directory of its own, replays the fixed set
# of commits in test/replay/determinism.yaml with each and fails if the three answers differ by a
# single byte. A pure matcher answers the same however it is compiled: a difference means a bug in
# the code or in the compiler. ref:DEC-matcher-determinism
#
#   tools/determinism-check.sh            matches from the trees cached in .canon-cache
#   tools/determinism-check.sh --fresh    also parses every file again, with a cache of its own per level
#   tools/determinism-check.sh --lint     also builds each level with -dcore-lint, which rejects what a
#                                         miscompiling optimisation makes of the code (slow)
#
# Each level's build is kept in .stack-work-O0, .stack-work-O1 and .stack-work-O2, which git ignores.
set -eu
cd "$(dirname "$0")/.."
fresh=0
lint=""
for argument in "$@"; do
  case "$argument" in
    --fresh) fresh=1 ;;
    --lint) lint="-dcore-lint" ;;
    *) echo "usage: tools/determinism-check.sh [--fresh] [--lint]" >&2; exit 2 ;;
  esac
done
out=$(mktemp -d "${TMPDIR:-/tmp}/canon-determinism.XXXXXX")
trap 'rm -rf "$out"' EXIT
for level in O0 O1 O2; do
  work=".stack-work-$level"
  stack build canon:exe:canon-replay --work-dir "$work" --ghc-options "-$level $lint"
  binary="$(stack path --work-dir "$work" --local-install-root)/bin/canon-replay"
  cache=".canon-cache"
  if [ "$fresh" = 1 ]; then cache="$out/cache-$level"; fi
  "$binary" explain --truth test/replay/determinism.yaml --cache "$cache" > "$out/explain-$level.txt" 2>&1
  "$binary" report --truth test/replay/determinism.yaml --cache "$cache" --out "$out/report-$level.txt" > "$out/report-$level.log" 2>&1
done
status=0
for level in O0 O2; do
  for kind in explain report; do
    if ! cmp -s "$out/$kind-O1.txt" "$out/$kind-$level.txt"; then
      echo "DIFFERENT: the $kind at -$level is not the $kind at -O1" >&2
      diff "$out/$kind-O1.txt" "$out/$kind-$level.txt" | head -40 >&2 || true
      status=1
    fi
  done
done
if [ "$status" = 0 ]; then echo "identical at -O0, -O1 and -O2"; fi
exit "$status"
