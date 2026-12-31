#!/bin/sh
# Rebuild jlt.db from the repository at its current state and rerun all checks.
# Reads the repository only: the Lean project is copied into ./leancopy and
# built and queried there (one lake/lean process at a time).
# Exit code 1 if a check has a violation.
set -e
HERE=$(cd "$(dirname "$0")" && pwd)
PAPER=${1:-$(cd "$HERE/.." && pwd)}
STD="$HERE/ext/draft/source"
if [ ! -d "$STD" ]; then
  mkdir -p "$HERE/ext"
  git clone -q --depth 1 --branch n4950 https://github.com/cplusplus/draft "$HERE/ext/draft"
fi
rsync -a --delete "$PAPER/lean/" "$HERE/leancopy/"
(cd "$HERE/leancopy" && lake build >/dev/null && lake env lean "$HERE/lean/Dump.lean" > "$HERE/lean/dump.tsv")
set +e
python3 -I "$HERE/build.py" "$PAPER" "$STD" "$HERE/lean/dump.tsv" "$HERE/jlt.db" "$HERE/report.txt" > /dev/null
rc=$?
grep -A60 '^CHECKS' "$HERE/report.txt" | sed '/^$/q'
exit $rc
