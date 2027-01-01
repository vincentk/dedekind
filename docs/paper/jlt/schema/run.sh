#!/bin/sh
# Rebuild jlt.db from the repository at its current state and rerun all checks.
#   usage: sh run.sh PAPER_DIR      (PAPER_DIR = the repository's docs/paper/jlt)
# Reads the repository only: the Lean project is copied into ./leancopy and
# built and queried there (one lake/lean process at a time).  The catalogues
# (forms.tsv, entities.tsv) are read from $JLT_CATALOGUE, by default ../catalogue.
# Writes jlt.db, report.txt and the text image jlt.sql.
# Exit code 1 if a hard check has a violation.
set -e
HERE=$(cd "$(dirname "$0")" && pwd)
PAPER=${1:?usage: sh run.sh PAPER_DIR, the docs/paper/jlt of the repository}
STD="$HERE/ext/draft/source"
if [ ! -d "$STD" ]; then
  mkdir -p "$HERE/ext"
  git clone -q --depth 1 --branch n4950 https://github.com/cplusplus/draft "$HERE/ext/draft"
fi
rsync -a --delete --exclude .lake "$PAPER/lean/" "$HERE/leancopy/"
(cd "$HERE/leancopy" && lake build >/dev/null && lake env lean "$HERE/lean/Dump.lean" > "$HERE/lean/dump.tsv")
set +e
rm -f "$HERE/report.txt"    # a crash must not leave the previous report to be read as this one's
(cd "$HERE" && python3 -I build.py "$PAPER" ext/draft/source lean/dump.tsv jlt.db report.txt > /dev/null 2> "$HERE/build.err")
rc=$?
if grep -q 'Traceback\|Error' "$HERE/build.err"; then
  cat "$HERE/build.err" >&2
  echo "build.py raised (exit $rc): see build.err" >&2
  exit 2
fi
if [ ! -s "$HERE/report.txt" ]; then
  echo "build.py failed (exit $rc): no report written" >&2
  exit 2
fi
(cd "$HERE" && python3 -I tables.py jlt.db out) || { echo "tables.py failed" >&2; exit 2; }
(cd "$HERE" && sqlite3 jlt.db .dump > jlt.sql) || { echo "sqlite3 dump failed" >&2; exit 2; }
grep -q "^paper: " "$HERE/report.txt" || { echo "report has no paper line" >&2; exit 2; }
grep -q "untriaged" "$HERE/report.txt" && echo "NOTE: untriaged checks in report.txt" >&2
grep -A80 '^CHECKS' "$HERE/report.txt" | sed '/^$/q'
exit $rc
