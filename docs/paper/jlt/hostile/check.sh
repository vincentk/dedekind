#!/bin/sh
# Compiles each program of this directory and compares the compiler's verdict
# with the first line of the file ("// expect: accept" or "// expect: reject").
# Usage: sh check.sh   (CXX names the compiler, default clang++)
cd "$(dirname "$0")" || exit 2
bad=0
for f in *.cpp; do
  want=$(sed -n '1s|^// expect: ||p' "$f")
  if "${CXX:-clang++}" -std=c++23 -fsyntax-only "$f" >/dev/null 2>&1; then got=accept; else got=reject; fi
  if [ "$got" = "$want" ]; then echo "ok    $f ($got)"; else echo "FAIL  $f (expected $want, got $got)"; bad=1; fi
done
exit $bad
