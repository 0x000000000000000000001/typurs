#!/bin/sh
set -eu
mode=${1:-corefn}
mkdir -p output
spago sources --offline > output/spago-sources.txt
# Pass glob patterns to purs itself. The test target has a separate Main.
grep -v '^test/' output/spago-sources.txt > output/compiler-sources.txt
set --
while IFS= read -r source; do
  set -- "$@" "$source"
done < output/compiler-sources.txt
case "$mode" in
  corefn) purs compile --codegen corefn --output output/typecheck "$@" ;;
  --portable) purs compile --codegen js --output output/portable "$@" 'test/scanner/**/*.purs' ;;
  *) echo 'Usage: tools/typecheck.sh [--portable]' >&2; exit 2 ;;
esac
