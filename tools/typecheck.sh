#!/bin/sh
set -eu
mkdir -p output
spago sources --offline > output/spago-sources.txt
# Pass glob patterns to purs itself. The test target has a separate Main.
grep -v '^test/' output/spago-sources.txt > output/compiler-sources.txt
set --
while IFS= read -r source; do
  set -- "$@" "$source"
done < output/compiler-sources.txt
purs compile --codegen corefn --output output/typecheck "$@"
