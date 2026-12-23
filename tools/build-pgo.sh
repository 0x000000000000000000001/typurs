#!/usr/bin/env bash
# Reproducible matched Fat LTO + strictly out-of-sample PGO release build for typurs.
# Requires Rust llvm-tools component (`rustup component add llvm-tools-preview`).
set -euo pipefail

ROOT="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
cd "$ROOT"

PURUST="${PURUST:-$(if [[ -x ../purust/purust/bin/purust ]]; then echo ../purust/purust/bin/purust; else echo purust; fi)}"
OUT_BIN="${1:-bin/typurs}"

find_llvm_profdata() {
  local sysroot
  sysroot="$(rustc --print sysroot)"
  local found
  found="$(find "$sysroot/lib/rustlib" -name llvm-profdata -type f 2>/dev/null | head -n 1 || true)"
  if [[ -n "$found" && -x "$found" ]]; then
    echo "$found"
    return 0
  fi
  if command -v llvm-profdata >/dev/null 2>&1; then
    command -v llvm-profdata
    return 0
  fi
  return 1
}

LLVM_PROFDATA="$(find_llvm_profdata || true)"
if [[ -z "$LLVM_PROFDATA" ]]; then
  echo "Error: llvm-profdata not found. Install it with: rustup component add llvm-tools-preview" >&2
  exit 1
fi

PGO_DIR="$(mktemp -d "${TMPDIR:-/tmp}/typurs-pgo-build-XXXXXX")"
trap 'rm -rf "$PGO_DIR"' EXIT

echo "=== [1/4] Building instrumented binary (matched Fat LTO profile) ==="
PURUST_RELEASE_LTO=fat PURUST_PGO_GENERATE="$PGO_DIR" \
  "$PURUST" --release --no-auto-par --main Main -o "$PGO_DIR/typurs-pgo-gen"

echo "=== [2/4] Running out-of-sample PGO training workload ==="
PGO_BIN="$PGO_DIR/typurs-pgo-gen" PGO_PROF_DIR="$PGO_DIR" \
  node tools/train-pgo.mjs

echo "=== [3/4] Merging raw LLVM profile data ==="
"$LLVM_PROFDATA" merge -o "$PGO_DIR/merged.profdata" "$PGO_DIR"/*.profraw

echo "=== [4/4] Building final Fat LTO + PGO release binary ==="
mkdir -p "$(dirname "$OUT_BIN")"
TMP_OUT="${OUT_BIN}.new"
PURUST_RELEASE_LTO=fat PURUST_PGO_USE="$PGO_DIR/merged.profdata" \
  "$PURUST" --release --no-auto-par --main Main -o "$TMP_OUT"
mv -f "$TMP_OUT" "$OUT_BIN"
echo "=== Built $OUT_BIN ($(du -h "$OUT_BIN" | awk '{print $1}')) ==="
