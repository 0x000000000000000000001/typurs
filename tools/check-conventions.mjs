#!/usr/bin/env node
// Mechanical convention and idiomaticity ratchet for typurs.
// Enforces zero purust internal leaks in Rust FFI, strict FFI file whitelist
// and LOC cap, leaf-only foreign imports, and PureScript purity ratchets.
import { readdirSync, readFileSync } from "node:fs";
import { join } from "node:path";
import { fileURLToPath } from "node:url";

const ROOT = fileURLToPath(new URL("../", import.meta.url));
const SRC_DIR = join(ROOT, "src");

const ALLOWED_RS_FILES = new Set([
  "src/Typurs/Memo.rs",
  "src/Typurs/NameIndex.rs",
  "src/Typurs/Parallel.rs",
  "src/Typurs/Project.rs",
  "src/Typurs/Scanner.rs",
  "src/Typurs/SharedMap.rs",
  "src/Typurs/System.rs",
]);

const ALLOWED_FFI_PURS_FILES = new Set(
  [...ALLOWED_RS_FILES].map(path => path.replace(/\.rs$/, ".purs")),
);

// Ratchet ceiling after Step 6.6 reduction (7,429 -> 5,410 lines).
const MAX_RUST_FFI_LOC = 5450;

const LEAK_PATTERNS = [
  { name: "purust_core", re: /\bpurust_core\b/ },
  { name: "perceus_ptr", re: /\bperceus_ptr\b/ },
  { name: "Purs_*", re: /\bPurs_[A-Za-z0-9_]+/ },
  { name: "Record_*", re: /\bRecord_[A-Za-z0-9_]+/ },
  { name: "unwrap_class", re: /\bunwrap_class\b/ },
];

const PURS_RATCHETS = [
  { name: "unsafeCoerce", re: /\bunsafeCoerce\b/, maxFiles: 0 },
  { name: "unsafePerformEffect", re: /\bunsafePerformEffect\b/, maxFiles: 0 },
  { name: "Data.Function.Uncurried", re: /\bData\.Function\.Uncurried\b/, maxFiles: 0 },
  { name: "Effect.Ref", re: /\bEffect\.Ref\b/, maxFiles: 2 },
  { name: "Control.Monad.ST", re: /\bControl\.Monad\.ST\b/, maxFiles: 5, maxMatches: 11 },
];

function walkFiles(dir, prefix = "src") {
  const out = [];
  for (const entry of readdirSync(dir, { withFileTypes: true })) {
    const rel = `${prefix}/${entry.name}`;
    const full = join(dir, entry.name);
    if (entry.isDirectory()) {
      out.push(...walkFiles(full, rel));
    } else if (entry.isFile()) {
      out.push({ rel, full });
    }
  }
  return out.sort((a, b) => a.rel.localeCompare(b.rel));
}

function lineCount(text) {
  if (!text) return 0;
  const parts = text.split("\n");
  if (parts[parts.length - 1] === "") parts.pop();
  return parts.length;
}

export function checkConventions() {
  const files = walkFiles(SRC_DIR);
  const errors = [];

  // 1. Rust FFI whitelist, LOC ratchet, and zero internal purust leaks.
  const rsFiles = files.filter(f => f.rel.endsWith(".rs"));
  let totalRsLoc = 0;
  for (const file of rsFiles) {
    if (!ALLOWED_RS_FILES.has(file.rel)) {
      errors.push(`Unexpected Rust FFI file outside whitelist: ${file.rel}`);
    }
    const text = readFileSync(file.full, "utf8");
    totalRsLoc += lineCount(text);
    const lines = text.split("\n");
    for (let i = 0; i < lines.length; i++) {
      for (const { name, re } of LEAK_PATTERNS) {
        if (re.test(lines[i])) {
          errors.push(`Internal purust leak (${name}) in ${file.rel}:${i + 1}: ${lines[i].trim()}`);
        }
      }
    }
  }
  if (totalRsLoc > MAX_RUST_FFI_LOC) {
    errors.push(`Total Rust FFI LOC (${totalRsLoc}) exceeds ratchet ceiling (${MAX_RUST_FFI_LOC})`);
  }

  // 2. PureScript foreign import whitelist and purity ratchets.
  const pursFiles = files.filter(f => f.rel.endsWith(".purs"));
  const ratchetStats = PURS_RATCHETS.map(r => ({ ...r, files: [], matches: 0 }));

  for (const file of pursFiles) {
    const text = readFileSync(file.full, "utf8");
    const lines = text.split("\n");
    let hasForeign = false;
    for (let i = 0; i < lines.length; i++) {
      const line = lines[i];
      if (/^foreign\s+import\b/.test(line)) {
        hasForeign = true;
      }
      for (const stat of ratchetStats) {
        if (stat.re.test(line)) {
          stat.matches++;
          if (stat.files[stat.files.length - 1] !== file.rel) {
            stat.files.push(file.rel);
          }
        }
      }
    }
    if (hasForeign && !ALLOWED_FFI_PURS_FILES.has(file.rel)) {
      errors.push(`Disallowed foreign import outside leaf FFI modules: ${file.rel}`);
    }
  }

  for (const stat of ratchetStats) {
    if (stat.files.length > stat.maxFiles) {
      errors.push(
        `PureScript ratchet exceeded for ${stat.name}: ${stat.files.length} files > ${stat.maxFiles} (${stat.files.join(", ")})`,
      );
    }
    if (stat.maxMatches !== undefined && stat.matches > stat.maxMatches) {
      errors.push(
        `PureScript ratchet exceeded for ${stat.name}: ${stat.matches} lines > ${stat.maxMatches}`,
      );
    }
  }

  if (errors.length > 0) {
    throw new Error(`Convention check failed:\n- ${errors.join("\n- ")}`);
  }

  return {
    rsFiles: rsFiles.length,
    totalRsLoc,
    maxRustFfiLoc: MAX_RUST_FFI_LOC,
    pursFiles: pursFiles.length,
    ratchets: Object.fromEntries(ratchetStats.map(s => [s.name, s.files.length])),
  };
}

if (process.argv[1] && fileURLToPath(import.meta.url) === process.argv[1]) {
  try {
    const stats = checkConventions();
    console.log(
      `Conventions OK: ${stats.rsFiles} Rust FFI files (${stats.totalRsLoc}/${stats.maxRustFfiLoc} LOC, 0 leaks), ${stats.pursFiles} PureScript modules (unsafeCoerce=${stats.ratchets.unsafeCoerce}, unsafePerformEffect=${stats.ratchets.unsafePerformEffect}, Uncurried=${stats.ratchets["Data.Function.Uncurried"]}, Effect.Ref=${stats.ratchets["Effect.Ref"]}, ST=${stats.ratchets["Control.Monad.ST"]}).`,
    );
  } catch (err) {
    console.error(err.message);
    process.exit(1);
  }
}
