import assert from 'node:assert/strict';
import { mkdtempSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join, resolve } from 'node:path';
import { fileURLToPath } from 'node:url';
import { check } from '../tools/reference.mjs';

const cli = resolve(process.env.TYPURS || fileURLToPath(new URL('../bin/typurs', import.meta.url)));
const reference = process.argv[2] && resolve(process.argv[2]);
const args = ['--ignoreConfig', '--pretty', 'false', '--strict', '--module', 'esnext',
  '--moduleDetection', 'force', '--skipLibCheck', '--target', 'esnext', '--noEmit'];

// Standalone tests pin status and diagnostic codes. With a TS7 binary,
// also compare each code's file, line and column, including duplicates.
export function withDiagnostics(name, cases) {
  const cwd = mkdtempSync(join(tmpdir(), 'typurs-' + name + '-'));
  const run = path => check({ path, args }, cwd, 'use.ts').result;
  function verify(source, codes = []) {
    writeFileSync(join(cwd, 'use.ts'), source);
    const actual = run(cli);
    if (reference) assert.deepEqual(actual, run(reference), source);
    const observed = actual.diagnostics.map(d => Number(d.split(' TS')[1]));
    assert.deepEqual(observed.toSorted(), codes.toSorted(), source);
    assert.equal(actual.status, codes.length ? 2 : 0, source);
  }
  try {
    cases(verify);
  } finally {
    rmSync(cwd, { recursive: true, force: true });
  }
}
