// Optional integration probe. The fixture only type-checks against the
// installed packages. No keys are generated and no Credo code is executed.
import assert from 'node:assert/strict';
import { mkdtempSync, readFileSync, rmSync, symlinkSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { fileURLToPath } from 'node:url';
import { check, compilers, revision } from './reference.mjs';
import { sha256 } from '../bench/hash.mjs';

const credo = fileURLToPath(new URL('../../purescript-credo/', import.meta.url));
const file = 'credo.mts';
const source = readFileSync(new URL('../test/integration/' + file, import.meta.url), 'utf8');
const cwd = mkdtempSync(join(tmpdir(), 'typurs-credotypes-'));
const args = ['--noEmit', '--ignoreConfig', '--pretty', 'false', '--strict',
  '--module', 'nodenext', '--target', 'es2022', '--noUncheckedIndexedAccess',
  '--experimentalDecorators', '--skipLibCheck'];
const expected = source.split('\n').flatMap((line, i) => {
  const match = /\/\/ (TS\d+)$/.exec(line);
  return match ? [`${file}(${i + 1}) ${match[1]}`] : [];
}).sort();
assert.equal(expected.length, 6);
try {
  symlinkSync(join(credo, 'node_modules'), join(cwd, 'node_modules'), 'dir');
  writeFileSync(join(cwd, file), source);
  const binaries = {};
  const diagnostics = {};
  for (const [name, { path }] of Object.entries(compilers())) {
    binaries[name] = sha256(readFileSync(path));
    const { result } = check({ path, args }, cwd, file);
    assert.equal(binaries[name], sha256(readFileSync(path)));
    assert.equal(result.status, 2);
    diagnostics[name] = result.diagnostics;
    assert.deepEqual(result.diagnostics.map(s => s.replace(/,\d+\)/, ')')).sort(), expected, name);
  }
  assert.deepEqual(diagnostics.typurs, diagnostics.tsc);
  console.log(JSON.stringify({ revision, binaries, args, source: sha256(source),
    lock: sha256(readFileSync(join(credo, 'package-lock.json'))), diagnostics }, null, 2));
} finally {
  rmSync(cwd, { force: true, recursive: true });
}
