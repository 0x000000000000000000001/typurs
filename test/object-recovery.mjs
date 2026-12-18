import assert from 'node:assert/strict';
import { mkdtempSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join, resolve } from 'node:path';
import { fileURLToPath } from 'node:url';
import { check } from '../tools/reference.mjs';

const cli = resolve(process.env.TYPURS || fileURLToPath(new URL('../bin/typurs', import.meta.url)));
const reference = process.argv[2] && resolve(process.argv[2]);
const cwd = mkdtempSync(join(tmpdir(), 'typurs-object-recovery-'));
const args = ['--ignoreConfig', '--pretty', 'false', '--strict', '--module', 'esnext',
  '--moduleDetection', 'force', '--skipLibCheck', '--target', 'esnext'];
function verify(text, codes = []) {
  writeFileSync(join(cwd, 'use.ts'), text);
  const modes = codes.length ? [['--noEmit']] :
    [['--noEmit'], ['--declaration', '--emitDeclarationOnly', '--noEmitOnError']];
  for (const flags of modes) {
    const run = path => check({ path, args: [...args, ...flags], timeout: 10000 }, cwd, 'use.ts').result;
    const actual = run(cli);
    if (reference) assert.deepEqual(actual, run(reference), text);
    assert.deepEqual(actual.diagnostics.map(v => Number(v.split(' TS')[1])).sort(), codes.toSorted(), JSON.stringify(actual));
    assert.equal(actual.status, codes.length ? 2 : 0);
  }
}
try {
  verify('const ok = { [`key`]: 42, nested: { [`n${2}`]: true } };');
  verify('const a = { `key`: 123 };', [1136, 1005, 1134, 1128]);
  verify('const b = { name: "🚀", `${key}`: "ok" };', [1136, 1005, 1134, 1128]);
  verify('const c = { `key` };', [1136, 1128]);
  verify(`const d = { , first: 1,, last: true };`, [1136, 1136]);
  verify(`const e = (a): => { return a };`, [1005, 1005]);
  verify(`let f = 2: 3;`, [1005, 1134]);
  verify(`let g = "x": binding;`, [1005]);
  verify(`let h = 2: true;`, [1005, 1389]);
  console.log('Object property and declaration recovery with template expressions and stray commas passed');
} finally { rmSync(cwd, { recursive: true, force: true }); }
