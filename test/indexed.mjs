import assert from 'node:assert/strict';
import { spawnSync } from 'node:child_process';
import { copyFileSync, mkdtempSync, rmSync, writeFileSync } from 'node:fs';
import { join, resolve } from 'node:path';
import { tmpdir } from 'node:os';
import { fileURLToPath } from 'node:url';

const cli = resolve(process.env.TYPURS || fileURLToPath(new URL('../bin/typurs', import.meta.url)));
const reference = process.argv[2] && resolve(process.argv[2]);
const cwd = mkdtempSync(join(tmpdir(), 'typurs-indexed-'));
function run(bin, args) {
  const cmd = spawnSync(bin, ['--noEmit', '--pretty', 'false', ...args], { cwd, encoding: 'utf8', timeout: 10000 });
  assert.ifError(cmd.error);
  const text = cmd.stdout + cmd.stderr;
  assert.equal(cmd.status, 2, text);
  return [...text.matchAll(/\((\d+),(\d+)\): error TS(\d+):/g)].map(m => m.slice(1).map(Number));
}
try {
  copyFileSync(new URL('./generics/indexed.mts', import.meta.url), join(cwd, 'indexed.mts'));
  const strict = [6, 7, 10, 11, 13, 14, 15, 16, 17];
  const ordinary = [15, 16, 17];
  const check = (args, lines) => {
    const actual = run(cli, args);
    assert.deepEqual(actual.map(d => d[0]), lines);
    assert.ok(actual.every(d => d[2] === 2322));
    if (reference) assert.deepEqual(actual, run(reference, args));
  };
  const flags = ['--strict', '--ignoreConfig', '--target', 'esnext', '--module', 'esnext', 'indexed.mts'];
  check(flags, ordinary);
  check([...flags, '--noUncheckedIndexedAccess'], strict);
  writeFileSync(join(cwd, 'base.json'), JSON.stringify({compilerOptions: {
    noUncheckedIndexedAccess: true, module: 'esnext', target: 'esnext', strict: true
  }}));
  writeFileSync(join(cwd, 'tsconfig.json'), JSON.stringify({extends: './base.json', files: ['indexed.mts']}));
  check(['-p', '.'], strict);
  check(['-p', '.', '--noUncheckedIndexedAccess', 'false'], ordinary);
  writeFileSync(join(cwd, 'tsconfig.json'), JSON.stringify({extends: './base.json', files: ['indexed.mts'],
    compilerOptions: { noUncheckedIndexedAccess: false }}));
  check(['-p', '.'], ordinary);
  check(['-p', '.', '--noUncheckedIndexedAccess', 'true'], strict);
  console.log('Checked indexed reads, writes, type queries and project option precedence');
} finally {
  rmSync(cwd, { force: true, recursive: true });
}
