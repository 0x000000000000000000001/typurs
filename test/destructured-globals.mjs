import assert from 'node:assert/strict';
import { spawnSync } from 'node:child_process';
import { mkdtempSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join, resolve } from 'node:path';
import { fileURLToPath } from 'node:url';

const cli = resolve(process.env.TYPURS || fileURLToPath(new URL('../bin/typurs', import.meta.url)));
const cwd = mkdtempSync(join(tmpdir(), 'typurs-destructured-globals-'));
const put = (name, value) => writeFileSync(join(cwd, name), value);
function check(tool, expected) {
  const run = spawnSync(resolve(tool), ['--noEmit', '--project', 'tsconfig.json'], { cwd, encoding: 'utf8' });
  const output = run.stdout + run.stderr;
  const diagnostics = [...output.matchAll(/([\w.-]+\.ts)\((\d+),(\d+)\): error TS(\d+)/g)];
  assert.equal(run.status === 0, expected.length === 0, output);
  assert.deepEqual(diagnostics.map(m => Number(m[4])).sort(), expected, output);
  return diagnostics.map(m => m.slice(1)).sort();
}
try {
  put('tsconfig.json', JSON.stringify({
    compilerOptions: { strict: true, moduleDetection: 'legacy', module: 'esnext', target: 'esnext' },
    files: ['types.d.ts', 'read.ts', 'consume.ts'],
  }));
  put('types.d.ts', `type Packet = { mode: "size"; value: number } | { mode: "name"; value: string }
declare function receive(): Packet`);
  for (const annotation of ['', ': Packet']) {
    put('read.ts', `const {mode: tag, value: content}${annotation} = receive()`);
    const good = 'if (tag === "size") content.toFixed(); else content.toUpperCase();';
    const bad = `
if (tag === "size") { const bad: string = content }
{ const tag = "size"; if (tag === "size") content.toFixed() }
{ const content = true; if (tag === "size") content.toFixed() }`;
    for (const errors of [[], [2322, 2339, 2339]]) {
      put('consume.ts', good + (errors.length ? bad : ''));
      const actual = check(cli, errors);
      if (process.argv[2]) assert.deepEqual(actual, check(process.argv[2], errors));
    }
  }
} finally {
  rmSync(cwd, { force: true, recursive: true });
}
