import assert from 'node:assert/strict';
import { spawnSync } from 'node:child_process';
import { mkdtempSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join, resolve } from 'node:path';
import { fileURLToPath } from 'node:url';

const cli = resolve(process.env.TYPURS || fileURLToPath(new URL('../bin/typurs', import.meta.url)));
const reference = process.argv[2] && resolve(process.argv[2]);
const cwd = mkdtempSync(join(tmpdir(), 'typurs-comma-'));
const put = (name, source) => writeFileSync(join(cwd, name), source);

function run(bin, args, expected) {
  const options = ['--strict', '--ignoreConfig', '--target', 'esnext', '--module', 'esnext', '--pretty', 'false', '--skipLibCheck'];
  const proc = spawnSync(bin, [...options, ...args], { cwd, encoding: 'utf8', timeout: 10000 });
  assert.ifError(proc.error);
  const text = proc.stdout + proc.stderr;
  assert.equal(proc.status, expected, text);
  return [...text.matchAll(/\((\d+),(\d+)\): error TS(\d+):/g)].map(m => m.slice(1).map(Number));
}

function check(source, codes) {
  put('case.mts', source);
  const args = ['--noEmit', 'case.mts'];
  const status = codes.length ? 2 : 0;
  const found = run(cli, args, status);
  assert.deepEqual(found.map(d => d[2]), codes, source);
  if (reference) assert.deepEqual(found, run(reference, args, status), source);
}

try {
  check(`function spans() {
  let start: number, stop: number;
  for (let cursor = 3; cursor < 8; cursor++) {
    for (start = cursor - 2, stop = start + 2; start < stop; start++) {}
    const end: number = start;
  }
}
function pair() {
  let x: number, y: number;
  [x] = [2], y = x;
  const last = (x = 3, y = x);
  return x + y + last;
}
function ordered() {
  let i: number, j: number;
  for (i = 0; j = i, i < j; i = 2, j = i) j++;
  if (i = 4, i < j) return i;
  return j;
}
function result() {
  let count: number, index: number;
  const add: (n: number) => number = (count = 1, n => n + 1);
  return (index = 4, count = add(index), index + count);
}
declare function assertPresent(x: unknown): asserts x;
function ensure(x: string | undefined) {
  return (assertPresent(x), x.toUpperCase());
}
`, []);

  check(`function backwards() {
  let x: number, y: number;
  y = x, x = 4;
  return x + y;
}
function conditional(run: boolean) {
  let start: number, stop: number;
  if (run) (start = 2, stop = start);
  return start + stop;
}
function skipped() {
  let next: number;
  for (let i = 0; i < 1; i++, next = 1) {}
  return next;
}
`, [2454, 2454, 2454, 2454]);

  check(`function discarded() {
  let i: number, j: number;
  1, i = 0, j = i;
  i, j;
  return (i, j, 1);
}
`, [2695, 2695, 2695, 2695]);

  check(`function append() {
  const values = [];
  let i: number;
  i = 0, values.push(i), values.push("label");
  const typed: (number | string)[] = values;
  const wrong: number[] = values;
  const fixed = (i = 3, []);
  fixed.push(3);
  return typed;
}
`, [2322, 2345]);
  console.log('Comma expressions propagate definite assignments in evaluation order.');
} finally {
  rmSync(cwd, { force: true, recursive: true });
}
