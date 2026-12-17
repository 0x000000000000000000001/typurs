import assert from 'node:assert/strict';
import { mkdtempSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join, resolve } from 'node:path';
import { fileURLToPath } from 'node:url';
import { check } from '../tools/reference.mjs';

const cli = resolve(process.env.TYPURS || fileURLToPath(new URL('../bin/typurs', import.meta.url)));
const reference = process.argv[2] && resolve(process.argv[2]);
const cwd = mkdtempSync(join(tmpdir(), 'typurs-destructured-defaults-'));

function verify(source, codes = []) {
  writeFileSync(join(cwd, 'case.ts'), source);
  const args = ['--ignoreConfig', '--noEmit', '--strict', '--module', 'esnext', '--target', 'esnext'];
  const run = path => check({path, args}, cwd, 'case.ts').result;
  const actual = run(cli);
  if (reference) assert.deepEqual(actual, run(reference), source);
  assert.equal(actual.status, codes.length ? 2 : 0, JSON.stringify(actual));
  assert.deepEqual(actual.diagnostics.map(d => Number(d.split(' TS')[1])).sort(), codes.toSorted(), source);
}

try {
  const shape = `function unpack([[id], label, [[flag, n]]] = [[1], "ready", [[true, 0]]]) {
  const a: number = id;
  const b: string = label;
  const c: boolean = flag;
  return n;
}`;
  verify(shape + `
const ready: number = unpack();
unpack([[5], "ok", [[false, 42]]]);
function lists([items, n] = [[1, 2], 0]) { items.push(n); }
function take([first, ...tail] = [1, "two", false]) {
  const id: number = first;
  const rest: [string, boolean] = tail;
}`);
  verify(shape + '\nunpack([["wrong"], 1, [[3, false]]]);', [2322, 2322, 2322, 2322]);
  verify(`function choose([id, label]) { return label; }
choose([1, "ready", true]);`, [7031, 7031, 2345]);
  verify(`function update(key: number, entry: { count: number }) {}
update("bad", { count: false });
update(1, { count: false });
update("bad", { count: unknownName });
update("bad", { count: (() => { const inner: number = "bad"; return 0; })() });`,
    [2345, 2322, 2345, 2304, 2345, 2322]);
  verify(`function merge(left: number[], right: string[]) {}
merge(["x", "y"], [1, 2]);
merge([0], [1, 2]);`, [2322, 2322, 2322, 2322]);
  // Each nested call has its own incompatible argument.
  let nested = '"bad"';
  for (let i = 0; i < 16; i++) nested = 'run(' + nested + ', "bad")';
  verify('declare function run(a: number, b: number): number;\n' + nested + ';', Array(16).fill(2345));
  verify(`declare const input: string | undefined;
function example([name = false, size = 1] = [input, 2]) {
  const value: string | boolean = name;
  return size;
}`);
} finally {
  rmSync(cwd, {recursive: true, force: true});
}
