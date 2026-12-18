import assert from 'node:assert/strict';
import { spawnSync } from 'node:child_process';
import { mkdtempSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join, resolve } from 'node:path';
import { fileURLToPath } from 'node:url';

const cli = resolve(process.env.TYPURS || fileURLToPath(new URL('../bin/typurs', import.meta.url)));
const reference = process.argv[2] && resolve(process.argv[2]);
const cwd = mkdtempSync(join(tmpdir(), 'typurs-type-recovery-'));

function check(source, expected, file = 'main.ts', extra = []) {
  writeFileSync(join(cwd, file), source);
  function run(bin) {
    const proc = spawnSync(bin, [
      '--pretty', 'false', '--noEmit', '--target', 'esnext', '--module', 'esnext', '--strict',
      ...extra, file
    ], { cwd, encoding: 'utf8', timeout: 15000 });
    assert.ifError(proc.error);
    const output = proc.stdout + proc.stderr;
    assert.equal(proc.status, expected.length ? 2 : 0, output);
    return [...output.matchAll(/^.+?\((\d+),(\d+)\): error TS(\d+): (.*)$/gm)]
      .map(([, row, col, code, message]) => [Number(row), Number(col), Number(code), message]);
  }
  const actual = run(cli);
  assert.deepEqual(actual.map(d => d.slice(0, 3)), expected, source);
  if (reference) assert.deepEqual(actual, run(reference), source);
}

try {
  // The planet takes two UTF-16 code units. A recovered identifier in
  // a declaration list can itself be followed by a missing comma.
  check(`declare const code: "🪐".charCodeAt(1);
declare let valid: true;
declare const names: null.prop;
declare const end: void.finish;`, [
    [1, 25, 1005], [1, 36, 1005], [3, 26, 1005], [4, 24, 1005]
  ], 'ambient.d.ts');

  for (const flags of [[], ['--noCheck']]) {
    check(`function inspect() {
  const key: false.typeof(value);
  let length: 1.25 . hasOwnProperty("x");
  let name: true.member.next();
}
type Tag = true.typeof(value);
type Word = "word".slice(0, 3);
const next: "literal"();
type Optional = "x"?.indexOf(1);`, [
      [2, 19, 1005], [2, 20, 1389], [3, 20, 1005], [3, 36, 1005],
      [4, 17, 1005], [4, 24, 1005], [4, 29, 1005], [4, 30, 1109],
      [6, 16, 1005], [7, 19, 1005], [8, 22, 1005], [8, 23, 1109], [9, 20, 1005]
    ], 'main.ts', flags);
  }

  check(`const head: 1 tail: 2;
type Missing = typeof (obj.x);
declare let fn: typeof (): number;
let d: typeof [key];
function bad() { return (): void {} }
type Value = typeof 42;`, [
    [1, 15, 1005], [2, 23, 1003], [3, 24, 1003], [3, 34, 1005],
    [4, 15, 1003], [5, 34, 1005], [6, 21, 1003]
  ]);

  // Across a line break the declaration has already ended.
  check('let x: "ready"\n.length;\ntype Flag = true\n?.valueOf()\n}\ncase\n]\n)\nelse',
    [2, 4, 5, 6, 7, 8, 9].map(row => [row, 1, 1128]));

  check(`type Tokens = false[] | null[] | void[];
type Length = "word"["length"];
namespace Types { export type Hit = "hit"; }
type Hit = Types.Hit;
class Box { self(): this { return this } }
const container = { label: "ready" as const };
type Label = typeof container.label;
const name: "value" = "value", enabled: true = true;
const count: number = "hello".charCodeAt(3);
const fact = true.valueOf();
type Flag = true
(() => true)();
const fn = (): false => false;
export {};`, []);

  console.log('Type syntax recovery preserves declaration boundaries and later errors');
} finally {
  rmSync(cwd, { recursive: true, force: true });
}
