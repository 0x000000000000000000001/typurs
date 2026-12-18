import assert from 'node:assert/strict';
import { mkdtempSync, readFileSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join, resolve } from 'node:path';
import { fileURLToPath, pathToFileURL } from 'node:url';
import { check } from '../tools/reference.mjs';

const cli = resolve(process.env.TYPURS || fileURLToPath(new URL('../bin/typurs', import.meta.url)));
const reference = process.argv[2] && resolve(process.argv[2]);
const cwd = mkdtempSync(join(tmpdir(), 'typurs-new-target-'));
const flags = ['--ignoreConfig', '--pretty', 'false', '--strict', '--module', 'esnext', '--target', 'esnext'];
const run = (path, file, args = ['--noEmit']) => check({ path, args: [...flags, ...args] }, cwd, file).result;
const read = file => readFileSync(join(cwd, file), 'utf8');
const put = (file, text) => writeFileSync(join(cwd, file), text);
function verify(source, codes = []) {
  put('use.ts', source);
  const actual = run(cli, 'use.ts');
  if (reference) assert.deepEqual(actual, run(reference, 'use.ts'), source);
  assert.deepEqual(actual.diagnostics.map(d => Number(d.split(' TS')[1])).sort(), codes.toSorted(), source);
  assert.equal(actual.status, codes.length ? 2 : 0);
}

async function execute(bin, dir) {
  const emitted = run(bin, 'runtime.mts', ['--declaration', '--noEmitOnError', '--outDir', dir]);
  assert.deepEqual(emitted, { status: 0, diagnostics: [] });
  const js = read(dir + '/runtime.mjs');
  assert.match(js, /new\.target\.label/);
  const declarations = read(dir + '/runtime.d.mts');
  assert.match(declarations, /function identify\(\): typeof identify;/);
  assert.match(declarations, /function capture\(\): .*typeof capture/);
  assert.match(declarations, /const expression: .*typeof expression/);
  assert.doesNotMatch(declarations, /new\.target/);
  const { Base, Derived, identify, capture, expression } = await import(pathToFileURL(join(cwd, dir, 'runtime.mjs')));
  assert.equal(new Base().seen, 'base');
  assert.equal(new Derived().seen, 'derived');
  assert.equal(identify(), undefined);
  assert.equal(expression(4), undefined);
  assert.equal(capture()(), undefined);
  assert.equal(Reflect.construct(identify, []), identify);
  assert.equal(Reflect.construct(expression, [3], Derived), Derived);
  assert.equal(Reflect.construct(identify, [], Derived), Derived);
  assert.equal(Reflect.construct(capture, [], Base)(), Base);
}

try {
  put('runtime.mts', `export class Base {
  static label = 'base';
  seen: string;
  constructor() {
    const nested = () => () => new.target.label;
    this.seen = nested()();
  }
}
export class Derived extends Base {
  static label = 'derived';
}
export function identify() { return new.target; }
export const expression = function (n: number) { return new.target; };
export function capture() { return () => new.target; }`);
  await execute(cli, 'out');
  if (reference) await execute(reference, 'ref');

  // A constructor sees its class's static side, even before super().
  verify(`class Parent {
  static id = 1;
  constructor(cls = new.target) {
    const n: number = cls.id;
    const c: typeof Parent = new.target;
  }
}
class Child extends Parent {
  constructor() { const n: number = new.target.id; super(); }
}
const obj = { value: function(n: number) { return () => new.target(n); } };`);

  // Nested ordinary functions replace the target. An arrow retains the
  // outer signature even if a parameter shadows the function's name.
  verify(`function outer(value: number) {
  const nested = function (n: string) { new.target(value); };
  const capture = (outer: boolean) => new.target(outer);
  const obj = { bad() { return new.target; }, arrow: () => new.target('bad') };
  class Local {
    static flag = true;
    constructor() {
      const bad: number = new.target.flag;
      const read = () => new.target.unknown;
    }
    method() { return new.target; }
    static { new.target; }
    field = () => new.target;
  }
}
function f(f: number) { new.target('bad'); }
function g(v: boolean) { const g = 1; new.target(2); }`,
    [2345, 2345, 17013, 2345, 2322, 2339, 17013, 17013, 17013, 2345, 2345]);

  // A function can observe properties assigned later in the same scope.
  verify(`function assertTrue(x: true) {}
function f() {
  const x: number = new.target.marked;
  if (new.target.marked === true) assertTrue(new.target.marked);
  if (new.target.marked === false) assertTrue(new.target.marked);
}
f.marked = true;
const g = function() {
  const x: string = new.target.value;
  const y: number = new.target.value;
};
g.value = 42;
const named = function own() {
  const x: boolean = new.target.tag;
  new.target.missing;
};
named.tag = false;`, [2322, 2345, 2322, 2339]);
  verify(`new.target;
const topArrow = () => new.target;
function f(n: number) {
  new.target();
  new.target.missing;
  new.other;
  new.target = 3;
  delete new.target;
}
new.other;`, [17013, 17013, 2554, 2339, 17012, 2364, 2703, 17013, 17012]);
  verify(`new.target = 1;
new.target++;`, [2364, 17013, 2357, 17013]);
  console.log('new.target passed scope, narrowing, runtime and declaration checks');
} finally {
  rmSync(cwd, { recursive: true, force: true });
}
