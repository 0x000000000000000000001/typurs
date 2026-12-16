import assert from 'node:assert/strict';
import { spawnSync } from 'node:child_process';
import { mkdtempSync, readFileSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join, resolve } from 'node:path';
import { fileURLToPath, pathToFileURL } from 'node:url';

const cli = resolve(process.env.TYPURS || fileURLToPath(new URL('../bin/typurs', import.meta.url)));
const reference = process.argv[2] && resolve(process.argv[2]);
const cwd = mkdtempSync(join(tmpdir(), 'typurs-predicates-'));
const put = (name, source) => writeFileSync(join(cwd, name), source);

function run(bin, args, expected = 0) {
  const options = ['--strict', '--ignoreConfig', '--target', 'es2022', '--module', 'esnext', '--pretty', 'false'];
  const proc = spawnSync(bin, [...options, ...args], { cwd, encoding: 'utf8', timeout: 10000 });
  assert.ifError(proc.error);
  const text = proc.stdout + proc.stderr;
  assert.equal(proc.status, expected, text);
  return [...text.matchAll(/\((\d+),(\d+)\): error TS(\d+):/g)].map(m => m.slice(1).map(Number));
}

async function execute(bin, dir) {
  run(bin, ['--declaration', '--outDir', dir, 'guards.mts']);
  const declaration = readFileSync(join(cwd, dir, 'guards.d.mts'), 'utf8');
  assert.match(declaration, /value is string/);
  assert.match(declaration, /asserts value is string/);
  assert.match(declaration, /asserts ok;/);
  assert.match(declaration, /ready\(\): this is/);
  assert.match(declaration, /inferred\(x: unknown\): x is number/);
  const ns = await import(pathToFileURL(join(cwd, dir, 'guards.mjs')));
  assert.equal(ns.describe(2), 3);
  assert.equal(ns.describe('abc'), 3);
  assert.equal(ns.sure('abc'), 3);
  assert.throws(() => ns.sure(2));
  assert.equal(ns.select('two', ns.isText), 'two');
  assert.deepEqual(ns.texts, ['two']);
  assert.deepEqual(ns.nums, [1]);
  assert.equal(ns.second('tag', 2), true);
  assert.equal(ns.second('tag', 'two'), false);
  const holder = new ns.Holder();
  assert.equal(ns.read(holder), '');
  holder.value = 'hello';
  assert.equal(ns.read(holder), 'hello');
}

try {
  put('guards.mts', `
    type Choice = number | string;
    type Guard<T> = (x: unknown) => x is T;
    export function isText(value: unknown): value is string { return typeof value === "string"; }
    export function inferred(x: unknown) { return typeof x === "number"; }
    export function second(this: void, tag: string, value: Choice): value is number {
      return typeof value === "number";
    }
    export function describe(x: Choice): number {
      if (!second("kind", x)) return x.length;
      return x + 1;
    }
    export function select<T>(value: unknown, guard: Guard<T>): T {
      if (!guard(value)) throw 0;
      return value;
    }
    export function assertText(value: unknown): asserts value is string {
      if (!isText(value)) throw 0;
    }
    export function assert(ok: unknown): asserts ok { if (!ok) throw 0; }
    export function sure(x: Choice) { assert(isText(x)); return x.length; }
    export class Holder {
      value: unknown;
      ready(): this is this & { value: string } { return isText(this.value); }
    }
    export function read(box: Holder): string { return box.ready() ? box.value : ""; }
    const arr: Choice[] = [1, "two"];
    export const texts: string[] = arr.filter(isText);
    export const nums: number[] = arr.filter((x): x is number => typeof x === "number");
    export const first: string | undefined = arr.find(isText);
  `);
  await execute(cli, 'out');
  if (reference) await execute(reference, 'ts');

  // Consume the actual Typurs declarations, including their module-private
  // type aliases and the selected overload on a callable interface.
  put('consumer.mts', `
    import { isText, assertText, second, Holder, select } from "./out/guards.mjs";
    declare const choose: {
      (a: string, x: unknown): x is string;
      (a: number, x: unknown): x is number;
    };
    declare function generic<T>(x: unknown, test: (x: unknown) => x is T): x is T;
    function use(x: unknown, holder: Holder): number {
      const flag: ReturnType<typeof isText> = true;
      if (holder.ready()) return holder.value.length;
      if (choose(1, x)) return x;
      if (generic(x, isText)) return x.length;
      const text: string = select(x, isText);
      assertText(x);
      return flag && isText(x) ? x.length : text.length;
    }
    function both(x: string | number) {
      if (second("tag", x)) return x + 1;
      return x.length;
    }
  `);
  run(cli, ['--noEmit', 'consumer.mts']);
  if (reference) run(reference, ['--noEmit', 'consumer.mts']);

  put('bad.mts', `
    function unknown(x: unknown): z is number { return true; }
    function impossible(x: string): x is number { return true; }
    function rest(...xs: string[]): xs is string[] { return true; }
    function pattern({n}: {n: number}): n is number { return true; }
    function invalid(x: unknown): x is number { return 1; }
    function absent(x: unknown): x is number {}
    function wrong(x: unknown): asserts x is number { return true; }
    function wrongSubject(x: unknown): asserts z {}
    type Guard = (x: number) => x is string;
    type Numeric = (x: unknown) => x is number;
    const miss: Numeric = (x: unknown): boolean => true;
    const bad: Numeric = (x: unknown): x is string => true;
    const shifted: (x:unknown,y:unknown) => x is number = (a,b): b is number => true;
    const reject = (x: unknown): asserts x is string => {};
    function unproven(x: unknown) { reject(x); return x.length; }
    declare function isText(value: unknown): value is string;
    function invert(x: string | number) {
      if (isText(x)) {
        const n: number = x;
        return n;
      }
      return x.length;
    }
    function noLeak(x: unknown) {
      const b: boolean = isText(x);
      return x.length;
    }
  `);
  const args = ['--noEmit', 'bad.mts'];
  const issues = run(cli, args, 2);
  assert.deepEqual(issues.map(d => d[2]), [
    1225, 2677, 1229, 1230, 2322, 2355, 2322, 1225, 2677,
    2322, 2322, 2322, 2775, 18046, 2322, 2339, 18046,
  ]);
  if (reference) assert.deepEqual(issues, run(reference, args, 2));
  console.log('Predicates passed guard and assertion flow, declaration consumers, runtime checks and diagnostic locations');
} finally {
  rmSync(cwd, { recursive: true, force: true });
}
