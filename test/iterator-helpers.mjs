import assert from 'node:assert/strict';
import { spawnSync } from 'node:child_process';
import { mkdtempSync, readFileSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join, resolve } from 'node:path';
import { fileURLToPath, pathToFileURL } from 'node:url';

const cli = resolve(process.env.TYPURS || fileURLToPath(new URL('../bin/typurs', import.meta.url)));
const reference = process.argv[2] && resolve(process.argv[2]);
const cwd = mkdtempSync(join(tmpdir(), 'typurs-iterator-helpers-'));
const put = (name, source) => writeFileSync(join(cwd, name), source);

function run(bin, args, expected = 0) {
  const options = ['--strict', '--ignoreConfig', '--target', 'esnext', '--module', 'esnext', '--pretty', 'false'];
  const proc = spawnSync(bin, [...options, ...args], { cwd, encoding: 'utf8', timeout: 10000 });
  assert.ifError(proc.error);
  const text = proc.stdout + proc.stderr;
  assert.equal(proc.status, expected, text);
  return [...text.matchAll(/\((\d+),(\d+)\): error TS(\d+):/g)].map(m => m.slice(1).map(Number));
}

function check(source, codes) {
  put('case.mts', source);
  const args = ['--noEmit', 'case.mts'];
  const actual = run(cli, args, codes.length ? 2 : 0);
  assert.deepEqual(actual.map(d => d[2]), codes, source);
  if (reference) assert.deepEqual(actual, run(reference, args, codes.length ? 2 : 0), source);
}

async function execute(bin, dir) {
  run(bin, ['--declaration', '--rootDir', '.', '--outDir', dir, 'helpers.mts']);
  const declaration = readFileSync(join(cwd, dir, 'helpers.d.mts'), 'utf8');
  assert.match(declaration, /bare: IteratorObject<string, undefined, unknown>/);
  assert.match(declaration, /named: IteratorObject<2, undefined, unknown>/);
  assert.doesNotMatch(declaration, /\bany\b/);
  if (typeof globalThis.Iterator?.from !== 'function' || typeof Map.groupBy !== 'function') return;
  const m = await import(pathToFileURL(join(cwd, dir, 'helpers.mjs')));
  assert.deepEqual(m.pipeline, [4, 4, 8, 6, 12]);
  assert.deepEqual(m.letters, ['A', 'B', 'C']);
  assert.deepEqual(m.mappedSet, [3, 2]);
  assert.deepEqual(m.pairs, [4, 7]);
  assert.deepEqual(m.gen, ['1', '2']);
  assert.deepEqual(m.seen, [5, 7]);
  assert.deepEqual(m.grouped.get(0), ['a', 'c']);
  assert.deepEqual([m.sum, m.text, m.even, m.positive, m.first], [6, '12', true, true, 2]);
  assert.deepEqual(m.wrap(['x', 'y']).toArray(), [['x'], ['y']]);
}

try {
  put('helpers.mts', `export const adapt = Iterator.from;
export const create: IteratorConstructor = Iterator;
export class Counter extends Iterator<number> {
  current = 0;
  next() { return { done: false, value: ++this.current } as const; }
}
export const pipeline = new Counter().drop(1).take(3)
  .map((x, i) => x + i)
  .flatMap(x => [x, x * 2])
  .filter(x => x > 3)
  .toArray();
export const letters = adapt("abc").map(s => s.toUpperCase()).toArray();
export const mappedSet = new Set(["abc", "de"]).values().map(x => x.length).toArray();
export const pairs = new Map([["a", 3], ["b", 6]]).entries().map(entry => entry[1] + 1).toArray();
export const sum = [2,3].values().reduce((prev, n, i) => prev + n + i, 0);
export const text = Iterator.from([1, 2]).reduce((prev, n) => prev + n, "");
export const even = Iterator.from([1, 2, 3]).some(n => n % 2 === 0);
export const positive = Iterator.from([1, 2, 3]).every(n => n > 0);
export const seen: number[] = [];
Iterator.from(new Uint8Array([5, 6])).forEach((v, i) => seen.push(v + i));
function* values() { yield 1; yield 2; }
export const gen = values().map(String).toArray();
export const bare = Iterator.from({ next() { return { done: Math.random() < 0, value: "hi" }; } });
export const small = Iterator.from([1,2] as const);
export const strings = adapt(["one", 2]).filter(x => typeof x === "string");
function isTwo(n: number): n is 2 { return n === 2; }
export const first = Iterator.from([1,2]).find(isTwo);
export const named = Iterator.from([1,2]).filter(isTwo);
export const predicate = Iterator.from([1, 2]).filter;
export const explicit = Iterator.from([1, 2]).find<2>(isTwo);
export const empty: Set<string> = new Set();
export const grouped = Map.groupBy("abc", (ch, i) => i % 2);
export function wrap<U>(source: Iterable<U>) {
  return Iterator.from(source).map(x => [x]);
}
`);
  await execute(cli, 'out');
  if (reference) {
    await execute(reference, 'ref');
    put('use.mts', `import * as actual from "./out/helpers.mjs";
import * as expected from "./ref/helpers.mjs";
const forward: typeof expected = actual;
const backward: typeof actual = expected;
const result: 2 | undefined = actual.first;
const narrowed: 2 | undefined = actual.explicit;
const letters: string[] = actual.strings.toArray();
const nested: string[][] = actual.wrap(["hello"]).toArray();
const small: (1 | 2)[] = actual.small.toArray();
// @ts-expect-error The guard narrowed the yielded values to 2.
const other: 1[] = actual.named.toArray();
// @ts-expect-error from() preserves the element type through a bare next().
const xs: number[] = actual.bare.toArray();
// @ts-expect-error A constructed iterator retains its numeric yield type.
const wrong: string[] = new actual.Counter().toArray();`);
    run(reference, ['--noEmit', 'use.mts']);
  }

  check(`const xs = Iterator.from([1, 2]);
Iterator.from([true]).take("3");
Iterator.from({ next: 1 });
Iterator.from({ something: "wrong" });
Iterator.from(1);
Iterator.from<string>([1]);
xs.drop(false);
xs.flatMap(x => x);
xs.map((x: string) => x);
xs.filter((x: string) => x === "");
xs.forEach(4);
xs.toArray(1);
xs.some((x: string) => x);
const wrong: string[] = xs.filter(x => x > 0).toArray();
declare const typed: Generator<string, number, boolean>;
Iterator.from(typed);
xs.flatMap(() => typed);
declare const plain: Iterator<number>;
declare const legacy: IterableIterator<number>;
declare const asyncIt: AsyncGenerator<string>;
plain.map(Number);
legacy.toArray();
asyncIt.take(2);
Iterator.from(asyncIt);
new Iterator<number>();
class Empty extends Iterator<number> {}
class Bad extends Iterator<number> {
  next() { return { done: false, value: 1 }; }
}
class Mixed extends Iterator<number> {
  next() { return Math.random() ? { done: false, value: 1 } as const : { done: true, value: 2 } as const; }
}`,
    [2345, 2322, 2353, 2345, 2345, 2345, 2322, 2345, 2769, 2345, 2554, 2345,
     2322, 2345, 2322, 2339, 2339, 2339, 2345, 2511, 2515, 2416, 2416]);

  check(`class Local {
  static from(value: number) { return value; }
}
const Iterator = Local;
const ok: number = Iterator.from(1);
const typed: string[] = globalThis.Iterator.from(["x"]).toArray();
Iterator.from("x");`, [2345]);

  check(`class Optional extends Iterator<number, string, boolean> {
  next(input?: boolean): IteratorResult<number, string> {
    return input ? { done: true, value: "stop" } : { done: false, value: 1 };
  }
}
declare const result: { done: boolean; value: number };
const valid: IteratorResult<number, number> = result;
const invalid: IteratorResult<number, string> = result;`, [2322]);
  check(`declare class Lookup<A,B> {
  constructor(entries: Iterable<[A, B]> | undefined);
  key: A;
  value: B;
}
const entries = new Lookup([["ok", 1]]);
const key: string = entries.key;
const val: number = entries.value;
const opt: Iterable<{ enabled: true }> | undefined = [{ enabled: true }];
const either: Iterable<{on: true}> | Iterable<{off: false}> = [{off: false}];
const mixed: Iterable<number> | "n"[] = [1];
const wrong: Iterable<number> | "n"[] = [false];
const invalid: Iterable<{ enabled: true }> | undefined = [{ enabled: false }];`, [2322, 2322]);

  check(`const xs = Iterator.from([1, 2]);
xs[Symbol.dispose]();
const tag: string = xs[Symbol.toStringTag];
xs.filter<string>((x): x is string => false);
xs.filter<number>(x => true);
xs.find((s: string) => false);
xs.find(x => x.invalid);
xs.filter();
xs.find("bad");`, [2344, 2677, 2345, 2769, 2339, 2554, 2769]);
  console.log('Iterator sources, helpers, subclasses and declaration consumers passed');
} finally {
  rmSync(cwd, { force: true, recursive: true });
}
