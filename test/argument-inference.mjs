import assert from 'node:assert/strict';
import { mkdtempSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join, resolve } from 'node:path';
import { fileURLToPath } from 'node:url';
import { check } from '../tools/reference.mjs';

const cli = resolve(process.env.TYPURS || fileURLToPath(new URL('../bin/typurs', import.meta.url)));
const reference = process.argv[2] && resolve(process.argv[2]);
const cwd = mkdtempSync(join(tmpdir(), 'typurs-argument-inference-'));
const args = ['--ignoreConfig', '--pretty', 'false', '--strict', '--module', 'esnext',
  '--moduleDetection', 'force', '--skipLibCheck', '--target', 'esnext', '--noEmit'];

function verify(source, codes = []) {
  writeFileSync(join(cwd, 'case.ts'), source);
  const run = path => check({ path, args }, cwd, 'case.ts').result;
  const actual = run(cli);
  if (reference) assert.deepEqual(actual, run(reference), source);
  const observed = actual.diagnostics.map(d => Number(d.split(' TS')[1]));
  assert.deepEqual(observed.toSorted(), codes.toSorted(), source);
  assert.equal(actual.status, codes.length ? 2 : 0);
}

try {
  // Adjacent dynamic spreads share a variadic slot only inside the same array literal.
  verify(`declare const nums: number[];
declare const strs: string[];
declare const bools: boolean[];
declare const pair: readonly [number, string];
declare function list<T>(...values: T[]): T[];
const direct = list(1, "a");
const spread = list(...[1, "a"]);
const arrays = list(...nums, ...strs);
const combined = list(...[...nums, ...strs]);
const nested = list(...[...nums, ...[...strs]]);
const mix = list(...[1, ...strs]);
const mixRev = list(...[...nums, "a"]);
const separate = list(...[1], ...strs);
const deeper = list(...[...[1, "a"]]);
const tuple = list(...pair);
const mixedPair = list(...[...pair]);
const result: number[] = combined;
const correct: (string | number)[] = combined;
const n: string[] = nested;
const s: number[] = mix;
const wrong: (string | number)[] = list(...[...nums, ...strs, ...bools]);
const mismatch = list<number>(...[...nums, ...strs]);
declare function fixed(a: number, b: string): void;
fixed(...[1, "a"]);
fixed(...[...nums, ...strs]);
fixed(...[1, ...strs]);
declare function start<T>(fixed: string, ...rest: T[]): T[];
const head = start("x", ...[...nums, ...strs]);
const prefix = start(...["x", ...nums, ...strs]);`, [2345, 2345, 2345, 2345, 2345, 2345, 2345, 2345, 2322, 2322, 2322, 2345, 2556, 2556]);

  // A single call signature supplies input types to generic callbacks.
  verify(`interface List<T> {
  [n: number]: T;
  length: number;
}
interface Mapper<A, B> {
  (value: A, index: number, list: A[]): B;
}
declare function transform<A, B>(values: List<A>, fn: Mapper<A, B>): B[];
declare function map<A, B>(values: List<A>, fn: (value: A) => B): B[];
declare function first<T>(values: List<T>): T;
declare function plain<T>(values: T[]): T;
declare const grid: number[][];
const v = first(grid);
const good: number[] = v;
const wrong: string[] = v;
const a = transform(grid, first);
const b = map(grid, first);
const c = transform(grid, plain);
const d = transform(grid, row => row[0]);
const e = map(grid, row => row[0]);
const ta: number[] = a;
const tb: number[] = b;
const tc: number[] = c;
const td: number[] = d;
const te: number[] = e;
const wa: string[] = a;
const wb: string[] = b;
const wc: string[] = c;
const wd: string[] = d;
const we: string[] = e;
const wrongFn = transform(grid, (x: string[]) => x.length);`, [2322, 2322, 2322, 2322, 2322, 2322, 2345]);

  // Destructured callback inputs contribute to the inferred rest tuple.
  verify(`declare function wrap<Args extends unknown[]>(fn: (...args: Args) => void): Args;
const a = wrap(({ cancelable } = {}) => {});
const b = wrap(({ name } = { name: "x" }) => {});
const c = wrap(({ name = "a" } = {}) => {});
const d = wrap(({ x }) => {});
const e = wrap((arg = {}) => {});
const f = wrap(([n] = [1]) => {});
const g = wrap(({ name }: { name?: string } = {}) => {});
const h = wrap((n = 1) => {});
const first: number | undefined = h[0];
declare function fixed(fn: (x: unknown) => void): void;
fixed(({ x } = {}) => {});
fixed(({ x } = { x: 1 }) => {});`, [2322, 2345, 2345]);

  // Ordinary unknown inputs still reject unsafe operations.
  verify(`declare function wrap<Args extends unknown[]>(fn: (...args: Args) => void): Args;
declare function rest(fn: (...args: unknown[]) => void): void;
declare function any<Args extends any[]>(fn: (...args: Args) => void): Args;
declare function numbers<Args extends number[]>(fn: (...args: Args) => void): Args;
const a = wrap(({ x }) => {
  const z: number = x;
  x.toUpperCase();
});
const b = wrap(({ x = 1 } = {}) => {
  const z: string = x;
});
const c = wrap(arg => arg.toFixed());
const d = wrap((x, y) => x + y);
const e = wrap((n = 1) => n.toFixed());
const f = wrap(([n]) => {
  const ok: string = n;
});
const g = wrap(({ x: y }) => {
  y();
});
const h = any(({ x } = {}) => {});
const k = numbers(({ x }) => {});
rest(({ x } = {}) => {});
rest(({ x }) => {});
const expect: [{ x: any }] = a;
const first: { x: any } = a[0];
const optional: [{ x?: number }?] = b;
const num: number = e[0];`, [2322, 18046, 18046, 18046, 18046, 2339, 2345, 2345, 2322]);

  // Numeric indexes infer array and tuple elements without inventing required members.
  verify(`interface Numeric<T> {
  [n: number]: T;
}
interface Dictionary<T> {
  [n: string]: T;
}
interface Extra<T> {
  [n: number]: T;
  required: string;
}
declare function read<T>(input: Numeric<T>): T;
declare function stringKey<T>(input: Dictionary<T>): T;
declare function more<T>(input: Extra<T>): T;
declare const tuple: readonly [1, 2];
declare const words: readonly string[];
const elem = read(words);
const stringElem: string = elem;
const numElem: number = elem;
const t = read(tuple);
const item: 1 | 2 = t;
const wrong: string = t;
const valid = read([1, 2, 3]);
const assign: number = valid;
const bad = more(words);
const stringBad = stringKey(words);
const empty = read([]);
const checkNever: never = empty;
const tupleValue = read(["a", 1] as const);
const mixed: 1 | "a" = tupleValue;`, [2322, 2322, 2741, 2345]);

  // Tuple spreads keep their fixed positions and preserve operand errors.
  verify(`declare const nums: number[];
declare const strs: string[];
declare const booleans: boolean[];
declare const pair: readonly [string, number];
declare function list<T>(...values: T[]): T[];
const combined = list(...[...nums, true, ...strs]);
const typed: (number | boolean | string)[] = combined;
const bad: string[] = combined;
const extra = list(...[...nums, ...strs, 1]);
const prefix = list(...[1, ...nums, ...strs]);
const tuple = list(...[...pair, ...nums]);
const tuple2 = list(...[...nums, ...pair]);
const mixed = list(...[...nums, ...pair, ...booleans]);
const exact = list(...[...([1, "x"] as const)]);
const ary = list(...[...[1, "x"]]);
const fail = list(...[...nums, ...nonexistent]);
const invalid = list(...[...nums, ...42]);
const wrong = list(...[...nums, ...strs], true);`, [2322, 2345, 2345, 2345, 2304, 2488, 2345]);

  // A conditional result retains the identity of a recursive interface.
  verify(`interface Bullean {}
interface BulleanConstructor {
  new (v1?: any): Bullean;
  <T>(v2?: T): v2 is T;
}
interface Ari<T> {
  filter<S extends T>(cb1: (value: T) => value is S): T extends any ? Ari<any> : Ari<S>;
  filter(cb2: (value: T) => unknown): Ari<T>;
}
declare var Bullean: BulleanConstructor;
declare let anys: Ari<any>;
var xs: Ari<any>;
var xs = anys.filter(Bullean);`, []);

  // Both branches select a named type. Incompatible redeclarations must fail.
  verify(`interface Container<T> {
  value: T;
}
interface Other<T> {
  other: T;
}
declare function wrap<T>(arg: T): T extends string ? Container<string> : Other<number>;
var s: Container<string>;
var s = wrap("hi");
var n: Other<number>;
var n = wrap(1);
var wrong: Container<string>;
var wrong = wrap(0);
const accepted: string = wrap("hi").value;
const invalid: number = wrap("hi").value;
declare function defaults<T>(value: T): T extends any ? Container<T> : Other<T>;
var a: Container<any>;
declare const unknownInput: any;
var a = defaults(unknownInput);
const bad: Other<any> = defaults("x");`, [2403, 2322, 2741]);

  // A binding pattern alone cannot determine a single unconstrained input.
  verify(`declare function one<T>(fn: (x: T) => void): T;
declare function rest<T extends unknown[]>(fn: (...args: T) => void): T;
const a = one(({ x }) => {});
const c = one(({ x }: { x: number }) => {});
const d = one(([x]) => {});
const e = one(({ x = 1 }) => {});
const z = rest(({ x }) => {});
const val: { x: number } = c;
const bad: { x: string } = c;
const alsoBad: { x: any } = a;
const two = rest(({ x } = {}) => {});`, [2345, 2345, 2345, 2322, 2322]);

  console.log('Argument inference, callback signatures and dynamic spreads passed');
} finally {
  rmSync(cwd, { recursive: true, force: true });
}
