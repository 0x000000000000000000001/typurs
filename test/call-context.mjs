import assert from 'node:assert/strict';
import { spawnSync } from 'node:child_process';
import { mkdtempSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join, resolve } from 'node:path';
import { fileURLToPath } from 'node:url';

const cli = resolve(process.env.TYPURS || fileURLToPath(new URL('../bin/typurs', import.meta.url)));
const reference = process.argv[2] && resolve(process.argv[2]);
const cwd = mkdtempSync(join(tmpdir(), 'typurs-call-context-'));

function check(source, codes) {
  writeFileSync(join(cwd, 'case.ts'), source);
  function run(bin) {
    const flags = ['--strict', '--ignoreConfig', '--target', 'esnext', '--module', 'esnext', '--pretty', 'false', '--noEmit'];
    const p = spawnSync(bin, [...flags, 'case.ts'], { cwd, encoding: 'utf8', timeout: 10000 });
    assert.ifError(p.error);
    const text = p.stdout + p.stderr;
    assert.equal(p.signal, null);
    assert.equal(p.status, codes.length ? 2 : 0, text);
    return [...text.matchAll(/\((\d+),(\d+)\): error TS(\d+):/g)].map(m => m.slice(1).map(Number));
  }
  const actual = run(cli);
  assert.deepEqual(actual.map(d => d[2]), codes, source);
  if (reference) assert.deepEqual(actual, run(reference), source);
}

try {
  // A type argument count error still leaves useful context for callbacks.
  check(`declare function map<T, U>(a: T[], f: (x: T) => U): U[];
const first = map<number>([1, ""], x => x.toString());
map<number>([""], x => x.toUpperCase());
map<number>([1], x => missing(x));
map<number, string, boolean>([1], x => x.toUpperCase());
const item: string = first[0];`, [2558, 2558, 2339, 2558, 2304, 2558, 2339, 2322]);

  check(`declare function pair<T, U>(a: T, f: (t: T, u: U) => void): void;
pair<string>("x", (a, b) => a.missing(b));
pair<string>("x", (a, b) => b.missing(a));
declare function untyped(a: unknown): void;
untyped<number>(n => n.toFixed());`, [2558, 2339, 2558, 18046, 2558, 7006]);

  // A callable constraint contributes its input and result types.
  check(`function choose<F extends { (v: string): number }>(fn: F) {
  const x: number = fn("x");
  const y: string = fn("y");
  fn(true);
}
function chained<F extends (n: number) => string, G extends F>(fn: G) {
  const text: string = fn(123);
  fn(false);
}
function bound<T extends unknown>(value: T) { value(); }
function unbound<T>(value: T) { value(); }
function dynamic<T extends any>(value: T) { value(); }`, [2322, 2345, 2345, 2349, 2349, 2349]);

  check(`function mixed(f: Function | ((x: number) => number)) {
  const ok: string = f(2);
  f();
  f("foo");
  f<number>(2);
}
function invalid(f: Function | object) { f(); }`, [2554, 2345, 2558, 2349]);

  // A deferred spread must retain each argument's properties after inference.
  check(`function extend<T>(value: T) { return { ...value, extra: true }; }
function open<T, U extends T>(value: U) { return { ...value }; }
function merge<A, B>(one: A, two: B) { return { ...one, ...two }; }
const both = merge({ a: 42 }, { b: "hello" });
const a: number = both.a;
const b: string = both.b;
const c: string = both.a;
const x: number = extend({ value: 1 }).value;
const y: string = extend({ value: 1 }).extra;`, [2322, 2322]);

  check(`function copy<T extends unknown>(value: T) { return { ...value }; }
function bad<T extends number | { x: number }>(value: T) { return { ...value }; }
function other(value: unknown) { return { ...value }; }
function conditional(value: { key: string, a?: string }) {
  return { ...(value.a && value) };
}
function maybe(value: { key: string } | 0 | "") { return { ...value }; }
function empty(value: false | null | undefined) { return { ...value }; }`, [2698, 2698, 2698, 2698]);

  check(`function all<T>(v: { [K in keyof T]: T[K] }) { return { ...v }; }
function and<T extends { a: string }>(v: T & { x: number }) { return { ...v }; }
const f: string = all({ k: "x" }).k;
const g: number = all({ k: "x" }).k;
const h: string = and({ a: "hello", x: 1 }).x;
function invalid<T extends number>(v: T & { x: number }) { return { ...v }; }
function valid<T>(v: T & { x: number }) { return { ...v }; }`, [2322, 2322, 2698]);

  check(`function loose<T extends any>(v: T) { return { ...v }; }
function missing<T, U extends any>(v: T & U) { return { ...v }; }
function present<T extends unknown>(v: T & {x: 1}) { return { ...v }; }
function absent<T extends null | undefined, U>(v: T & U) { return { ...v }; }
function empty<T extends 0 | "">(v: T | undefined) { return { ...v }; }
function maybe<T extends false>(v: {a: string} | T) { return { ...v }; }`, [2698, 2698, 2698, 2698]);

  check(`type F = Function;
function repeated(f: F | Function) { f(1); f<string>(1); }`, [2347]);

  check(`declare const absent: undefined | null;
var first: { id: string };
var { ...first } = absent;
var repeated: { x: number };
var { ...repeated } = { x: "str" };
function f<T extends any>(p:T) { const {...r} = p; }
function g<T>(p:T) { const {...r} = p; }`, [2700, 2403, 2700]);

  // A wrong number of type arguments suppresses the call's return
  // check but preserves errors inside the callback.
  check(`declare function take<T>(fn: (x: T) => string): void;
take<number, boolean>(n => n);
take<number, boolean>(n => { return n; });
take<number, boolean>((n): string => n);
take<number, boolean>(n => { const x: string = n; return ""; });
take<number, boolean>(n => n.bad());`, [2558, 2558, 2558, 2322, 2558, 2322, 2558, 2339]);

  console.log('Call context and generic spread tests passed');
} finally {
  rmSync(cwd, { recursive: true, force: true });
}
