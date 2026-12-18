import assert from 'node:assert/strict';
import { mkdtempSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join, resolve } from 'node:path';
import { fileURLToPath } from 'node:url';
import { check } from '../tools/reference.mjs';

const cli = resolve(process.env.TYPURS || fileURLToPath(new URL('../bin/typurs', import.meta.url)));
const reference = process.argv[2] && resolve(process.argv[2]);
const cwd = mkdtempSync(join(tmpdir(), 'typurs-inference-evidence-'));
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
  // An intersection inside a union can supply a literal or never.
  verify(`type Paths<T> = unknown extends T ? string : string;
declare function route<R extends { p: any }, const T extends string = string>(opts: {
  from?: (T & Paths<R["p"]>) | Paths<R["p"]>;
  via: string extends T ? "wide" : "narrow";
}): T;
const x = route({ from: "x", via: "narrow" });
const y = route({ from: "y" as "y", via: "narrow" });
const n = route({ from: "x" as never, via: "narrow" });
const w = route({ via: "wide" });
const bad = route({ from: "m", via: "wide" });
const wrong = route({ via: "narrow" });
const literal: "x" = x;
const incorrect: "y" = x;
const unreachable: never = n;
declare const wide: string;
const broad = route({ from: wide, via: "wide" });`, [2322, 2322, 2322]);

  // An exact object match leaves no candidate for the free part of
  // an intersection. Extra keys and readonly modifiers change the shape.
  verify(`declare function f<T>(a: (T & { x: 1 }) | number): T;
declare function boxed<T>(a: (T & { x: number }) | string): [T];
declare function optional<T>(a: (T & { x: 1 }) | null): T;
const exact = f({ x: 1 });
const unknown: { x: number } = exact;
const asserted = f({ x: 1 } as { x: 1 });
const same: { x: number } = asserted;
const extended = f({ x: 1, more: 2 });
const value: { x: 1; more: number } = extended;
const readonly: { x: 1 } = f({ x: 1 } as const);
const tuple = boxed({ x: 1 });
const unknownMember: { x: number } = tuple[0];
const extra = boxed({ x: 1, more: 2 });
const member: number = extra[0].more;
const absent = optional({ x: 1 });
const missing: { x: number } = absent;`, [2322, 2322, 2322, 2322]);

  // Structural identity is independent of property order and aliases.
  verify(`interface Tag { x: 1 }
type Named = { x: 1 };
declare const named: Named;
declare function alias<T>(value: (T & Tag) | string): T;
declare function fields<T>(value: (T & { x: 1; y: string }) | number): T;
const a = alias({ x: 1 });
const b = alias(named);
const c = fields({ y: "name", x: 1 });
const invalidA: Tag = a;
const invalidB: Tag = b;
const invalidC: Tag = c;
const more = alias({ x: 1, label: "ok" });
const label: string = more.label;`, [2322, 2322, 2322]);

  // A top-level result preserves literals and enum members through aliases.
  verify(`enum E {
  A,
  B
}
declare function nn<T>(v: T): NonNullable<T>;
declare function intersect<T>(v: T): T & {};
declare function optional<T>(v: T): T | undefined;
declare function boxed<T>(v: T): { value: T };
declare function cond<T>(v: T): T extends null ? never : T;
type Present<U> = U & {};
declare function alias<T>(v: T): Present<T>;
const a: E.A = nn(E.A);
const b: E.B = nn(E.A);
const c: E.A = intersect(E.A);
const d: E.A | undefined = optional(E.A);
const e: E.A = boxed(E.A).value;
const g: E.A = cond(E.A);
const h: E.A = alias(E.A);
const i: "a" = nn("a");
const j: "a" = intersect("a");
const retained = nn("hi");
const check: "hi" = retained;
const inferred = cond("hi");
const widened: "hi" = inferred;
const contextual: "hi" = cond("hi");`, [2322, 2322, 2322]);

  // Const mapped callbacks keep the producer result for sibling consumers.
  verify(`declare function take<const T>(route: {
  [K in keyof T]: { read: () => T[K]; write: (entry: { value: T[K] }) => void };
}): T;
const one = take({ x: { read: () => "a", write: e => { const valid: "a" = e.value; } } });
const two = take({ x: { read: () => "a", write: e => { const invalid: "b" = e.value; } } });
const three = take({ x: { read: () => 123, write: e => { const valid: 123 = e.value; } } });
const returned: "a" = one.x;
const wrong: "b" = two.x;
const numeric: 123 = three.x;
const arr = take({ x: { read: () => [1, 2], write: e => { const valid: readonly [1, 2] = e.value; } } });
declare function normal<T>(route: {
  [K in keyof T]: { read: () => T[K]; write: (entry: { value: T[K] }) => void };
}): T;
const normalRoute = normal({ x: { read: () => "a", write: e => { const invalid: "a" = e.value; } } });
const ordinary: "a" = normalRoute.x;
declare const text: string;
const ordinary2 = take({ x: { read: () => text, write: e => { const invalid: "a" = e.value; } } });
const explicit = take({ x: { read: (): string => "a", write: e => { const invalid: "a" = e.value; } } });`, [2322, 2322, 2322, 2322, 2322, 2322]);

  // Check object returns, unary minus and forwarding through a mapped alias.
  verify(`declare function take<const T>(route: { [K in keyof T]: { read: () => T[K]; write: (entry: T[K]) => void } }): T;
const obj = take({ a: { read: () => ({ name: "x" }), write: x => { const val: "x" = x.name; } } });
const name: "x" = obj.a.name;
const wrongName: "y" = obj.a.name;
const neg = take({ a: { read: () => -1, write: x => { const val: -1 = x; } } });
const minus: -1 = neg.a;
type Routes<T> = { [K in keyof T]: { make: () => T[K]; use: (x: T[K]) => void } };
declare function route<const T>(routes: Routes<T>): T;
const routes = route({ a: { make: () => "x", use: x => { const val: "x" = x; } } });
const kind: "x" = routes.a;
declare function get<T>(make: () => T): T;
const given: readonly [1, 2] = get(() => [1, 2]);
const mismatch: readonly [1, 2] = get(() => [1, 3]);`, [2322, 2322]);

  // Repeated literals form a union without widening independent alternatives.
  verify(`declare function f<T>(x: T, y: T | string): T;
declare const sn: string | number;
const a = f(1, 2);
const b = f(1, sn);
const c = f("foo", "bar");
const d = f(true, false);
const e = f(1, "foo");
const bad = f("x", 1);
const checkA: 1 | 2 = a;
const wrongA: 1 = a;
const checkB: number = b;
const wrongB: 1 = b;
const checkC: "foo" = c;
const checkD: boolean = d;
const wrongD: true = d;
const checkE: 1 = e;
declare function repeated<T>(a: T, b: T): T;
const both = repeated("a", "b");
const union: "a" | "b" = both;
const one: "a" = both;
const mixed = repeated("a", 1);`, [2345, 2322, 2322, 2322, 2322, 2345]);

  // Inference through inherited callbacks keeps an any source.
  verify(`interface Delayed<T, U> {
  then(cb: (value: T) => void): void;
  thenUnion(cb: (value: T | U) => void): this;
}
interface Same<T, U> extends Delayed<T, U> {}
declare function id<T, U>(p: Same<T, U>): Delayed<T, U>;
declare const initial: Delayed<boolean, any>;
declare const named: Delayed<number, string>;
const copy = id(initial);
const safe = id(named);
var repeated = id(initial);
var repeated: Delayed<boolean, any>;
var namedRepeat = id(named);
var namedRepeat: Delayed<number, string>;
const first: Delayed<boolean, any> = copy;
const second: Delayed<number, string> = safe;
const wrong: Delayed<number, any> = copy;`, [2403, 2322, 2322]);

  // A shared union candidate remains available for each unsolved parameter.
  verify(`declare function f<X, Y>(x: X, y: X | Y): [X, Y];
declare function g<X, Y>(x: X | Y): [X, Y];
declare function h<X, Y>(x: { first: X; second: X | Y }): [X, Y];
const x = f(1, "a");
const y = f(1, 2);
const u = g(1);
const p = h({ first: 1, second: "b" });
const right: string = x[1];
const numeric: number = y[1];
const first: number = u[0];
const next: number = u[1];
const prop: string = p[1];
const mismatch: string = u[1];`, [2322]);

  // Independent arguments outrank union evidence regardless of order.
  verify(`declare function f<X, Y>(x: X, y: X | Y): [X, Y];
declare function reverse<X, Y>(y: X | Y, x: X): [X, Y];
const one = f(1, "a");
const two = reverse("a", 1);
const chosen: number = one[0];
const flip: number = two[0];
const right: string = two[1];
declare function constrained<X extends number, Y>(x: X | Y): [X, Y];
const failed = constrained("a");
const str: string = failed[1];
const num: number = failed[0];`, []);

  // Each tuple key determines the bound for the next key.
  verify(`interface State {
  a: { b: string; c: number };
  d: boolean;
}
declare const state: State;
declare function read<T, K extends keyof T>(source: T, path: [K]): T[K];
declare function read2<T, K extends keyof T, J extends keyof T[K]>(source: T, path: [K, J]): T[K][J];
declare function set<T, K extends keyof T, J extends keyof T[K]>(source: T, path: [K, J], value: T[K][J]): T;
const p = read(state, ["a"]);
const q = read2(state, ["a", "b"]);
const r = read2(state, ["a", "c"]);
const val: string = q;
const num: number = r;
const wrong: string = r;
const bad: number = q;
const x = set(state, ["a", "b"], "okay");
const y = set(state, ["a", "b"], 42);
const z = set(state, ["a", "c"], 42);
const w = set(state, ["a", "bogus"], 42);
const unknown = read(state, ["bad"]);
const obj: { b: string; c: number } = p;
const nope: boolean = p;
declare function tuple<A extends string, B extends number>(x: [A, B]): [A, B];
const literal = tuple(["x", 1]);
const exact: ["x", 1] = literal;
const mismatch: ["z", 2] = literal;
declare function ordinary<A, B>(x: [A, B]): [A, B];
const normal = ordinary(["x", 1]);
const wide: ["x", 1] = normal;`, [2322, 2322, 2345, 2322, 2322, 2322, 2322, 2322]);

  // Labels and optional keys preserve inference. Invalid arities retain their diagnostics.
  verify(`interface State {
  a: { b: string; c: number };
  d: boolean;
}
declare const state: State;
declare function read<T, K extends keyof T, J extends keyof T[K]>(state: T, path: readonly [K, J]): T[K][J];
declare function named<T, K extends keyof T, J extends keyof T[K]>(state: T, path: [base: K, key: J]): T[K][J];
declare function opt<T, K extends keyof T, J extends keyof T[K]>(state: T, path: [K, J?]): T[K][J];
const a = read(state, ["a", "b"]);
const b = named(state, ["a", "c"]);
const c = opt(state, ["a", "b"]);
const s: string = a;
const n: number = b;
const val: string = c;
const invalid: number = a;
const invalid2: string = b;
const bad: boolean = c;
const bogus = read(state, ["d", "b"]);
const unknown = read(state, ["bad", "c"]);
const absent = named(state, ["a"]);
const wrong = named(state, ["a", "b", "z"]);
const alias = ["a", "b"] as const;
const fromVariable: string = read(state, alias);
const surplus = read(state, ["a", "b", "z"]);
const notEnough = read(state, ["a"]);
const extraOpt = opt(state, ["a", "b", "z"]);
const absentOpt = opt(state, ["a"]);
const notArray = read(state, 42);`, [2322, 2322, 2322, 2322, 2322, 2322, 2345, 2322, 2322, 2345, 2322, 2345]);

  console.log('Literal returns, mapped callbacks and union inference passed');
} finally {
  rmSync(cwd, { recursive: true, force: true });
}
