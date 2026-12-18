import assert from 'node:assert/strict';
import { mkdtempSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join, resolve } from 'node:path';
import { fileURLToPath } from 'node:url';
import { check } from '../tools/reference.mjs';

const cli = resolve(process.env.TYPURS || fileURLToPath(new URL('../bin/typurs', import.meta.url)));
const reference = process.argv[2] && resolve(process.argv[2]);
const cwd = mkdtempSync(join(tmpdir(), 'typurs-reverse-context-'));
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
  // Each forwarding alias preserves the owner and its projected properties.
  verify(`type Entry<T> = { seed: T; test: (item: T) => boolean };
type Map1<T> = { [K in keyof T]: Entry<T[K]> };
type Map2<S> = Map1<S>;
type Map3<S> = Map2<S>;
declare function one<T>(opts: Map1<T>): T;
declare function two<T>(opts: Map2<T>): T;
declare function three<T>(opts: Map3<T>): T;
declare function wrap<T>(arg: { opts: Map2<T> }): T;
const a = one({ item: { seed: "x", test: s => s.length > 1 } });
const b = two({ item: { seed: "x", test: s => s.length > 1 } });
const c = three({ item: { seed: "x", test: s => s.length > 1 } });
const d = wrap({ opts: { item: { seed: "x", test: s => s.length > 1 } } });
const aa: string = a.item;
const bb: string = b.item;
const cc: string = c.item;
const dd: string = d.item;
const mismatch: number = b.item;
const wrong = two({ tag: { seed: 3, test: s => s.toUpperCase() } });
const missing = two({ tag: { test: s => s.toUpperCase() } });
const invalid = two({ tag: { seed: "x", test: s => s } });`, [2322, 2339, 18046, 2322]);

  // Tuple inputs type both per-key and whole-object callbacks.
  verify(`type Inputs<T> = { [K in keyof T]: [T[K], (all: T) => boolean] };
type Direct<T> = { [K in keyof T]: [T[K], (thisOne: T[K]) => boolean] };
type Conditional<T> = { [K in keyof T]: [T[K], unknown extends T ? unknown : (all: T) => boolean] };
type Frozen<T> = { readonly [K in keyof T]: readonly [T[K], (all: T) => boolean] };
declare function collect<T>(input: Inputs<T>): T;
declare function direct<T>(input: Direct<T>): T;
declare function cond<T>(input: Conditional<T>): T;
declare function frozen<T>(input: Frozen<T>): T;
const a = collect({ k: [1, all => all.k > 0] });
const b = direct({ k: [1, x => x > 0] });
const c = cond({ k: [1, all => all.k > 0] });
const d = frozen({ k: [1, all => all.k > 0] });
const mixed = collect({ n: [2, a => a.s.length > 0], s: ["x", a => a.n > 0] });
const n: number = a.k;
const n2: number = b.k;
const n3: number = c.k;
const n4: number = d.k;
const s: string = mixed.s;
const wrong: string = mixed.n;
const bad = collect({ k: [1, a => a.bad] });
const wrongDirect = direct({ k: [1, x => x.toUpperCase()] });
const fail = collect({ k: [1, a => a.k] });
const wrongLiteral = collect({ k: [1, a => a.k.length > 0] });`, [2322, 2339, 2339, 2322, 2339]);

  // Preserve tuple arity checks and infer from a later position through an alias.
  verify(`type Inputs<T> = { [K in keyof T]: [T[K], (all: T) => boolean] };
declare function collect<T>(input: Inputs<T>): T;
const arity = collect({ k: [1] });
const tooMany = collect({ k: [1, x => true, 2] });
const invalid = collect({ k: [1, (n: number) => true] });
type Reversed<T> = { [K in keyof T]: [(all: T) => boolean, T[K]] };
declare function reversed<T>(input: Reversed<T>): T;
const reverse = reversed({ k: [all => all.k.length > 1, "x"] });
const er: number = reverse.k;
type Pair<X> = [X, (el: X) => string];
type Named<M> = { [K in keyof M]: Pair<M[K]> };
declare function byName<T>(input: Named<T>): T;
const c = byName({ k: [1, n => n.toFixed()] });
const wrong = byName({ k: [1, n => n.toUpperCase()] });
const extra: string = c.k;`, [2322, 2322, 2322, 2322, 2339, 2322]);

  // Local parameters shadow the owner even across reordered arguments.
  verify(`type Entry<T> = { seed: T; test: (item: T) => boolean };
type Map1<T> = { [K in keyof T]: Entry<T[K]> };
type Map2<S> = Map1<S>;
declare function two<T>(opts: Map2<T>): T;
type Forward<Y, T> = Map1<T>;
type Hop<T, Y> = Forward<Y, T>;
declare function multi<Y>(arg: Hop<Y, number>): Y;
const swap = multi({ item: { seed: "x", test: s => s.length > 1 } });
const asString: string = swap.item;
const asNumber: number = swap.item;
type Alias<T> = Map2<{ local: T }>;
declare function constrained<T>(arg: Alias<T>): T;
const wrong = constrained({ other: { seed: 2, test: s => true } });
type Key<T> = { [K in keyof T]: { seed: T[K]; test: <T>(value: T) => boolean } };
type Through<U> = Key<U>;
declare function local<T>(opts: Through<T>): T;
const tag = local({ name: { seed: "s", test: x => true } });
const use: string = tag.name;
const error: number = tag.name;
const invalid = local({ name: { seed: "s", test: x => x.length > 0 } });
const bound = two({ name: { seed: 32, test: <T,>(s: T) => s.length > 0 } });`, [2322, 2353, 7006, 2322, 2339, 2339]);

  // The key test can select a branch after both have supplied inference candidates.
  verify(`interface Config<T> {
  initial: T;
  validate?: (x: T) => void;
  optional?: boolean;
}
declare function validate<T, U = {}>(
  opts: string extends keyof U ? Readonly<Config<T> & U> : Pick<Readonly<Config<T> & U>, "initial" | "validate">
): T;
const simple = validate({ initial: { name: "a" }, validate: x => x.name });
const text: string = simple.name;
const bad = validate({ initial: { name: "a" }, validate: x => x.bad });
declare function configure<T = object, U = {}>(
  opts: string extends "initial" | "validate" | keyof U
    ? Readonly<Config<T> & U>
    : Pick<Readonly<Config<T> & U>, "initial" | "validate" | Exclude<keyof U, "optional">> &
        Partial<Pick<Readonly<Config<T> & U>, "optional" | Extract<keyof U, "optional">>>
): T;
const values = configure({ initial: { name: "a" }, validate: x => x.name });
const name: string = values.name;
const unknownField = configure({ initial: { name: "a" }, validate: x => x.bad });
declare function g<X = string, U = {}>(x: string extends keyof U ? { v: X } : { v: number }): X;
declare function h<X = string, U = {}>(x: string extends keyof U ? { v: number } : { v: X }): X;
const g1 = g({ v: 1 });
const gnum: number = g1;
const gstr: string = g1;
const h1 = h({ v: 1 });
const hnum: number = h1;
const hstr: string = h1;
declare function f<X = string, U = {}>(x: string extends keyof { k: U } ? { v: X } : { v: number }): X;
const f1 = f({ v: 1 });
const fnum: number = f1;
const fstr: string = f1;`, [2339, 2339, 2322, 2322, 2322]);

  // Ordinary tuple values widen. Const arguments and assertions keep their literal types.
  verify(`type Inputs<T> = { [K in keyof T]: [T[K], (all: T) => boolean] };
type Frozen<T> = { readonly [K in keyof T]: readonly [T[K], (all: T) => boolean] };
declare function collect<T>(input: Inputs<T>): T;
declare function captured<const T>(a: Inputs<T>): T;
declare function captures<const T>(a: Frozen<T>): T;
const ca = captured({ k: [1, a => a.k > 0] });
const n: 1 = ca.k;
const n2: 2 = ca.k;
const cb = captures({ k: ["x", a => a.k.length > 0] });
const b: "x" = cb.k;
const b2: "y" = cb.k;
const cx = collect({ k: [1 as const, a => a.k > 0] });
const x: 1 = cx.k;
const x2: 2 = cx.k;
const cy = collect({ k: [{ t: "ABC" }, a => a.k.t.length > 0] });
const y: "ABC" = cy.k.t;
const cz = captured({ k: [{ t: "ABC" }, a => a.k.t.length > 0] });
const z: "ABC" = cz.k.t;
const z2: "DEF" = cz.k.t;
const cz2 = captured({ k: [{ t: "ABC" }, a => a.k.t.foo > 0] });`, [2322, 2322, 2322, 2322, 2322, 2339]);

  // A key query becomes concrete after substitution and remains deferred in a generic body.
  verify(`type Branch<X> = string extends "prop" | keyof X ? number : string;
type Yn<X> = "name" extends "k" | keyof X ? "yes" : "no";
const b1: Branch<{}> = "a";
const b2: Branch<{}> = 1;
const b3: Branch<Record<string, boolean>> = "a";
const b4: Branch<Record<string, boolean>> = 1;
const b7: Yn<{ name: 1 }> = "yes";
const b8: Yn<{}> = "no";
const b9: Yn<{ name: 1 }> = "no";
const b10: Yn<{}> = "yes";
function missed<X>(s: X) {
  const yes: Yn<X> = "yes";
  const no: Yn<X> = "no";
}`, [2322, 2322, 2322, 2322, 2322, 2322]);

  console.log('Reverse mapped arguments and conditional signatures passed');
} finally {
  rmSync(cwd, { recursive: true, force: true });
}
