import assert from 'node:assert/strict';
import { mkdtempSync, readFileSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join, resolve } from 'node:path';
import { fileURLToPath } from 'node:url';
import { check } from '../tools/reference.mjs';
import { withDiagnostics } from './check-diagnostics.mjs';

// The emitted signature must bind the callback's own parameters.
// Read it back with library checks enabled and use it in another module.
const cli = resolve(process.env.TYPURS || fileURLToPath(new URL('../bin/typurs', import.meta.url)));
const oracle = process.argv[2] && resolve(process.argv[2]);
const cwd = mkdtempSync(join(tmpdir(), 'typurs-variadic-callbacks-'));
const flags = ['--ignoreConfig', '--pretty', 'false', '--strict', '--module', 'esnext',
  '--moduleDetection', 'force', '--target', 'esnext'];
try {
  writeFileSync(join(cwd, 'api.ts'), `declare function lift<P extends readonly any[], R>(cb: (...xs: P) => R): (...xs: P) => R;
type Slot<P extends any[], R> = (...xs: P) => R;
declare function viaAlias<P extends any[], R>(cb: Slot<P, R>): Slot<P, R>;
export const id = lift(<K>(item: K) => item);
export const bounded = viaAlias(<N extends number>(n: N) => n);
export const pair = lift(<A, B>(one: A, two: B) => ({ one, two }));
type RecordOf<X, M> = M extends { key: infer K } ? { value: X; key: K } : X;
declare const make: <M>() => <P extends ReadonlyArray<any>, R>(fn: (...xs: P) => R) => (...xs: P) => RecordOf<R, M>;
export class Host {
  convert = make<this>()(<N extends number>(n: N) => ({ item: n }));
}`);
  writeFileSync(join(cwd, 'use.ts'), `import { id, bounded, pair, Host } from "./out/api.js";
const msg: "ok" = id("ok");
const exact: 10 = bounded(10);
const together: { one: number; two: string } = pair(1, "x");
declare const host: Host;
const n: 1 = host.convert(1).item;
const wrong: string = id(1);
bounded("wrong");
const bad: number = pair(1, "x").two;
host.convert(false);`);
  function verifyEmission(path) {
    rmSync(join(cwd, 'out'), { recursive: true, force: true });
    const args = [...flags, '--skipLibCheck', '--declaration', '--emitDeclarationOnly', '--noEmitOnError', '--outDir', 'out'];
    const built = check({ path, args }, cwd, 'api.ts').result;
    assert.deepEqual(built, { status: 0, diagnostics: [] });
    const text = readFileSync(join(cwd, 'out/api.d.ts'), 'utf8');
    assert.match(text, /id: <K>/);
    assert.match(text, /bounded: <N extends number>/);
    assert.match(text, /convert: <N extends number>/);
    const used = check({ path: oracle || cli, args: [...flags, '--noEmit'] }, cwd, 'use.ts').result;
    assert.equal(used.status, 2, text);
    assert.deepEqual(used.diagnostics.map(d => Number(d.split(' TS')[1])).toSorted(), [2322, 2322, 2345, 2345], text);
    return used;
  }
  const actual = verifyEmission(cli);
  if (oracle) assert.deepEqual(actual, verifyEmission(oracle));
} finally {
  rmSync(cwd, { recursive: true, force: true });
}

withDiagnostics('variadic-callbacks', verify => {
  // Lift type parameters from the whole rest tuple and retain their bounds.
  verify(`declare function lift<Args extends readonly unknown[], R>(fn: (...args: Args) => R): (...args: Args) => R;
const id = lift(<K>(value: K) => value);
const n: 1 = id(1);
const msg: "ok" = id("ok");
const wrong: string = id(1);
id();
id("a", "b");
const pair = lift(<A, B>(one: A, two: B) => ({ one, two }));
const s: string = pair(1, "two").two;
const invalid: number = pair(1, "two").two;
pair(1);
const constrained = lift(<N extends number>(n: N) => n);
const one: 1 = constrained(1);
constrained("wrong");
const regular = lift((n: number) => n + 1);
regular("wrong");`, [2322, 2554, 2554, 2322, 2554, 2345, 2345]);

  // Aliases on the input or output use the same inference path as a direct signature.
  verify(`type Fn<Args extends any[], R> = (...args: Args) => R;
declare function direct<Args extends any[], R>(fn: (...args: Args) => R): Fn<Args, R>;
declare function alias<Args extends any[], R>(fn: Fn<Args, R>): (...args: Args) => R;
declare function both<Args extends any[], R>(fn: Fn<Args, R>): Fn<Args, R>;
declare function id<T>(x: T): T;
const a = direct(id);
const b = alias(id);
const c = both(id);
const ok: 1 = a(1);
const ok2: "two" = b("two");
const ok3: true = c(true);
const wrong: string = a(1);
const wrong2: number = b("two");
const wrong3: string = c(true);
const tagged = both(<N extends number>(n: N, opt?: string) => ({ value: n }));
const actual: 10 = tagged(10).value;
tagged(10, "x");
tagged("no");
tagged(10, 5);`, [2322, 2322, 2322, 2345, 2345]);

  // Conditional return types depend on the receiver and the callback result.
  verify(`type EventOf<T> = { value: T };
type Wrapped<T, M> = M extends { tag: infer Tag } ? EventOf<[T, Tag]> : T;
declare const make: <M>() => <Args extends ReadonlyArray<any>, R>(fn: (...args: Args) => R) => (...args: Args) => Wrapped<R, M>;
class Worker {
  run = make<this>()(<N extends number>(n: N) => ({ item: n }));
}
declare const worker: Worker;
const got: 1 = worker.run(1).item;
const bad: string = worker.run(1).item;
worker.run(false);
const tagged = make<{ tag: string }>()(<N extends number>(n: N) => n);
const first: 3 = tagged(3).value[0];
const second: string = tagged(3).value[1];
const badTag: boolean = tagged(3).value[1];
tagged("bad");`, [2322, 2345, 2322, 2345]);

  // Fixed tuples determine the callback inputs before its local parameters are instantiated.
  verify(`declare function pin<Args extends unknown[], R>(args: Args, fn: (...xs: Args) => R): (...xs: Args) => R;
declare function reverse<Args extends unknown[], R>(fn: (...xs: Args) => R, args: Args): (...xs: Args) => R;
declare const fixed: [number, string];
const forward = pin(fixed, <A, B>(x: A, y: B) => y);
const backwards = reverse(<A, B>(x: A, y: B) => y, fixed);
const ok: string = forward(1, "ok");
const ok2: string = backwards(1, "ok");
const bad: number = forward(1, "ok");
const bad2: number = backwards(1, "ok");
forward("bad", "ok");
backwards(1, true);
forward(1);
const inconsistent = pin(fixed, <N extends number>(x: boolean, n: N) => n);`, [2322, 2322, 2345, 2345, 2554, 2345]);

  // A type parameter shadowing an existing name gets a fresh binding.
  verify(`declare function lift<Args extends any[], R>(fn: (...xs: Args) => R): (...xs: Args) => R;
type N = string;
const nested = lift(<N extends number>(value: N) => value);
const exact: 3 = nested(3);
const fail: N = nested(3);
nested("not a number");
function wrap<T>(outer: T) {
  const local = lift(<T>(inner: T) => ({ outer, inner }));
  const keep: T = local(1).outer;
  const no: T = local(1).inner;
  return local;
}
const keep = wrap("x")(1);
const right: string = keep.outer;
const wrong: string = keep.inner;`, [2322, 2345, 2322, 2322]);

  // Overload selection and generic propagation must agree on the applicable signature.
  verify(`declare function lift<Args extends unknown[], R>(fn: (...args: Args) => R): (...args: Args) => R;
declare function lift(value: string): string;
declare function convert(x: string): number;
declare function convert<T extends number>(x: T): T;
const wrapped = lift(convert);
const value: 1 = wrapped(1);
const bad: string = wrapped(1);
wrapped("no");
const other = lift("x");
const ok: string = other;
const nope: number = other;
lift(false);`, [2322, 2322, 2345, 2322, 2769]);

  // Keep a fixed prefix, optional positions and trailing array parameters separate.
  verify(`declare function pass<Args extends unknown[], R>(fn: (tag: string, ...args: Args) => R): (...args: Args) => R;
const fn = pass(<N extends number>(tag: string, n: N, suffix?: boolean) => n);
const ok: 5 = fn(5);
const ok2: 5 = fn(5, true);
const fail: string = fn(5);
fn();
fn("bad");
fn(5, "no");
const many = pass(<T>(tag: string, first: T, ...rest: T[]) => first);
const value: number = many(1, 2, 3);
const bad: string = many(1, 2, 3);
many(1, "bad");`, [2322, 2554, 2345, 2345, 2322, 2345]);

  // Without a returned signature the callback cannot export its local parameters.
  verify(`declare function capture<Args extends unknown[], R>(fn: (...args: Args) => R): R;
const x = capture(<T>(v: T) => v);
const constrained = capture(<N extends number>(v: N) => v);
const right: unknown = x;
const bad: number = x;
const ok: number = constrained;
const no: string = constrained;`, [2322, 2322]);

  // A second callback can consume the first callback's result.
  verify(`declare function chain<Args extends unknown[], R, S>(first: (...args: Args) => R, second: (v: R) => S): (...args: Args) => S;
const chained = chain(<T>(x: T) => x, <T>(x: T) => ({ value: x }));
const ok: number = chained(1).value;
const bad: string = chained(1).value;
const other = chain(<T>(x: T) => ({ value: x }), obj => obj.value);
const yes: string = other("hi");
const nope: number = other("hi");`, [2322, 2322]);

  // A lifted wrapper passed into another wrapper keeps its original positional arguments.
  verify(`declare function pipe<Args extends any[], R>(first: (...xs: Args) => R): (...xs: Args) => R;
declare function pipe<Args extends any[], R, S>(first: (...xs: Args) => R, next: (x: R) => S): (...xs: Args) => S;
declare function enclose<V>(value: V): { item: V };
declare function wrap<T>(item: T): T[];
const composed: <T>(item: T) => { item: T[] } = pipe(wrap, pipe(enclose));
const inferred = pipe(wrap, pipe(enclose));
const ok: number[] = inferred(1).item;
const wrong: string[] = inferred(1).item;
const inferredTwo = pipe(<A, B>(one: A, two: B) => ({ one, two }));
const valid: boolean = inferredTwo("a", true).two;
const invalid: number = inferredTwo("a", true).one;`, [2322, 2322]);

  // Named callback declarations preserve references to the surrounding type parameter too.
  verify(`declare function lift<P extends any[], R>(cb: (...xs: P) => R): (...xs: P) => R;
function capture<A>(outer: A) {
  function inner<A>(x: A) { return { outer, x }; }
  const both = lift(inner);
  const a: A = both(1).outer;
  const b: A = both(1).x;
}`, [2322]);

  // Direct calls without a returned function instantiate local variables at their bounds.
  verify(`declare function call<R, Args extends unknown[]>(fn: (...args: Args) => R, ...xs: Args): R;
const a = call(<N extends number>(n: N) => n, 1);
const literal: 1 = a;
const wrong: string = a;
const c = call(<T>(n: T) => n, 1);
const right: number = c;
const bad: string = c;
call(<N extends number>(n: N) => n, "x");`, [2322, 2322, 2322, 2345]);
});
