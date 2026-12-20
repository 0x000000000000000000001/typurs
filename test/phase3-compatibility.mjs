import { withDiagnostics } from './check-diagnostics.mjs';

withDiagnostics('phase3-compatibility', verify => {
  // Generic intersection instantiation preserves non-generic object members.
  verify(`
interface ErrCtor {
  new <T>(value: T): { value: T };
}
declare const Err: ErrCtor & { tag: string };
type NumErr = typeof Err<number>;
declare const ctor: NumErr;
const ok: { value: number } = new ctor(1);
const bad: { value: string } = new ctor(1);
`, [2322]);

  // Capture-avoiding alpha-renaming prevents outer type parameter capture.
  verify(`
interface IList<T> {
  map<U>(fn: (x: T) => U): IList<U>;
}
function lift<U>(xs: IList<U>): IList<number> {
  return xs.map(x => {
    const same: U = x;
    return same ? 1 : 0;
  });
}
function badLift<U>(xs: IList<U>): IList<string> {
  return xs.map(x => 1);
}
`, [2322]);

  // Generic method override constraint relaxation in Method mode.
  verify(`
interface BaseSnap {
  child(path: string): BaseSnap;
}
interface TypedSnap<T> extends BaseSnap {
  child<U extends Extract<keyof T, string>>(path: U): TypedSnap<T[U]>;
}
interface BadSnap<T> extends BaseSnap {
  child<U extends number>(path: U): BaseSnap;
}
`, [2430]);

  // Deferred mapped-type equality, intersection-to-mapped, and enum product reduction.
  verify(`
type Attrs<K extends keyof any> = { [P in K]: string };
class Query<A extends Attrs<keyof A>> {
  join<B extends Attrs<keyof B>>(other: B): Query<A & B> {
    return {} as Query<A & B>;
  }
}
enum Kind { A, B }
type Tagged<T extends Kind> = { kind: T } & ({ kind: Kind.A; a: number } | { kind: Kind.B; b: boolean });
type MappedTagged<T extends Kind> = { [K in keyof Tagged<T>]: string };
const okA: MappedTagged<Kind.A> = { kind: "a", a: "ok" };
const okB: MappedTagged<Kind.B> = { kind: "b", b: "ok" };
const badA: MappedTagged<Kind.A> = { kind: "a", b: "no" };
declare let ma: MappedTagged<Kind.A>;
declare let mb: MappedTagged<Kind.B>;
ma = mb;
`, [2353, 2741]);

  // Homomorphic mapped type over a union of tuples is comparable to an empty array.
  verify(`
type MappedTuple<T> = { [P in keyof T]: T[P] extends string ? boolean : null };
function f1<T extends [number] | [string]>() {
  const a: any[] = [] as MappedTuple<T>;
  const b: readonly any[] = [] as MappedTuple<T>;
}
function f2<T extends [number] | readonly [string]>() {
  const a: any[] = [] as MappedTuple<T>;
  const b: readonly any[] = [] as MappedTuple<T>;
}
`, [2322]);

  // Filter conditionals (Extract) for indexed access and generic call inference.
  verify(`
function getStr<T, K extends keyof T>(obj: T, key: Extract<K, string>): T[K] {
  return obj[key];
}
function getStr2<T, K extends Extract<keyof T, string>>(obj: T, key: K): T[K] {
  return obj[key];
}
const sym = Symbol();
interface Row { first: string; second: number; [sym]: string }
declare const row: Row;
const a: string = getStr(row, "first");
const b: string = getStr2(row, "first");
const c: string = getStr(row, sym);
const d: string = getStr2(row, sym);
`, [2345, 2322, 2345]);

  // Contextual typing across intersection of index signature and mapped constraint.
  verify(`
declare function makeSlice<T>(reducers: { [k: string]: (state: string) => void } & { [K in keyof T]: object }): void;
makeSlice({
  inc(s) {
    const n: number = s.length;
  },
});
`, []);

  // Concise zero-parameter arrow vs mismatched arity in call argument position.
  verify(`
function produce<T>(fn: () => T) {}
produce<Date>(() => undefined);
function consume(fn: (x: string) => string) {}
const id = (x: string) => x;
consume(() => id);
`, [2322, 2345]);

  // Self-referencing class expression preserves private member identity.
  verify(`
const Box = class {
  #val = this.#get();
  #get() { return 1; }
  static make() { return new Box(); }
  read() { return this.#val; }
};
Box.make().read();
Box.make().#get;
Box.make().#val;
`, [18013, 18013]);

  // Class + interface merging satisfies inherited abstract members and checks base conflicts.
  verify(`
abstract class Base { abstract value: number; }
class Good extends Base {}
interface GoodProps { value: number; }
interface Good extends GoodProps {}
new Good().value;

class Bad extends Base {}
interface BadProps { value: string; }
interface Bad extends BadProps {}
`, [2320]);

  // Static field initializers reading forward-declared enum, const object, and namespace.
  verify(`
class Holder {
  static a = ForwardEnum.X;
  static b = ForwardObj.X;
  static c = ForwardNs.X;
}
enum ForwardEnum { X }
const ForwardObj = { X: 1 };
namespace ForwardNs { export let X = 1; }
`, [2450, 2729, 2448, 2729, 2729]);

  // Bivariant instantiated generic methods vs covariant callback methods.
  verify(`
interface A { a: string }
interface B extends A { b: string }
interface PromiseLike2<T> { then(cb: (value: T) => void): void }
declare let pa: PromiseLike2<A>;
declare let pb: PromiseLike2<B>;
pa = pb;
pb = pa;

type Setter1<T> = { set(value: T): void };
type Setter2<T> = { set(value: T): void };
declare let s1: Setter1<(x: unknown) => void>;
declare let s2: Setter2<(x: string) => void>;
s1 = s2;
s2 = s1;
`, [2322]);

  // Destructuring nullability, rest-tuple inference, boxed constraint common type, and do-while flow.
  verify(`
const {} = undefined;
const {} = null;
const {}: undefined = 1;
function takeTuple([a, b, [[c]], ...rest]) {}
takeTuple([1, 2, [["ok"]], true, false]);
takeTuple([1, 2, 3, true]);
takeTuple([1, 2]);
enum NumE { A, B }
function takeNums<T extends Number>(...xs: T[]) {}
takeNums(1, 2, 3, NumE.A);
`, [2532, 2531, 2532, 7031, 7031, 7031, 7031, 2322, 2345]);

  verify(`
declare let flag: boolean;
function loopBreak() {
  let x: string | number = "";
  do {
    x = 1;
    break;
  } while (flag);
  const ok: number = x;
  const bad: string = x;
}
function loopTest() {
  let x: string | number = 1;
  do {
    x = "";
  } while (x = x.length);
  const n: number = x;
  const bad: string = x;
}
function loopBody() {
  let x: string | number = "";
  do {
    if (flag) { x = 1; break; }
  } while (flag);
  const ok: string | number = x;
}
`, [2322, 2322]);

  // Instantiation expressions with instanceof and assignment, qualified enum properties, and type defaults.
  verify(`
declare class Wrap<T> { v: T }
declare const u: unknown;
u instanceof Wrap;
u instanceof Wrap<number>;
u instanceof (Wrap<number>);
Wrap<number> instanceof Object;
let fn: <T>() => T;
fn<number> = () => 1 as any;
`, [2848, 2848, 2454, 2364]);

  verify(`
enum Palette { Red, Blue }
type PObj = typeof Palette;
let a: Palette.Red.toString;
let b: PObj.Red.toString;
let c: PObj.Red["toString"];
`, [2749, 2713, 2713]);

  verify(`
type F = ({ x = 0 }: { x?: number }) => void;
type G = (a: number = 1) => void;
type H = { get foo() { return 1 } };
`, [2371, 2371, 1183]);

  verify(`
function badMap<T extends { [P in T]: number }>(x: T) {}
class BaseC<T> { bar: T; constructor(v: T) { this.bar = v; } }
class NextC<C extends { p: any }, T = C["p"]> extends BaseC<T> {}
class SelfC extends NextC<SelfC> { p: { ok: true } = { ok: true }; }
`, [2313, 2313, 2310]);

  verify(`
function callWithValueTypeArg() {
  var fn: any, val: any;
  fn<val>(1);
}
`, [2347, 2749]);
});
