import { withDiagnostics } from './check-diagnostics.mjs';

withDiagnostics('conditional-infer-intersections', verify => {
  // An intersection can supply an inferred field from either side.
  verify(`type Result<M> = M extends { key: infer X } ? { tag: X } : { tag: never };
interface Host {
  run(n: number): void;
}
declare const one: Result<Host & { key: Host }>;
declare const two: Result<{ key: Host } & Host>;
const a: Host = one.tag;
const b: string = one.tag;
const c: Host = two.tag;
const d: number = two.tag;
one.tag.run(1);
one.tag.run(false);
two.tag.run(true);
const no: never = one.tag;`, [2322, 2322, 2345, 2345, 2322]);

  // Follow aliases and inherited members without changing the type of the field.
  verify(`type PickValue<M> = M extends { key: infer X } ? X : never;
type Flag = { other: boolean };
type Item<T> = Flag & { key: T };
interface Value {
  key: number;
}
interface Customer extends Flag, Value {}
declare const a: PickValue<Item<number>>;
declare const b: PickValue<Value & Flag>;
declare const c: PickValue<Customer>;
const ok: number = a;
const x: string = a;
const y: string = b;
const z: string = c;
const fail: PickValue<Item<number>> = "no";
const yes: PickValue<Item<number>> = 123;
a.toUpperCase();`, [2322, 2322, 2322, 2322, 2339]);

  // Separate properties provide distinct captures. Repeated variables combine their evidence.
  verify(`type Pair<M> = M extends { x: infer A; y: infer B } ? [A, B] : never;
type Same<M> = M extends { x: infer U; y: infer U } ? U : never;
type Many = { x: number } & { y: string };
declare const pair: Pair<Many>;
const first: number = pair[0];
const other: string = pair[1];
const bad: string = pair[0];
const bad2: boolean = pair[1];
const bad3: Pair<Many> = ["x", "s"];
const num: Same<Many> = 1;
const str: Same<Many> = "ok";
const no: Same<Many> = false;
const no2: Pair<{ x: number } & { other: string }> = [1, "x"];`, [2322, 2322, 2322, 2322, 2322]);

  // Duplicate property declarations are intersected before their types are captured.
  verify(`type Choice<T> = T extends { key: infer X } ? X : false;
type App = { key: string } & { key: "one" };
declare const x: Choice<App>;
const ok: "one" = x;
const bad: "two" = x;
const other: Choice<App> = "two";
type Items = { key: { n: number } } & { key: { s: string } };
declare const i: Choice<Items>;
const o: number = i.n;
const p: string = i.s;
const q: string = i.n;
const absent: Choice<{ a: 1 } & { b: 2 }> = true;
const impossible: Choice<{ key: string } & { key: number }> = false;`, [2322, 2322, 2322, 2322, 2322]);

  // Named patterns, nested records and tuple wrappers retain the same inference.
  verify(`type Box<T> = { key: T };
type Via<T> = T extends Box<infer V> ? V : "none";
type Nest<T> = T extends { node: { key: infer V } } ? V : "none";
type Tuple<T> = [T] extends [{ key: infer V }] ? V : "none";
type Flag = { changed: boolean };
type Shape = Flag & Box<number>;
declare const via: Via<Shape>;
declare const nested: Nest<{ node: Shape }>;
declare const tuple: Tuple<Shape>;
const a: string = via;
const b: string = nested;
const c: string = tuple;
const ok: number = via;
const ok2: number = nested;
const ok3: number = tuple;`, [2322, 2322, 2322]);

  // Infer constraints and optionality still control branch selection.
  verify(`type Get<T> = T extends { key: infer V extends number } ? V : false;
type Optional<T> = T extends { key?: infer V } ? V : false;
type Flag = { more: string };
type K = Flag & { key: 42 };
type O = Flag & { key?: 42 };
declare const a: Get<K>;
declare const b: Optional<O>;
const yes: 42 = a;
const no: false = a;
const y: 42 = b;
const n: string = b;
const notNum: Get<Flag & { key: "x" }> = false;
const invalid: Get<Flag & { key: "x" }> = 1;
const opt: Get<O> = false;
const optional: Optional<K> = "x";`, [2322, 2322, 2322, 2322]);

  // Arrays, functions and primitives can carry additional object properties.
  verify(`type Get<T> = T extends { key: infer V } ? V : false;
type Mixed = string & { key: number };
type Callable = (() => void) & { key: number };
type Tagged = number[] & { key: number };
declare const a: Get<Mixed>, b: Get<Callable>, c: Get<Tagged>;
const one: number = a;
const two: number = b;
const three: number = c;
const wrong1: string = a;
const wrong2: string = b;
const wrong3: string = c;`, [2322, 2322, 2322]);

  // Distribute unions before gathering evidence and discard impossible discriminants.
  verify(`type Key<T> = T extends { key: infer K } ? K : false;
type Alias<T> = { key: T };
type Flag = { changed: boolean };
type Union = (Flag & Alias<number>) | ({ x: 1 } & Alias<string>);
const one: Key<Union> = 2;
const two: Key<Union> = "two";
const three: Key<Union> = false;
const four: Key<Union> = null;
type Conflict = { kind: "a"; key: number } & { kind: "b"; other: boolean };
const bad: Key<Conflict> = false;
const bad2: Key<Conflict> = 1;
type Never = { key: string } & { key: number };
const bad3: Key<Never> = "x";`, [2322, 2322, 2322, 2322, 2322]);

  // An inferred member cannot satisfy a separate requirement that is missing or incompatible.
  verify(`type Flag = { extra: string };
type Test<M> = M extends { key: infer X; flag: true } ? X : false;
type Good = Flag & { key: number } & { flag: true };
type Bad = Flag & { key: number } & { flag: false };
const a: Test<Good> = false;
const b: Test<Good> = 1;
const c: Test<Bad> = false;
const d: Test<Bad> = 1;
const e: Test<Flag & { key: boolean }> = true;
declare function use(x: Test<Good>): void;
use("no");`, [2322, 2322, 2322, 2345]);

  // Computed keys and nested infer scopes keep their binding identities.
  verify(`declare const key: unique symbol;
type Value<T> = T extends { [key]: infer X } ? X : "other";
type D = { other: string } & { [key]: number };
const good: Value<D> = 123;
const bad: Value<D> = "x";
type Nested<T> = T extends { entry: infer X } ? (X extends { key: infer X } ? X : null) : false;
type A = { x: string } & { entry: { changed: boolean } & { key: 42 } };
const no: Nested<A> = false;
const ok: Nested<A> = 42;
const wrong: Nested<A> = "hi";`, [2322, 2322, 2322]);

  // Signatures nested in a property expose their inputs and result.
  verify(`type Handler<T> = T extends { fn: (item: infer A) => infer R } ? [A, R] : never;
type Source = { a: number } & { fn: (arg: string) => number };
const x: Handler<Source> = ["s", 1];
const y: Handler<Source> = [1, "s"];
type Nested<T> = T extends { key: infer K; raw: infer K } ? K : false;
type Overlap = { key: string; raw: boolean } & { key: "literal" };
const ok: Nested<Overlap> = "literal";
const also: Nested<Overlap> = true;
const fail: Nested<Overlap> = "no";`, [2322, 2322, 2322]);

  // A missing optional member leaves its capture at the declared bound or unknown.
  verify(`type Optional<T> = T extends { a: number; key?: infer V } ? V : false;
type Bound<T> = T extends { a: number; key?: infer V extends number } ? V : false;
type T = { a: number } & { b: string };
declare const value: Optional<T>;
const a: string = value;
const b: unknown = value;
value.toUpperCase();
declare const bounded: Bound<T>;
const x: number = bounded;
const y: false = bounded;
const z: string = bounded;
bounded.toFixed();
type Repeat<T> = T extends { x: infer U; y?: infer U } ? U : false;
const other: Repeat<{ x: string } & { z: boolean }> = 1;
type Source = { a: number } & { key?: boolean };
declare const opt: Optional<Source>;
const ok: boolean = opt;
const invalid: string = opt;`, [2322, 18046, 2322, 2322, 2322, 2322]);

  // The distributed variable retains the full intersection after the required field is selected.
  verify(`type Key<T> = T extends { key: infer K } ? K : "none";
type A = { key: "a" } & { b: true };
type B = { key: "b" } & { b: false };
type Test<T> = T extends { key: infer K } ? [T, K] : never;
declare const x: Test<A>;
const a: true = x[0].b;
const b: false = x[0].b;
const c: "a" = x[1];
const d: "b" = x[1];`, [2322, 2322]);

  // The optional marker absorbs undefined from a union but retains an explicitly undefined field.
  verify(`type Optional<T> = T extends { key?: infer X } ? X : false;
type M = string & { key?: number };
declare const value: Optional<M>;
const n: number = value;
const x: string = value;
const xx: Optional<M> = undefined;
type A = { x: number } & { key?: number };
const z: Optional<A> = undefined;
type B = (() => void) & { key?: number };
const y: Optional<B> = undefined;
type WithAlias = number | undefined;
type Full = { key: WithAlias } & { x: string };
const typed: Optional<Full> = undefined;
const u: Optional<{ key: undefined } & { extra: boolean }> = undefined;`, [2322, 2322, 2322, 2322, 2322]);
});
