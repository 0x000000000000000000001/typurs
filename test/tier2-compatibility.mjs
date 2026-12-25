import { withDiagnostics } from './check-diagnostics.mjs';

withDiagnostics('tier2-compatibility', verify => {
  // 1. Overloaded method projection (Q["select"]) vs explicit function intersection.
  verify(`
interface QueryApi {
  select(): { all: true };
  select<T extends Record<string, number>>(fields: T): T;
}
function wrapApi<Q extends QueryApi>(primary: Q) {
  const select: Q["select"] = (...args: []) => primary.select(...args);
  return select;
}
type Show = (n: number) => string;
type Identity = <T>(item: T) => T;
const badInter: Show & Identity = (x: number) => String(x);
void wrapApi; void badInter;
`, [2322]);

  // 2. Merged interface + class with ReturnType<this["prepare"]>["execute" | "iterator"], Assume<...>, and async generator outer `this`.
  verify(`
interface QueryConfig { execute: unknown; iterator: unknown; }
interface QueryHKT { readonly config: unknown; readonly type: unknown; }
type Equal<X, Y> = (<T>() => T extends X ? 1 : 2) extends (<T>() => T extends Y ? 1 : 2) ? true : false;
type Assume<T, U> = T extends U ? T : U;
abstract class Prepared<T extends QueryConfig> {
  abstract execute(params?: Record<string, unknown>): Promise<T["execute"]>;
  abstract iterator(params?: Record<string, unknown>): AsyncGenerator<T["iterator"]>;
}
type PreparedKind<K extends QueryHKT, C extends QueryConfig, A extends boolean = false> =
  Equal<A, true> extends true
    ? Assume<(K & { readonly config: C })["type"], Prepared<C>>
    : (K & { readonly config: C })["type"];
interface BaseHKT extends QueryHKT {
  type: Prepared<Assume<this["config"], QueryConfig>>;
}
interface QueryBuilder<HKT extends BaseHKT, Row> {
  readonly _: { readonly hkt: HKT; readonly row: Row };
}
class QueryBuilder<HKT extends BaseHKT, Row> {
  prepare(): PreparedKind<this["_"]["hkt"], QueryConfig & { execute: Row[]; iterator: Row }, true> {
    return null as any;
  }
  execute: ReturnType<this["prepare"]>["execute"] = (params) => {
    return this.prepare().execute(params);
  };
  private createIterator = (): ReturnType<this["prepare"]>["iterator"] => {
    const self = this;
    return async function*(params) {
      yield* self.prepare().iterator(params);
    };
  };
  iterator = this.createIterator();
}
declare const qb: QueryBuilder<BaseHKT, { id: number }>;
const okExec: Promise<{ id: number }[]> = qb.execute();
const okIter: AsyncGenerator<{ id: number }> = qb.iterator();
const badExec: Promise<string> = qb.execute();
void okExec; void okIter; void badExec;
`, [2322]);

  // 3. Variance reliability: type-parameter default (QueryPromise.then<R = T>) stays reliable while local constraint touching outer param falls back structurally.
  verify(`
abstract class QueryPromise<T> implements Promise<T> {
  [Symbol.toStringTag] = "QueryPromise";
  catch<R = never>(onRejected?: ((reason: any) => R | PromiseLike<R>) | null): Promise<T | R> { return null as any; }
  finally(onFinally?: (() => void) | null): Promise<T> { return null as any; }
  then<R1 = T, R2 = never>(
    onFulfilled?: ((value: T) => R1 | PromiseLike<R1>) | null,
    onRejected?: ((reason: any) => R2 | PromiseLike<R2>) | null,
  ): Promise<R1 | R2> { return null as any; }
  abstract execute(): Promise<T>;
}
interface ResultHKT { readonly $brand: "H"; readonly row: unknown; readonly type: unknown; }
interface SubResultHKT extends ResultHKT { type: [string[], number]; }
type ResultKind<K extends ResultHKT, R> = (K & { readonly row: R })["type"];
interface PrepConfig { execute: unknown; }
interface PrepHKT { readonly config: unknown; readonly type: unknown; }
type Eq<X, Y> = (<T>() => T extends X ? 1 : 2) extends (<T>() => T extends Y ? 1 : 2) ? true : false;
type Asm<T, U> = T extends U ? T : U;
abstract class Prep<T extends PrepConfig> { abstract execute(p?: Record<string, unknown>): Promise<T["execute"]>; }
type PrepKind<K extends PrepHKT, C extends PrepConfig, A extends boolean = false> =
  Eq<A, true> extends true ? Asm<(K & { readonly config: C })["type"], Prep<C>> : (K & { readonly config: C })["type"];
interface MyPrep extends PrepHKT { type: Prep<Asm<this["config"], PrepConfig>>; }
type AnyUpdateBase = UpdateBase<any, any>;
type UpdatePrepare<T extends AnyUpdateBase> = PrepKind<
  T["_"]["prepared"],
  PrepConfig & { execute: ResultKind<T["_"]["queryResult"], never> },
  true
>;
interface UpdateBase<K extends ResultHKT, P extends PrepHKT> extends QueryPromise<ResultKind<K, never>> {
  readonly _: { readonly queryResult: K; readonly prepared: P };
}
class UpdateBase<K extends ResultHKT, P extends PrepHKT> extends QueryPromise<ResultKind<K, never>> {
  prepare(): UpdatePrepare<this> { return null as any; }
  override execute: ReturnType<this["prepare"]>["execute"] = () => null as any;
}
class Db<K extends ResultHKT, P extends PrepHKT> {
  with(..._q: string[]) {
    function update(): { set(): UpdateBase<K, P> } { return null as any; }
    return { update };
  }
}
abstract class Session<K extends ResultHKT, P extends PrepHKT> {
  abstract transaction<T>(cb: (tx: Db<K, P>) => Promise<T>): Promise<T>;
}
class SubSession extends Session<ResultHKT, MyPrep> {
  override async transaction<T>(cb: (tx: Db<SubResultHKT, MyPrep>) => Promise<T>): Promise<T> { return null as any; }
}
class Req<P extends string = any, I extends Record<string, unknown> = {}> {
  param<P2 extends P = P>(key: P2): string { return key; }
  valid<K extends keyof I>(target: K): I[K] { return null as any; }
}
declare const reqAny: Req<any, any>;
const reqSpecific: Req<"/users", { json: number }> = reqAny;
const reqBack: Req<string, {}> = reqSpecific;
void SubSession; void reqBack;
`, [2416]);

  // 4. Deferred mapped intersection indexing (Partial<Mapped> & Mapped) with union and parameter keys.
  verify(`
type Width = "full" | "long" | "medium" | "short";
type DefaultWidth = "full";
type WidthMap<V> = Partial<{ [W in Width]: V }> & { [W in DefaultWidth]: V };
function buildLookup<DW extends Width, V>(
  formats: Partial<{ [K in Width]: V }> & { [K in DW]: V },
  defaultWidth: DW,
  requested?: Width,
): V {
  const key = requested || defaultWidth;
  return formats[key] || formats[defaultWidth];
}
function badLookup(formats: WidthMap<string>) {
  return formats["missing"];
}
void buildLookup; void badLookup;
`, [7053]);

  // 5. Simplify<T> (mapped type & {}) union distribution and empty remapped domain.
  verify(`
type Simplify<T> = { [K in keyof T]: T[K] } & {};
type Pair = Simplify<{ kind: "num"; v: number } | { kind: "str"; v: string }>;
const p1: Pair = { kind: "num", v: 42 };
const p2: Pair = { kind: "str", v: "ok" };
const pBad: Pair = { kind: "num", v: "wrong" };
type EmptyMapped<T> = { [K in keyof T as never]: T[K] };
const emptyOk: EmptyMapped<{ a: number; b: boolean }> = {};
void p1; void p2; void pBad; void emptyOk;
`, [2322]);

  // 6. Overloaded generic interface call signatures with distinct type-parameter constraints, plus any indexing through conditional/indexed types.
  verify(`
interface Env { Variables?: Record<string, unknown> }
interface Get<E extends Env> {
  <K extends keyof E["Variables"]>(key: K): E["Variables"][K];
  <K extends string>(key: K): K extends keyof E["Variables"] ? E["Variables"][K] : unknown;
}
class Ctx<E extends Env = any> {
  get: Get<E> = (key: any) => key;
}
class ConcreteCtx extends Ctx<{ Variables: { count: number; flag: boolean } }> {
  readCount(): number { return this.get("count"); }
  readFlag(): boolean { return this.get("flag"); }
  badCount(): string { return this.get("count"); }
}
void ConcreteCtx;
`, [2322]);

  // 7. Union-discriminated intersection keyof depends on generic parameter.
  verify(`
type Kind = "a" | "b";
type Tagged<T extends Kind> = { kind: T } & ({ kind: "a"; a: number } | { kind: "b"; b: string });
type Mapped<T> = { [K in keyof T]: T[K] };
declare let ma: Mapped<Tagged<"a">>;
declare let mb: Mapped<Tagged<"b">>;
ma = mb;
const okA: number = ma.a;
const okB: string = mb.b;
void okA; void okB;
`, [2741]);

  // 8. Indexed and parameter bounds assignable to never, plus literal intersection context preservation with any.
  verify(`
type ParseOut<T> = { ok: true; value: T } | { ok: false };
abstract class Schema<Out> {
  readonly _out!: Out;
  abstract parse(): ParseOut<Out>;
}
class NeverSchema extends Schema<never> {
  parse(): ParseOut<this["_out"]> { return { ok: false }; }
}
class NumSchema extends Schema<number> {
  parse(): ParseOut<never> { return { ok: false }; }
}
const ctxInter: (() => { a: 1 }) & (() => { a: any }) = () => ({ a: 1 });
const ctxBad: (() => { a: 1 }) & (() => { a: any }) = () => ({ a: 2 });
void NeverSchema; void NumSchema; void ctxInter; void ctxBad;
`, [2322]);

  // 9. Rest-parameter callback variance (Bus<[name: string]> <: Bus<[string, boolean]>) and built-in generic arity mismatch (Generator<never, T>).
  verify(`
interface Bus<Args extends unknown[]> {
  emit(...args: Args): void;
}
declare const b1: Bus<[name: string]>;
const b2: Bus<[string, boolean]> = b1;
const bBad: Bus<[number]> = b1;
type Task<T> = Generator<never, T>;
function checkTask<T>(t: Task<T>): Generator<never, T, unknown> { return t; }
function badTask(t: Task<string>): Generator<never, number, unknown> { return t; }
void b2; void bBad; void checkTask; void badTask;
`, [2322, 2322]);

  // 10. Conditional upper bound inside property access and indexed validation (Assume<T, Obj>["_"]).
  verify(`
type AssumeObj<T, U> = T extends U ? T : U;
interface Aliased<T = unknown> { readonly _: { readonly brand: "aliased"; readonly type: T } }
function readAliased<T>(x: AssumeObj<T, Aliased<number>>) {
  const t: number = x._.type;
  const bad: string = x._.type;
  return [t, bad];
}
function checkIndexed<T extends Aliased<string>>(x: AssumeObj<T, Aliased>["_"]["brand"]) {
  const ok: "aliased" = x;
  return ok;
}
void readAliased; void checkIndexed;
`, [2322]);

  // 11. Union-constrained type parameter cast comparability, Required/Partial/Readonly variance, void return covariance fallback, and RemapRecord as-clause.
  verify(`
interface BaseA { foo(): string; }
interface SubB extends BaseA { bar(): number; }
interface OtherC { baz(): boolean; }
declare function isC(x: unknown): x is OtherC;
function castUnionOk<T extends BaseA | OtherC>(x: T) {
  const a = isC(x) ? x.baz() : (x as SubB).bar();
  const b = (x as SubB).bar();
  return [a, b];
}
function castSingleBad<T extends BaseA>(x: T, b: SubB) {
  const e1 = x as SubB;
  const e2 = b as T;
  return [e1, e2];
}
function castToUnionParamBad<T extends BaseA | OtherC>(_x: T, b: SubB) {
  return b as T;
}
interface ReqBox<T> { a: Required<T>; }
declare let reqA: ReqBox<{ a?: 1; x: 1 }>;
declare let reqB: ReqBox<{ b?: 1; x: 1 }>;
reqA = reqB;
interface PartBox<T> { new (s: Partial<T>): Partial<T>; }
declare let partA: PartBox<{ a: number; b: string }>;
declare let partB: PartBox<{ a: number; c: boolean }>;
partA = partB;
interface RetBox<T> { x(): T; }
class RetParent { get(): RetBox<void> { return { x() {} }; } }
class RetChild extends RetParent { get(): RetBox<number> { return { x() { return 1; } }; } }
type RemapRec<K extends keyof any, V> = { [_ in never as K]: V };
interface BadExt<K extends keyof any, V> extends RemapRec<K, V> {}
void castUnionOk; void castSingleBad; void castToUnionParamBad; void reqA; void partA; void RetChild;
`, [2352, 2352, 2352, 2322, 2312]);

  // 12. Generic class method overloads erase own signature type parameters before comparing return types and parameters.
  verify(`
interface InvBox<T> { get(): T; set: (v: T) => void; }
type Fields = Record<string, string | number>;
class OverloadedBuilder {
  selectAny(): InvBox<undefined>;
  selectAny<T extends Fields>(fields: T): InvBox<T>;
  selectAny(fields?: Fields): InvBox<any> { return null as any; }

  selectNarrow(): InvBox<undefined>;
  selectNarrow<T extends Fields>(fields: T): InvBox<T>;
  selectNarrow(fields?: Fields): InvBox<Fields | undefined> { return null as any; }

  accept<T extends number>(x: T): void;
  accept(x: string): void { void x; }

  wrap<T extends { a: string }>(x: T): T;
  wrap(x: { a: number }): { a: number } { return x; }

  badRet<T extends number>(x: T): string;
  badRet(x: number): number { return x; }

  badParam(x: number): void;
  badParam(x: string): void { void x; }
}
void OverloadedBuilder;
`, [2394, 2394, 2394]);

  // 13. Concrete conditional type-alias extractors reduce directly rather than comparing unreduced recursive input schemas.
  verify(`
type Out<T> = T extends { _meta: { out: any } } ? T["_meta"]["out"] : unknown;
interface CheckFn<V> { (value: V): void; }
interface SchemaA<O> {
  _meta: { out: O };
  check(fn: CheckFn<Out<this>>): this;
  tagA: "a";
}
interface SchemaB<O> {
  _meta: { out: O };
  check(fn: CheckFn<Out<this>>): this;
  tagB: "b";
}
declare const okVal: Out<SchemaA<{ kty: "OKP"; x: string }>>;
const okTarget: Out<SchemaB<{ kty: "OKP"; x: string } | { kty: "EC"; y: number }>> = okVal;
declare const badVal: Out<SchemaA<{ kty: "RSA"; n: number }>>;
const badTarget: Out<SchemaB<{ kty: "OKP"; x: string } | { kty: "EC"; y: number }>> = badVal;
const okNum: Out<SchemaB<number | boolean>> = (0 as unknown as Out<SchemaA<number>>);
const badStr: Out<SchemaB<number>> = ("" as unknown as Out<SchemaA<string>>);
void okTarget; void badTarget; void okNum; void badStr;
`, [2322, 2322]);

  // 14. Two-pass union type-predicate narrowing (drop non-matching arms when another arm matches, intersect only as fallback) and for...in indexing on generic mapped types.
  verify(`
interface Item { id(): string; }
interface Extra { tag: number; }
declare function isExtra(x: unknown): x is Extra;
function ensureArray(x: Item | Item[]): Item[] {
  if (!Array.isArray(x)) {
    x = [x];
  }
  return x;
}
function narrowSingle(x: Item): number {
  if (isExtra(x)) {
    return x.tag + x.id().length;
  }
  return 0;
}
function mapForIn<T, K extends keyof T>(obj: { [P in K]: T[P] }, k: K) {
  let k1: K;
  for (k1 in obj) {
    const v1 = obj[k1];
    void v1;
  }
  for (let k2 in obj) {
    const v2 = obj[k2];
    const bad: number = k2;
    void v2; void bad;
  }
  return k;
}
void ensureArray; void narrowSingle; void mapForIn;
`, [2322]);
});
