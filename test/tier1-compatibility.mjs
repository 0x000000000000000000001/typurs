import { withDiagnostics } from './check-diagnostics.mjs';

withDiagnostics('tier1-compatibility', verify => {
  // 1. Tuple-constrained generic literal preservation vs primitive-constrained tuple widening.
  verify(`
const arrayToEnum = <T extends string, U extends [T, ...T[]]>(
  items: U
): { [k in U[number]]: k } => {
  const obj: any = {};
  for (const item of items) obj[item] = item;
  return obj as any;
};
const Codes = arrayToEnum(["alpha", "beta"]);
const ok: "alpha" = Codes.alpha;
const bad: "beta" = Codes.alpha;
declare function wideTuple<U extends [string, ...string[]]>(items: U): U;
const w = wideTuple(["alpha", "beta"]);
const wBad: ["alpha", "beta"] = w;
void ok; void bad; void wBad;
`, [2322, 2322]);

  // 2. Discriminated union inside an intersection: control-flow narrowing, object spread, and weak-type check.
  verify(`
type OmitKeys<T, K extends string> = Pick<T, Exclude<keyof T, K>>;
type StripPath<T extends object> = T extends any ? OmitKeys<T, "path"> : never;
type IssueA = { path: string[]; code: "a"; count: number };
type IssueB = { path: string[]; code: "b"; text: string };
type IssueC = { path: string[]; code: "c"; flag: boolean };
type Issue = (IssueA | IssueB | IssueC) & { fatal?: boolean; message: string };
type IssueData = StripPath<IssueA | IssueB> & { path?: string[]; message?: string };

function describe(issue: Issue): string {
  if (issue.code === "a") {
    return String(issue.count);
  } else if (issue.code === "b") {
    return issue.text;
  } else {
    return issue.flag ? issue.message : "";
  }
}
function exhaust(issue: (IssueA | IssueB) & { message: string }): string {
  if (issue.code === "a") return String(issue.count);
  if (issue.code === "b") return issue.text;
  const unreachable: never = issue;
  return unreachable;
}
function materialize(d: IssueData): Issue {
  return { ...d, path: [], message: "ok" };
}
function checkNested(p: { issueData: IssueData }) { return p; }
checkNested({ issueData: { code: "a", count: 1 } });
checkNested({ issueData: { code: "a", text: "wrong" } });
void describe; void exhaust; void materialize;
`, [2353]);

  // 3. Nested union alias contextual typing and member-path discriminant selection.
  verify(`
type OK<T> = { status: "valid"; value: T };
type DIRTY<T> = { status: "dirty"; value: T };
type INVALID = { status: "aborted" };
type SyncRet<T> = OK<T> | DIRTY<T> | INVALID;
type ParseRet<T> = SyncRet<T> | Promise<SyncRet<T>>;

function makeValid(p: Promise<SyncRet<number>>): ParseRet<number> {
  return p.then((r) => ({ status: "valid", value: r.status === "valid" ? r.value : 0 }));
}
function makeBad(): ParseRet<number> {
  const bad = { status: "other", value: 1 };
  return bad;
}
void makeValid; void makeBad;
`, [2322]);

  // 4. Overloaded method .bind(this) preserves all overloads on 1-arg bind and uses last overload on partial bind.
  verify(`
class Binder {
  m(x: string): string;
  m(x: number): number;
  m(x: string | number): string | number { return x; }
  constructor() {
    this.m = this.m.bind(this);
    const okNum: () => number = this.m.bind(this, 1);
    const badStr: () => string = this.m.bind(this, "x");
    void okNum; void badStr;
  }
}
void Binder;
`, [2322, 2345]);

  // 5. override on Object.prototype and Function.prototype inherited members.
  verify(`
class Base {}
class Sub extends Base {
  override toString() { return "ok"; }
  static override toString() { return "static-ok"; }
  override missingMethod() { return 1; }
}
void Sub;
`, [4113]);

  // 6. typeof property narrowing for "object" and never-returning call terminating control flow.
  verify(`
function assertNever(_x: never): never { throw new Error(); }
type Validation = "email" | { includes: string; position?: number } | { startsWith: string };
function format(x: { v: Validation }): string {
  let msg: string;
  if (typeof x.v === "object") {
    if ("includes" in x.v) {
      msg = x.v.position !== undefined ? String(x.v.position) : x.v.includes;
    } else if ("startsWith" in x.v) {
      msg = x.v.startsWith;
    } else {
      assertNever(x.v);
    }
  } else {
    msg = x.v;
  }
  return msg;
}
function missingReturn(flag: boolean): string {
  if (flag) return "ok";
}
void format; void missingReturn;
`, [2366]);

  // 7. Polymorphic this inside generic interface argument and class override with this["_output"].
  verify(`
interface Def<T> { schema: T }
abstract class Base<Out, D = any> {
  readonly _output!: Out;
  readonly _def: D;
  constructor(def: D) { this._def = def; }
  abstract parse(x: number): { status: "ok"; value: Out } | { status: "bad" };
  wrap(): Wrap<this, Out> {
    return new Wrap({ schema: this });
  }
}
class Wrap<T extends Base<any, any>, Out = T["_output"]> extends Base<Out, Def<T>> {
  parse(x: number): { status: "ok"; value: Out } | { status: "bad" } { return { status: "bad" }; }
}
type Ret<T> = { status: "ok"; value: T } | { status: "bad" };
class NeverBase extends Base<never, { kind: "never" }> {
  parse(x: number): Ret<this["_output"]> { return { status: "bad" }; }
}
class StrBase extends Base<string, { kind: "str" }> {
  parse(x: number): Ret<string> { return { status: "ok", value: "" }; }
}
type KeyBase = Base<string | number | symbol, any>;
const okKey: KeyBase = new StrBase({ kind: "str" });
const badKey: Base<number, any> = new StrBase({ kind: "str" });
void okKey; void badKey; void NeverBase;
`, [2322]);

  // 8. Promise.then Awaited flattening and async return contextual generic inference.
  verify(`
class Box<T = any> { readonly _t!: T; }
type SyncR<T> = { ok: true; data: T } | { ok: false };
type ParseR<T> = SyncR<T> | Promise<SyncR<T>>;
type SafeR<I, O> = { ok: true; data: O } | { ok: false; err: Box<I> };
declare function handle<I, O>(r: SyncR<O>): { ok: true; data: O } | { ok: false; err: Box<I> };
async function safe<I, O>(r: SyncR<O>): Promise<SafeR<I, O>> {
  return handle(r);
}
function flattenThen(p: Promise<SyncR<number>>, next: (x: SyncR<number>) => ParseR<number>): ParseR<number> {
  return p.then((d) => next(d));
}
function badThen(p: Promise<number>): Promise<string> {
  return p.then((n) => n);
}
void safe; void flattenThen; void badThen;
`, [2322]);

  // 9. for...of post-loop narrowing invalidation, generic tuple iteration, Set<T[number]>, and T[number] writes.
  verify(`
function loopMutation(items: number[]): number {
  let found: { v: number } | undefined = undefined;
  for (const n of items) {
    if (n > 0 && !found) found = { v: n };
  }
  if (found) return found.v;
  return 0;
}
class TupleSet<T extends [string, ...string[]]> {
  #cache: Set<T[number]> | undefined;
  values!: T;
  get options() { return this.values; }
  has(x: string): boolean {
    if (!this.#cache) this.#cache = new Set(this.values);
    return this.#cache.has(x as any);
  }
  collect(): Map<string, T[number]> {
    const m: Map<string, T[number]> = new Map();
    for (const v of this.options) m.set(v, v);
    return m;
  }
  badWrite(n: number): T[number] { return n; }
}
void loopMutation; void TupleSet;
`, [2322]);

  // 10. Mapped/indexed constraints (noNever, Exactly mask indexing, ReturnType on conditional bound, FilterEnum, constrained overload).
  verify(`
interface Item { readonly tag: string }
interface WrapItem<T extends Item> extends Item { readonly inner: T }
type Shape = { [k: string]: Item };
type Exactly<T, X> = T & Record<Exclude<keyof X, keyof T>, never>;
type noNeverKeys<T> = { [k in keyof T]: [T[k]] extends [never] ? never : k }[keyof T];
type noNever<T> = { [k in noNeverKeys<T>]: k extends keyof T ? T[k] : never };
interface Container<T extends Shape> { readonly shape: T }
type PartialMask<T extends Shape, Mask> = Container<noNever<{ [k in keyof T]: k extends keyof Mask ? WrapItem<T[k]> : T[k] }>>;
function readMask<T extends Shape, Mask extends Exactly<{ [k in keyof T]?: true }, Mask>>(mask: Mask, key: string) {
  return mask[key];
}
type InnerFn<Args extends { _o: any }, Ret extends { _i: any }> =
  Args["_o"] extends Array<any> ? (...args: Args["_o"]) => Ret["_i"] : never;
function checkReturn<Args extends { _o: any }, Ret extends { _i: any }, F extends InnerFn<Args, Ret>>(fn: F): ReturnType<F> {
  return null as any;
}
type Writeable<T> = { -readonly [P in keyof T]: T[P] };
class EnumWrap<T extends [string, ...string[]]> { values!: T; }
function makeEnum<U extends string, T extends Readonly<[U, ...U[]]>>(v: T): EnumWrap<Writeable<T>>;
function makeEnum<U extends string, T extends [U, ...U[]]>(v: T): EnumWrap<T>;
function makeEnum(v: [string, ...string[]]) { return new EnumWrap(); }
function badOverload(x: string): number;
function badOverload(x: number): string { return String(x); }
type FilterEnum<Values, ToExclude> = Values extends []
  ? []
  : Values extends [infer Head, ...infer Rest]
  ? Head extends ToExclude ? FilterEnum<Rest, ToExclude> : [Head, ...FilterEnum<Rest, ToExclude>]
  : never;
function useFilter<T extends [string, ...string[]], E extends readonly [T[number], ...T[number][]]>(x: FilterEnum<T, E[number]>) {
  const ok: Readonly<[string, ...string[]]> = x;
  return ok;
}
void readMask; void checkReturn; void makeEnum; void badOverload; void useFilter;
`, [2394]);

  // 11. Ternary object spread contextual typing and empty-object fallback subsumption.
  verify(`
type ErrMsg = string | { message?: string };
const errToObj = (m?: ErrMsg) => (typeof m === "string" ? { message: m } : m || {});
const okMsg: string | undefined = errToObj("hi").message;
interface Opts { errorMap?: (issue: string, ctx: number) => { message: string } }
declare function configure(o: Opts): void;
function withErr(msg?: ErrMsg) {
  configure({
    ...(msg !== undefined ? { errorMap: (issue, ctx) => ({ message: errToObj(msg).message ?? issue + ctx }) } : {}),
  });
}
void okMsg; void withErr;
`, []);

  // 12. Variadic tuple spread of never and distributive vs non-distributive conditional constraints.
  verify(`
type SpreadNever = [string, ...never];
declare const sn: SpreadNever;
const okNever: number = sn;
type ContraDist<T> = T extends string ? (x: T) => void : never;
type ContraNonDist<T> = [T] extends [string] ? (x: T) => void : never;
type FilterRec<V, E> = V extends []
  ? []
  : V extends [infer H, ...infer R]
  ? H extends E ? FilterRec<R, E> : [H, ...FilterRec<R, E>]
  : never;
function checkDist<T extends string, S extends [string, ...string[]], E extends string>(
  a: ContraDist<T>,
  b: ContraNonDist<T>,
  c: FilterRec<S, "a">,
  d: FilterRec<S, E>
) {
  const f1: (x: string) => void = a;
  const f2: (x: string) => void = b;
  const f3: number = c;
  const f4: [string, ...string[]] = d;
  void f1; void f2; void f3; void f4;
}
void okNever; void checkDist;
`, [2322, 2322]);

  // 13. Non-distributive union-source conditional inference across implementing classes.
  verify(`
interface Format { key: string; payload: unknown }
interface FmtA extends Format { key: "a"; payload: { alpha: number } }
interface FmtB extends Format { key: "b"; payload: { beta: string } }
interface Proto<Fs extends Format[] = Format[]> {
  run(opts: { formats: Fs }): { result: Fs };
}
class ProtoV1 implements Proto<[FmtA]> {
  run(opts: { formats: [FmtA] }): { result: [FmtA] } { return { result: opts.formats }; }
}
class ProtoV2<Fs extends Format[]> implements Proto<Fs> {
  run(opts: { formats: Fs }): { result: Fs } { return { result: opts.formats }; }
}
type FormatsFrom<P extends Proto[]> = P[number] extends Proto<infer Fs> ? Fs : never;
type PayloadMap<Fs extends Format[]> = { [F in Fs[number] as F["key"]]?: F["payload"] };
declare const p: PayloadMap<FormatsFrom<(ProtoV1 | ProtoV2<(FmtA | FmtB)[]>)[]>>;
const okA: { alpha: number } | undefined = p.a;
const okB: { beta: string } | undefined = p.b;
const badC = p.c;
void okA; void okB; void badC;
`, [2339]);

  // 14. Recursive variadic-tuple conditional alias over deferred keyof T must terminate cleanly.
  verify(`
type UnionToIntersectionFn<T> = (
  T extends unknown ? (k: () => T) => void : never
) extends (k: infer Intersection) => void
  ? Intersection
  : never;
type GetUnionLast<T> = UnionToIntersectionFn<T> extends () => infer Last ? Last : never;
type UnionToTuple<T, Tuple extends unknown[] = []> = [T] extends [never]
  ? Tuple
  : UnionToTuple<Exclude<T, GetUnionLast<T>>, [GetUnionLast<T>, ...Tuple]>;
type CastToStringTuple<T> = T extends [string, ...string[]] ? T : never;
type UnionToTupleString<T> = CastToStringTuple<UnionToTuple<T>>;
interface TupleBox<X extends [string, ...string[]]> { x: X }
declare function makeTupleBox<T extends Record<string, any>>(): TupleBox<UnionToTupleString<keyof T>>;
declare function badTupleBox(): TupleBox<number[]>;
void makeTupleBox; void badTupleBox;
`, [2344]);

  // 15. Key-remapped optional mapped types must compare structurally rather than misfiring contravariantly.
  verify(`
type RemapPayload<Items extends { key: string; val: unknown }[], Tag extends string> = {
  [I in Items[number] as I["key"]]?: I["val"] | Tag;
};
declare const strP: RemapPayload<{ key: "a"; val: string }[], "x">;
const okWidening: RemapPayload<({ key: "a"; val: string } | { key: "b"; val: number })[], "x"> = strP;
const badVal: RemapPayload<{ key: "a"; val: number }[], "x"> = strP;
void okWidening; void badVal;
`, [2322]);

  // 16. Inherited generic methods erase shared type parameters like TS7, while overrides and contravariant properties still error.
  verify(`
class BaseRef<Output> {
  refine<R extends Output>(check: (arg: Output) => arg is R): R;
  refine(check: (arg: Output) => unknown): Output;
  refine(check: (arg: Output) => unknown): Output { return null as any; }
}
class SubRef extends BaseRef<string> { extra!: number; }
class SubOver extends BaseRef<string> {
  refine<R extends string>(check: (arg: string) => arg is R): R { return null as any; }
}
class BaseContraProp<Output> {
  f!: <R extends Output>(x: Output) => R;
}
class SubContraProp extends BaseContraProp<string> { extra!: number; }
interface UnrelA { refine<R extends string>(check: (arg: string) => arg is R): R; }
interface UnrelB { refine<R extends string | number>(check: (arg: string | number) => arg is R): R; }
declare const sRef: SubRef;
declare const sOver: SubOver;
declare const sContra: SubContraProp;
declare const uA: UnrelA;
const okSub: BaseRef<string | number> = sRef;
const okPick: Pick<BaseRef<string | number>, "refine"> = sRef;
const badOver: BaseRef<string | number> = sOver;
const badContra: BaseContraProp<string | number> = sContra;
const badUnrel: UnrelB = uA;
void okSub; void okPick; void badOver; void badContra; void badUnrel;
`, [2322, 2322, 2322]);
});
