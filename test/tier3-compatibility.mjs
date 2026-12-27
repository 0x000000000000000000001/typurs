import assert from 'node:assert/strict';
import { mkdtempSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join, resolve } from 'node:path';
import { fileURLToPath } from 'node:url';
import { check } from '../tools/reference.mjs';
import { withDiagnostics } from './check-diagnostics.mjs';

const cli = resolve(process.env.TYPURS || fileURLToPath(new URL('../bin/typurs', import.meta.url)));
const reference = process.argv[2] && resolve(process.argv[2]);

withDiagnostics('tier3-compatibility', verify => {
  // 1. Anonymous class expressions with polymorphic `this` methods, `readonly self = this`,
  //    constructor `new` preserving instance `#anon#this`, nested unrelated class `: this`,
  //    and coinductive comparison against target classes/interfaces.
  verify(`
class Trace {
  private static readonly _None = new class extends Trace {
    constructor() { super(0); }
    override stop() {}
    override branch() { return this; }
  };
  static getNone(flag: boolean): Trace {
    return flag ? Trace._None : new Trace(1);
  }
  constructor(readonly kind: number) {}
  stop(): void {}
  branch(): Trace { return new Trace(2); }
}

interface IPart { readonly mainPart: IPart; }
class BaseService implements IPart {
  readonly mainPart = this;
  get self() { return this; }
}
declare function acceptPart(p: IPart): void;
const sub = new class extends BaseService { extra = 1; }();
acceptPart(sub);

class OutlineModel {
  _compact() { return this; }
}
interface IOutlineService {
  getOrCreate(): Promise<OutlineModel>;
}
declare function acceptOutline(s: IOutlineService): void;
declare function mock<T>(): { new(): T };
acceptOutline(new class extends mock<IOutlineService>() {
  override async getOrCreate() { return new OutlineModel(); }
});

interface IFluent {
  on(event: string, fn: () => void): this;
  on(event: "close", fn: (code: number) => void): this;
  kill(): boolean;
}
declare function acceptFluent(f: IFluent): void;
const mockFluent = new class extends mock<IFluent>() {
  override kill(): boolean { return true; }
}();
acceptFluent(mockFluent);
const chained: IFluent = mockFluent.on("close", c => { const n: number = c; void n; });
const badFluent: { kill(): string } = mockFluent;
void Trace; void chained; void badFluent;
`, [2322]);

  // 2. Generic class passing outer `this` as a type argument (`BoxDef<this>`) must not
  //    rebind generic argument receiver sites to the wrapper interface/class.
  verify(`
interface BoxDef<T extends BaseBox> {
  innerType: T;
  tag: "default";
}
class BaseBox<O = any, D = any> {
  readonly _def!: D;
  readonly _output!: O;
  withDefault(val: O) {
    return new DefaultBox({ innerType: this, tag: "default" });
  }
}
class DefaultBox<T extends BaseBox> extends BaseBox<T["_output"], BoxDef<T>> {
  constructor(def: BoxDef<T>) { super(); void def; }
  unwrap(): T { return this._def.innerType; }
}
declare const b: BaseBox<number, { kind: "num" }>;
const d = b.withDefault(1);
const okOut: number = d._output;
const okInner: BaseBox<number, { kind: "num" }> = d.unwrap();
const badInner: string = d.unwrap();
void okOut; void okInner; void badInner;
`, [2322]);

  // 3. Deferred conditional with `infer` over a concrete union and a constrained generic
  //    pattern parameter (`ParamsOf<Req, M> <: ParamsOf<Req, ReqMethod>`), plus deferred
  //    `Extract<Union, { type: K }>` and non-deferred `Assume<Config & { x: T }, Config>`.
  verify(`
type Req =
  | { method: "a"; params: { x: number } }
  | { method: "b"; params: { y: string } };
type MethodOf<U> = U extends { method: infer M } ? M : never;
type ParamsOf<U, M> = U extends { method: M; params: infer P } ? P : never;
type ReqMethod = MethodOf<Req>;
type ReqParams<M extends ReqMethod> = ParamsOf<Req, M>;

class Client {
  readonly requests: ReqParams<ReqMethod>[] = [];
  request<M extends ReqMethod>(_m: M, p: ReqParams<M>): void {
    this.requests.push(p);
    const onlyA: { x: number } = p;
    void onlyA;
  }
}

type SessionEvent = { type: "start"; id: number } | { type: "end"; reason: string };
type EventOf<K extends SessionEvent["type"]> = Extract<SessionEvent, { type: K }>;
function forwardEvent<K extends SessionEvent["type"]>(
  ev: EventOf<K>,
  sink: (e: EventOf<K>) => void,
  all: (e: SessionEvent) => void,
) {
  sink(ev);
  all(ev);
}

type Assume<T, U> = T extends U ? T : U;
interface Cfg { run: unknown; }
type CheckAssume<T> = Assume<Cfg & { run: T }, Cfg>;
const okCfg: Cfg = null as unknown as CheckAssume<number>;
void Client; void forwardEvent; void okCfg;
`, [2322]);

  // 4. Forward-captured `const` inside closures following early-exit narrowing guards
  //    (`if (!this.editor.hasModel()) { return; }` and `if (!x) { return; }`).
  verify(`
interface ITextModel { uri: string; }
interface ICodeEditor {
  hasModel(): this is IActiveCodeEditor;
  getModel(): ITextModel | null;
}
interface IActiveCodeEditor extends ICodeEditor {
  getModel(): ITextModel;
}
declare function useModel(m: ITextModel): void;
declare function useActive(e: IActiveCodeEditor): void;

class Contrib {
  private editor!: ICodeEditor;
  async setDecorations(): Promise<void> {
    if (!this.editor.hasModel()) {
      return;
    }
    const helper = () => {
      useModel(model);
      const u: string = activeEditor.getModel().uri;
      useActive(activeEditor);
      void u;
    };
    const activeEditor = this.editor;
    const model = activeEditor.getModel();
    helper();
  }
}

function guardNull(x: string | null): void {
  if (!x) {
    return;
  }
  const read = () => {
    const s: string = captured;
    const bad: number = captured;
    void s; void bad;
  };
  const captured = x;
  read();
}
void Contrib; void guardNull;
`, [2322]);

  // 5. Generic rest tuple `ConstructorParameters<Ctor>` preserving contextual `any[]`
  //    for nested `createInstance` with return-only generic `R extends InstanceType<Ctor>`.
  verify(`
interface Brand { _serviceBrand: undefined; }
type GetLeadingNonServiceArgs<TArgs extends any[]> =
  TArgs extends [] ? []
  : TArgs extends [...infer TFirst, Brand] ? GetLeadingNonServiceArgs<TFirst>
  : TArgs;
interface IInstantiationService {
  createInstance<Ctor extends new (...args: any[]) => any, R extends InstanceType<Ctor>>(
    ctor: Ctor,
    ...args: GetLeadingNonServiceArgs<ConstructorParameters<Ctor>>
  ): R;
}
interface IRenderer<T> { render(el: T): void; }
class Tree<T> {
  constructor(_container: string, _renderers: IRenderer<T>[], _svc: Brand) {}
}
class MyRenderer implements IRenderer<number> {
  constructor(_svc: Brand) {}
  render(_el: number): void {}
}
function build(inst: IInstantiationService) {
  return inst.createInstance(
    Tree<number>,
    "root",
    [inst.createInstance(MyRenderer)],
  );
}
void build;
`, []);

  // 6. Overload selection with `Array.prototype.every` / `Object.entries` and `TS2345` vs `TS2769`
  //    precision, plus `Object.fromEntries` fallback.
  verify(`
interface Item { id: number; ok?: boolean; }
function allValid(items: readonly Item[], pred: (item: Item) => boolean): boolean {
  return items.every(pred);
}
function entriesCheck(rec: Record<string, number>) {
  const pairs = Object.entries(rec);
  const rebuilt: Record<string, number> = Object.fromEntries(pairs);
  return rebuilt;
}
declare function overloaded(a: string): number;
declare function overloaded(a: number): string;
const ok1: number = overloaded("x");
const bad1 = overloaded(true);
void allValid; void entriesCheck; void ok1; void bad1;
`, [2769]);

  // 7. Recursive conditional over built-in `Function` (`Dto<Function>`) and
  //    comparability of unsealed vs sealed `T as Mapped<T>` type assertions.
  verify(`
interface URI { scheme: string; }
type Dto<T> = T extends URI ? { $mid: number }
  : T extends Function ? never
  : T extends object ? { [K in keyof T]: Dto<T[K]> }
  : T;
declare const fnDto: Dto<Function>;
const neverCheck: never = fnDto;

type Proxied<T> = { [K in keyof T]: T[K] extends (...a: infer P) => infer R ? (...a: P) => Promise<R> : never };
function castUnsealed<T>(x: T): Proxied<T> {
  return x as Proxied<T>;
}
function castSealed<T extends { [k: string]: number }>(x: T): { [K in keyof T]: string } {
  return x as { [K in keyof T]: string };
}
void neverCheck; void castUnsealed; void castSealed;
`, [2352]);

  // 8. `Required<X> <: Record<string, unknown>`, `isObject(x): x is Object` false-branch
  //    narrowing on `unknown`, `fromUnionHint` `any` preservation, and `Awaited<T>` / `Promise.resolve`.
  verify(`
function acceptRecord(r: Record<string, unknown>): void { void r; }
function passRequired<T extends { a?: number }>(x: Required<T>): void {
  acceptRecord(x);
}
declare function isObject(x: unknown): x is Object;
function checkUnknown(x: unknown): void {
  if (!isObject(x)) {
    const stillUnknown: unknown = x;
    const notObj: string = x;
    void stillUnknown; void notObj;
  }
}
function fromAnyUnion(flag: boolean): { kind: "a"; v: number } | any {
  return flag ? { kind: "a", v: 1 } : { other: true };
}
async function noDoubleWrap<T>(p: Promise<T>): Promise<Awaited<T>> {
  return await Promise.resolve(p);
}
void passRequired; void checkUnknown; void fromAnyUnion; void noDoubleWrap;
`, [2322]);

  // 9. Spread object literal discriminant preservation, base-aware literal hints in union
  //    contexts, intra-signature `U extends T` promotion, and contravariant `T | undefined` inference.
  verify(`
type Action = { kind: "add"; value: number } | { kind: "remove"; id: string };
function makeAction(base: { value: number }): Action {
  return { kind: "add", ...base };
}
function narrowList<T, S extends T>(items: readonly T[], guard: (x: T) => x is S): S[] {
  return items.filter(guard);
}
const nums: number[] = narrowList<string | number, number>(["a", 1], (x): x is number => typeof x === "number");
const inferredNums: number[] = narrowList(["a", 1], (x): x is number => typeof x === "number");
declare function observe<T>(
  reader: () => T,
  handler: (prev: T | undefined, next: T) => void,
): void;
observe(() => 123, (prev, next) => {
  const a: number | undefined = prev;
  const b: number = next;
  const bad: string = next;
  void a; void b; void bad;
});
void makeAction; void nums; void inferredNums;
`, [2322]);

  // 10. Large interface with string-enum computed keys (`[Enum.Key]`) against
  //     `Partial<...>` weak-type checking (`fieldSet` / `hasField` indexed path).
  verify(`
const enum SettingKey {
  K1 = "k1", K2 = "k2", K3 = "k3", K4 = "k4", K5 = "k5",
  K6 = "k6", K7 = "k7", K8 = "k8", K9 = "k9", K10 = "k10",
}
interface SettingDefaults {
  [SettingKey.K1]: string;
  [SettingKey.K2]: number;
  [SettingKey.K3]: boolean;
  [SettingKey.K4]: string;
  [SettingKey.K5]: number;
  [SettingKey.K6]: boolean;
  [SettingKey.K7]: string;
  [SettingKey.K8]: number;
  [SettingKey.K9]: boolean;
  [SettingKey.K10]: string;
}
declare const defaults: SettingDefaults;
declare const unrelated: { unrelated: number };
const okPartial: Partial<SettingDefaults> = defaults;
const badPartial: Partial<SettingDefaults> = unrelated;
void okPartial; void badPartial;
`, [2559]);
});

// 10. Compiler flags: `allowUnreachableCode: false` (TS7027) including exhaustive same-enum
//     vs cross-enum / numeric-literal switch non-exhaustiveness, and `noUnusedLocals: true`
//     (TS6133) for unused vs used private class fields.
{
  const cwd = mkdtempSync(join(tmpdir(), 'typurs-tier3-flags-'));
  const flagArgs = [
    '--ignoreConfig', '--pretty', 'false', '--strict', '--module', 'esnext',
    '--moduleDetection', 'force', '--skipLibCheck', '--target', 'esnext', '--noEmit',
    '--allowUnreachableCode', 'false', '--noUnusedLocals',
  ];
  const run = path => check({ path, args: flagArgs }, cwd, 'use.ts').result;
  const source = `
enum E1 { A = 1, B = 2 }
enum E2 { A = 1, B = 2 }

function exhaustiveSameEnum(e: E1): number {
  switch (e) {
    case E1.A: return 1;
    case E1.B: return 2;
  }
  return 3; // TS7027
}

function crossEnumNotExhaustive(e: E1): number {
  switch (e) {
    case E2.A as unknown as E1: return 1;
    case E2.B as unknown as E1: return 2;
  }
  return 3; // NOT unreachable (cross-enum cases)
}

function numericLiteralNotExhaustive(e: E1): number {
  switch (e) {
    case 1: return 1;
    case 2: return 2;
  }
  return 3; // NOT unreachable
}

function afterExplicitThrow(): number {
  throw new Error("stop");
  return 1; // TS7027
}

class PrivateFieldCheck {
  private unusedField = 1; // TS6133
  private usedField = 2;
  read(): number { return this.usedField; }
}

export { exhaustiveSameEnum, crossEnumNotExhaustive, numericLiteralNotExhaustive, afterExplicitThrow, PrivateFieldCheck };
`;
  try {
    writeFileSync(join(cwd, 'use.ts'), source);
    const actual = run(cli);
    if (reference) assert.deepEqual(actual, run(reference), source);
    const observed = actual.diagnostics.map(d => Number(d.split(' TS')[1]));
    assert.deepEqual(observed.toSorted(), [6133, 7027, 7027].toSorted(), JSON.stringify(actual));
    assert.equal(actual.status, 2);
  } finally {
    rmSync(cwd, { recursive: true, force: true });
  }
}

console.log('Tier 3 compatibility checks passed.');
