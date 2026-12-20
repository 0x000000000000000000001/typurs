import assert from 'node:assert/strict';
import { mkdirSync, mkdtempSync, readFileSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { dirname, join, resolve } from 'node:path';
import { fileURLToPath } from 'node:url';
import { check } from '../tools/reference.mjs';

const cli = resolve(process.env.TYPURS || fileURLToPath(new URL('../bin/typurs', import.meta.url)));
const reference = process.argv[2] && resolve(process.argv[2]);
const cwd = mkdtempSync(join(tmpdir(), 'typurs-phase4-declarations-'));

const strictFlags = [
  '--ignoreConfig', '--pretty', 'false', '--strict',
  '--module', 'esnext', '--moduleDetection', 'force', '--target', 'esnext', '--skipLibCheck',
];

function writeTree(base, files) {
  for (const [name, content] of Object.entries(files)) {
    const full = join(base, name);
    mkdirSync(dirname(full), { recursive: true });
    writeFileSync(full, content);
  }
}

function emitDts(compilerPath, workDir, outDir, entry) {
  const args = [...strictFlags, '--declaration', '--emitDeclarationOnly', '--noEmitOnError', '--outDir', outDir];
  const { result } = check({ path: compilerPath, args }, workDir, entry);
  assert.deepEqual(result, { status: 0, diagnostics: [] }, `${compilerPath} failed on ${entry}: ${JSON.stringify(result)}`);
  return readFileSync(join(workDir, outDir, entry.replace(/\.ts$/, '.d.ts')), 'utf8');
}

function verifyConsumer(workDir, dtsDir, consumerCode, expectedCodes = [], label = dtsDir) {
  if (!reference) return;
  const consumerFile = join(dtsDir, '__consumer.ts');
  writeFileSync(join(workDir, consumerFile), consumerCode);
  const args = [...strictFlags, '--noEmit'];
  const { result } = check({ path: reference, args }, workDir, consumerFile);
  const codes = result.diagnostics.map(d => Number(/TS(\d+)$/.exec(d)?.[1]));
  assert.deepEqual(codes, expectedCodes, `TS7 consumer mismatch for ${label}: ${JSON.stringify(result.diagnostics)}`);
}

try {
  // 1. Standalone declaration emit cases verified with TS7 re-consumption.
  const standaloneCases = [
    {
      name: 'enum-overflow-and-computed',
      source: `
export enum Overflow { Big = 1e999, Neg = -1e999 }
export enum Computed { A = +"123", B = 1 }
export const a = Computed.A;
`,
      patterns: [/export declare enum Overflow/, /export declare enum Computed/, /export declare const a = Computed\.A;/],
      consumer: `
import { Overflow, Computed, a } from "./case";
const x: Overflow = Overflow.Big;
const y: Computed = a;
// @ts-expect-error string is not Overflow
const bad: Overflow = "nope";
`,
    },
    {
      name: 'infer-extends-and-nested',
      source: `
export type FirstStr<T> = T extends [infer U extends string, ...unknown[]] ? U : never;
export type Deep<T> = T extends { [K in keyof { a: infer V extends number }]: { a: infer V extends number }[K] } ? V : never;
export declare function pickStr<T>(x: T): FirstStr<T>;
`,
      patterns: [/infer U extends string/, /export declare function pickStr/],
      consumer: `
import { FirstStr, pickStr } from "./case";
const ok: FirstStr<["hi", 1]> = "hi";
const ok2: "go" = pickStr(["go", 2] as const);
// @ts-expect-error number does not match "hi"
const bad: FirstStr<["hi", 1]> = 42;
`,
    },
    {
      name: 'as-const-satisfies-and-const-type-param',
      source: `
export const obj = { array: [{ n: 1 }, { n: 2 }] } as const satisfies { array?: Readonly<{ n: unknown }>[] };
declare function wrap<const T extends { array?: Readonly<{ n: unknown }>[] }>(arg: T): T;
export const call = wrap({ array: [{ n: 1 }, { n: 2 }] });
`,
      patterns: [
        /obj:\s*\{\s*readonly array:\s*\[\{\s*readonly n:\s*1;\s*\},\s*\{\s*readonly n:\s*2;\s*\}\];\s*\};/,
        /call:\s*\{\s*readonly array:\s*\[\{\s*readonly n:\s*1;\s*\},\s*\{\s*readonly n:\s*2;\s*\}\];\s*\};/,
      ],
      consumer: `
import { obj, call } from "./case";
const n1: 1 = obj.array[0].n;
const n2: 2 = call.array[1].n;
call.array.push({ n: 1 }, { n: 2 });
// @ts-expect-error readonly property n cannot be mutated
call.array[0].n = 1;
`,
    },
    {
      name: 'class-private-modifiers-and-recursive-static',
      source: `
export class Holder<T> {
  private readonly items: T[] = [];
  private get T(): T { throw ""; }
  private set secret(v: number) {}
  static #rec() { return Holder.#rec; }
  static getRec() { return Holder.#rec; }
  public read(): T { return this.items[0]; }
}
`,
      patterns: [
        /private readonly items;/,
        /private get T\(\);/,
        /private set secret\(value\);/,
        /static getRec\(\): \(\) => any;/,
      ],
      consumer: `
import { Holder } from "./case";
declare const h: Holder<string>;
const s: string = h.read();
const fn: () => any = Holder.getRec();
// @ts-expect-error private property inaccessible
h.items;
`,
    },
    {
      name: 'local-type-and-class-inlining',
      source: `
export function makeAlias() {
  type Local = { ok: boolean };
  const x: Local = { ok: true };
  return x;
}
export function makeClass() {
  class Base { get value() { return 1; } }
  return class extends Base { extra = "x"; };
}
`,
      patterns: [/makeAlias\(\): \{\s*ok: boolean;\s*\};/, /makeClass\(\): \{/],
      consumer: `
import { makeAlias, makeClass } from "./case";
const a: boolean = makeAlias().ok;
const C = makeClass();
const inst = new C();
const v: number = inst.value;
const e: string = inst.extra;
// @ts-expect-error wrong type
const bad: string = inst.value;
`,
    },
    {
      name: 'expando-overloads-late-bound-and-enum-alias',
      source: `
export enum Mode { Fast, Slow }
export function run(x: number): void;
export function run(x: string): void;
export function run(x: number | string) {}
const dynKey = "extra";
const dashed = "non-ident";
const sym = Symbol();
run.mode = Mode;
run[dynKey] = 42;
run[dashed] = "ignored-in-ns";
run[sym] = "ignored-sym";
export function shadowed() {}
{
  const shadowed = () => {};
  shadowed.inner = 1;
}
shadowed.outer = true;
`,
      patterns: [
        /export declare namespace run \{\nexport \{ Mode as mode \};\nexport var extra: number;\n\}/,
        /export declare namespace shadowed \{\nvar outer: boolean;\n\}/,
      ],
      forbid: [/non-ident/, /inner:/],
      consumer: `
import { Mode, run, shadowed } from "./case";
run(1);
run("a");
const m: Mode = run.mode.Fast;
const n: number = run.extra;
const b: boolean = shadowed.outer;
// @ts-expect-error boolean is not number
const bad: number = shadowed.outer;
`,
    },
    {
      name: 'enum-computed-keys-and-reduction',
      source: `
export enum E { A = "a", B = "not-id" }
export const rec = { [E.A]: E.A, [E.B]: E.B } as const;
export function allOf(x: E | undefined) { return x ?? E.A; }
export namespace Single {
  enum Only { X = "x" }
  export const item = { [Only.X]: Only.X } as const;
}
export const enum NonId { regular = 0, "has-dash" = 1 }
export const c1 = NonId.regular;
export const c2 = NonId["has-dash"];
`,
      patterns: [
        /readonly \[E\.A\]: E\.A;/,
        /readonly \[E\.B\]: E\.B;/,
        /allOf\(x: E \| undefined\): E;/,
        /readonly \[Only\.X\]: Only;/,
        /export declare const c1 = NonId\.regular;/,
        /export declare const c2 = NonId\["has-dash"\];/,
      ],
      consumer: `
import { E, rec, allOf, Single, NonId, c1, c2 } from "./case";
const va: E.A = rec[E.A];
const vb: E.B = rec[E.B];
const ve: E = allOf(undefined);
const n1: NonId.regular = c1;
const n2: (typeof NonId)["has-dash"] = c2;
// @ts-expect-error wrong member
const bad: E.A = rec[E.B];
`,
    },
    {
      name: 'canonical-literals-unions-methods-and-patterns',
      source: `
export const sur = "\\ud83d\\ude03" as const;
export const lone = "\\ud83d" as const;
export const bigs = [100n, -100n, 2n, -10n, 0n] as const;
export const flat = [...bigs];
export declare function mix(): number | string | boolean;
export const methods = {
  new(x: number) { return x + 1; },
  id<M extends string>(v: M): M { return v; },
};
export function destructured({ a: renamed, b = 1 }: { a: string; b?: number }) {
  return renamed.length + b;
}
export declare type KeepDeclare<T> = T;
export namespace CleanNs {
  export const x = 1;
  export let y = "hi";
}
`,
      patterns: [
        /sur: "😃";/,
        /lone: "\\uD83D";/,
        /flat: \(-100n \| -10n \| 0n \| 2n \| 100n\)\[\];/,
        /mix\(\): string \| number \| boolean;/,
        /"new"\(x: number\): number;/,
        /id<M extends string>\(v: M\): M;/,
        /destructured\(\{ a: renamed, b \}: \{ a: string; b\?: number; \}\): number;/,
        /export declare type KeepDeclare<T> = T;/,
        /export declare namespace CleanNs \{\nconst x = 1;\nlet y: string;\n\}/,
      ],
      consumer: `
import { sur, lone, flat, mix, methods, destructured, KeepDeclare, CleanNs } from "./case";
const s: "😃" = sur;
const l: "\\uD83D" = lone;
const b: -100n | -10n | 0n | 2n | 100n = flat[0];
const m: string | number | boolean = mix();
const n: number = methods.new(1);
const k: KeepDeclare<"ok"> = methods.id("ok");
const d: number = destructured({ a: CleanNs.y });
// @ts-expect-error wrong literal
const bad: "no" = methods.id("ok");
`,
    },
    {
      name: 'deep-constraints-and-unknown-union',
      source: `
type Enum = Record<string, string | number>;
type TypeMap<E extends Enum> = { [key in E[keyof E]]: number | boolean | string | number[] };
export class BufferPool<E extends Enum, M extends TypeMap<E>> {
  setArray<K extends E[keyof E]>(_: K, array: Extract<M[K], ArrayLike<any>>) {
    return array.length;
  }
}
export const unk = Promise.resolve(1 as unknown);
export type NumIdx<T extends string[]> = { [K in keyof T]: { [s: string]: number }[K] };
`,
      patterns: [/export declare class BufferPool/, /unk: Promise<unknown>;/],
      consumer: `
import { BufferPool, unk, NumIdx } from "./case";
declare const pool: BufferPool<{ A: "a" }, { a: number[] }>;
const len: number = pool.setArray("a", [1, 2]);
const p: Promise<unknown> = unk;
const idx: NumIdx<string[]> = [1, 2];
// @ts-expect-error string is not number
const bad: NumIdx<string[]> = ["x"];
`,
    },
    {
      name: 'mixin-diamond-and-nested-ctor-access',
      source: `
class Outer {
  private constructor() {}
  static Inner = class {
    make() { return new Outer(); }
  };
}
export const inner = new Outer.Inner();
type Ctor<T = {}> = new (...args: any[]) => T;
class Base { protected tag = 1; }
function Mix<T extends Ctor<Base>>(B: T) {
  return class extends B { readTag() { return this.tag; } };
}
const Mixed = Mix(Base);
export const tagNum = new Mixed().readTag();
`,
      patterns: [/export declare const inner:/, /export declare const tagNum: number;/],
      consumer: `
import { inner, tagNum } from "./case";
const o = inner.make();
const n: number = tagNum;
// @ts-expect-error number is not string
const bad: string = tagNum;
`,
    },
    {
      name: 'non-unique-symbol-computed-method',
      source: `
declare const sym: symbol;
type Ctor = new (...args: any[]) => {};
declare function Mix<T extends Ctor>(cls: T): T & (new (...args: any[]) => { mixed: true });
export const Mixed = Mix(class {
  [sym]() { return 1; }
});
`,
      patterns: [/\[sym\]: \(\) => number;/],
      forbid: [/\bsym: \(\) => number;/],
      consumer: `
import { Mixed } from "./case";
const inst = new Mixed();
const ok: true = inst.mixed;
// @ts-expect-error sym is not a string property name
const bad = inst.sym;
`,
    },
  ];

  for (const tc of standaloneCases) {
    const dir = join(cwd, tc.name);
    writeTree(dir, { 'case.ts': tc.source });
    const dts = emitDts(cli, dir, 'out', 'case.ts');
    for (const pat of tc.patterns) {
      assert.match(dts, pat, `${tc.name}: expected ${pat} in:\n${dts}`);
    }
    for (const pat of tc.forbid || []) {
      assert.doesNotMatch(dts, pat, `${tc.name}: unexpected ${pat} in:\n${dts}`);
    }
    verifyConsumer(dir, 'out', tc.consumer, [], tc.name);
  }

  // 2. Multi-file project: extensionless bundler import() + default export merged with expando.
  {
    const dir = join(cwd, 'project-bundler');
    writeTree(dir, {
      'tsconfig.json': JSON.stringify({
        compilerOptions: {
          strict: true, target: 'esnext', module: 'esnext',
          moduleResolution: 'bundler', types: [], skipLibCheck: true,
          declaration: true, emitDeclarationOnly: true, rootDir: '.', outDir: 'out',
        },
        files: ['box.ts', 'mid.ts', 'app.ts', 'merged.ts', 'enumBase.ts', 'enumSpread.ts'],
      }),
      'box.ts': 'export class Box<T> { constructor(public value: T) {} }\n',
      'mid.ts': 'import { Box } from "./box";\nexport function wrap(n: number) { return new Box(n); }\n',
      'app.ts': 'import { wrap } from "./mid";\nexport const boxed = wrap(1);\n',
      'merged.ts': 'import { Box } from "./box";\nexport default function Make(): void {}\nMake.Box = Box;\n',
      'enumBase.ts': 'export const enum K { One = "101", Two = "202" }\nexport interface I { [K.One]: string; [K.Two]: string; }\nexport class Base { get(): I { return { [K.One]: "a", [K.Two]: "b" }; } }\n',
      'enumSpread.ts': 'import { Base } from "./enumBase";\nexport class Sub extends Base { get() { return { ...super.get(), extra: "c" }; } }\n',
    });
    const { result } = check({ path: cli, args: ['--project'] }, dir, 'tsconfig.json');
    assert.deepEqual(result, { status: 0, diagnostics: [] });
    const appDts = readFileSync(join(dir, 'out/app.d.ts'), 'utf8');
    assert.match(appDts, /import\("\.\/box"\)\.Box<number>/, appDts);
    const mergedDts = readFileSync(join(dir, 'out/merged.d.ts'), 'utf8');
    assert.match(mergedDts, /declare function Make\(\): void;\nexport default Make;\ndeclare namespace Make \{\nexport \{ Box \};\n\}/, mergedDts);
    const spreadDts = readFileSync(join(dir, 'out/enumSpread.d.ts'), 'utf8');
    assert.match(spreadDts, /"101": string;/, spreadDts);
    assert.doesNotMatch(spreadDts, /\[import\(/, spreadDts);
    if (reference) {
      writeTree(dir, {
        'use/tsconfig.json': JSON.stringify({
          compilerOptions: { strict: true, target: 'esnext', module: 'esnext', moduleResolution: 'bundler', types: [], skipLibCheck: true, noEmit: true },
          files: ['use.ts'],
        }),
        'use/use.ts': `
import { boxed } from "../out/app";
import Make from "../out/merged";
import { Sub } from "../out/enumSpread";
const n: number = boxed.value;
Make();
const b = new Make.Box("ok");
const s: string = b.value;
const sub = new Sub().get();
const k1: string = sub["101"];
const ex: string = sub.extra;
// @ts-expect-error number is not string
const bad: string = boxed.value;
`,
      });
      const r = check({ path: reference, args: ['--project'] }, join(dir, 'use'), 'tsconfig.json').result;
      assert.deepEqual(r, { status: 0, diagnostics: [] });
    }
  }

  // 3. Implements numeric index signature mismatch emits TS2420 (not TS2416).
  {
    const dir = join(cwd, 'implements-index');
    writeTree(dir, {
      'case.ts': `
interface Base { foo: string }
interface Derived extends Base { bar: string }
interface Indexer<T extends Base> { [x: number]: T }
class Bad implements Indexer<Derived> { [x: number]: Base; }
`,
    });
    const checkOne = bin => check({ path: bin, args: [...strictFlags, '--noEmit'] }, dir, 'case.ts').result;
    const actual = checkOne(cli);
    assert.ok(actual.diagnostics.some(d => d.endsWith('TS2420')), `expected TS2420, got ${JSON.stringify(actual.diagnostics)}`);
    if (reference) {
      assert.deepEqual(actual, checkOne(reference));
    }
  }

  console.log(`Phase 4 declaration parity & consumer checks passed (${standaloneCases.length} standalone + 2 project/diagnostic checks)`);
} finally {
  rmSync(cwd, { recursive: true, force: true });
}
