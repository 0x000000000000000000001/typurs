import assert from 'node:assert/strict';
import { spawnSync } from 'node:child_process';
import { mkdtempSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join, resolve } from 'node:path';
import { fileURLToPath } from 'node:url';

const cli = resolve(process.env.TYPURS || fileURLToPath(new URL('../bin/typurs', import.meta.url)));
const reference = process.argv[2] && resolve(process.argv[2]);
const cwd = mkdtempSync(join(tmpdir(), 'typurs-union-signatures-'));
const put = (name, source) => writeFileSync(join(cwd, name), source);

function run(bin, args, expected) {
  const options = ['--strict', '--ignoreConfig', '--target', 'esnext', '--module', 'esnext', '--pretty', 'false', '--skipLibCheck'];
  const proc = spawnSync(bin, [...options, ...args], { cwd, encoding: 'utf8', timeout: 10000 });
  assert.ifError(proc.error);
  const text = proc.stdout + proc.stderr;
  assert.equal(proc.status, expected, text);
  return [...text.matchAll(/\((\d+),(\d+)\): error TS(\d+):/g)].map(m => m.slice(1).map(Number));
}

function check(source, codes) {
  put('case.mts', source);
  const args = ['--noEmit', 'case.mts'];
  const status = codes.length ? 2 : 0;
  const found = run(cli, args, status);
  assert.deepEqual(found.map(d => d[2]), codes, source);
  if (reference) assert.deepEqual(found, run(reference, args, status), source);
}

try {
  check(`interface Factory<T> {
  (arg: string): T;
  (arg: number): "numeric";
  new (arg: string): { value: T };
  new (arg: number): { count: number };
}
interface Local extends Factory<boolean> {
  (arg: string): 1;
  new (arg: string): { value: 2 };
}
interface Local { (arg: string): 3; }
interface Inherited extends Local {
  (arg: null): undefined;
}
declare const make: Inherited;
const primary: 3 = make("x");
const own: undefined = make(null);
const numeric: "numeric" = make(2);
const built: 2 = new make("x").value;
const count: number = new make(2).count;
const compatible: Factory<boolean> = make;
const last: ReturnType<Inherited> = "numeric";
const instance: InstanceType<Inherited> = { count: 1 };
const wrong: 1 = make("x");
const wrongCtor: boolean = new make("x").value;
interface Invalid extends Factory<boolean> { extra: boolean }
interface Incorrect extends Invalid { extra: string }`, [2322, 2322, 2430]);

  check(`interface GetA {
  (key: number): 1;
  (key: string): "a";
  <T>(key: T[]): T;
}
interface GetB {
  (name: number): 2;
  <U>(key: U[]): U;
  (name: string): "b";
}
declare const query: GetA | GetB;
const numeric: 1 | 2 = query(1);
const result: "a" | "b" = query("");
const value: boolean = query([false]);
const error: "b" = query("");
query(false);
query();
declare const choice: { new (id: number): {one: 1}; new (id: string): {two: 2} }
                     | { new (key: string): {two: 3}; new (key: number): {one: 4} };
const a: 1 | 4 = new choice(1).one;
const b: 2 | 3 = new choice("").two;
const invalid: 4 = new choice(1).one;
new choice(true);`, [2322, 2769, 2554, 2322, 2769]);

  check(`type Rest = (x:string, ...xs: string[]) => 1;
type Fixed = (a:string, b:string) => 2;
declare const together: Rest | Fixed;
const ok: 1 | 2 = together("", "");
together("");
together("", "", "");
declare const mixed: ((a:string,...xs:number[])=>1) | ((a:string,b?:number,c?:number)=>2);
const one: 1 | 2 = mixed("");
const many: 1 | 2 = mixed("", 1, 2, 3);
mixed("", "bad");
declare const f: { (v: string): number; (v: number): string } | { (v:boolean):number;(v:null):string };
f(true);`, [2554, 2554, 2345, 2349]);

  check(`type Box<T> = {value: T};
interface A { map<T>(fn: (value: string) => T): Box<T> }
interface B { map(fn: (value: number) => unknown): Box<number> }
declare const source: A | B;
const result: string | number = source.map(value => value).value;
interface X<T> { get<K extends keyof T>(name: K): T[K] }
declare const test: X<{tag:"a"}> | X<{tag:"b"}>;
const tag: "a" | "b" = test.get("tag");
const bad: "a" = test.get("tag");
test.get("no");`, [2322, 2345]);

  check(`interface A{a:number} interface B{b:string}
declare const both: { run(this:B):void; all(this:A&B):void } & A;
both.run();
both.all();
declare const fn: { (this:void,i?:number):void } | { (this:number,i?:number):void } | ((i:number)=>void);
fn(0);`, [2741, 2684, 2684]);

  check(`export type MaybeCtor = abstract new <T>(x:T)=>{value:T};
export type Other = new (x:number)=>{value:number};
declare const m: MaybeCtor;
declare const x: Other;
declare const mixed: MaybeCtor | Other;
new m(1);
new mixed(1);
new x(1);
const wrong: Other = m;
const base: abstract new (x:number) => {value:number} = x;
abstract class A { abstract readonly n:number }
const ok:abstract new () => A = A;
const no:new () => A = A;
type I=InstanceType<typeof A>;`, [2511, 2511, 2322, 2322]);

  check(`abstract class Base { abstract readonly n:number; public constructor() {} }
abstract class Protected { abstract readonly n:number; protected constructor() {} }
abstract class Other { abstract readonly n:number; }
class Concrete { readonly n=0 }
class Private { readonly n=0; private constructor() {} }
const a: typeof Base = Base;
const b: typeof Base = Other;
const c: typeof Base = Concrete;
const d: typeof Base = Protected;
const e: typeof Protected = Protected;
const f: typeof Protected = Base;
const g: typeof Concrete = Base;
const h: typeof Private = Concrete;
const i: typeof Protected = Private;
const list = [Base, Other].map(cls => cls);
const values = [Concrete, Other].map(cls => new cls());`, [2322, 2322, 2322, 2511]);

  check(`type Loose = any;
declare const convert: ((x: Loose) => 1) | ((x: string) => 2);
const valid: 1 | 2 = convert("ok");
convert(1);
declare const nested: ((x: { id: any }) => 1) | ((x: { id: number }) => 2);
nested({ id: "bad" });
declare const each: ((...xs: string[]) => 1) | ((...xs: any[]) => 2);
each("a", "b", 1);
declare const ctor: (new (x: string) => { a: 1 }) | (new (x: any) => { a: 2 });
new ctor(false);
declare const run: ((x: any) => 1) | ((x?: string) => 2);
run(1);
declare const skip: ((x?: number) => 1) | ((...xs: string[]) => 2);
skip();
skip(undefined);`, [2345, 2322, 2345, 2345, 2345]);

  check(`declare const create: abstract new () => { name: string };
const product = new create();
const wrong: number = product.name;
abstract class Base { id = 1 }
const base = new Base();
const bad: string = base.id;
class Private { private constructor() {} id = 1 }
const instance = new Private();
const invalid: string = instance.id;`, [2511, 2322, 2511, 2322, 2673, 2322]);

  check(`declare const request: ((arg: any) => 1) | ((arg: void) => 2);
request("ok");
request();
type Done = void;
declare const complete: ((id: number, tag: any) => 1) | ((id: number, tag: Done) => 2);
complete(1, "ok");
complete(1);
declare const blocked: ((x?: string) => 1) | ((x: void) => 2);
blocked();`, [2554, 2554, 2554]);

  // Both compilers must be able to consume each other's inferred declarations.
  put('api.ts', `export interface Product { tag: string }
export declare function keep(make: abstract new (name: string) => Product): abstract new (name: string) => Product;
export const factory = keep;
export interface Maker<T> {
  (a: string): T;
  (a: number): "number";
  new (a: string): { value: T };
  new (a: number): { n: number };
}
export interface Special extends Maker<boolean> {
  (a: string): 1;
  new (a: string): { value: 2 };
}
export declare const make: Special;
export const result = make("x");
export const built = new make("x");
type GetA = { (key: number): 1; (key: string): "a" };
type GetB = { (name: string): "b"; (name: number): 2 };
declare const query: GetA | GetB;
export const numberResult = query(1);
export const stringResult = query("");`);
  const compilers = reference ? [cli, reference] : [cli];
  for (const [i, writer] of compilers.entries()) {
    const out = 'output' + i;
    run(writer, ['--declaration', '--emitDeclarationOnly', '--outDir', out, 'api.ts'], 0);
    put(out + '/valid.ts', `import { result, built, numberResult, stringResult } from './api.js';
const a: 1 = result;
const b: 2 = built.value;
const n: 1 | 2 = numberResult;
const s: 'a' | 'b' = stringResult;`);
    put(out + '/invalid.ts', `import { result, factory } from './api.js';
class Concrete { tag = ''; }
const ctor = factory(Concrete);
new ctor('x');
const wrong: 2 = result;`);
    for (const reader of compilers) {
      run(reader, ['--noEmit', out + '/valid.ts'], 0);
      const diagnostics = run(reader, ['--noEmit', out + '/invalid.ts'], 2);
      assert.deepEqual(diagnostics.map(d => d[2]), [2511, 2322]);
    }
  }
  console.log('Inherited and union signatures, receivers and abstract constructors verified');
} finally {
  rmSync(cwd, { recursive: true, force: true });
}
