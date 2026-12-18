import assert from 'node:assert/strict';
import { mkdtempSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join, resolve } from 'node:path';
import { fileURLToPath } from 'node:url';
import { check } from '../tools/reference.mjs';

const cli = resolve(process.env.TYPURS || fileURLToPath(new URL('../bin/typurs', import.meta.url)));
const reference = process.argv[2] && resolve(process.argv[2]);
const cwd = mkdtempSync(join(tmpdir(), 'typurs-reflect-library-'));
const args = ['--ignoreConfig', '--pretty', 'false', '--strict', '--module', 'esnext', '--target', 'esnext',
  '--skipLibCheck', '--noEmit'];
function verify(source, codes = [], mode = 'force') {
  writeFileSync(join(cwd, 'use.ts'), source);
  const run = path => check({ path, args: [...args, '--moduleDetection', mode] }, cwd, 'use.ts').result;
  const actual = run(cli);
  if (reference) assert.deepEqual(actual, run(reference), source);
  assert.equal(actual.status, codes.length ? 2 : 0, JSON.stringify(actual));
  assert.deepEqual(actual.diagnostics.map(d => Number(d.split(' TS')[1])).sort(), codes.toSorted(), source);
}

try {
  verify(`const obj = {name:"hi", id: 1};
const n: number = Reflect.get(obj, "id");
const s: string = Reflect.get(obj, "name", {});
const fail: boolean = Reflect.get(obj, "name");
const absent: string = Reflect.get(obj, "absent");
const item = Reflect.getOwnPropertyDescriptor(obj, "id");
const v: number | undefined = item?.value;
const w: string = item!.value!;
const k = Reflect.ownKeys(obj);
const keys: (string | symbol)[] = k;
const wrong: string[] = k;`, [2322, 2322, 2322]);

  verify(`function add(this: {value:number}, n:number) { return this.value + n; }
const a: number = Reflect.apply(add, {value:1}, [2]);
const b: string = Reflect.apply(add, {value:1}, [2]);
const c: string = Reflect.apply(add, {}, [false]);
class Box { constructor(public n:number) {} }
const box = Reflect.construct(Box, [1]);
const x: number = box.n;
const y: string = box.n;
const z: boolean = Reflect.construct(Box, ["hi"]);
const f: string = Reflect.construct(() => true, []);`, [2322, 2322]);

  verify(`Reflect.has(12, "foo");
Reflect.get("foo", "bar");
Reflect.get({}, true);
Reflect.set({}, {}, true);
Reflect.deleteProperty(null, "foo");
Reflect.setPrototypeOf({}, 123);
Reflect.defineProperty({}, "k", { writable: "error" });
Reflect.ownKeys();
Reflect.apply(123, {}, []);
Reflect.construct({}, []);
Reflect.apply(() => 1, {}, 2);
Reflect.construct(Date, [], false);`, [2345, 2345, 2345, 2769, 2345, 2345, 2322, 2554, 2769, 2769, 2769, 2769]);

  verify(`const Reflect = { get(x: number) { return x; } };
const ok: number = Reflect.get(1);
const bad: string = Reflect.get(1);
const t = globalThis.Reflect;
const x: number = t.get({n:1}, "n");
const y: string = t.get({n:1}, "n");
const k: (number|string)[] = globalThis.Reflect.ownKeys({});`, [2322, 2322, 2322]);

  verify(`const sym = Symbol();
const record = { a: 1, b: true, [sym]: "str", 2: 3 } as const;
const a: 1 = Reflect.get(record, "a");
const b: true = Reflect.get(record, "b");
const c: 3 = Reflect.get(record, 2);
const d: "str" = Reflect.get(record, sym);
const w: string = Reflect.get(record, "a");
const x: number = Reflect.get(record, "b");
const y: boolean = Reflect.get(record, 2);
const z: number = Reflect.get(record, sym);
declare const key: "a" | "b";
const values: 1 | true = Reflect.get(record, key);
const fail: 1 = Reflect.get(record, key);`, [2322, 2322, 2322, 2322, 2322]);

  verify(`const t = {name:"value"};
const key = Reflect.get;
const f: boolean = key(t, "name");
const str: string = key<typeof t, "name">(t,"name");
const bad: number = Reflect.get<typeof t, "name">(t, "name");
const get = Reflect["get"];
const fail: number = get(t,"name");
Reflect.set(t, "name", false);
Reflect.set<typeof t, "name">(t, "name", 1);`, [2322, 2322, 2322, 2345]);

  verify(`type Readonly<T> = string;
type PropertyKey = false;
type PropertyDescriptor = never;
type TypedPropertyDescriptor<T> = boolean;
type Function = null;
type ArrayLike<T> = number;
const a = Reflect.apply((n: number) => n, null, [1]);
const b: string = a;
const c = Reflect.getOwnPropertyDescriptor({name: "x"}, "name");
const d: number = c!.value!;
Reflect.defineProperty({}, "key", { value: true });`, [2322, 2322]);

  verify(`const noOp = () => {};
const x = Reflect.apply(noOp, this, []);
const y: undefined = this;
const z: number = this;
const me = () => this;
const w: string = me();
function foo() { return this; }`, [2322, 2322, 2683]);

  verify(`const obj = { name: "x" };
const ok: boolean[] = [
  Reflect.defineProperty(obj, "n", { configurable: true, get() { return this.missing; } }),
  Reflect.deleteProperty(obj, Symbol()), Reflect.has(obj, 1),
  Reflect.isExtensible(obj), Reflect.preventExtensions(obj),
  Reflect.set(obj, "name", 1, {}), Reflect.setPrototypeOf(obj, null)
];
const proto: object | null = Reflect.getPrototypeOf(obj);
const no: object = Reflect.getPrototypeOf(obj);
const bad: string = Reflect.setPrototypeOf(obj, {});
Reflect.defineProperty(obj, "n", { value: true, badOption: 1 });`, [2322, 2322, 2353]);

  verify(`this++; ++this; this.foo; const q = this!.x;
type T = typeof this; const z: T = 1; const me = () => this; const bad: number = me();
namespace N { const q = this; }
const that = this;
function f(){ return this; }`, [2357, 2532, 2357, 2532, 2532, 2339, 2322, 2322, 2331, 2683, 2683]);

  verify(`class Model {
  static create = this;
  self = this;
  method = () => this;
}
const item: Model = new Model.create();
const self: Model = item.self;
const method: Model = item.method();
const fail: number = item.self;`, [2322]);

  verify(`declare function f(a: number, b?: string): number;
const arr = [2, "yes"] as const;
const a: string = Reflect.apply(f, undefined, arr);
const b: string = Reflect.apply(f, undefined, [1]);
const c: string = Reflect.apply(f, undefined, [false]);
const d: string = Reflect.apply(f, undefined, []);
class P { constructor(public v: number) {} }
class Q extends P {}
const r: string = Reflect.construct(P, [1], Q).v;
const q: number = Reflect.construct(P, [1], Q).v;
const p: string = Reflect.construct(P, [1] as const).v;`, [2322, 2322, 2322, 2322]);

  verify(`function get<T extends object, K extends keyof T>(obj:T, key:K):T[K] {
 return Reflect.get(obj, key);
}
const obj = { a: 1, b: "hi" };
const ok: string = get(obj,"b");
const bad: string = get(obj,"a");
const key = Symbol();
interface Obj { [key]: string; opt?: number; }
declare const o: Obj;
const val: number = Reflect.get(o, "opt");
const val2: number = Reflect.get(o, key);
const a: number = Reflect.get(o, "invalid");`, [2322, 2322, 2322]);

  verify(`const o = {f(){return 2;}};
const apply = Reflect.apply;
const a: string = apply(o.f, o, []);
const b: string = Reflect.apply<{}, [], number>(o.f, {}, []);
Reflect.apply<{}, [], number>(o.f, {}, [1]);
const bad: string = Reflect.construct<[], Date>(Date, []);
const t: string = Reflect.apply(() => 2, null, []);
const str: string = Reflect.apply(() => 2, null, { length: 1, 0: 1 });
const absent: number = Reflect.get([42], "other");
const fail1: boolean = Reflect.get([42], "length");
const fail2: boolean = Reflect.get([42], 0);
const fail3: boolean = Reflect.get([42], "0");`, [2322, 2322, 2345, 2322, 2322, 2322, 2322]);

  verify(`const data = new Uint8Array([1, 2, 3]);
const blob = new Blob([data, "text"], { type: "text/plain", endings: "native" });
const file = new File([blob, data.buffer, "tail"], "data.txt", { lastModified: 1 });
const b: Blob = file;
const text: Promise<string> = file.text();
const buffer: Promise<ArrayBuffer> = file.arrayBuffer();
const bytes: Promise<Uint8Array<ArrayBuffer>> = file.bytes();
const section: Blob = file.slice(0, 3);
const filename: string = file.name;
const changed: number = file.lastModified;
const payload = new Response(file);
const req = fetch("example", { method:"POST", body: file });`);

  verify(`new File();
new File([], 1);
new File([123], "x");
new File([], "x", {lastModified: "y"});
new Blob([{}]);
new Blob([], {endings:"bad"});
declare const file: File;
file.name = "x";
file.size = 10;
const mismatch: number = file.name;
const part: File = file.slice(0);
const p: Promise<number> = file.text();`, [2554, 2345, 2322, 2322, 2322, 2322, 2540, 2540, 2322, 2739, 2322]);

  verify(`declare const files: FileList;
const f: File = files[0];
const first: File | null = files.item(0);
for (const file of files) { const size: number = file.size; }
const read: ReadableStream<Uint8Array<ArrayBuffer>> = f.stream();
const wrong: string = read.locked;
const r = read.getReader();
const x = await r.read();
const value: Uint8Array<ArrayBuffer> | undefined = x.value;
const nope: string = x.value!;
const cancel: Promise<void> = r.cancel();`, [2322, 2322]);

  verify(`type Images<K extends string> = { [P in K]: File } & { prepare(): K };
declare function images<K extends string>(keys: K[]): Images<K>;
const { prepare, ...rest } = images(["cover"]);
const title: string = rest.cover.name;
const no: number = rest.cover.name;
const result: "cover" = prepare();`, [2322]);

  verify(`import get = Reflect.get;
const a: string = get({x:1},"x");
const b: number = get({x:1},"x");`, [2322]);

  verify(`import R = Reflect;
const a: string = R.get({x:1},"x");
const b: number = R.get({x:1},"x");`, [2322]);

  verify(`type R = Reflect;
type G = Reflect.get;
type Bad = Reflect.missing;
type G2 = typeof Reflect.get;
const f: G2 = Reflect.get;
const x: string = f({a:1},"a");`, [2709, 2749, 2694, 2322]);

  verify(`const o = {};
Reflect.apply(() => 1, null, "hi");
Reflect.construct(Date, "hi");
const n: number = Reflect.get(o, Symbol());
const c: string = Reflect.get(Date, "name");
const d: number = Reflect.apply((...a:number[]) => a.length, null, [1]);
const e: string = Reflect.apply((...a:number[]) => a.length, null, [1]);`, [2322]);

  verify(`const a: ArrayLike<string> = "hi";
const b: ArrayLike<number> = "hi";
const c: { [key:number]: string } = "hi";
const d: { [key:string]: string } = "hi";
const e: { [key:number]: boolean } = "hi";
const f: { length: number; [key:number]: string } = "hi";`, [2322, 2322, 2322]);

  verify(`const f = new File(["alpha"], "alpha.txt");
const parts = f.stream().tee();
const status: boolean = parts[0].locked;
for await (const chunk of f.stream()) {
 const x: Uint8Array<ArrayBuffer> = chunk;
 const y: string = chunk;
}
const a = await f.stream().getReader().read();
if (!a.done) {const chunk: Uint8Array<ArrayBuffer> = a.value;}`, [2322]);

  verify(`class File { constructor(public n: number) {} }
const f = new File(1);
const name: string = f.name;
const g = new globalThis.File([""],"ok");
const str: string = g.name;
const bad: number = g.name;`, [2339, 2322]);

  verify(`type T = typeof Reflect;
type A = Reflect;
const Reflect = { get(x: number) { return x; } };
import read = Reflect.get;
const wrong: string = read({a:1},"a");`, [2709, 2437, 2322]);

  verify(`const obj = { a: 1 };
const out = Reflect.get(obj, "a");
const q: number = out;
const descriptor = Reflect.getOwnPropertyDescriptor(obj, "a");
const maybe: number | undefined = descriptor?.value;
const keys = Reflect.ownKeys(obj);
const p = Reflect.getPrototypeOf(obj);
Reflect.defineProperty(obj,"b",{get() { return this.a; }});`);

  verify(`const f = new File([], "foo");
const t: Blob = f;
const x: string = (await t.bytes())[0];
const y: string = t.stream().locked;
const z: boolean = f.webkitRelativePath;
const w = new Blob([new SharedArrayBuffer(2)]);`, [2322, 2322, 2322, 2322]);

  verify(`const me: typeof globalThis = this;
const unlikely: undefined = this;
const f = () => this;
function f1() { return this; }`, [2322, 7041, 2683], "legacy");

  console.log('Reflect signatures, receiver scopes and library types passed');
} finally {
  rmSync(cwd, { recursive: true, force: true });
}
