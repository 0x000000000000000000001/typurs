import assert from 'node:assert/strict';
import { spawnSync } from 'node:child_process';
import { mkdtempSync, readFileSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join, resolve } from 'node:path';
import { fileURLToPath, pathToFileURL } from 'node:url';

const cli = resolve(process.env.TYPURS || fileURLToPath(new URL('../bin/typurs', import.meta.url)));
const reference = process.argv[2] && resolve(process.argv[2]);
const cwd = mkdtempSync(join(tmpdir(), 'typurs-overloads-'));
const put = (name, source) => writeFileSync(join(cwd, name), source);

function run(bin, args, expected = 0) {
  const options = ['--strict', '--ignoreConfig', '--target', 'esnext', '--module', 'esnext', '--pretty', 'false'];
  const proc = spawnSync(bin, [...options, ...args], { cwd, encoding: 'utf8', timeout: 10000 });
  assert.ifError(proc.error);
  const text = proc.stdout + proc.stderr;
  assert.equal(proc.status, expected, text);
  return [...text.matchAll(/\((\d+),(\d+)\): error TS(\d+):/g)].map(m => m.slice(1).map(Number));
}

function check(source, codes) {
  put('case.mts', source);
  const args = ['--noEmit', 'case.mts'];
  const actual = run(cli, args, codes.length ? 2 : 0);
  assert.deepEqual(actual.map(d => d[2]), codes, source);
  if (reference) assert.deepEqual(actual, run(reference, args, codes.length ? 2 : 0), source);
}

async function execute(bin, dir) {
  run(bin, ['--declaration', '--outDir', dir, 'api.mts', 'group.mts', 'anonymous.mts']);
  const emitted = readFileSync(join(cwd, dir, 'api.mjs'), 'utf8');
  assert.equal(emitted.match(/function convert\(/g)?.length, 1);
  const declared = readFileSync(join(cwd, dir, 'api.d.mts'), 'utf8');
  assert.equal(declared.match(/function convert\(/g)?.length, 2);
  assert.doesNotMatch(declared, /function convert\(x: [^)]*\|/);
  const load = name => import(pathToFileURL(join(cwd, dir, name + '.mjs')));
  const api = await load('api');
  assert.equal(api.answer, 42);
  assert.equal(api.convert('hello'), 'HELLO');
  assert.equal(api.unpack([1, 2, 3]), 1);
  assert.equal(api.unpack('typed'), 't');
  assert.equal(api.identity(3), 3);
  assert.equal(await api.toAsync('ok'), 'ok');
  assert.deepEqual([...api.emit(5)], [5]);
  assert.equal(api.nested(7), 14);
  assert.equal(api.flag(false), 'off');
  const group = await load('group');
  assert.equal(group.Api.select('typed'), 'typed');
  assert.equal(group.default(7), 7);
  assert.equal((await load('anonymous')).default('value'), 'value');
}

try {
  // Overloads can be offset by unrelated members. Try a later signature
  // if the first one with the right name has an incompatible return type.
  const reordered = `
    interface Source {
      extra: number;
      parse(value: number): number;
      parse(value: string): string;
      stamp: boolean;
    }
    declare const source: Source;
    const target: {
      stamp: boolean;
      parse(value: string): string;
      parse(value: number): number;
      missing?: string;
    } = source;
  `;
  check(reordered, []);
  check(reordered + 'const wrong: { parse(value: number): string } = source;', [2322]);
  check(reordered + 'const wrong: { stamp?: number } = source;', [2322]);
  check(reordered + 'const wrong: { extra: number; stamp: boolean; missing: number } = source;', [2741]);

  // A nested intersection of functions keeps all its signatures. An
  // intersection of objects still has to combine their properties.
  const callable = `
    type Convert = ((x: string) => string) & ((x: number) => number);
    type Flag = (x: boolean) => boolean;
    declare const convert: Convert & Flag;
    const fromString: (x: string) => string = convert;
    const fromFlag: Flag = convert;
    declare const both: { a: number } & { b: boolean };
    const merged: { b: boolean; a: number } = both;
  `;
  check(callable, []);
  check(callable + 'const wrong: (x: boolean) => number = convert;', [2322]);
  check(callable + 'const wrong: { a: boolean; b: boolean } = both;', [2322]);

  // Later interface groups take precedence for ordinary parameters.
  // Literal overloads retain their original order across declarations.
  const merged = `
    interface Entry {
      read(k: "first"): string;
      read(k: string): string;
      read(k: number): number;
      (k: "left"): boolean;
      new (value: string): { parsed: string };
    }
    interface Entry {
      read(k: "first"): number;
      read(k: "second"): string;
      read(k: string): number;
      (k: "right"): number;
      new (value: number): { parsed: number };
    }
    declare const entry: Entry;
    const first: string = entry.read("first");
    const second: string = entry.read("second");
    const wide: number = entry.read("other");
    const old: number = entry.read(7);
    const left: boolean = entry("left");
    const right: number = entry("right");
    const a: string = new entry("a").parsed;
    const b: number = new entry(2).parsed;
  `;
  check(merged, []);
  check(merged + `
    const bad: string = entry.read("other");
    const wrong: number = entry("left");
    const nope: string = new entry(2).parsed;
  `, [2322, 2322, 2322]);

  // Ordinary declarations and a nested shadow must leave both ambient
  // signatures available to subsequent top-level calls.
  check(`
    declare function read(label: string): number;
    declare function read(code: number): string;
    const isNumber: number = read("main");
    const isString: string = read(2);
    let fallback: number = read("other");
    function local() {
      const read = (a: boolean) => a;
      const isBoolean: boolean = read(true);
      return read(2);
    }
    const wrong: string = read("top");
    const duplicate = 1;
    const duplicate = 2;
  `, [2345, 2322, 2451, 2451]);

  put('api.mts', `
    export const answer = convert(21);
    export function convert(x:number):number;
    export function convert(x:string):string;
    export function convert(x:number|string):number|string {return typeof x==="number" ? x * 2 : x.toUpperCase();}
    export function unpack<T>(x:T[]):T;
    export function unpack(x:string):string;
    export function unpack(x:any):any {return x[0];}
    export function identity(x:number):number;
    export function identity(x:number|string){return x;}
    export function toAsync(x:number):Promise<number>;
    export function toAsync(x:string):Promise<string>;
    export async function toAsync(x:any) { return x; }
    export function emit(x:string):Generator<string>;
    export function emit(x:number):Generator<number>;
    export function* emit(x:any):Generator<any> {yield x;}
    export function nested(x:number) {
      function double(n:number):number;
      function double(n:string):string;
      function double(n:any){return n+n;}
      return double(x);
    }
    export function flag(on: true): "on";
    export function flag(on: false): "off";
    export function flag(on: boolean) {return on?"on":"off";}
  `);
  put('group.mts', `
    export namespace Api {
     export function select(x:number):number;
     export function select(x:string):string;
     export function select(x:number|string) {return x;}
    }
    export default function render(x:number):number;
    export default function render(x:string):string;
    export default function render(x:number|string) {return x;}
  `);
  put('anonymous.mts', `
    export default function(x:string):string;
    export default function(x:number):number;
    export default function(x:string|number){return x;}
  `);

  await execute(cli, 'native');
  if (reference) await execute(reference, 'reference');

  check(`
    import { convert, unpack, flag, emit, toAsync } from './native/api.mjs';
    import render, { Api } from './native/group.mjs';
    import anonymous from './native/anonymous.mjs';
    const n: number = convert(2);
    const s: string = convert('x');
    const first: number = unpack([2, 3]);
    const yes: 'on' = flag(true);
    const event: Promise<number> = toAsync(3);
    const iterator: Generator<string> = emit('x');
    const selected: number = Api.select(2);
    const rendered: string = render('ok');
    const result: number = anonymous(1);
  `, []);
  check(`
    import { convert, identity } from './native/api.mjs';
    convert(true);
    identity('x');
    const n: number = convert('x');
  `, [2769, 2345, 2322]);

  check(`
    function foo(x:number):number;
    function foo(x:string):string;
    function foo(x:any): any { return x; }
    foo(true);
    foo();
    foo(1,2);
    const wrong:string=foo(123);
    function one(x:string):number;
    function one(x:string|number){return 1;}
    one(1);
    function nothing(n:number):void;
    const x=1;
    function red(a:number):void;
    function blue(a:number):void {}
    function fail(x:number):string;
    function fail(x:string):string;
    function fail(x:boolean):string {return '';}
    function fail2(x:boolean):number;
    function fail2(x:string):number;
    function fail2(x:number):string {return '';}
    function optional(x:string):string;
    function optional(x?:string):string {return '';}
    function required(x?:string):number;
    function required(x:string):number {return 1;}
    function arity():string;
    function arity(x:string):string;
    function arity(x:string):string {return '';}
    function fallback(): number;
    function fallback(): string {return '';}
    function dup(x:number):number;
    function dup(x:number){return x;}
    function dup(x:number){return x;}
    function other(x:number):string;
    declare function other(x:string):string;
    function lone(a:number):number;
    function lone(a:string):string;
  `, [2769, 2554, 2554, 2322, 2345, 2391, 2389, 2394, 2394, 2394, 2394, 2394, 2393, 2393, 2393, 2384, 2391]);
  check(`
    export function mixed(a:string):string;
    function mixed(a:number):number;
    function mixed(a:any){return a;}
    function mixed2(a:string):string;
    export function mixed2(a:number):number;
    export function mixed2(a:any){return a;}
    export function mixed3(a:string):string;
    function mixed3(a:any){return a;}
    declare function declared(s:string):string;
    function declared(s:any):any{return s;}
    function sig(x) ;
    function sig(x:any){ return 2; }
    function defaults(x:number=1):number;
    function defaults(x=1){return x;}
    function* gen(s:number):Generator<string>;
    function* gen(s:number):Generator<string>{yield 'ok';}
    function bad1(a:number):string;
    const bad2 = 1;
    function bad1(a:number):string{return '';}
    function lacks(a:number):string;
    function lacks(a:string):number;
    function foo(a:number):void;
    function foo(a:number):void {}
    function takes<T>(x:T):T;
    function takes(x:unknown) {return x;}
    function num(x:number):number;
    function num(x:number) {return "ok";}
    function okay(): void;
    function okay() { return 1;}
    function okay2(): number;
    function okay2():void {}
  `, [2383, 2383, 2383, 2384, 7010, 7006, 2371, 1222, 2391, 2391, 2394, 2394]);
  check(`
    declare function early(x:number):number;
    const before = pick(true);
    function pick(x:string):string;
    function pick(x:number):number;
    function pick(x:boolean):boolean;
    function pick(x:any):any{ return x; }
    pick({});
    const bad:number = pick("x");
    function trim(x:string):string;
    function trim(x:string,n:number):string;
    function trim(x:string,n?:number){return x;}
    trim(2);
    trim("x",false);
    trim();
    trim("x",1,2);
    function item(n:number):string;
    function item(s:string):number;
    function item(value:string|number){return typeof value==="number" ? "" : 0;}
    item(false);
    function unwrap<T>(x:T[]):T;
    function unwrap<T>(x:T):T;
    function unwrap(value:any){return value;}
    const s:string=unwrap([1]);
    const huge:string=unwrap(1);
    function tag(mode:"compact",n:number):string;
    function tag(mode:"full",n:number):number;
    function tag(mode:string,n:number):string|number{return n;}
    tag("unknown",1);
    function exact(x:"a"):1;
    function exact(x:"b"):2;
    function exact(x:string):number{ return x==="a"?1:2; }
    exact("c");
    const y:2=exact("a");
    function internal(x:string):string;
    function internal(x:number):number;
    function internal(x:any){ if(typeof x==="boolean") return internal(false); return x; }
    function overloaded<T>(x:T[]):T;
    function overloaded(x: number):number;
    function overloaded(x:any){return x;}
    const z=overloaded<boolean>(true);
  `, [2769, 2322, 2345, 2345, 2554, 2554, 2394, 2769, 2322, 2322, 2769, 2769, 2322, 2769, 2345]);
  check(`
    function a(x:number|string):number;
    function a(x:number){return x;}
    function b(x:any):string;
    function b(x:number){return '';}
    function c(x:{a:string}):string;
    function c(x:{a:string,b:string}){return '';}
    function d(x?:number):string;
    function d(x:number){return '';}
    function e(...x:string[]):number;
    function e(x:string){return 1;}
    function f(x:number,y:string):number;
    function f(x:number){return 1;}
    function g(x:number):number;
    function g(x:number,y?:string){return 1;}
    function h(x:number):number;
    function h(x:number):number|string {return '';}
    function i(x:number):number|string;
    function i(x:number):number{return 1;}
    function j(x:number):void;
    function j(x:number){return 1;}
    function k<T>(x:T):string;
    function k(x:number){ return ''; }
    function l(n:string):string;
    function l(x:number): string {return '';}
    function t(this: string, value: string):string;
    function t(this: number, value: string): string {return '';}
  `, [2394, 2394, 2394, 2394, 2394]);
  check(`
    function a(x:number):number;
    function a(x:string):string;
    function b(x:any) {return x;}
    function c(x:number):number;
    function d(x:number):number;
    function d(x:any){return x;}
    function e(x:number):number;
    interface X {}
    function e(x:any){return x;}
    function f(x:number):number;
    function f(x:number):string;
    function f(x:any){return true;}
    function g(x:number):number;
    function g(x:number):string;
    function h(x:number):number;
    declare function h(x:string):string;
    function k(x:number):number;
    function k(x:string):string;
    function k(x:number|string):number {return 1;}
    function m(x:number):string;
    function m(x:number):string{return '';}
    function m(x:number):string;
    function n(x:string):string;
    function n(x:string):string{return '';}
    function n(x:number):number;
    function n(x:number):number{return 1;}
    export function gen(x:number):number;
    export function gen(x:string):string;
    function gen(x:any){return x;}
  `, [2389, 2391, 2391, 2394, 2391, 2384, 2394, 2391, 2393, 2393, 2393, 2394, 2393, 2383, 2383]);

  // Either signature can satisfy an assignment. A call still picks the
  // first applicable overload, including through inherited intersections.
  check(`
    interface Left { select(x: string, n?: number): "left"; }
    interface Right { select(x: string, n?: number): "right"; }
    declare const combined: Left & Right;
    const a: Left = combined;
    const b: Right = combined;
    const left: "left" = combined.select("x");
    const wrong: "right" = combined.select("x", 1);
    const invalid: { select(x: string, n?: number): "other" } = combined;
  `, [2322, 2322]);
  check(`
    type Parse = ((...values: readonly number[]) => string) & ((flag: boolean) => number);
    declare const parse: Parse;
    const text: (...values: readonly number[]) => string = parse;
    const wrong: (...values: readonly string[]) => string = parse;
    declare const required: ((x: string) => number) & ((x: number) => string);
    const optional: (x?: string) => number = required;
  `, [2322, 2322]);
  check(`
    declare const one: unique symbol;
    declare const two: unique symbol;
    declare const choose: ((key: "x") => typeof one) & ((key: "y") => typeof two);
    const valid: (key: "x") => typeof one = choose;
    const wrong: (key: "x") => typeof two = choose;
    declare const map: (<T>(item: T) => T[]) & ((n: number) => string);
    const identity: (item: string) => string = map;
  `, [2322, 2322]);

  // Overloaded sources use erased signatures. An intersection with a
  // property still has just one call signature. A target intersection
  // requires assignment to each of its components independently.
  check(`
    type Convert = <T>(item: T) => T[];
    type Identity = <T>(item: T) => T;
    type Show = (n: number) => string;
    declare const combined: Convert & Show;
    declare const reversed: Show & Convert;
    declare const alone: Convert;
    declare const tagged: Convert & { tag: string };
    declare const show: Show;
    const a: Identity = combined;
    const b: Identity = reversed;
    const c: Show & Identity = combined;
    const d: Identity = alone;
    const e: Identity = tagged;
    const f: Show & Identity = show;
    const g: <T>(item: T) => { a: T } = combined;
  `, [2322, 2322, 2322, 2322]);

  // Only distinct call signatures count, including through aliases and object members.
  check(`
    type Convert = <T>(item: T) => T[];
    type Show = (item: number) => string;
    type Identity = <T>(item: T) => T;
    declare const taggedBoth: Convert & Show & { tag: string };
    const ok: Identity = taggedBoth;
    interface Over { <T>(x: T): T[]; (n: number): string; }
    declare const over: Over;
    const ok2: Identity = over;
    type Both = Convert & Show;
    declare const nested: Both & { extra: boolean };
    const ok3: Identity = nested;
    declare const repeated: Convert & Convert;
    const fail: Identity = repeated;
    declare const recast: Convert & (<A>(item: A) => A[]);
    const fail2: Identity = recast;
    declare const fn: Convert & { extra: string };
    const fail3: Identity = fn;
    type Alias = Convert;
    declare const same: Convert & Alias;
    const dup: Identity = same;
  `, [2322, 2322, 2322, 2322]);

  // An explicit receiver affects assignment even though it takes no argument position.
  check(`
    declare const pair: (<T>(this: string, x: T) => T[]) & ((this: string, x: number) => string);
    const bad: <T>(this: number, x: T) => T = pair;
    declare const single: (this: string, x: number) => number;
    const badSingle: (this: number, x: number) => number = single;
    declare const noContext: (this: void, x: number) => number;
    const compatible: (this: number, x: number) => number = noContext;
    const badVoid: (this: void, x: number) => number = single;
    type Action = (this: string, value: string) => string;
    declare const direct: Action & ((this: string, value: number) => number);
    const wrongReceiver: (this: number, value: string) => string = direct;
    type A = { x: string };
    type B = A & { n: number };
    declare const wide: (this: A) => number;
    declare const narrow: (this: B) => number;
    const acceptsNarrow: (this: B) => number = wide;
    const rejectsWide: (this: A) => number = narrow;
    declare const item: { run(this: B): number };
    const method: { run(this: A): number } = item;
  `, [2322, 2322, 2322, 2322, 2322]);

  // Infer the receiver and ordinary arguments independently, including recursive methods.
  check(`
    declare function receiver<T>(work: (this: T) => void): T;
    declare function h(this: number): void;
    const numberOk: number = receiver(h);
    const stringBad: string = receiver(h);
    declare function map<T, U>(work: (this: T, value: U) => void): [T, U];
    declare function handle(this: "hello", value: number): void;
    const pair: ["hello", number] = map(handle);
    const invalid: [number, "hello"] = map(handle);
    interface Self { run(this: this, n: number): void; data: string; }
    interface Other { run(this: this, n: number): void; data: number; }
    function test(x: Self | Other) { x.run(1); }
  `, [2322, 2322, 2684]);

  // Intersected object members can carry several copies of a signature.
  // Distinguish aliased parameters, optional properties and return types.
  check(`
    interface Entry<T> { value: T }
    interface Model { title: string; load(i: Entry<number>): string; render(): string }
    interface LayerA extends Model {}
    interface LayerB extends Model {}
    type Stack = LayerA & LayerB & LayerA & LayerB;
    declare const stack: Stack;
    const title: string = stack.title;
    const name: () => string = stack.render;
    const badRead: boolean = stack.title;
    const wrongResult: () => boolean = stack.render;
    const wrongArg: (e: Entry<string>) => string = stack.load;
    declare const optional: (Entry<string> | undefined);
    const forward: undefined | Entry<string> = optional;
    const mismatch: Entry<number> | undefined = optional;
  `, [2322, 2322, 2322, 2322]);
  // Keep overload pairing and nominal identity, even with equal arity.
  check(`
    type Enabled = { kind: "on"; n: number };
    type Disabled = { kind: "off"; s: string };
    declare const first: unique symbol;
    declare const second: unique symbol;
    type A = { load: (this: Enabled, id: number, tag?: string) => typeof first; note?: string | number };
    type B = { load: (this: Disabled, id: number, tag?: string) => typeof second; note?: string | number };
    type SetOne = A & B & A;
    declare const original: SetOne["load"];
    const intact: SetOne["load"] = original;
    const inverse: (B & A)["load"] = original;
    const receiver: (this: Enabled, id: number, tag?: string) => typeof second = original;
    const input: (this: Enabled, id: string, tag?: string) => typeof first = original;
    const rest: (this: Enabled, id: number, ...tag: number[]) => typeof first = original;
    const wrongUnion: typeof first | undefined = null as unknown as typeof second | undefined;
  `, [2322, 2322, 2322, 2322]);

  // The repeated method may appear at either end of the overload list.
  // A single incompatible result still fails at every depth.
  for (const width of [2, 5, 16]) {
    const parts = Array.from({ length: width }, (_, i) =>
      `interface Part${i} { method(s: string): number; title: string }`);
    const all = parts.map((_, i) => 'Part' + i).join(' & ');
    check(`${parts.join('\n')}
type Collection = ${all};
type Read = Collection["method"];
declare const read: Read;
declare const input: Collection;
const fn: (s: string) => number = read;
const same: Read = input.method;
const result: number = read("ok");
const different: string = input.title;
const wrong: ((s: string) => number) & ((s: string) => string) = read;
const second: (s: boolean) => number = read;
const third: string = read("bad");`, [2322, 2322, 2322]);
  }

  console.log('Overload resolution, implementation compatibility, erasure and declarations passed');
} finally {
  rmSync(cwd, { recursive: true, force: true });
}
