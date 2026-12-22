import assert from 'node:assert/strict';
import { spawnSync } from 'node:child_process';
import { mkdtempSync, readFileSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join, resolve } from 'node:path';
import { fileURLToPath, pathToFileURL } from 'node:url';

const cli = resolve(process.env.TYPURS || fileURLToPath(new URL('../bin/typurs', import.meta.url)));
const reference = process.argv[2] && resolve(process.argv[2]);
const cwd = mkdtempSync(join(tmpdir(), 'typurs-generators-'));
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
  run(bin, ['--declaration', '--outDir', dir, 'runtime.mts']);
  const declaration = readFileSync(join(cwd, dir, 'runtime.d.mts'), 'utf8');
  assert.match(declaration, /range\(start\?: number, end\?: number\): Generator<number, number, unknown>/);
  assert.match(declaration, /delegate\(\): Generator<string, number, boolean>/);
  assert.match(declaration, /events\(\): AsyncGenerator<number, string, unknown>/);
  const ns = await import(pathToFileURL(join(cwd, dir, 'runtime.mjs')));
  assert.deepEqual([...ns.range(2)], [2, 3, 4]);
  assert.deepEqual([...ns.values(['a', 'b'])], ['a', 'b']);
  assert.deepEqual([...new ns.Count()], [2, 3, 4]);
  assert.deepEqual([...new ns.Count().single()], [7]);
  assert.deepEqual([...ns.generator()], ['a', 'b', 'c']);
  assert.deepEqual([...ns.methods.read()], [11]);
  assert.deepEqual([...ns.branches(true)], ['a', 'c']);
  assert.deepEqual([...ns.default()], [undefined, undefined]);
  const it = ns.delegate();
  assert.deepEqual(it.next(), { value: 'ready', done: false });
  assert.deepEqual(it.next(true), { value: 'done', done: false });
  assert.deepEqual(it.next(), { value: 1, done: true });
  const interrupted = ns.delegate();
  interrupted.next();
  assert.deepEqual(interrupted.return(42), { value: 'done', done: false });
  assert.deepEqual(interrupted.next(), { value: 42, done: true });
  const echo = ns.echo();
  assert.equal(echo.next().value, 'number');
  assert.equal(echo.next(3).value, 3);
  assert.deepEqual(echo.next(), { value: 4, done: true });
  assert.deepEqual([ns.defaults(), ns.defaults(3), ns.first(undefined, 4), ns.unpack()], [3, 5, 7, 7]);
  const events = ns.wrapped();
  for (const value of [1, 2, 3]) assert.deepEqual(await events.next(), { value, done: false });
  assert.deepEqual(await events.next(), { value: 'finished', done: true });
  assert.equal(await ns.consume(), 6);
}

try {
  put('runtime.mts', `
    export function* range(start = 0, end = start + 3) {
      for (let i = start; i < end; i++) yield i;
      return end;
    }
    export function* ask(): Generator<string, number, boolean> {
      const ready: boolean = yield "ready";
      return ready ? 1 : 0;
    }
    export function* delegate() {
      try { return yield* ask(); }
      finally { yield "done"; }
    }
    export function* echo() {
      const n:number = yield "number";
      yield n;
      return n + 1;
    }
    export function* values<T>(items: readonly T[]) {
      yield* items;
    }
    export class Count implements Iterable<number> {
      *[Symbol.iterator]() { yield* range(2, 5); }
      *single(value = 7) { yield value; }
    }
    export const generator = function* (word = "abc") {
      yield* word;
      return word.length;
    };
    export const methods = { *read() { yield 11; } };
    export function* branches(yes:boolean) {
      if (yes) {yield "a";} else {yield "b";}
      switch (yes) {case true: yield "c";}
    }
    export function defaults(n=1, m=n+2):number {return m;}
    export function first(a=3, b:number) {return a+b;}
    export function unpack({a,b}={a:2,b:5}) {return a+b;}
    export async function* events() {
      yield Promise.resolve(1);
      yield* [Promise.resolve(2),Promise.resolve(3)];
      return "finished";
    }
    export async function* wrapped(): AsyncGenerator<number, string> {
      return yield* events();
    }
    export async function consume() {
      let total=0;
      for await (const event of wrapped()) total+=event;
      return total;
    }
    export default function* fallback() {
      yield;
      yield
      42;
    }
  `);
  await execute(cli, 'native');
  if (reference) await execute(reference, 'reference');

  put('consumer.mts', `
    import {range, ask, events, Count, values, consume, defaults} from "./native/runtime.mjs";
    const g: Generator<number, number, unknown> = range();
    const result = ask().next(true);
    if (result.done) {const n: number = result.value;}
    else {const s: string = result.value;}
    const ns: number[] = [...new Count()];
    const strings: string[] = [...values(["a", "b"])];
    const total: number = await consume();
    const received: AsyncGenerator<number, string, unknown> = events();
    const value: number = defaults();
  `);
  run(cli, ['--noEmit', 'consumer.mts']);
  if (reference) run(reference, ['--noEmit', 'consumer.mts']);

  // Exercise normalization both directly and via a generic projection.
  const literals = Array.from({length: 24}, (_, i) => `"v${i}"`);
  const yields = literals.map(x => `yield ${x};`).join(' ');
  const aliases = `type A = "A"; type B = "B";`;
  put('wide.mts', `
    ${aliases}
    export function* wide(a: A, b: B) {
      yield a; yield b; yield a; ${yields} yield "v0";
    }
  `);
  run(cli, ['--declaration', '--outDir', 'native', 'wide.mts']);
  const wide = readFileSync(join(cwd, 'native', 'wide.d.mts'), 'utf8');
  const match = wide.match(/Generator<([^,]+),/);
  assert.ok(match, wide);
  assert.deepEqual(match[1].split(' | ').toSorted(), ['A', 'B', ...literals].toSorted(), wide);
  assert.equal(wide.match(/"v0"/g).length, 1);
  check(`
    ${aliases}
    const left: unique symbol = Symbol();
    const right: unique symbol = Symbol();
    function* symbols(a: A, b: B) {
      yield a; yield b; yield left; yield right; yield left; ${yields} yield "v0";
    }
    const xs = [...symbols("A","B")];
    xs.push(left); xs.push(right);
    const wrong: unique symbol = Symbol();
    xs.push(wrong);
  `, [2345]);
  check(`
    type Row = ${literals.map(x => `{name: ${x}}`).join(' | ')};
    type Selected<T extends Row["name"]> = T;
    function project<T extends Row["name"]>(name: T): Selected<T> { return name; }
    type Invalid = Selected<"v0" | "other">;
  `, [2344]);

  check(`
    function* invalid(): number {yield 1; return 1;}
    function* bad(): Generator<number,string,boolean> { const x:number = yield 'bad'; return 1; }
    function* noReturn(): Generator<number,string,boolean> {yield 1;}
    function* noYield(): Generator<number, void> { yield; }
    function* bare() { const x = yield 1; return x; }
    function* assign() { const x: string = yield 1; return x; }
    function* star() { yield* 12; }
    function* missing(): void { yield true; }
    function* extra(): Generator<number,void> {yield 1; return 1;}
    function other() {yield 1;}
    declare function* ambient(): Generator<string>;
    function* badParam(x = yield 1) {yield x;}
    const g = bad(); g.next(1); g.next(false,true); g.return(123); g.throw();
  `, [2322, 2322, 2322, 2322, 2355, 2322, 7057, 2488, 2505, 2322, 1163, 1221, 2523, 7057, 2345, 2345, 2345, 2554]);
  check(`
    declare const g: Generator<number, string, boolean>;
    for (const x of g) {x;}
    const [x] = g;
    const a = [...g];
    const v = g.next(undefined);
    g.next('abc');
    g.next(0,1);
    g.return();
    g.throw();
    declare const f: Generator<number, void>;
    f.return();
    declare const w: AsyncGenerator<string, string, boolean>;
    for await (const x of w) {x;}
    for (const x of w) {x;}
    for await (const y of g) {y;}
    async function* foo(){yield* 1;}
    function* bar() {yield* w}
    function* input():Generator<number, number, boolean> {return yield* [1,2]}
    function* q(): Generator<number, string, unknown> {const value:number = yield 1; return 'ok';}
  `, [2763, 2765, 2764, 2345, 2345, 2345, 2554, 2554, 2763, 2488, 2763, 2504, 2488, 2322, 2322]);
  check(`
    async function* next():AsyncGenerator<number, string, boolean> {
     const x = yield Promise.resolve(1);
     const y:boolean=x;
     const b:number=x;
     return Promise.resolve("hello");
    }
    const result = await next().next(true);
    if (result.done) {const ok:string=result.value; const bad:number=result.value;}
    else { const ok:number=result.value; const bad:string=result.value; }
    for await (const x of next()) {const ok:number=x; const wrong:string=x;}
    async function* inner():AsyncGenerator<number,string> {
     yield* [Promise.resolve(2)];
     return Promise.resolve("ok");
    }
    async function* outer():AsyncGenerator<number,string> {
     return yield* inner();
    }
    async function* bad():AsyncGenerator<string, number> {yield Promise.resolve(1);return Promise.resolve("x");}
    function* delegate<T>(items:Iterable<T>):Generator<T> {yield* items;}
  `, [2322, 2322, 2322, 2763, 2322, 2322, 2322]);
  check(`
    type F = (x:string)=>number;
    function* x1():Generator<F,F,F> { yield x=>x.length; return x=>x.length; }
    function* x2():Iterator<F,F,F> { yield x=>x.length; return x=>x.length; }
    function* x3():Iterable<F,F,F> { yield x=>x.length; return x=>x.length; }
    function* x4():IterableIterator<F,F,F> { yield x=>x.length; return x=>x.length; }
    async function* x5():AsyncIterator<F,F,F> { yield x=>x.length; return x=>x.length; }
    declare let gen: Generator<F,F,F>;
    const gen2:Iterator<F,F,F> = gen;
    const gen3:Iterable<F,F,F> = gen;
    const gen4:IterableIterator<F,F,F> = gen;
    function* side():Generator<string, number, boolean> {yield "a"; return 1;}
    const a:Iterable<string> = side();
    const b:Iterator<string, number> = side();
    const c:Generator<string, number> = side();
    const d:Generator<string, boolean> = side();
    const e:Generator<boolean> = side();
    const f:Generator<string,number,number> = side();
    const z:Generator<string,number,unknown> = side();
  `, [2322, 2322, 2322]);
  check(`
    declare let n:number;
    declare const x:number;
    for(n of ["a"]) {}
    for(n of [1]) {}
    for(x of [1]) {}
    for(m of [1]) {}
    for(n in {}) {}
    function of() {for await (const x of [1]) {}}
    function* generator() {yield 1; return 42;}
    const g=generator(); const v=g.next();
    if(v.done) {const r:string=v.value;}
    else { const n:number=v.value; }
  `, [2322, 2588, 2304, 2405, 1103, 2322]);
  check(`
    function a(a:number=a){}
    function b(a=1,b=a+1, c=b){}
    function c(a=1,b = missing){}
    function d(x?:number=1){}
    function e(...x:number[]=[]){}
    async function f(a = await Promise.resolve(1)){}
    function h(x:null|undefined=null){ const z:null = x; }
  `, [2372, 2304, 1015, 1048, 2524]);
  check(`
    type Dic<T,K extends keyof T,V> = Record<K,V>;
    type Named<T,K extends keyof T> = Record<K,string>;
    type A<T> = Record<keyof T, number>;
    type Obj<K extends string | number> = Record<K,number>;
    type B<T> = Obj<keyof T>;
    type C<T,K extends keyof T> = Obj<K>;
    type D<T,K extends keyof T> = Pick<T,K>
    type E<T,K extends T> = Record<K,number>
  `, [2344, 2344, 2344]);
  console.log('Generators passed runtime delegation, async iteration, declaration consumers, defaults and diagnostic locations');
} finally {
  rmSync(cwd, { recursive: true, force: true });
}
