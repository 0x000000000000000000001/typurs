import assert from 'node:assert/strict';
import { spawnSync } from 'node:child_process';
import { mkdtempSync, readFileSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join, resolve } from 'node:path';
import { fileURLToPath, pathToFileURL } from 'node:url';

const cli = resolve(process.env.TYPURS || fileURLToPath(new URL('../bin/typurs', import.meta.url)));
const reference = process.argv[2] && resolve(process.argv[2]);
const cwd = mkdtempSync(join(tmpdir(), 'typurs-functions-'));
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
  run(bin, ['--declaration', '--outDir', dir, 'runtime.mts', 'box.mts', 'async.mts', 'gen.mts', 'arrow.mts']);
  const emitted = readFileSync(join(cwd, dir, 'runtime.mjs'), 'utf8');
  assert.doesNotMatch(emitted, /from ["']\.\/hidden\.mjs/);
  const declaration = readFileSync(join(cwd, dir, 'runtime.d.mts'), 'utf8');
  assert.match(declaration, /<T>\(first: T, count\?: number\)/);
  assert.match(declaration, /Promise<number>/);
  assert.match(declaration, /Generator<number>/);
  const load = name => import(pathToFileURL(join(cwd, dir, name + '.mjs')));
  const ns = await load('runtime');
  assert.equal(ns.factorial.name, 'recur');
  assert.equal(ns.factorial(6), 720);
  assert.equal(ns.factorial.length, 1);
  assert.equal(await ns.twice(4), 8);
  assert.deepEqual([...ns.countdown(3)], [3, 2, 1]);
  assert.deepEqual(ns.map('x'), ['x', 'x']);
  assert.deepEqual(ns.label, { x: 'ok' });
  assert.equal(ns.closure(9)(), 9);
  assert.equal(ns.nested(3), 6);
  assert.equal(ns.capture(), 4);
  assert.equal(ns.contextual(7), '7.00');
  assert.equal(ns.precise, 6);
  assert.equal(ns.rec(2), 123);
  assert.equal(ns.args('a', 'b'), 2);
  assert.deepEqual(ns.friends, [2, 3, 4]);
  assert.equal(ns.iife, 6);
  assert.equal(ns.receiver.call({n: 4}, 2), 6);
  assert.deepEqual((await load('box')).default(false), {x: false, message: 'ok'});
  assert.equal(await (await load('async')).default('abc'), 3);
  assert.deepEqual([...(await load('gen')).default(['a', 'b'])], ['a', 'b']);
  assert.equal((await load('arrow')).default('hello'), 'HELLO');
}

try {
  put('hidden.mts', 'export const recur = 5; throw new Error("type-only dependency was loaded");');
  put('runtime.mts', `
    import {recur} from "./hidden.mjs";
    export const factorial = function recur(n: number): number {
      return n < 2 ? 1 : n * recur(n - 1);
    };
    export const twice = async function loop(x: number): Promise<number> {
      return x < 1 ? 0 : 2 + await loop(x - 1);
    };
    export const countdown = function* down(n: number): Generator<number> {
      if (n > 0) { yield n; yield* down(n - 1); }
    };
    export const map = function identity<T>(first: T, count = 2): T[] {
      const result: T[] = [];
      for (let i = 0; i < count; i++) result.push(first);
      return result;
    };
    export const label = (function build<T>(x: T) { return {x}; })("ok");
    export const closure = function who(x: number) { return () => arguments[0]; };
    export const nested = function same(same: number) { return same * 2; };
    export const capture = function one() { const one = 4; return one; };
    export const contextual: (a: number) => string = function show(n) { return n.toFixed(2); };
    export const precise = (function plus(n = 0) { return n + 1; })(5);
    export const rec = function loop(x: number) { if (x > 0) return loop(x - 1); return 123; };
    export const args = function read() { return arguments.length; };
    export const friends = [1, 2, 3].map(function f(v) { return v + 1; });
    export const iife = (function sum(a, b) { return a + b; })(4, 2);
    export const receiver = function add(this: {n: number}, k: number) { return this.n + k; };
  `);
  put('box.mts', 'export default function<T>(x: T, message = "ok") { return {x, message}; }');
  put('async.mts', 'export default async function (x: string): Promise<number> { return x.length; }');
  put('gen.mts', 'export default function* (xs: string[]) { yield* xs; return xs.length; }');
  put('arrow.mts', 'export default (x: string) => x.toUpperCase();');
  await execute(cli, 'native');
  if (reference) await execute(reference, 'reference');
  put('consumer.mts', `
    import { factorial, twice, countdown, map, friends, rec, iife } from "./native/runtime.mjs";
    import box from "./native/box.mjs";
    import count from "./native/async.mjs";
    import words from "./native/gen.mjs";
    import upper from "./native/arrow.mjs";
    const n: number = box(factorial(3)).x;
    const num: number = await count("a") + await twice(2) + rec(3) + iife;
    const strings: string[] = [...words(map("x"))];
    const numbers: number[] = [...countdown(2), ...friends];
    const s: string = upper("a");
  `);
  run(cli, ['--noEmit', 'consumer.mts']);
  if (reference) run(reference, ['--noEmit', 'consumer.mts']);

  check(`
    const f = function recur(n:number): number { return n ? recur(n-1) : 0; };
    recur(1);
    const g = function recur(n:number) { recur = f; return n; };
    const h = function recur(n:number) { return recur("bad"); };
    const shadow = function value(value: number) { return value(); };
    const strict = function eval() { };
    const invalid = function takes(x) { return x; };
    const asyncFn = async function wait(n:number): Promise<number> { return wait("bad"); };
    const generator = function* down(n:number):Generator<number> { yield* down(false); };
  `, [2304, 2630, 2345, 2349, 1215, 7006, 2345, 2345]);
  check(`
    const num:string = twice(21);
    const use = () => what();
    const x:string = use();
    function twice(n:number) { return n*2; }
    function what() { return 1; }
    const nested = function inside(x:number) { return helper(x); function helper(n:number){return n.toFixed(2);} };
    const bad:number = nested(1);
    const typed = function recur(n:number) {return n ? recur(n-1) : 1;};
    const badCall:number = late(1);
    const late = function(n:number) {return n;};
  `, [2322, 2322, 2322, 7023, 2448, 2454]);
  check(`
    export const recurse = function call(n:number) { return call(n - 1); };
    export const conditional = function loop(n:number) {return n ? loop(n-1) : 0;};
    export const self = function cycle() {return cycle;};
    export const repeat = function again(x:number) { if (x > 0) again(x-1); };
    export const annotated = function f(x:number){ const y:number=f(x-1); return x; };
    export const recursive = (x:number) => recursive(x);
    export const fact: (n:number)=>number = function(n){return n ? n*fact(n-1) : 1;};
    export function f(n:number){return f(n-1);}
    export const call = (x:number)=>{const y = call(x); return 42;};
  `, [7023, 7023]);
  check(`
    const fn: (s:string)=>1|2 = function f(x){return 1;};
    const fn2: (s:string)=>1|2 = function f(x){return 4;};
    const f1:(n:number)=>{ foo:number } = function(n){return {foo:n,bar:n}};
    const f2:(n:number)=>{ foo:number } = function(n){return {foo:"x"}};
    const f3:(n:number)=>{ foo:number } = function(n){return {bar:n}};
    const cb: ()=>(s:string)=>number = function make(){return function get(s){return s.length}};
    const cb2: (n:number)=>(s:string)=>number = function make(n){return function get(s){return s}};
    const cb3: (n:number)=>[string,number] = function(n){return ["x",n]};
    const cb4: (n:number)=>[string,number] = function(n){return [n,"x"]};
    declare function takes(cb:(n:number)=>string):void;
    takes(function text(n){return n;});
    takes(n=>n);
    takes(n=>{return n;});
    const fn3: (s:string)=>1|2 = x => 3;
    const fn4: (s:string)=>1|2 = function f(x:string) {return 1;};
  `, [2322, 2322, 2322, 2322, 2322, 2345, 2322, 2345, 2322]);
  check(`
    declare function takes(cb:(n:number)=>string):void;
    takes(function text(n){return n;});
    takes(function(n){return n;});
    takes(function (n:string){return n;});
    takes(function k(n:string){return n;});
    takes((n:number)=>n);
    takes((n:number)=>{return n;});
    takes((n:string)=>n);
    takes((n)=>{return n;});
    takes((n,x)=>{return n;});
    takes(function foo(n,x){return n;});
    const mapped = [1,2].map(function f(v){return v+1;});
    const wrong: string = mapped[0];
    function outer({v}:{v:number}) {return function inner(x:number){return x+v;}}
  `, [2345, 2345, 2345, 2345, 2345, 2345, 2345, 2345, 2345, 7006, 7006, 2345, 7006, 7006, 2322]);
  check(`
    type Validate = (n:number) => number;
    declare function use(f:string | Validate):void;
    use(n=>n*2);
    const a: string | Validate = n => n*2;
    interface I {f:string | Validate; normalize?: (text:string)=>void; }
    const b:I = {f:n=>n*2, normalize: s=>s.length};
    const c:string|I = {f:n=>n*2, normalize:s=>s.length};
    interface U { f: (s:string)=>boolean; }
    interface V { f: (n:number)=>boolean; }
    const d:U|V = {f: n => n>2};
  `, [7006, 7006]);

  check(`
    type N = ReturnType<typeof factory>;
    const wrong: N = "bad";
    function factory() { return value(); }
    const answer = read();
    function read() { return value(); }
    function value() { return 7; }
    const incorrect: string = answer;
    const second = caller();
    function prior() { return tail(); }
    function caller() { return prior(); }
    function tail() { return {x: "ok"}; }
    const incorrect2: number = second.x;
  `, [2322, 2322, 2322]);
  check(`
    const a = function go(n: number) { const rec = go; return n ? rec(n-1) : 1; };
    const b = function go(n: number) { const rec = go; const second = rec; return second(n-1) + 1; };
    const c = function go(n: number) { const rec = go; const x = rec(n-1); return x; };
    const d = function go(n: number) { const rec = go; return rec(n-1); };
    const e = function go(n: number) {
      const rec = go;
      if (n > 0) { const rec = (x: number) => x; return rec(n) + 1; }
      return 0;
    };
  `, [7023, 7023, 7023, 7022]);
  console.log('Function expressions passed recursion, contextual typing, runtime erasure and declaration checks');
} finally {
  rmSync(cwd, { recursive: true, force: true });
}
