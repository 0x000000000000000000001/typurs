import assert from 'node:assert/strict';
import { mkdtempSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join, resolve } from 'node:path';
import { fileURLToPath } from 'node:url';
import { check } from '../tools/reference.mjs';

const cli = resolve(process.env.TYPURS || fileURLToPath(new URL('../bin/typurs', import.meta.url)));
const reference = process.argv[2] && resolve(process.argv[2]);
const cwd = mkdtempSync(join(tmpdir(), 'typurs-conditional-bounds-'));
const args = ['--ignoreConfig', '--pretty', 'false', '--strict', '--skipLibCheck',
  '--module', 'esnext', '--target', 'esnext', '--moduleDetection', 'force', '--noEmit'];

function nested(value) {
  return `type Visit<T> = [T] extends [any[]] ? { child:Visit<T[0]> } : { leaf:T };
    declare const tree: Visit<number[][]>;
    const value: { child: { child: { leaf:${value} } } } = tree;`;
}

function handler(key, arg) {
  return `type Handlers = { [P in "a" | "b"]: (value:P) => void };
    function run<K extends "a"|"b", L extends "a"|"b">(m:Handlers, key:${key}, value:K) {
      m[key](${arg});
    }`;
}

function discriminated(arg) {
  return `type Item = { kind:"a", a:number } | { kind:"b", b:string };
    type Handlers = { [P in Item['kind']]: (value:Item & {kind:P})=>string };
    function run<K extends Item["kind"], J extends Item["kind"]>(
      m:Handlers, item:Item & {kind:K}, other:Item & {kind:J}
    ) {
      const key = item.kind;
      const fn = m[key];
      return fn(${arg});
    }`;
}

const cases = [
  [nested('number')],
  [nested('string'), [2322]],
  [`type Test<T> = [T] extends [any[]] ? 1 : 2; const y:Test<number[][0]> = 2;`],
  [`type Test<T> = [T] extends [any[]] ? 1 : 2; const y:Test<number[][0]> = 1;`, [2322]],

  [`type Read<T> = "p" extends keyof T ? T["p"] : never;`],
  [`type Read<T> = "p" extends keyof T ? T["q"] : T["p"];`, [2536,2536]],
  [`type Read<T> = "p" extends keyof T ? <T>() => T["p"] : never;`, [2536]],
  [`type Inputs<T,K extends keyof T> = T[K] extends (...a:any[])=>void ? Parameters<T[K]> : never;`],
  [`type Output<T,K extends keyof T> = T[K] extends (...a:any[])=>void ? ReturnType<T[K]> : never;`],
  [`type Inputs<T,K extends keyof T,L extends keyof T> =
      T[K] extends (...a:any[])=>void ? Parameters<T[L]> : never;`, [2344]],
  [`type Inputs<T,K extends keyof T> = T[K] extends string ? Parameters<T[K]> : never;`, [2344]],

  [`function f<T>(x: number extends T ? (n:number)=>number : never) { const y:T=x(1); }`],
  [`function f<T>(x: number extends T ? (n:number)=>number : never) { x("bad"); }`, [2345]],
  [`function f<T>(x: number extends T ? (n:number)=>number : string) { x(1); }`, [2349]],
  [`function f<T>(x: number extends T ? (cb:(n:number)=>void)=>void : never) {
      function use(t:T) {} x(n=>use(n));
    }`],
  [`function f<T>(x: number extends T ? (cb:(n:number)=>void)=>void : never) {
      x(n=>{ const y:string=n; });
    }`, [2322]],
  [`function f<T>(x: T extends string ? never : (n:number)=>number) { const y:number=x(1); }`],
  [`function f<T>(x: T extends string ? (n:T)=>T : never, a:T) { const y:string=x(a); }`, [2345]],
  [`type F<S>=S extends number ? (n:S)=>S : never;
    function f<T>(x:F<T>,a:T) { const y:number=x(a); }`],

  [discriminated('item')],
  [discriminated('other'), [2345]],
  [`function get<K extends string>(x:"a"&K, m:{a:1}) { const v:1=m[x]; }`],
  [`function get<K extends string>(x:"a"&K, m:{a:1}) { const v:2=m[x]; }`, [2322]],
  [`function get<K extends number>(x:2&K, m:{2:1}) { const v:1=m[x]; }`],
  [`function get<K extends number>(x:2&K, m:{2:1}) { const v:2=m[x]; }`, [2322]],
  [handler('K','value')],
  [handler('K','"a"'), [2345]],
  [handler('("a"&K)|("b"&K)','value')],
  [handler('("a"&K)|("b"&K)','"b"'), [2345]],
  [handler('("a"&K)|("b"&L)','value'), [2345]],
  [handler('"a"&K','key')],
  [handler('"a"&K','"a"'), [2345]],
  [`function read<K extends "a"|"b">(m:{[P in "a"|"b"]?:P}, k:K) { const v:K=m[k]; }`, [2322]],
  [`function read<K extends "a"|"b">(m:{[P in "a"|"b"]?:P}, k:K) { const v:K|undefined=m[k]; }`],
  [`type Obj = {a:1,b:2};
    const m: { [K in keyof Partial<Obj>]: Obj[K] } = {};
    const read = <K extends keyof typeof m>(key:K) => m[key].toString();`, [2532]],
];

try {
  for (const [source, codes = []] of cases) {
    writeFileSync(join(cwd, 'use.ts'), source);
    const run = path => check({ path, args }, cwd, 'use.ts').result;
    const actual = run(cli);
    if (reference) assert.deepEqual(actual, run(reference), source);
    assert.deepEqual(actual.diagnostics.map(d => Number(d.split(' TS')[1])).sort(), codes.toSorted(), source);
    assert.equal(actual.status === 0, codes.length === 0, source);
  }
  console.log(`Checked ${cases.length} conditional bound cases.`);
} finally {
  rmSync(cwd, { recursive: true, force: true });
}
