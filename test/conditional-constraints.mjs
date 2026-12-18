import assert from 'node:assert/strict';
import { mkdtempSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join, resolve } from 'node:path';
import { fileURLToPath } from 'node:url';
import { check } from '../tools/reference.mjs';

const cli = resolve(process.env.TYPURS || fileURLToPath(new URL('../bin/typurs', import.meta.url)));
const reference = process.argv[2] && resolve(process.argv[2]);
const cwd = mkdtempSync(join(tmpdir(), 'typurs-conditional-constraints-'));
const args = ['--ignoreConfig', '--pretty', 'false', '--strict', '--skipLibCheck',
  '--module', 'esnext', '--target', 'esnext', '--moduleDetection', 'force', '--noEmit'];


function dependent(body) {
  return `type Check<A,B extends A> = [A,B];
    type Result<A,B extends A> = ${body};`;
}

function choice(output) {
  return `function cast<T>(value:T): { as:<A extends T>()=>null extends T ? A|null : A } {
      return { as:<K extends T>():${output} => { return null!; } };
    }`;
}

function tagged() {
  return `type Item = { kind:"a", a:number } | { kind:"b", a:number };
    type Need<T extends Item> = T extends T ? { a:T["a"] } : never;
    type Extend<T> = T & { extra:boolean };
    type Result<T extends Item> = Need<Extend<T>>["a"];`;
}

function rest(target) {
  return `function rename<T extends {a:string}>(obj:T) {
      const {a,...other}=obj;
      return {...other,b:a};
    }
    const result:${target}=rename({a:"s",x:1});`;
}

const cases = [
  [dependent('A extends unknown ? Check<A,B> : never'), [2344]],
  [dependent('A extends B ? never : Check<A,B>'), [2344]],
  [dependent('A extends B ? Check<A,B> : never'), [2344]],
  [dependent('B extends unknown ? Check<A,B> : never')],
  [dependent('[A] extends [B] ? Check<A,B> : never')],
  [dependent('A extends unknown ? B extends A ? Check<A,B> : never : never')],
  [dependent('A extends unknown ? <A,B extends A>()=>Check<A,B> : never')],
  [`type X<K extends string,T>=K extends T ? {[P in K]:P}:never;`],
  [`type X<K,T>=K extends T ? {[P in K]:P}:never;`, [2322]],
  [`type X<K extends string,T>=K extends T ? T extends infer K ? {[P in K]:P}:never:never;`, [2322]],
  [`type X<T>= {[K in keyof T as string]-?:()=>K}[string];`],
  [`type X<T>= {[K in keyof T as number]-?:()=>K}[number];`],
  [`type X<T>= {[K in keyof T as "id"]-?:()=>K}["id"];`],
  [`type Empty = {[K in keyof {} as "id"]: 1}["id"];`, [2339]],
  [`type Pos<I extends any[]> = I["length"]; type Read<T extends any[],I extends any[]> = T[Pos<I>];`],
  [`type Read<T extends any[],I extends {x:number}> = T[I["x"]];`],
  [`type Read<T extends any[],I extends {x:string}> = T[I["x"]];`, [2536]],
  [`type Read<T extends any[],I extends {x?:number}> = T[I["x"]];`, [2536]],
  [`type Read<T extends any[],I extends {x:number|string}> = T[I["x"]];`, [2536]],
  [`type Cast<X,Y>=X extends Y ? X:Y;type Need<X extends any[]> = X;
    type Test<T>=Need<T extends infer G ? Cast<G,any[]>: never>;`],
  [`type Cast<X,Y>=X extends Y ? X:Y;type Need<X extends any[]> = X;
    type Test<T>=Need<T extends infer G ? Cast<G,string>: never>;`, [2344]],
  [tagged()],
  [`type U={a:number,kind:"a"}|{a:number,kind:"b"}; type Need<T extends U>=T;
    type Wrap<T>=T&{b:string}; type Test<T>=Need<Wrap<T>>;`, [2344]],
  [`type PickIt<T>=T extends string?{a:T}:{a:1}; type X<T>=PickIt<T>["a"];`],
  [choice('null extends T ? K|null : K')],
  [choice('null extends T ? K|null : string'), [2322]],
  [choice('undefined extends T ? K|null : K'), [2322]],
  [`function f<T,K>(v:K):null extends T ? K|null : undefined extends T ? K|undefined : K { return v; }`],
  [`function f<T,K>(v:K):null extends T ? K|null : string { return v; }`, [2322]],
  [`function f<T,K>(v:K) { const x:T extends null ? K|null : K = v; }`, [2322]],
  [`function f<T>() { const x: any[] extends T ? any[] : never = 0 as any; }`],

  [`class Item { a=1; private token=1; method() {} }
    function f<T extends Item>(obj:T){const {a,...r}=obj; r.token; r.method(); }`, [2339,2339]],
  [`class Item { a=1; protected token=1; method() {} }
    function f<T extends Item>(obj:T){const {...r}=obj; r.token; r.method(); }`, [2339,2339]],
  [`function f<T extends {a:string,b:string}>(obj:T){
      type Omit<X,Y> = {bad:true};
      const {a,...r}=obj; const x:string=r.b; return r;
    }`],
  [`function f<T extends {a:string,b:string}>(obj:T){ const {a,...r}=obj;return {...r,other:true};}
    const v:{x:number}=f({a:"a",b:"b",x:1});`],
  [rest('{b:string,x:number}')],
  [rest('{b:string,x:string}'), [2322]],
  [rest('{a:string}'), [2741]],
  [`function f<T extends {a:string,b:string}>(obj:T){ let {a,...r}=obj; const x:string=r.b; return r; }`],
  [`function f<T extends {a:string,b:string}>(obj:T){ let {a,...r}=obj; const x:string=r.a; return r; }`, [2339]],
  [`function f<T extends {a:string,b:string}>(obj:T){ let {a,...r}=obj; const x:number=r.b; return r; }`, [2322]],
  [`function f<T extends {a:string}>(obj:T){ let {a,...r}=obj; return r; }
    const x=f({a:"s",x:1}); const y:number=x.x;`],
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
  console.log(`Checked ${cases.length} conditional constraint cases.`);
} finally {
  rmSync(cwd, { recursive: true, force: true });
}
