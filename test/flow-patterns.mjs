import assert from 'node:assert/strict';
import { mkdtempSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join, resolve } from 'node:path';
import { fileURLToPath } from 'node:url';
import { check } from '../tools/reference.mjs';

const cli = resolve(process.env.TYPURS || fileURLToPath(new URL('../bin/typurs', import.meta.url)));
const reference = process.argv[2] && resolve(process.argv[2]);
const cwd = mkdtempSync(join(tmpdir(), 'typurs-flow-patterns-'));
const args = ['--ignoreConfig', '--pretty', 'false', '--strict', '--module', 'esnext', '--target', 'esnext',
  '--skipLibCheck', '--moduleDetection', 'force', '--noEmit'];
function verify(source, codes = []) {
  writeFileSync(join(cwd, 'use.ts'), source);
  const run = path => check({ path, args }, cwd, 'use.ts').result;
  const actual = run(cli);
  if (reference) assert.deepEqual(actual, run(reference), source);
  assert.equal(actual.status, codes.length ? 2 : 0, JSON.stringify(actual));
  assert.deepEqual(actual.diagnostics.map(d => Number(d.split(' TS')[1])).sort(), codes.toSorted(), source);
}

try {
  verify(`declare const c:boolean;
declare function result(): {ok:boolean,error?:string};
function f(){ if(c) return {ok:true}; return result(); }
const valid:string|undefined=f().error;
const wrong:number=f().error;
function g(){ if(c) return {ok:true,other:0}; return result(); }
g().error;g().other;
function h(){ const item={ok:true}; if(c) return item; return result(); }
h().error;`, [2322, 2339, 2339, 2339]);

  verify(`function f<X extends {foo:string},Y extends {bar:string}, S extends X, U extends X&{x: number}>(v:X|Y|S|U){
function test(o:X|Y):o is X{ return 'foo' in o; }
if(test(v)){v.foo;let x:X=v; v.bar;}else{v.bar; v.foo;}
}
function g<X extends {foo:string}, U extends X & {x:number}>(v:U){
 v.foo;v.x;
}`, [2339, 2339]);

  verify(`function f<A extends {item:{foo:string}}>(v:A["item"]) {
 const a:string=v.foo;
 const b:number=v.foo;
 const c:string=v["foo"];
 v.bad;
}`, [2322, 2339]);

  verify(`type Dict = { [name:string]: Dict|{x:number}|"ok" };
type U = Dict|{x:number}|"ok";
const a:U={x:"ok"};
const b:U={x:"bad"};
const c:U={x:1};
const d:U={other:"ok"};
const e:U={x:"bad",other:"ok"};`, [2322, 2322]);

  verify(`interface Foo{ id:number }; interface Bar extends Foo{ x:string }
function get<U extends {item:Bar}>(v:U['item']) {
 const a:string=v.x; const b:number=v.id; const c:boolean=v.x;
 v.bad;
}
function deep<U extends {entry: {v: Bar}}>(p:U["entry"]["v"]){ const x:string=p.x; }`, [2322, 2339]);

  verify(`function g<X extends {foo:string}, U extends X & {x:number}>(v:U){
 const y:string=v.foo;
 const z:number=v["foo"]; v.x; v.y;
}
function f<X extends {foo:string}>(v:X&{foo:number}){
 const w:never=v.foo;
}`, [2322, 2339]);

  verify(`type A={x:"a"}|{x:number};
const a:A={x:"a"};
const b:A={x:"b"};
type B={x:number}|{[key:string]:"a"};
const c:B={x:"a"};
const d:B={x:"b"};
const e:B={x:true};
type C={x:number}|{[key:string]:boolean};
const f:C={x:true};
const g:C={x:"b"};`, [2322, 2322, 2322, 2322]);

  verify(`declare const flag:boolean;
function a(){if(flag)return {ok:true};return {ok:true,msg:"x"};}
const m:string|undefined=a().msg;
declare function get():{ok:boolean,msg:string};
function b(){if(flag)return {ok:true};return get();}
b().msg;
declare function getOptional():{ok:boolean,msg?:string};
function c(){if(flag)return {ok:1};return getOptional();}
c().msg;`, [2339, 2339]);

  verify(`type Clone<T extends readonly unknown[]> = { [K in keyof T]: T[K] };
type Alias<T extends readonly unknown[]> = Clone<T>;
function f<T extends any[]>(a:Alias<T>,fn:(...v:Clone<T>)=>string,wrong:number[]){
 const s:string = fn(...a);
 fn(...wrong);
 fn(...[true,2]);
}
function g<T extends readonly any[]>(a:Clone<T>,fn:(...v:Clone<T>)=>void){fn(...a);}`, [2345, 2345]);

  verify(`type Copy<T extends unknown[]> = { [K in keyof T]: T[K] };
function f<T extends unknown[]>(a: Copy<T>, fn:(x:string,...p:Copy<T>)=>number, other:any[]) {
 const i:number=fn("x",...a);
 fn(1,...a);
 fn("x",...other);
 const s:string=fn("x",...a);
}`, [2345, 2345, 2322]);

  verify(`interface Output {valid:boolean; msg?:string}
declare function get():Output;
declare const cond:boolean;
function choose(){ if(cond)return get(); return {valid:true}; }
const good:string|undefined = choose().msg;
const wrong:boolean=choose().msg;
function sibling(){ if(cond)return {name:"a"}; return {age:1}; }
const a:string|undefined=sibling().name;
const age:number|undefined=sibling().age;`, [2322]);

  verify(`function f<T extends {key?: { foo:number }}>(v:T["key"]){
 const ok:number|undefined=v?.foo;
 const bad:string=v?.foo;
 v.foo;
}
function g<T extends {name:{x:string}|{y:boolean}}>(p:T['name']) { p.x; }`, [2322, 18048, 2339]);

  verify(`function test<T extends { item: { val:number } }>(x:T['item']){
 const y:T["item"]=x; const z:number=x.val;
 function inner<T extends {item:{val:boolean}}>(v:T["item"]){ const a:boolean=v.val; const wrong:number=v.val; }
}
type Disc = { kind:"hddvd" } | { kind:"bluray" };
const d: Disc={ kind:"hdpvd" };
const e: Disc={ kind:"wrong" };
declare function accept(name:"hddvd"|"bluray"):void;
accept("hdpvd");`, [2322, 2820, 2322, 2345]);

  verify(`type Color = "orange"|"green"|"yellow";
const typo:Color="oragne";
const miss:Color="hello";
const nested = {field:"oragne"} satisfies {field:Color};
declare function accepts(x:Color):void;
accepts("oragne");`, [2820, 2322, 2820, 2345]);

  verify(`type Box<T extends any[]> = { [K in keyof T]: {v:T[K]} };
function open<T extends any[]>(a:Box<T>,fn:(...p:Box<T>)=>void) { fn(...a); }
function wrong<T extends any[]>(a:T,fn:(...p:Box<T>)=>void) { fn(...a); }`, [2345]);

  verify(`declare const flag:boolean;
type Check = {valid:boolean; msg?: undefined} | {valid:boolean; msg:string};
declare function validate():Check;
function choose(){ if(flag) return {valid:true}; return validate(); }
const msg:string|undefined=choose().msg;`);

  verify(`type MapIt<T extends any[]> = { [K in keyof T]: T[K] };
function f<T extends any[]>(a:MapIt<T>,fn:(...p:MapIt<T>)=>void){ fn(...a);fn(...[...a]); }`);

  verify(`type MapIt<T extends any[]> = { [K in keyof T]: T[K] };
function f<T extends any[]>(a:MapIt<T>,fn:(...p:MapIt<T>)=>void){ fn(...42);fn(...{});fn(...null); fn(...[...a]); }`, [2345, 2488, 2345, 2488, 2345, 2488]);

  verify(`type Label = "alpha" | "green" | "orange";
type Red = Label & ("alpha" | "orange");
type Green = Label & ("alpha" | "green");
const a: Red="oragne";
const b: Green="oragne";`, [2820, 2322]);

  verify(`function f<T extends unknown[]>(a:T,fn:(...p:T)=>void,b:number[]){fn(...a);fn(...b);fn(...[...a]);fn(...1);}`, [2345, 2345, 2488]);

  verify(`type MapIt<T extends any[]> = { [K in keyof T]: T[K] };
function f<T extends any[]>(a:MapIt<T>,fn:(...p:MapIt<T>)=>void){ const b=[...a];const x:T=a;const y:MapIt<T>=a;fn(...a); }`);

  verify(`type F<T extends any[]> = { [K in keyof T]: [T[K]] };
function f<T extends any[]>(a:F<T>,fn:(...p:F<T>)=>void){ fn(...a);fn(...[...a]); }`);

  verify(`type Clone<T extends any[]> = { [K in keyof T]: T[K] };
function f<T extends any[]>(a: Clone<T>, fn:(...p:Clone<T>)=>void, other:any[]) {
 fn(...a);fn(...other);fn(...[true,2]);fn(...[...a]);
}
function g<T extends readonly any[]>(a:Readonly<T>, fn:(...p:Readonly<T>)=>void) { fn(...a); }`, [2345, 2345]);
  verify(`declare function all<T extends unknown[]>(...args:T):T;
declare const values:readonly number[];
all(...[...values]);
all(...[..."abc"]);
all(...[...new Set([1])]);
function copy<T extends readonly number[]>(values:T) { all(...[...values]); }`);

  verify(`function copied(flag:boolean) {
  if (flag) return {a:1};
  return {...{a:1,b:2}};
}
copied(true).b;
function literal(flag:boolean) {
  if (flag) return {a:1};
  return {a:1,b:2};
}
const value:number|undefined = literal(true).b;`, [2339]);
  verify(`const a: {x?:number} | {[s:string]:boolean} = {x:undefined};
const b: {x:null} | {[s:string]:boolean} = {x:null};
const c: {x:number} | {x:"a"} = {x:"a", extra:0};
const d: {x:number} | {x:"a", extra?:number} = {x:"a", extra:0};`, [2353]);

  verify(`function f<T extends {a:number}>(v:T){const {a,...r}=v;return {...r,b:undefined}}
f({a:1,b:'b',x:0}).x;
const valid:number=f({a:1,x:0}).x;`, [2339]);
  console.log('Fresh returns, contextual properties, projected members and mapped spreads passed');
} finally {
  rmSync(cwd, { recursive: true, force: true });
}
