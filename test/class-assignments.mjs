import assert from 'node:assert/strict';
import { mkdtempSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join, resolve } from 'node:path';
import { fileURLToPath } from 'node:url';
import { check } from '../tools/reference.mjs';

const cli = resolve(process.env.TYPURS || fileURLToPath(new URL('../bin/typurs', import.meta.url)));
const reference = process.argv[2] && resolve(process.argv[2]);
const cwd = mkdtempSync(join(tmpdir(), 'typurs-class-assignments-'));
const args = ['--ignoreConfig', '--pretty', 'false', '--strict', '--skipLibCheck',
  '--module', 'esnext', '--target', 'esnext', '--moduleDetection', 'force', '--noEmit'];
const cases = [
  ...[0, 1, 2].map(position => {
    const declarations = [
      "declare function F(x:string|number):string;",
      "declare function F(x:string):number;",
    ];
    declarations.splice(position, 0, "declare class F { constructor(x:boolean); }");
    return [declarations.join("\n") + `
      const instance = new F(true);
      const first: string = F("s");
      const wrong: number = F("s");`, [2322]];
  }),
  [`declare class A {}
    declare function A(x:string):string;
    declare function A(x:string):number;
    const ok:string = A("x");
    const wrong:number = A("x");`, [2322]],
  [`declare class A {}
    declare function A(x:string):string;
    declare function A(x:"a"):number;
    const ok:number = A("a");
    const wrong:string = A("a");`, [2322]],
  [`declare class E extends Error {}
    declare class F extends E {}
    const e = new E("text");
    const e2 = E("text");
    const f = F("text");
    declare function Thing(input: number): number;
    declare class Thing extends Error {}
    const a = Thing("foo");
    const b = Thing(2);
    declare class Thing2 extends Thing {}
    const c = Thing2(2);
    const d = new Thing2("text");`, [2348, 2348, 2345, 2348]],
  ["class C { #p=1; f(y:number){ (((this.#p as number)))=y; (this.#p as number)=\"x\"; }}", [2322]],
  ["let x=2; (x)=false; ((x))=\"s\"; (x as number)=false;", [2322, 2322, 2322]],
  ["(foo())=missing;", [2304, 2364, 2304]],
  ["let x=1; (1,x)=0;", [2364, 2695]],
  ["let y:any; (y?.x as number)=3; (y?.x satisfies number) = 1;", [2779, 2779]],
  ["((2 as number))=3; (2 satisfies number) = 5; (Math.random() as number) = 3;", [2364, 2364, 2364]],
  ["let x:number; (x as number)=4; let y:number; (y satisfies number)=4;", [2454, 2454]],
  ["const x = 1; (x as number)=2; (x satisfies number)=2;", [2322]],
  ["const y: {readonly k: number} = {k:2}; (y.k as number) = 2; (y.k satisfies number)=4;"],
  ["let x=1; for ((x as number) of [1]){} for ((x satisfies number) of [1]){}"],
  ["let x = 1; ++(x satisfies number); ++(x as number);"],
  ["let n:number; [(n satisfies number)] = [1];", [2454]],
  ["declare const t:{x:string|number}; t.x=42; const a:number=t.x; const b:string=t.x;", [2322]],
  ["interface T { get x():string|number; set x(v:string|number|boolean); } declare const t:T; t.x=1; const a:number=t.x; t.x=false; const b:string=t.x; const c:boolean=t.x;", [2322, 2322]],
  ["class C {get x():string|number{return \"\"} set x(v:string|number|boolean){} } const t=new C(); t.x=1; const n:number=t.x; t.x=false; const b:boolean=t.x;", [2322]],
  ["declare function Foo(x:number):number; declare class Foo { constructor(x:string); } const n:number=Foo(1);const c=new Foo(\"\");"],
  ["declare class Foo {constructor(x:string); static val:boolean} declare function Foo(a:number): number; const n=Foo(\"a\"); const a=new Foo(1); const b=Foo.val;", [2345, 2345]],
  ["declare class Foo {constructor();} declare function Foo(x:string): string; declare function Foo(x:number):number; const c=new Foo(); const n=Foo(1); const k=Foo(\"a\");"],
  ["declare class C{} const x=C();", [2348]],
  ["class A{static value=new B()} class B {}", [2449]],
  ["type T={x:\"a\"}; const c:T=class {static x=\"a\"};", [2322]],
  ["type T={ x:{kind:\"a\"} }; const c:T=class {static x={kind:\"a\"}};"],
  ["type T={ x:{kind:\"a\"} }; const c:T=class {static x={kind:\"b\"}};", [2322]],
  ["type T={ x:{kind:\"a\"} }; const c:T=class {static x={kind:\"a\",extra:2}};"],
  ["const k=\"x\"; type T={ x:{kind:\"a\"} }; const c:T=class {static [k]={kind:\"a\"}};"],
  ["type T={ x:(n:number)=>number }; const c:T=class {static x=n=>n};"],
  ["type T={ x:{kind:\"a\"} }; const c:T=class {x={kind:\"a\"}};", [2741]],
  ["const C = class { static x={kind:\"a\"} }; const c:{x:{kind:\"a\"}}=C;", [2322]],
  ["type T={kind:\"a\"}; const C= class {static x = {kind:\"a\"}} satisfies {x:T}; C.x.kind=\"b\";", [2322]],
  ["type I={ x:{kind:\"a\"} }; let {c = class { static x={kind:\"a\"} }}:{c?:I}={};"],
  ["type I={ x:{kind:\"a\"} }; let c:I|undefined = class { static x={kind:\"a\"} };"],
  ["class X { #foo(){} f() { this.#foo = 1; } }", [2322, 2803]],
  ["class X { #foo(){} f() { this.#foo = () => {}; } }", [2803]],
  ["class X { readonly #foo=1; f() { this.#foo=\"x\"; } }", [2540]],
  ["class X { #foo(n:number){return n;} f() { this.#foo = s=>s; } }", [2803]],
  ["class X { #foo(){} f() { (this.#foo as any) = 1; } }"],
  ["type I={ x:{kind:\"a\"} }; let c:I|null = class { static x={kind:\"a\"} };"],
  ["type I={ x:{kind:\"a\"} }; type J=I|undefined; let c:J = class { static x={kind:\"a\"} };"],
  ["let x=1; ((x as string)) = 5; (x as number) = \"a\"; (x satisfies number)=\"a\";", [2322, 2352, 2322, 2322]],
  ["class A { static #p=1; static f(){ ((A.#p as number))=1; }}"],
  ["declare function F(x:string): string; declare function F(x:number):number; declare class F {constructor();} const c=new F();const n:number=F(1);const k:string=F(\"a\");"],
  ["declare function f(a:any):any; f((1)=2).x=3;", [2364]],
  ["let o:any; ((o?.x=3) as any).x=5;", [2779]],
  ["let a=1; ((a as number) satisfies number)=\"x\";", [2322]],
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
  console.log(`Checked ${cases.length} class assignment cases.`);
} finally {
  rmSync(cwd, { recursive: true, force: true });
}
