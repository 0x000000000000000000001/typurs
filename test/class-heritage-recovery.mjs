import assert from 'node:assert/strict';
import { mkdtempSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join, resolve } from 'node:path';
import { fileURLToPath } from 'node:url';
import { check } from '../tools/reference.mjs';

const cli = resolve(process.env.TYPURS || fileURLToPath(new URL('../bin/typurs', import.meta.url)));
const reference = process.argv[2] && resolve(process.argv[2]);
const cwd = mkdtempSync(join(tmpdir(), 'typurs-class-heritage-'));
const args = ['--ignoreConfig', '--pretty', 'false', '--strict', '--skipLibCheck',
  '--module', 'esnext', '--target', 'esnext', '--moduleDetection', 'force', '--noEmit'];
const cases = [
  ['class A extends null {} class B extends ((null)) { constructor() {} }'],
  ['declare const nil: null; class A extends nil { constructor() { super(); } }', [17005]],
  ['class A extends (null) { f() { return super.x; } }', [2531]],
  ['class A extends 12 {} class B extends [] {} class C extends "abc" {}', [2507, 2507, 2507]],
  ['class A extends "".missing {}', [2339]],
  ['class A extends { x: 1; } {}', [1005]],
  ['namespace N { export interface I<T> {} } class C extends N.I<number> {}', [2689]],
  ['namespace N { export class B {} } class C extends N?.B {}'],
  ['namespace N { export namespace M { export class B {} } } class A extends N.M?.B {}'],
  ['class C extends function() {} {}', [2507]],
  ['namespace N { export class B {} } class C implements N?.B {} interface D extends N?.B {}', [2500, 2499]],
  ['function base<T>() { return class {}; } class A<T> extends base<T>() {}', [2562]],
  ['function base<T>() { return class {}; } class A extends base<number>() {}'],
  ['class A extends B { a: number; } class B extends A { b: number; }', [2449, 2506, 2506, 2564, 2564]],
  ['abstract class A { abstract f(): number; } class B extends A {} const C = class extends A {};', [2515, 2653]],
  ['abstract class A { abstract x: string; abstract y: number; } const C = class Named extends A {};', [2656]],
  ['class A { #x() {} get #x(){return 1;} }', [2300, 2300]],
  ['class A { get #x(){return 1;} set #x(n:number){} }'],
  ['class A { #m() {} #m() {} }', [2393, 2393]],
  ['class A { #m() {} static #m() {} }', [2804, 2804]],
  ['class A { const() {} static out = 1; in = 2; }'],
  ['class A { static const x = 1; out y = 2; in z = 3; }', [1248, 1274, 1274]],
  ['class A { @decorator() static {} }', [1206]],
  ['declare class A { m(): boolean {} }', [1183, 2355]],
  ['class A { f(n: number): void; static f(n: number){} }', [2388]],
  ['abstract class A { abstract f(): void; f(n: string): void; }', [2391, 2512]],
  ['abstract class A { abstract f(x:number):void; abstract f(x:string):void; }'],
  ['interface I {f(v:string):string; f(v:number):number;} declare class A implements I {f(v:number):number; f(v:string):string;}'],
  ['interface I {f(v:string):string;} declare class A implements I {f(v:number):number; f(v:boolean):boolean;}', [2416, 2416]],
  ['interface I {f(v:string):string;} class A implements I {f(v:number):number; f(v:any){return v;}}', [2416, 2416]],
  ['interface I {f(...args:[number]|[string,string]):void} declare class A implements I {f(n:number):void; f(s:string,t:string):void;}'],
  ['interface I {f(...args:[number]|[string]):void} declare class A implements I {f(x:boolean):void;}', [2416]],
];
for (const count of [5, 6]) {
  const members = Array.from({ length: count }, (_, n) => `abstract x${n}(): void;`).join(' ');
  cases.push([`abstract class A { ${members} } const B = class extends A {}; class C extends A {}`,
    count === 5 ? [2656, 2654] : [2650, 2655]]);
}

try {
  for (const [source, codes = []] of cases) {
    writeFileSync(join(cwd, 'use.ts'), source);
    const run = path => check({ path, args }, cwd, 'use.ts').result;
    const actual = run(cli);
    if (reference) assert.deepEqual(actual, run(reference), source);
    assert.deepEqual(actual.diagnostics.map(d => Number(d.split(' TS')[1])).sort(), codes.toSorted(), source);
    assert.equal(actual.status === 0, codes.length === 0, source);
  }
  console.log(`Checked ${cases.length} class heritage and member cases.`);
} finally {
  rmSync(cwd, { recursive: true, force: true });
}
