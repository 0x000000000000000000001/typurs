import assert from 'node:assert/strict';
import { mkdtempSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join, resolve } from 'node:path';
import { fileURLToPath } from 'node:url';
import { check } from '../tools/reference.mjs';

const cli = resolve(process.env.TYPURS || fileURLToPath(new URL('../bin/typurs', import.meta.url)));
const reference = process.argv[2] && resolve(process.argv[2]);
const cwd = mkdtempSync(join(tmpdir(), 'typurs-grammar-context-'));
const args = ['--ignoreConfig', '--pretty', 'false', '--strict', '--skipLibCheck',
  '--module', 'esnext', '--target', 'esnext', '--moduleDetection', 'force', '--noEmit'];
const cases = [
  ["class A { var count = 0; } class B { function init() {} }", [1068, 1128, 1068, 1128]],
  ["class C { f(){ static n = 1; private g() {} } }", [1128, 1128]],
  ["class C { global item }", [1068, 1005, 1128]],
  ["class C { global = 1; type() {} module = false; readonly readonly = 3; }"],
  ["class C { readonly readonly prop = 1; }", [1030]],
  ["const x = { [public]: 0 }; class C { [protected]() {} }", [1214, 2304, 1213, 2304]],
  ["const x = { public: 1, [ \"yield\" ]: 2 }; class C { static static() {} }"],
  ["interface Props { [private]: string; }", [1214, 2304]],
  ["const x = { [0,1]: 3 };", [1171, 2695]],
  ["declare function f(): void; const x = { [(f(), \"ok\")]: 1 };"],
  ["let declare: any; declare instanceof Object; declare.foo; declare(1); declare + 1;"],
  ["declare export class C {}", [1029]],
  ["{ declare function f() {} export function f() {} declare export function f() {} }", [1184, 2393, 1183, 1184, 2393, 1184, 2393, 1183]],
  ["declare const o:any; ({...o?.x} = {}); ({...o?.[\"name\"].k} = {});", [2778, 2778]],
  ["declare const o:any; ({x: o?.x} = {x: 4}); [...o?.k] = [];", [2779, 2779]],
  ["declare const o:any; ({...(o?.v).y} = {}); ({...o.x} = {});"],
  ["({...missing?.y} = {});", [2304, 2778]],
  ["module { module {} } declare namespace {}", [1437, 1437, 1437]],
  ["declare module `A` {} declare module `B${2}` {}", [1443, 1443]],
  ["declare const module: any; module`ordinary`; namespace Legal { export const x = 1; }"],
  ["const { ...a: b } = {};", [2566]],
  ["function f({ 3:x, ...rest: renamed }: [boolean, string]) {}", [2493, 2566]],
  ["declare const pair:[string, number]; const {\"2\": x} = pair; const y: string = x;", [2493, 2322]],
  ["declare const tuple:[number]; const {0:q, 2:w=0, ...rest}=tuple;"],
  ["class A { get x(,) { return 1 } } function f(,a:number,,) {}", [1138, 1138, 1138]],
  ["function build<T>(){} build<>(); class C{} new C<>();", [1099, 1099]],
  ["call<A,,B>(); call<,C>();", [1110, 1110]],
  ["type F = (public name) => unknown; type G = (private key:string) => string;", [2369, 7006, 2369]],
  ["type T = (readonly string[]); type U = (readonly [string,number]); type F = (readonly: string) => void;"],
  ["declare function f<T>(x:T):T; const n = f<number>(2); const smaller = 1 < 3;"],
  ["type Public = typeof public; class C { test!:typeof protected }", [1214, 2304, 1213, 2304]],
  ["const x = { class(){}, function: 1, new: 2 };"],
  ["const x = { if cond, new z, return msg };", [1005, 1005, 1005]],
  ["const x = {class C {}};", [1005, 1005, 1128]],
  ["declare const o:any; ({...o?.x} = 3);", [2778]],
  ["function f(){ let x:any; ({...x?.foo} = undefined); }", [2778]],
  ["type Fn = (private key:string, value:any) => string;", [2369]],
  ["class C { f(){ return 1 } static g(){} }"],
  ["const f = @tag function(){};", [1109, 1005, 1003]],
  ["const f = @tag () => {};", [1109, 1005]],
  ["const x = @tag(2) value;", [1109, 1005]],
  ["declare const dec:any; const c = @dec class {};"],
  ["function f(@dec this: object) {} function g(@dec() this: {}) {}", [1433, 1433]],
  ["class C { constructor(private this: C){} }", [1433]],
  ["function f(@dec() @foo this: object, x: number){ return x; }", [1433]],
  ["class C { constructor(public readonly name: string) {} m(this:C) { return this.name; } }"],
  ["function f(this: object, readonly: number) { return readonly; }"],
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
  console.log(`Checked ${cases.length} grammar and binding cases.`);
} finally {
  rmSync(cwd, { recursive: true, force: true });
}
