import assert from 'node:assert/strict';
import { mkdtempSync, readFileSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join, resolve } from 'node:path';
import { fileURLToPath } from 'node:url';
import { check } from '../tools/reference.mjs';

const cli = resolve(process.env.TYPURS || fileURLToPath(new URL('../bin/typurs', import.meta.url)));
const reference = process.argv[2] && resolve(process.argv[2]);
const cwd = mkdtempSync(join(tmpdir(), 'typurs-declaration-exports-'));
const args = ['--ignoreConfig', '--pretty', 'false', '--strict', '--module', 'esnext',
  '--moduleDetection', 'force', '--target', 'esnext', '--skipLibCheck'];

// Check order as well as marker count. A side-effect import marks a module
// but cannot by itself prevent an ambient helper from becoming public.
const hidden = 'type Local = boolean; export type Result = Local;';
const cases = [
  ['export {};'],
  ['export {}; export {};'],
  ['export type {};'],
  ['export {}; export type A = string;'],
  ['export type A = string; export {}; export type B = A;'],
  ['export {}; ' + hidden],
  [hidden + ' export {};'],
  [hidden + ' export {}; export {};'],
  ['type Local = boolean; type Outer = Local; export { Outer };'],
  [hidden, hidden + ' export {};'],
  ['type Local = boolean; export type {Local as Public};'],
  ['type Local = boolean; export {type Local as Public};'],
  [hidden + ' export * from "./dep.js";'],
  ['export * as tools from "./dep.js";'],
  ['import "./dep.js";'],
  ['import type { Foo } from "./dep.js";', 'export {};'],
  ['export type Result = Foo; import type { Foo } from "./dep.js";'],
  ['export type Result = Foo; import { type Foo } from "./dep.js";'],
  ['export { Foo as Result } from "./dep.js";'],
  [hidden + ' import "./dep.js";', hidden + ' import "./dep.js"; export {};'],
  ['import "./dep.js"; declare global { interface Env {} }'],
  ['export type { Foo } from "./dep.js";'],
  ['export {} from "./dep.js";'],
  ['export type {} from "./dep.js";'],
  ['export default function make():number { return 1 }', 'export default function make(): number;'],
  ['export declare enum Kind { Open, Closed } export declare const start: Kind;'],
  ['export default 42;', 'declare const _default = 42; export default _default;'],
  ['export const a = 1;', 'export declare const a = 1;'],
  ['export const a = -4;', 'export declare const a = -4;'],
  ['export const a = true;', 'export declare const a = true;'],
  ['export const a = "hello";', 'export declare const a = "hello";'],
  ['export const a = 1 as const;', 'export declare const a: 1;'],
  ['export const a = -8n as const;', 'export declare const a: -8n;'],
  ['export const a: 1 = 1;', 'export declare const a: 1;'],
  ['export const a = 3n satisfies bigint;', 'export declare const a = 3n;'],
  ['export const a = 1 satisfies 1|2;', 'export declare const a = 1;'],
  ['export const a = 3n!;', 'export declare const a = 3n;'],
  ['export const a = true ? 3n : 3n;', 'export declare const a = 3n;'],
  ['export const a = true ? 3n : 3n as const;', 'export declare const a: 3n;'],
  ['export const a = (1 as const)!;', 'export declare const a: 1;'],
  ['const n = -3n satisfies bigint; export const a = n!;', 'export declare const a = -3n;'],
  ['const n = 3n as const; export const a = n satisfies bigint;', 'export declare const a: 3n;'],
  ['declare const n = 3n; export const a = n;', 'export declare const a = 3n;'],
  ['class A {readonly x=3n} export const a=new A().x;', 'export declare const a = 3n;'],
  ['class A {static readonly n=3} export const a=A.n;', 'export declare const a = 3;'],
  ['class A {static readonly n=3 as const} export const a=A.n;', 'export declare const a: 3;'],
  ['function f<T>(x:T):T{return x} export const a=f(3n);', 'export declare const a = 3n;'],
  ['function f<T>(x:T):T{return x} export const a=f(3n as const);', 'export declare const a: 3n;'],
  ['function f<T>(x:T):T{return x} export const a=f<3>(3);', 'export declare const a: 3;'],
  ['function f<T extends number>(x:T):T{return x} export const a=f(3);', 'export declare const a: 3;'],
  ['const x = 3n; export const a = x ?? 3n;', 'export declare const a = 3n;'],
  ['const x = 3n; export const a = x || 3n as const;', 'export declare const a = 3n;'],
  ['const x = 3n; export const a = x && 3n as const;', 'export declare const a: 3n;'],
  ['const obj={n:3n}; export const a=(obj.n=3n);', 'export declare const a = 3n;'],
  ['const n = 1 satisfies number; export const a = `${n}`;', 'export declare const a: string;'],
  ['const n = 1!; export const a = `${n}`;', 'export declare const a: string;'],
  ['const n = true ? 1 : 1; export const a = `${n}`;', 'export declare const a: string;'],
  ['const n = 1; export const a = `${n}`;', 'export declare const a = "1";'],
  ['const n = 7; const other = n; export const a = other;', 'export declare const a = 7;'],
  ['const n = 7 as const; export const a = n;', 'export declare const a: 7;'],
  ['declare function f(): 7; export const a = f();', 'export declare const a: 7;'],
];

const compact = source => source.replace(/\s+/g, '');
try {
  writeFileSync(join(cwd, 'dep.ts'), 'export interface Foo {}');
  const files = cases.map(([source], i) => {
    const file = 'case' + i + '.ts';
    writeFileSync(join(cwd, file), source);
    return file;
  });
  const fixture = 'api.ts';
  writeFileSync(join(cwd, fixture), hidden + `
export const fresh = 1;
export const fixed = 1 as const;
export const limit = 3n satisfies bigint;
`);
  for (const [path, dir] of [[cli, 'app'], [reference, 'ref']]) {
    if (!path) continue;
    const flags = [...args, '--declaration', '--emitDeclarationOnly', '--noEmitOnError', '--outDir', dir, ...files];
    assert.deepEqual(check({ path, args: flags }, cwd, fixture).result, { status: 0, diagnostics: [] });
    for (const [i, [source, expected = source]] of cases.entries()) {
      const printed = readFileSync(join(cwd, dir, 'case' + i + '.d.ts'), 'utf8');
      assert.equal(compact(printed), compact(expected), dir + ' ' + source);
    }
    if (!reference) continue;
    writeFileSync(join(cwd, dir, 'read.ts'), `import type { Local, Result } from "./api.js";
import { fresh, fixed, limit } from "./api.js";
const ok: Result = true;
let x = fresh;
x = 2;
let y = fixed;
y = 2;
let z = limit;
z = 42n;
`);
    const client = check({ path: reference, args: [...args, '--noEmit'] }, join(cwd, dir), 'read.ts');
    assert.deepEqual(client.result, { status: 2, diagnostics: ['read.ts(1,15) TS2459', 'read.ts(7,1) TS2322'] });
  }
  console.log('Declaration order, module markers and literal initializers passed ' + cases.length + ' cases');
} finally {
  rmSync(cwd, { force: true, recursive: true });
}
