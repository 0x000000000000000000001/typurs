import assert from 'node:assert/strict';
import { mkdtempSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join, resolve } from 'node:path';
import { fileURLToPath } from 'node:url';
import { check } from '../tools/reference.mjs';

const cli = resolve(process.env.TYPURS || fileURLToPath(new URL('../bin/typurs', import.meta.url)));
const reference = process.argv[2] && resolve(process.argv[2]);
const cwd = mkdtempSync(join(tmpdir(), 'typurs-member-grammar-'));

function verify(source, codes = [], noCheck = false) {
  writeFileSync(join(cwd, 'case.ts'), source);
  const args = ['--strict', '--ignoreConfig', '--target', 'esnext', '--module', 'esnext',
    '--moduleDetection', 'force', '--pretty', 'false', '--noEmit'];
  if (noCheck) args.push('--noCheck');
  const run = path => check({ path, args }, cwd, 'case.ts').result;
  const actual = run(cli);
  if (reference) assert.deepEqual(actual, run(reference), source);
  assert.equal(actual.status, codes.length ? 2 : 0, source);
  assert.deepEqual(actual.diagnostics.map(d => Number(d.split(' TS')[1])).sort(), codes.toSorted(), source);
}

try {
  verify(`interface Context { public: number; readonly: string; async(): void; get(): number }
declare const key: unique symbol;
interface Dict { [key]: string; readonly [other: number]: boolean }
const p = { public:1, private:2, static(){return 1}, async:1, async work(){}, readonly:1, get item() {return 1;} };
const methods = { async ["ok"]() { return false; }, readonly(){}, static:1, abstract(){}, get(){} };`);

  verify(`const obj = { async async() {}, async *items() {} };`);
  const duplicate = `const obj = { async async m(){}, async async async n<T>(){}, async async *items(){} };`;
  verify(duplicate, [1030, 1030, 1030]);
  verify(duplicate, [], true);

  const optional = `const n = 1;
const props = { n?, size?: 2, ["key"]?: false, method?(){}, last!: true };`;
  verify(optional, [1162, 1162, 1162, 1162, 1255]);
  verify(optional, [], true);
  verify(`const obj = { private a: 1, readonly b: 2, public run(){}, protected get name(){} };
interface Shape { public title: string; static tag: number; }
type Data = { private count: number };`, [1042, 1042, 1042, 1184, 1042, 2378, 1070, 1070, 1070]);
  const separators = `const obj = { method() {}; a: 1; get count(){return 3;}; };`;
  verify(separators, [1005, 1005, 1005]);
  verify(separators, [1005, 1005, 1005], true);

  const signatures = `interface A { [readonly k: number]: boolean }
class B { [k: number = 1]: string }
interface C { [k?: number]: string; [a: number, b: string]: string }
interface D { [...k: symbol[]]; }
interface E { [k: number,] }
class F { readonly [k: string,]: boolean }
interface G { [public k?: symbol] }
type H = { [key: boolean] };
class I { [i: string] }
interface J { b: boolean = true }
type L = { nested: { count: number = 2 } };`;
  verify(signatures, [2369, 1018, 1020, 2371, 1019, 1096, 1017, 1021, 1025, 1025, 2369, 1018, 1268, 1021, 1246, 1247]);
  verify(signatures, [], true);
  verify(`interface Invalid { [a,]: string }
interface Mixed { [first: number, second?: string]: boolean }
type Literal = { readonly [name: boolean]: unknown };
interface Initializer { [key: number = Math.max(1, 2)]: string }`,
    [1022, 7006, 1025, 1096, 1268, 1020, 2371]);

  // Initializers are erased with their declarations. Their expressions
  // still need to parse, including the commas in generic calls.
  const nested = `declare function pair<T,U>(x:T, y:U): [T,U];
interface Bag {
  pair: [string,number] = pair<string,number>("a", 1)
  other: boolean = true
}
type Result = { value: any = () => ({ a: "x", b: 3 }) };`;
  verify(nested, [1246, 1246, 1247]);
  verify(nested, [], true);
  verify(`interface X { a: string = + }`, [1109]);
  verify(`interface X { a: string = + }`, [1109], true);
  verify(`type X = { b: boolean = 1 1; c: string }`, [1005], true);
  verify(`class X { [k: number = x ? x :] : boolean }`, [1109], true);
  verify(`interface X { [k: string = +]: number }`, [1109], true);

  verify(`declare let key: any;
declare let row: { [key: string]: number };
declare let list: { readonly [n: number]: string };
declare let tokens: { [s: symbol]: number };
declare let pair: { [s: string]: string | number; [n: number]: number };
declare let both: { [n: number]: string; [s: symbol]: boolean };
declare let named: { x: number };
declare const tag: unique symbol;
declare let fixed: { [tag]: string };
const a: number = row[key];
const b: string = list[key];
const c: number = tokens[key];
const d: number = pair[key];
const mismatch: never = both[key];
const bad: string = row[key];
list[key] = "wrong";
named[key];
fixed[key];`, [2322, 2542, 7053, 7053]);

  // A with body is dynamic. The receiver and following statements
  // are still checked. Nested statements still have strict diagnostics.
  verify(`with({}) {unknownFn(); let x:number = ""; }
with(a) return;
async function f(){with(b){ return xyz }}
with (q()) with (w()) {}
outside();`, [1101, 2410, 1101, 2410, 2304, 1101, 1300, 2410, 2304, 1101, 2410, 2304, 1101, 2304]);
  console.log('Object grammar, index signatures and strict with statements passed');
} finally {
  rmSync(cwd, { force: true, recursive: true });
}
