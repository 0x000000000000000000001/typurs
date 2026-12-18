import assert from 'node:assert/strict';
import { spawnSync } from 'node:child_process';
import { existsSync, mkdtempSync, readFileSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join, resolve } from 'node:path';
import { fileURLToPath, pathToFileURL } from 'node:url';

const cli = resolve(process.env.TYPURS || fileURLToPath(new URL('../bin/typurs', import.meta.url)));
const cwd = mkdtempSync(join(tmpdir(), 'typurs-cli-'));
const path = file => join(cwd, file);
const put = (file, text) => writeFileSync(path(file), text);
const read = file => readFileSync(path(file), 'utf8');
// The native CLI must be able to check and emit a project without finding
// node, tsc, purust or any other build tools on PATH.
const env = { ...process.env, PATH: path('no-tools') };
let assertions = 0;
function run(args, status = 0, expected) {
  const proc = spawnSync(cli, args, { cwd, env, encoding: 'utf8', timeout: 10000 });
  assert.ifError(proc.error);
  const text = proc.stderr + proc.stdout;
  assert.equal(proc.signal, null, args.join(' '));
  assert.equal(proc.status, status, text);
  if (expected) assert.match(text, expected);
  else assert.equal(text, '');
  assertions++;
}

try {
  run(['--version'], 0, /PureScript.*purust/);
  run(['--unknown'], 1, /TS5023/);
  run(['--outDir'], 1, /TS6044/);
  run(['--noEmit', 'missing.ts'], 2, /TS6053/);
  put('utf.ts', '/* 💡 */\r\n/* 💡 */ const café: string = false;');
  run(['--noEmit', 'utf.ts'], 2, /utf\.ts\(2,16\): error TS2322/);
  assert.ok(!existsSync(path('utf.js')));
  put('good.ts', 'export const x: number = 1;');
  run(['--noEmitOnError', 'good.ts', 'utf.ts'], 1, /TS2322/);
  run(['--noEmit', '--noEmitOnError', 'good.ts', 'utf.ts'], 2, /TS2322/);
  assert.ok(!existsSync(path('good.js')));
  run(['--noCheck', 'utf.ts']);
  assert.ok(read('utf.js').includes('café = false'));
  run(['--noEmit', '--noCheck', 'good.ts']);
  assert.ok(!existsSync(path('good.js')));
  put('bad.ts', 'const item = ;');
  run(['--noCheck', 'bad.ts'], 2, /TS1109/);
  assert.ok(!existsSync(path('bad.js')));
  put('bad.ts', 'const item = 1 /*');
  run(['bad.ts'], 2, /TS1010/);
  put('bad.ts', 'function fail(a: string) {');
  run(['bad.ts'], 2, /TS1005/);
  put('bad.ts', 'const x = ' + '('.repeat(300) + '1' + ')'.repeat(300));
  run(['bad.ts'], 2, /TS90002/);

  put('lib.mts', 'interface Hidden { amount: number }\nexport function fee(x: Hidden): number { return x.amount * 2 }');
  put('main.mts', 'import { fee as twice } from "./lib.mjs"\ninterface Hidden { amount: string }\nexport const total = twice({ amount: 21 })');
  run(['--outDir', 'dist', 'main.mts', './lib.mts']);
  assert.equal((await import(pathToFileURL(path('dist/main.mjs')))).total, 42);
  put('main.mts', read('main.mts').replace('21', '"oops"'));
  run(['--noEmit', 'main.mts'], 2, /TS2322/);
  put('main.mts', 'import { missing } from "./lib.mjs";');
  run(['--noEmit', 'main.mts'], 2, /TS2305/);
  put('main.mts', 'import "./unavailable.mjs";');
  run(['--noEmit', 'main.mts'], 2, /TS2882/);
  put('main.mts', 'import "./lib.mjs";');
  put('lib.mts', 'import "./main.mjs";');
  run(['--noEmit', 'main.mts']);

  put('model.mts', [
    'export interface Row { amount: number }',
    'export const add = (r: Row): number => r.amount + 1',
    'export const unused = 123',
  ].join('\n'));
  put('client.mts', [
    'import { Row as Record, add as increase, unused } from "./model.mjs"',
    'const input: Record = { amount: 41 }',
    'function local(unused: number): number { return unused }',
    'export const result = local(increase(input))',
  ].join('\n'));
  run(['client.mts']);
  assert.match(read('client.mjs'), /^import \{ add as increase \}/);
  assert.equal((await import(pathToFileURL(path('client.mjs')))).result, 42);

  put('edits.mts', [
    '/* untouched */',
    '',
    '/*! attached to the alias */ export type Wrap<T> = { value: T };',
    'export function id<T>(v: T): T { return v }',
    'const fn = (x: number, y?: number): number => x + (y ?? 0);',
    'export const a = fn(id<number>(40), 2) satisfies number;',
    'export const b = (a < 0) ? "bad" : "/*:string*/";',
    'export const c = (1 + 2) * 3 as number;',
  ].join('\n'));
  run(['edits.mts']);
  assert.ok(read('edits.mjs').includes('/* untouched */'));
  assert.ok(!read('edits.mjs').includes('attached to the alias'));
  const exports = await import(pathToFileURL(path('edits.mjs')));
  assert.deepEqual([exports.a, exports.b, exports.c], [42, '/*:string*/', 9]);
  put('ambient.mts', [
    '/*! detached license */',
    '',
    '/*! attached to first declaration */',
    'declare const erased: string;',
    '',
    '// attached to second declaration',
    'declare function skipped(): void;',
  ].join('\r\n'));
  run(['ambient.mts']);
  assert.match(read('ambient.mjs'), /^\/\*! detached license \*\/\nexport \{\};\n$/);

  put('headers.mts', [
    '/*! first line',
    ' * detached header */',
    '   ',
    '/*! attached to value */',
    'declare const value: number; // erased with value',
    'export const start = 2; /*! retained trailing */',
    '/** erased with contract */',
    'export interface Contract { value: number } // erased with interface',
    '/** erased with type */',
    'export type Label = "light" | "dark"; // erased with alias',
    '/*! retained with code */',
    'export const finish = start + 1;',
  ].join('\r\n'));
  run(['--sourceMap', '--declaration', 'headers.mts']);
  const header = read('headers.mjs');
  assert.match(header, /detached header/);
  assert.match(header, /retained trailing/);
  assert.match(header, /retained with code/);
  assert.doesNotMatch(header, /attached to value|erased with/);
  const api = read('headers.d.mts');
  assert.match(api, /export interface Contract \{ value: number \}/);
  assert.match(api, /export type Label = "light" \| "dark";/);
  assert.equal((await import(pathToFileURL(path('headers.mjs')))).finish, 3);

  put('grouping.mts', [
    'export let result = 0;',
    '(function direct() { result += 1; } as any)();',
    '(function build() { return { add(n: number) { result += n; } }; } as any)().add(2); // chain',
    '(function apply(n: number) { result += n; } as any).call(null, 4);',
    'export const total = (function read() { return result; } as any)();',
    '(function plain() { result += 8; })();',
  ].join('\n'));
  run(['grouping.mts']);
  const grouped = read('grouping.mjs');
  assert.match(grouped, /function direct\(\).*}\s*\)\(\)/);
  assert.match(grouped, /function build\(\).*}\s*\(\)\.add\(2\)\)\s*;\s*\/\/ chain/);
  assert.match(grouped, /function apply\(n\).*}\s*\.call\(null, 4\)\)/);
  assert.match(grouped, /function plain\(\).*}\s*\)\(\)/);
  const grouping = await import(pathToFileURL(path('grouping.mjs')));
  assert.deepEqual([grouping.total, grouping.result], [7, 15]);

  // Removing a cast can remove its parentheses after an assignment.
  // An arrow that returns an object must still return an expression.
  put('asserted.mts', [
    'export class Box {',
    '  #value = 0;',
    '  change(n: number) {',
    '    (((this.#value as number))) = n;',
    '    ((this.#value)) += 1;',
    '    return this.#value;',
    '  }',
    '}',
    'export let seen = 0;',
    'export function skip() {',
    '  return',
    '  ({ value: 1 } as { value: number }).value;',
    '}',
    'export function line() {',
    '  return /* end',
    '  */ ({ value: 2 } satisfies { value: number }).value;',
    '}',
    'export function read() {',
    '  return ({ value: 3 } as const).value;',
    '}',
    '({ value: seen } = ({ value: 42 } as { value: number }));',
    'export const value = ({ n: 1 } satisfies { n: number }).n;',
    'export const payload = () => (({ value: seen } as any) as { value: number });',
    'export const literal = () => ({ value: 2 } satisfies { value: number });',
    'export function direct() { return ({ value: 3 } as const); }',
    'export const nested = { field: ({ x: 4 } as { x: number }) };',
  ].join('\n'));
  run(['--noEmitOnError', 'asserted.mts']);
  assert.match(read('asserted.mjs'), /seen \} = \{ value: 42 \}/);
  const asserted = await import(pathToFileURL(path('asserted.mjs')));
  assert.match(read('asserted.mjs'), /^\s*this\.#value\s*= n;/m);
  assert.match(read('asserted.mjs'), /\(\(this\.#value\)\) \+= 1;/);
  assert.equal(new asserted.Box().change(41), 42);
  assert.deepEqual([asserted.skip(), asserted.line(), asserted.read()], [undefined, undefined, 3]);
  assert.deepEqual([asserted.seen, asserted.value, asserted.payload().value, asserted.literal().value,
    asserted.direct().value, asserted.nested.field.x], [42, 1, 42, 2, 3, 4]);


  put('tsconfig.json', '{"files":["good.ts"]}');
  run(['good.ts'], 1, /TS5112/);
  run(['--ignoreConfig', '--noEmit', 'good.ts']);
  console.log(`CLI, parser, imports and JavaScript emission passed (${assertions} invocations)`);
} finally {
  rmSync(cwd, { force: true, recursive: true });
}
