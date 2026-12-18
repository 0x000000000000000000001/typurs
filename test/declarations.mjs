import assert from 'node:assert/strict';
import { spawnSync } from 'node:child_process';
import { existsSync, mkdirSync, mkdtempSync, readFileSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join, resolve } from 'node:path';
import { fileURLToPath } from 'node:url';

const cli = resolve(process.env.TYPURS || fileURLToPath(new URL('../bin/typurs', import.meta.url)));
const reference = process.argv[2] && resolve(process.argv[2]);
const cwd = mkdtempSync(join(tmpdir(), 'typurs-declarations-'));
const path = name => join(cwd, name);
const put = (name, contents) => writeFileSync(path(name), contents);
const read = name => readFileSync(path(name), 'utf8');
function run(bin, args, expected) {
  const proc = spawnSync(bin, args, { cwd, encoding: 'utf8', timeout: 30000 });
  assert.ifError(proc.error);
  assert.equal(proc.signal, null);
  const output = proc.stdout + proc.stderr;
  if (expected) {
    assert.notEqual(proc.status, 0, args.join(' '));
    assert.match(output, expected);
  } else {
    assert.equal(proc.status, 0, output);
    assert.equal(output, '');
  }
}

try {
  const libFlags = ['--ignoreConfig', '--strict', '--module', 'esnext', '--target', 'esnext'];
  put('regexp.ts', [
    'export const ctor = RegExp;',
    'export const rule = new RegExp("ok", "du");',
    'export const match = rule.exec("ok");',
    'export const key: PropertyKey = Symbol();',
    'export const label = encodeURIComponent(rule.source);',
  ].join('\n'));
  run(cli, [...libFlags, '--declaration', '--emitDeclarationOnly', '--outDir', 'builtins', 'regexp.ts']);
  const builtins = read('builtins/regexp.d.ts');
  assert.match(builtins, /ctor: RegExpConstructor;/);
  assert.match(builtins, /rule: RegExp;/);
  assert.match(builtins, /RegExpExecArray \| null/);
  if (reference) {
    const consumer = [
      'import { ctor, rule, match, key, label } from "./builtins/regexp";',
      'new ctor(rule, "g").test(label);',
      'const index: number | undefined = match?.index;',
      'const property: PropertyKey = key;',
    ].join('\n');
    put('use-regexp.ts', consumer);
    run(reference, [...libFlags, '--noEmit', 'use-regexp.ts']);
    put('use-regexp.ts', consumer + '\nconst bad: string = match;');
    run(reference, [...libFlags, '--noEmit', 'use-regexp.ts'], /TS2322/);
  }

  // Preserve the original class identity through an export alias. Its
  // imported spelling is shadowed inside get, so another route is needed.
  put('source.ts', [
    'export default class Token<T> {',
    '  private brand = 1;',
    '  constructor(public data: T) {}',
    '}',
    'export function make<T>(data: T): Token<T> { return new Token(data); }',
    'interface Hidden { code: string }',
    'export function opaque(x: Hidden): Hidden { return x; }',
  ].join('\n'));
  put('barrel.ts', 'export { default as Alternate, default as Renamed, make } from "./source.js";');
  put('api.ts', [
    'import { Renamed as Item, make } from "./barrel.js";',
    'import * as other from "./source.js";',
    'export const instance = new Item("abc");',
    'export const constructor = other.default;',
    'export const copy = other.opaque;',
    'export function get<Item>(value: Item) { return make(value); }',
    'export const nested = { item: make(123) };',
  ].join('\n'));
  put('forward.ts', 'import { make } from "./source.js"; export { make };');
  mkdirSync(path('sub'));
  put('sub/downstream.ts', [
    'import { make } from "../forward.js";',
    'interface Token<T> { data: T }',
    'export const nested = { item: make(123) };',
  ].join('\n'));
  for (const [bin, dir] of [[cli, 'api-types'], [reference, 'api-ref']]) {
    if (!bin) continue;
    const strict = ['--ignoreConfig', '--strict', '--module', 'esnext', '--target', 'esnext'];
    run(bin, [...(bin === cli ? [] : strict), '--declaration', '--emitDeclarationOnly',
      '--rootDir', '.', '--outDir', dir, 'api.ts', 'sub/downstream.ts']);
    const api = read(dir + '/api.d.ts');
    assert.match(api, /instance: Item<string>/);
    assert.match(api, /copy: typeof other\.opaque/);
    assert.doesNotMatch(api, /Hidden|\bany\b/);
    const indirect = read(dir + '/sub/downstream.d.ts');
    assert.match(indirect, /import\("\.\.\/source\.js"\)\.default<number>/);
    if (!reference) continue;
    put('use-api.ts', [
      'import Token from "./' + dir + '/source.js";',
      'import * as api from "./' + dir + '/api.js";',
      'import { nested } from "./' + dir + '/sub/downstream.js";',
      'const first: Token<string> = api.instance;',
      'const next: Token<number> = api.get(123);',
      'const local: Token<number> = api.nested.item;',
      'const distant: Token<number> = nested.item;',
      'const fresh: Token<boolean> = new api.constructor(true);',
      'const text: string = api.copy({ code: "ok" }).code;',
      '// @ts-expect-error a matching data property cannot forge the class brand',
      'const forged: typeof nested.item = { data: 1 };',
      '// @ts-expect-error the imported callable still checks its private parameter',
      'api.copy({ code: 123 });',
      '// @ts-expect-error the module does not export its private interface',
      'type Leak = import("./' + dir + '/source.js").Hidden;',
    ].join('\n'));
    run(reference, [...strict, '--noEmit', 'use-api.ts']);
  }
  put('secret.ts', 'class Secret { private brand = 1; }\nexport function read(): Secret { return new Secret(); }');
  put('private-result.ts', 'import { read } from "./secret.js"; export const hidden = read();');
  run(cli, ['-d', '--emitDeclarationOnly', 'private-result.ts'], /TS90004/);
  assert.ok(!existsSync(path('private-result.d.ts')));
  if (reference) {
    const strict = ['--ignoreConfig', '--strict', '--module', 'esnext', '--target', 'esnext'];
    run(reference, [...strict, '--declaration', '--emitDeclarationOnly', 'private-result.ts'], /TS4094/);
    put('symbol-keys.d.ts', [
      'export declare const stamp: unique symbol;',
      'export declare const value: { [K in typeof stamp]: true };',
      'export declare function stampValue(): typeof value;',
    ].join('\n'));
    put('symbol-result.ts', 'import { stampValue } from "./symbol-keys.js"; export const result = stampValue();');
    run(reference, [...strict, '--declaration', '--emitDeclarationOnly', 'symbol-result.ts'], /TS4118/);
    run(cli, ['-d', '--emitDeclarationOnly', 'symbol-result.ts'], /TS90004/);
    assert.ok(!existsSync(path('symbol-result.d.ts')));
  }

  put('keys.ts', [
    'declare const pair: { name: string; alt: string; id: number };',
    'export const values = { [pair.name]: 1, [pair.alt]: "entry", fixed: true };',
    'export const numbers = { [pair.id]: 42, label: "x" };',
    'export default { ["p" + "0"]: 1, ["p" + "1"]: 2 };',
    'export interface Map { fixed: "a"; [id: string]: string; }',
    'export type Dict = { fixed: "a"; [id: string]: string; };',
    'export function exact(x: { fixed: "a"; [id: string]: string; }) { return x; }',
  ].join('\n'));
  run(cli, ['--declaration', '--emitDeclarationOnly', '--outDir', 'generated', 'keys.ts']);
  const keys = read('generated/keys.d.ts');
  assert.equal(keys.match(/fixed: "a"; \[id: string\]: string;/g)?.length, 4, keys);
  if (reference) {
    put('use-keys.ts', [
      'import fallback, { values, numbers } from "./generated/keys";',
      'declare const key: string;',
      'const value: string | number | boolean = values[key];',
      'const fixed: boolean = values.fixed;',
      'const count: number = numbers[1];',
      'const item: number = fallback[key];',
      '// @ts-expect-error a computed key may have a non-numeric value',
      'const bad: number = values[key];',
      '// @ts-expect-error every computed default value is numeric',
      'const wrong: string = fallback[key];',
    ].join('\n'));
    run(reference, ['--ignoreConfig', '--strict', '--module', 'esnext', '--target', 'esnext', '--noEmit', 'use-keys.ts']);
  }

  // The key of a default export travels through its generic alias. A
  // string index would silently allow consumers to read unrelated names.
  put('metric.ts', [
    'type Metric<K> = { code: K };',
    'declare function metric<K extends string>(definition: Metric<K>): Metric<K>;',
    'export default metric({ code: "latency" });',
  ].join('\n'));
  put('table.ts', [
    'import * as definitions from "./metric";',
    'export const table = { [definitions.default.code]: 12 };',
  ].join('\n'));
  run(cli, ['--module', 'esnext', '--declaration', '--emitDeclarationOnly', '--rootDir', '.',
    '--outDir', 'catalog', 'table.ts', 'metric.ts']);
  assert.match(read('catalog/table.d.ts'), /latency:\s*number/);
  if (reference) {
    put('use-table.ts', [
      'import metric from "./catalog/metric";',
      'import { table } from "./catalog/table";',
      'const key: "latency" = metric.code;',
      'const ms: number = table[key];',
      '// @ts-expect-error the table has no string index',
      'const invalid = table.throughput;',
      '// @ts-expect-error numeric metric',
      'const bad: string = table.latency;',
    ].join('\n'));
    run(reference, ['--ignoreConfig', '--strict', '--module', 'esnext', '--target', 'esnext', '--noEmit', 'use-table.ts']);
  }

  put('models.mts', [
    'interface Named { readonly name: string; }',
    'interface Internals<T> extends Named { value: T; next?: Internals<T>; }',
    'type Internal = Internals<number>;',
    'type Unused = string;',
    'const implementation = 42;',
    'export interface Pair<T> { left: T; right: T; }',
    'export type Result<T> = Pair<T> | null;',
    'export function read(input: Internal): number { return input.value; }',
    'export function id<T>(value: T) { return value; }',
    'export const label = "typurs";',
    'export const twice = (n: number) => n * 2;',
    'export let count = 0;',
    'export var visible = true;',
    'export enum Color { Red, Green = 3, Blue, Text = "text" }',
    'export class Box<T> { value: T; static tested = true; constructor(v: T) { this.value = v; } get() { return this.value; } }',
    'export class Child extends Box<number> {}',
    'export class Vault { #value = 1; static #count = 0; read(): number { return this.#value; } }',
  ].join('\n'));
  put('client.mts', [
    'import { type Pair as Duo, id, count } from "./models.mjs";',
    'export function first<T>(pair: Duo<T>): T { return pair.left; }',
    'export const publicCount: number = count;',
  ].join('\n'));
  put('global.ts', 'interface Entry { name: string }\nconst initial: Entry = {name: "x"};');
  put('private.mts', 'const hidden = 1;');
  run(cli, ['--declaration', '--emitDeclarationOnly', '--outDir', 'types',
    'client.mts', 'global.ts', 'private.mts']);
  assert.ok(!existsSync(path('types/models.mjs')));
  assert.ok(!existsSync(path('types/client.mjs')));
  assert.ok(!existsSync(path('types/global.js')));
  const models = read('types/models.d.mts');
  assert.match(models, /interface Named.*readonly name/);
  assert.match(models, /interface Internals<T> extends Named/);
  assert.match(models, /type Internal = Internals<number>/);
  assert.doesNotMatch(models, /implementation|Unused|return |this\.|=> n \*/);
  assert.match(models, /export declare function id<T>\(value: T\): T;/);
  assert.match(models, /export declare const label = "typurs";/);
  assert.match(models, /export declare class Box<T>/);
  assert.match(models, /static tested: boolean;/);
  assert.match(models, /export declare class Vault \{\s+#private;\s+read\(\): number;\s+\}/);
  assert.doesNotMatch(models, /#value|#count/);
  assert.match(models, /get\(\): T;/);
  assert.match(models, /export declare enum Color .*Blue = 4/);
  assert.match(read('types/global.d.ts'), /declare const initial: Entry;/);
  assert.equal(read('types/private.d.mts').trim(), 'export {};');
  assert.match(read('types/client.d.mts'), /import .*Pair as Duo.*from ".\/models.mjs";/);
  assert.doesNotMatch(read('types/client.d.mts'), /\bid\b/);

  run(cli, ['-d', '--outDir', 'both', 'models.mts']);
  assert.ok(existsSync(path('both/models.mjs')));
  assert.equal(read('both/models.d.mts'), models);
  run(cli, ['--emitDeclarationOnly', 'models.mts'], /TS5069/);

  run(cli, ['-d', '--noCheck', '--emitDeclarationOnly', '--outDir', 'unchecked', 'models.mts']);
  assert.equal(read('unchecked/models.d.mts'), models);
  put('unnameable.mts', [
    'export function get() {',
    '  interface Local {value: string}',
    '  const local: Local = { value: "private" };',
    '  return local;',
    '}',
  ].join('\n'));
  run(cli, ['-d', '--emitDeclarationOnly', 'unnameable.mts'], /TS90004.*Local/);
  assert.ok(!existsSync(path('unnameable.d.mts')));

  // Direct exports are fixed at their declaration. An export list
  // publishes the local's declared type, while a snapshot uses flow.
  put('arrays.mts', [
    'export const direct = [];',
    'const local = [];',
    'local.push("item");',
    'export const snapshot = local;',
    'export { local as items };',
    'export function collect() { const data = []; data.push(1); return data; }',
  ].join('\n'));
  for (const [compiler, dir] of [[cli, 'native-types'], [reference, 'reference-types']]) {
    if (!compiler) continue;
    run(compiler, ['--strict', '--ignoreConfig', '--target', 'esnext', '--module', 'esnext',
      '--declaration', '--emitDeclarationOnly', '--outDir', dir, 'arrays.mts']);
    const api = read(dir + '/arrays.d.mts').replace(/\((\w+)\)\[\]/g, '$1[]');
    assert.match(api, /const direct: never\[\]/);
    assert.match(api, /const local: any\[\]/);
    assert.match(api, /const snapshot: string\[\]/);
    assert.match(api, /function collect\(\): number\[\]/);
  }

  // Check generated APIs again without access to the implementations.
  const source = [
    'import { read, id, type Pair, Color, label, twice, Child, Vault } from "./types/models.mjs";',
    'import { first } from "./types/client.mjs";',
    'const p: Pair<number> = { left: id(1), right: 2 };',
    'const n: number = twice(first(p)) + new Child(1).get();',
    'const stored: number = new Vault().read();',
    'const text: "typurs" = label;',
    'const color: 4 = Color.Blue;',
    'const value: number = read({ name: "ok", value: 42 });',
  ].join('\n');
  put('consume.mts', source);
  run(cli, ['-d', '--outDir', 'consume', 'consume.mts']);
  assert.ok(existsSync(path('consume/consume.mjs')));
  assert.ok(!existsSync(path('consume/types/models.d.mjs')));
  assert.ok(!existsSync(path('types/models.d.mjs')));
  assert.equal(read('types/models.d.mts'), models);
  put('consume.mts', source.replace('value: 42', 'value: "bad"'));
  run(cli, ['--noEmit', 'consume.mts'], /TS2322/);
  put('collision.ts', 'export const item = 1;');
  put('collision.d.ts', 'export declare const item: 2;');
  run(cli, ['-d', 'collision.ts', 'collision.d.ts'], /TS5055/);
  assert.equal(read('collision.d.ts'), 'export declare const item: 2;');
  assert.ok(!existsSync(path('collision.js')));

  if (reference) {
    // Use TypeScript 7 as a consumer, checking the declarations themselves
    // and both positive and negative uses. No skipLibCheck here.
    put('consumer.mts', [
      'import {read, id, Color, label, twice, Child, Vault, type Pair, type Result} from "./types/models.mjs";',
      'import {first} from "./types/client.mjs";',
      'const pair: Pair<number> = {left: id(1), right: 2};',
      'const result: Result<number> = pair;',
      'const n: number = twice(first(pair)) + new Child(1).get();',
      'const s: "typurs" = label;',
      'const c: 4 = Color.Blue;',
      'const value: number = read({name: "ok", value: 42});',
      'const entry: Entry = initial;',
      'const stored: number = new Vault().read();',
      '// @ts-expect-error a matching public method does not confer the private brand',
      'const fake: Vault = { read() { return 1; } };',
      '// @ts-expect-error a private helper type must remain private',
      'import {type Internal} from "./types/models.mjs";',
      '// @ts-expect-error verify the original parameter type was preserved',
      'read({name: "bad", value: "oops"});',
    ].join('\n'));
    run(reference, ['--pretty', 'false', '--noEmit', '--strict', '--ignoreConfig',
      '--target', 'esnext', '--module', 'esnext', 'consumer.mts', 'types/global.d.ts']);
  }
  // Force marks non-declaration sources as modules even after erasure.
  // Legacy still requires module syntax, including in an .mts source.
  put('privacy.ts', 'const hidden = 12;\n');
  put('import-private.ts', 'import * as Private from "./privacy.js";\n');
  put('import-ambient.ts', 'import * as Ambient from "./ambient.js";\n');
  put('legacy.mts', 'const inner = 11;\n');
  put('surface.ts', 'export interface Public { id: number }\n');
  put('visibility.ts', 'interface Hidden { id: number }\nexport declare const item: Hidden;\n');
  put('ambient.d.ts', 'interface Envelope { value: number }\n');
  put('reads.ts', 'const env: Envelope = {value: 1};');
  put('settings.json', JSON.stringify({compilerOptions: {
    module: 'esnext', moduleDetection: 'force', target: 'esnext', declaration: true, skipLibCheck: true,
  }}));
  put('privacy.json', JSON.stringify({ extends: './settings.json', files: [
    'privacy.ts','legacy.mts','surface.ts','visibility.ts','reads.ts','ambient.d.ts',
  ] }));
  for (const [label, bin] of [['app', cli], ['ref', reference]]) {
    if (!bin) continue;
    run(bin, ['--moduleDetection', 'invalid', 'privacy.ts'], /TS6046/);
    for (const mode of ['force', 'legacy', 'auto']) {
      const flags = mode === 'force' ? [] : ['--moduleDetection', mode.toUpperCase()];
      const output = label + '-' + mode;
      const check = ['--ignoreConfig', '--pretty', 'false', '--noEmit', '--strict',
        '--module', 'esnext', '--target', 'esnext', '--skipLibCheck', '--moduleDetection', mode];
      run(bin, [...check, 'import-private.ts'], mode === 'force' ? undefined : /TS2306/);
      run(bin, [...check, 'import-ambient.ts'], /TS2306/);
      run(bin, ['-p', 'privacy.json', '--outDir', output, ...flags]);
      const text = name => read(output + '/' + name);
      assert.equal(text('privacy.js').includes('export {}'), mode === 'force');
      assert.equal(text('privacy.d.ts').includes('hidden'), mode !== 'force');
      assert.equal(text('legacy.mjs').includes('export {}'), mode !== 'legacy');
      assert.equal(text('legacy.d.mts').includes('inner'), mode === 'legacy');
      assert.match(text('surface.js'), /export \{\};/);
      assert.doesNotMatch(text('surface.d.ts'), /export \{\};/);
      assert.match(text('visibility.d.ts'), /export \{\};/);
    }
  }

  console.log('Declaration visibility, inference, imports, classes and enums passed' +
    (reference ? ' with a TypeScript 7 consumer' : ''));
} finally {
  rmSync(cwd, { force: true, recursive: true });
}
