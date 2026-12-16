import assert from 'node:assert/strict';
import { spawnSync } from 'node:child_process';
import { existsSync, mkdtempSync, readFileSync, rmSync, writeFileSync } from 'node:fs';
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
  assert.match(models, /export declare const label: "typurs";/);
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
  console.log('Declaration visibility, inference, imports, classes and enums passed' +
    (reference ? ' with a TypeScript 7 consumer' : ''));
} finally {
  rmSync(cwd, { force: true, recursive: true });
}
