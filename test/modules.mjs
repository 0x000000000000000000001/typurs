import assert from 'node:assert/strict';
import { spawnSync } from 'node:child_process';
import { mkdtempSync, readFileSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join, resolve } from 'node:path';
import { fileURLToPath, pathToFileURL } from 'node:url';

const cli = resolve(process.env.TYPURS || fileURLToPath(new URL('../bin/typurs', import.meta.url)));
const reference = process.argv[2] && resolve(process.argv[2]);
const cwd = mkdtempSync(join(tmpdir(), 'typurs-modules-'));
const put = (file, text) => writeFileSync(join(cwd, file), text);
const read = file => readFileSync(join(cwd, file), 'utf8');
const opts = ['--ignoreConfig', '--strict', '--module', 'esnext', '--target', 'esnext', '--pretty', 'false', '--skipLibCheck'];
function run(bin, args, expected) {
  const proc = spawnSync(bin, args, { cwd, encoding: 'utf8', timeout: 10000 });
  assert.ifError(proc.error);
  assert.equal(proc.signal, null);
  const text = proc.stderr + proc.stdout;
  if (expected) {
    assert.notEqual(proc.status, 0, args.join(' '));
    assert.match(text, expected);
  } else {
    assert.equal(proc.status, 0, text);
    assert.equal(text, '');
  }
  return text;
}
function check(file, error) {
  run(cli, ['--noEmit', file], error);
  if (reference) run(reference, [...opts, '--noEmit', file], error);
}
try {
  // Empty exports disappear when another declaration marks the module.
  // Otherwise the emitter restores a single marker after the runtime code.
  put('value.ts', 'export {}; const n = 1; export {}; export const number = n;');
  put('marker.ts', 'export {} from "./value.js"; const props = { export: "yes", import: 1 }; props.export;');
  put('dynamic.ts', 'export {}; declare const file: string; const later = () => import(file);');
  put('meta.ts', 'export {}; const url = import.meta.url;');
  for (const [binary, dir] of [[cli, 'markers'], [reference, 'ref-markers']]) {
    if (!binary) continue;
    const flags = [...opts, '--moduleDetection', 'force', '--outDir', dir];
    run(binary, [...flags, 'value.ts', 'marker.ts']);
    run(binary, [...flags, 'dynamic.ts', 'meta.ts']);
    assert.doesNotMatch(read(dir + '/value.js'), /export\s*\{/);
    for (const file of ['marker', 'dynamic', 'meta']) {
      const js = read(dir + '/' + file + '.js');
      assert.equal(js.match(/export\s*\{/g)?.length, 1, js);
      assert.match(js, /export\s*\{\s*\};\s*$/);
    }
  }
  put('source.mts', [
    'interface Private { value: number }',
    'export interface Box extends Private {}',
    'export default function read(box: Box): number { return box.value; }',
    'const unit = 1;',
    'export { unit as step };',
  ].join('\n'));
  put('public.mts', [
    'export { type Box as Entry, default as get } from "./source.mjs";',
    'export type { Box } from "./source.mjs";',
    'import { step as increment } from "./source.mjs";',
    'export { increment };',
    'export default increment;',
  ].join('\n'));
  put('main.mts', [
    'import delta, { Entry, get, increment } from "./public.mjs";',
    'interface Private { value: string }',
    'const data: Entry = { value: 40 };',
    'export const total = get(data) + increment + delta;',
  ].join('\n'));
  check('main.mts');
  run(cli, ['-d', '--outDir', 'build', 'main.mts']);
  assert.doesNotMatch(read('build/public.mjs'), /Box|Entry/);
  assert.doesNotMatch(read('build/main.mjs'), /Entry/);
  assert.equal((await import(pathToFileURL(join(cwd, 'build/main.mjs')))).total, 42);
  if (reference) {
    put('consumer.mts', 'import delta, { Entry, get } from "./build/public.mjs"; const n: number = get({value: delta}); const x: Entry = {value: n};');
    run(reference, [...opts, '--noEmit', 'consumer.mts']);
  }
  put('bad.mts', 'import { get } from "./public.mjs"; get({value: "wrong"});');
  check('bad.mts', /TS2322/);
  put('missing.mts', 'export { notHere };');
  check('missing.mts', /TS2304/);
  put('bad.mts', 'export { Missing } from "./public.mjs";');
  check('bad.mts', /TS2614/);
  put('bad.mts', 'import missing from "./main.mjs";');
  check('bad.mts', /TS1192/);
  put('query-default.mts', [
    'import read from "./source.mjs";',
    'import * as source from "./source.mjs";',
    'const alias: typeof source.default = read;',
    'export { default as forwarded } from "./source.mjs";',
  ].join('\n'));
  check('query-default.mts');
  // The declaration emitter can place the base namespace after the
  // subclass. Neither consumers nor type-only defaults evaluate a read.
  put('model-source.mts', [
    'export namespace Model { export class Base { protected id = 1; } }',
    'export class Row extends Model.Base { getId() { return this.id; } }',
    'export type View = { readonly value: number } | { value: number };',
    'export default Item;',
    'export interface Item { id: number }',
  ].join('\n'));
  run(cli, ['-d', '--outDir', 'published', 'model-source.mts']);
  assert.doesNotMatch(read('published/model-source.mjs'), /export default Item/);
  put('model-reader.mts', [
    'import Item, { Row, Model, View } from "./published/model-source.mjs";',
    'const row: Model.Base = new Row();',
    'const item: Item = { id: new Row().getId() };',
    'declare const view: View;',
    'const value: number = view.value;',
  ].join('\n'));
  run(cli, ['--noEmit', 'model-reader.mts']);
  if (reference) run(reference, [...opts.filter(flag => flag !== '--skipLibCheck'), '--noEmit', 'model-reader.mts']);
  put('model-write.mts', [
    'import { View } from "./published/model-source.mjs";',
    'declare const view: View;',
    'view.value = 2;',
  ].join('\n'));
  check('model-write.mts', /TS2540/);
  put('early-default.mts', 'export default state; var state = 1;');
  check('early-default.mts', /TS2454/);
  put('forward-binding.mts', 'export { state as default }; const state = 1;');
  check('forward-binding.mts');
  put('holder.mts', 'export default class<T> { constructor(public value: T) {} next() { return this; } again(): this { return this; } }');
  put('base.mts', 'export default abstract class { abstract id(): number; }');
  run(cli, ['-d', '--outDir', 'anonymous', 'holder.mts', 'base.mts']);
  put('anonymous-use.mts', [
    'import Holder from "./anonymous/holder.mjs";',
    'import Base from "./anonymous/base.mjs";',
    'class Derived extends Base { id() { return 1; } }',
    'const slot: Holder<number> = new Holder(new Derived().id());',
    'const value: number = slot.next().again().value;',
  ].join('\n'));
  check('anonymous-use.mts');
  put('anonymous-error.mts', 'import Base from "./base.mjs"; new Base();');
  check('anonymous-error.mts', /TS2511/);
  // A type query captures a value in its declaring module, even when it
  // is private or imported solely for its type. Verify both module graphs.
  put('config.mts', [
    'const config = {answer: 42};',
    'export type Configuration = typeof config;',
    'export function get(x: Configuration) {return x.answer}',
  ].join('\n'));
  put('barrel.mts', [
    'import type { get } from "./config.mjs";',
    'import * as library from "./config.mjs";',
    'export type Output = ReturnType<typeof get>;',
    'export const value = library.get({ answer: 42 });',
    'export type Saved = library.Configuration;',
  ].join('\n'));
  check('barrel.mts');
  run(cli, ['-d', '--outDir', 'build', 'barrel.mts']);
  assert.doesNotMatch(read('build/barrel.mjs'), /import type|import \{.*get/);
  assert.match(read('build/barrel.d.mts'), /import \* as library/);
  assert.match(read('build/config.d.mts'), /declare const config/);
  assert.equal((await import(pathToFileURL(join(cwd, 'build/barrel.mjs')))).value, 42);
  for (const dir of ['./', './build/']) {
    const source = 'import {value, type Output, type Saved} from "' + dir + 'barrel.mjs";\n';
    put('use.mts', source + 'const config = {answer: "wrong"}; const ok: Saved = {answer: value}; const n: Output = ok.answer;');
    check('use.mts');
    for (const mismatch of ['const x: Output = "wrong";', 'const x: string = value;',
      'const config = {answer:"shadowed"}; const x: Saved = config;']) {
      put('use.mts', source + mismatch);
      check('use.mts', /TS2322/);
    }
  }
  put('use.mts', 'import type {get} from "./config.mjs"; get({answer: 42});');
  check('use.mts', /TS1361/);
  put('use.mts', 'import type * as lib from "./config.mjs"; const n: ReturnType<typeof lib.get> = "wrong";');
  check('use.mts', /TS2322/);
  // Interfaces remain open across module boundaries. A closed type with
  // the same named fields can instead supply an implicit string index.
  put('shape.mts', 'export interface Open<T> { a:T } export type Alias<T> = Open<T>; export type Closed = {a:number};');
  put('dictionary.mts', 'import type {Closed} from "./shape.mjs"; declare const value: Closed; const dict: Record<string,number> = value;');
  check('dictionary.mts');
  for (const name of ['Open','Alias']) {
    put('dictionary.mts', `import type {${name}} from "./shape.mjs"; declare const value: ${name}<number>; const dict: Record<string,number> = value;`);
    check('dictionary.mts', /TS2322/);
  }

  // Circular imports do not imply circular value inference. Exercise
  // both entry points and the declaration consumer, then execute the JS.
  const even = 'import {odd} from "./odd.mjs"; export function even(n:number):boolean { return n ? odd(n-1) : true; }';
  const odd = 'import {even} from "./even.mjs"; export function odd(n:number):boolean { return n ? even(n-1) : false; }';
  put('even.mts', even);
  put('odd.mts', odd);
  for (const root of ['even.mts', 'odd.mts']) check(root);
  run(cli, ['-d', '--sourceMap', '--outDir', 'build', 'even.mts']);
  assert.deepEqual(JSON.parse(read('build/odd.mjs.map')).sources, ['../odd.mts']);
  assert.equal((await import(pathToFileURL(join(cwd, 'build/even.mjs')))).even(42), true);
  put('parity.mts', 'import {odd} from "./build/odd.mjs"; const result: boolean = odd(5);');
  check('parity.mts');
  put('odd.mts', odd.replace('even(n-1)', 'even("bad")'));
  for (const root of ['even.mts', 'odd.mts']) check(root, /TS2345/);
  put('odd.mts', odd.replace('even}', 'missing as even}'));
  check('even.mts', /TS2305/);
  put('even.mts', even.replace(':boolean', ''));
  put('odd.mts', odd.replace(':boolean', ''));
  check('even.mts', /TS7023/);
  put('start.mts', 'import {mid} from "./mid.mjs"; export const seed=1; export const result=mid;');
  put('mid.mts', 'import {end} from "./end.mjs"; export const mid=end;');
  put('end.mts', 'import {seed,result} from "./start.mjs"; export const end=seed; const bad:string=result;');
  for (const root of ['start.mts', 'mid.mts', 'end.mts']) check(root, /TS2322/);
  put('start.mts', 'export const start=2; import {start as local} from "./start.mjs"; const bad: string=local;');
  check('start.mts', /TS2322/);
  put('x.mts', 'import {y as other} from "./y.mjs"; export const x=other;');
  put('y.mts', 'import {x} from "./x.mjs"; export const y=x;');
  check('x.mts', /TS7022/);
  put('x.mts', 'export {x} from "./y.mjs";');
  put('y.mts', 'export {x} from "./x.mjs";');
  check('x.mts', /TS2303/);
  if (reference) {
    for (const name of ['even.mts','x.mts']) {
      const positions = bin => [...run(bin, [...opts, '--noEmit', name], /TS/).matchAll(/(\w+\.mts\(\d+,\d+\): error TS\d+)/g)].map(m => m[1]).sort();
      assert.deepEqual(positions(cli), positions(reference));
    }
  }

  // Declaration cycles have no initialization order. Follow each edge
  // twice so that a dropped or incorrectly qualified alias is observable.
  put('left.d.mts', [
    'import type { Right } from "./right.mjs";',
    'export interface Left<T> { next: Right<T>; id: T }',
    'export function read(): Left<number>;',
  ].join('\n'));
  put('right.d.mts', [
    'import type { Left } from "./left.mjs";',
    'export interface Right<T> { prev: Left<T>; id: string }',
    'export function back(b: Right<number>): Left<number>;',
  ].join('\n'));
  const cycleImports = ['import { read } from "./left.mjs";', 'import { back } from "./right.mjs";'];
  for (const order of [cycleImports, [...cycleImports].reverse()]) {
    const prefix = order.join('\n') + '\n';
    put('cycle.mts', prefix + 'const n: number = read().next.prev.id; const s: string = back(read().next).next.id;');
    check('cycle.mts');
    for (const mismatch of ['const n: string = read().next.prev.id;', 'const s: number = back(read().next).next.id;']) {
      put('cycle.mts', prefix + mismatch);
      check('cycle.mts', /TS2322/);
    }
  }
  // The alias has no local name for Left. Its inferred signature must
  // survive a second declaration writer and both downstream type checkers.
  put('provider.mts', 'import type { Left } from "./left.mjs"; export function first(x: Left<number>) { return x.id; }');
  put('alias.mts', 'import { first as get } from "./provider.mjs"; export const alias = get;');
  put('indirect.mts', 'import { alias } from "./alias.mjs"; export const copy = alias;');
  for (const bin of [cli, reference].filter(Boolean)) {
    const dir = bin === cli ? 'alias-local' : 'alias-ref';
    run(bin, [...opts, '--declaration', '--emitDeclarationOnly', '--outDir', dir, 'provider.mts', 'alias.mts', 'indirect.mts']);
    if (bin === cli) assert.match(read(dir + '/alias.d.mts'), /alias: typeof get;/);
    put(dir + '/left.d.mts', read('left.d.mts'));
    put(dir + '/right.d.mts', read('right.d.mts'));
    const text = 'import { read } from "./left.mjs"; import { copy } from "./' + dir + '/indirect.mjs";';
    put('accept.mts', text + ' const ok: number = copy(read());');
    put('refuse.mts', text + ' const bad: string = copy(read());');
    check('accept.mts');
    check('refuse.mts', /TS2322/);
  }
  put('inline.mts', [
    'export type Params = import("./config.mjs").Configuration;',
    'export type Output = ReturnType<typeof import("./config.mjs").get>;',
    'export type Lib = typeof import("./config.mjs");',
    'export const count: Output = 42;',
  ].join('\n'));
  check('inline.mts');
  run(cli, ['-d', '--outDir', 'build', 'inline.mts']);
  assert.doesNotMatch(read('build/inline.mjs'), /config/);
  assert.match(read('build/inline.d.mts'), /typeof import\("\.\/config.mjs"\)\.get/);
  for (const path of ['inline', 'build/inline']) {
    const source = 'import type {Params, Output, Lib} from "./' + path + '.mjs"; ';
    put('use.mts', source + 'declare const api: Lib; const x: Output = api.get({answer: 42});');
    check('use.mts');
    for (const mismatch of ['const x: Params = {answer: false};', 'const x: Output = "bad";',
      'declare const lib: Lib; const x: string = lib.get({answer: 42});']) {
      put('use.mts', source + mismatch);
      check('use.mts', /TS2322/);
    }
  }
  put('use.mts', 'type Missing = import("./config.mjs").Nope;');
  check('use.mts', /TS2694/);
  // Distinct private declarations with matching names have separate identities.
  for (const side of ['alpha', 'beta']) {
    put(side + '.mts', [
      'export class Box {',
      '  private secret = 42;',
      '  readonly id: number;',
      '  constructor(id: number) {this.id = id;}',
      '  get value(): number {return this.secret;}',
      '}',
    ].join('\n'));
    run(cli, ['-d', '--outDir', 'build', side + '.mts']);
  }
  for (const dir of ['./', './build/']) {
    const source = 'import { Box as A } from "' + dir + 'alpha.mjs"; import { Box as B } from "' + dir + 'beta.mjs"; const box = new A(1); ';
    put('use.mts', source + 'const n: number = box.value;');
    check('use.mts');
    for (const [invalid, error] of [['box.id = 2;', /TS2540/], ['box.secret;', /TS2341/],
      ['const other: B = box;', /TS2322/], ['box.value = 2;', /TS2540/]]) {
      put('use.mts', source + invalid);
      check('use.mts', error);
    }
  }
  put('a0.ts', 'export interface Tag { n: number }');
  put('b0.ts', 'export interface Tag { n: string }');
  // Each pair shares both dependencies. A type belongs to its defining module
  // regardless of the number of paths from the entry point to that module.
  for (let i = 1; i <= 20; i++) {
    for (const id of ['a','b']) {
      put(id+i+'.ts', `import type { Tag as A } from "./a${i-1}.js"; import type { Tag as B } from "./b${i-1}.js"; export type Tag = ${id.toUpperCase()};`);
    }
  }
  const graph = 'import type { Tag as L } from "./a20.js"; import type { Tag as R } from "./b20.js"; const x: L = { n: 1 }; const y: R = { n: ';
  put('graph.ts', graph + '"ok" };');
  check('graph.ts');
  put('graph.ts', graph + '2 };');
  check('graph.ts', /TS2322/);
  // Imports with their own errors do not erase unrelated public types.
  put('partial.mts', 'import { broken } from "./absent.mjs"; export interface Account { id: string }');
  put('dependent.mts', 'import type { Account } from "./partial.mjs"; declare const account: Account; const n: number = account.id;');
  for (const [binary, args] of [[cli, []], [reference, opts]]) {
    if (!binary) continue;
    const diagnostics = run(binary, [...args, '--noEmit', 'dependent.mts'], /TS2307/);
    assert.match(diagnostics, /dependent.mts.*TS2322/);
    assert.doesNotMatch(diagnostics, /TS2304|TS2305/);
  }

  // A record reached through a payload and a re-export has one identity.
  // A different module's private class of the same name stays distinct.
  put('model.d.mts', [
    'type Labels = { [name: string]: string | boolean };',
    'export declare class Entity { private token: string; id: string; update(labels: Labels & Partial<Labels>): void; }',
    'export declare enum Kind { Open = "open", Closed = "closed" }',
  ].join('\n'));
  put('message.d.mts', 'import { Entity } from "./model.mjs"; export interface Envelope { entity: Entity }');
  put('route.d.mts', 'export { type Entity as Public, Kind } from "./model.mjs"; export type { Envelope } from "./message.mjs";');
  const routes = [
    'import { type Public, type Envelope, Kind as State } from "./route.mjs";',
    'declare function processItem(item: Public): void;',
    'declare const envelope: Envelope;',
    'const state: State.Open = State.Open;',
    'processItem(envelope.entity);',
  ].join('\n');
  put('records.mts', routes);
  check('records.mts');
  put('records.mts', routes + '\nconst wrong: State.Open = State.Closed;');
  check('records.mts', /TS2322/);
  put('other.d.mts', read('model.d.mts'));
  put('records.mts', routes + '\nimport type { Entity } from "./other.mjs"; declare const different: Entity; processItem(different);');
  check('records.mts', /TS2345/);

  // Built-in library return values stay resolved across module boundaries
  // even when an ambient declaration file redeclares the same global interface.
  put('ambient-lib.d.ts', [
    'interface Array<T> { length: number; [n: number]: T; pop(): T | undefined; shift(): T | undefined; }',
    'interface RegExp {}',
    'interface RegExpMatchArray extends Array<string> { index?: number; input?: string; }',
    'interface String { match(re: RegExp): RegExpMatchArray | null; }',
  ].join('\n'));
  put('matcher.mts', [
    'export const parseMatch = (s: string) => {',
    '  const m = s.match(/a/);',
    '  if (!m) throw new Error();',
    '  return m;',
    '};',
  ].join('\n'));
  put('use-matcher.mts', [
    'import { parseMatch } from "./matcher.mjs";',
    'const res = parseMatch("a");',
    'const last: string | undefined = res.pop();',
    'const [first] = res;',
    'const idx: number | undefined = res.index;',
    'export { last, first, idx };',
  ].join('\n'));
  run(cli, ['--noEmit', 'ambient-lib.d.ts', 'use-matcher.mts']);
  put('use-matcher-bad.mts', 'import { parseMatch } from "./matcher.mjs"; const bad: number = parseMatch("a").pop();');
  run(cli, ['--noEmit', 'ambient-lib.d.ts', 'use-matcher-bad.mts'], /TS2322/);
  console.log('Module aliases, default exports, re-exports and shared type dependencies passed');
} finally {
  rmSync(cwd, { recursive: true, force: true });
}
