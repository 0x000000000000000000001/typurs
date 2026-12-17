import assert from 'node:assert/strict';
import { runInNewContext } from 'node:vm';
import { spawnSync } from 'node:child_process';
import { mkdirSync, mkdtempSync, readFileSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { dirname, join, resolve } from 'node:path';
import { fileURLToPath, pathToFileURL } from 'node:url';

const cli = resolve(process.env.TYPURS || fileURLToPath(new URL('../bin/typurs', import.meta.url)));
const reference = process.argv[2] && resolve(process.argv[2]);
const cwd = mkdtempSync(join(tmpdir(), 'typurs-namespaces-'));
function put(name, source) {
  const file = join(cwd, name);
  mkdirSync(dirname(file), {recursive:true});
  writeFileSync(file, source);
}
function run(bin, args, expected = [], mode = 'nodenext') {
  const command = ['--ignoreConfig', '--pretty', 'false', '--module', mode, '--target', 'esnext', '--strict', ...args];
  const proc = spawnSync(bin, command, { cwd, encoding:'utf8', timeout:15000 });
  assert.ifError(proc.error);
  assert.equal(proc.signal, null);
  const output = proc.stdout + proc.stderr;
  const diagnostics = [...output.matchAll(/\((\d+),(\d+)\): error TS(\d+):/g)];
  assert.deepEqual(diagnostics.map(m => Number(m[3])), expected, output);
  assert.equal(proc.status === 0, !expected.length, output);
  return diagnostics.map(m => m[0]);
}
function check(file, codes = [], mode) {
  const args = ['--noEmit', file];
  const positions = run(cli, args, codes, mode);
  if (reference) assert.deepEqual(positions, run(reference, args, codes, mode), file);
}
function sample(source, codes, mode) {
  put('use.mts', source);
  check('use.mts', codes, mode);
}

try {
  const api = `declare namespace Api {
    class Builder<T> { value: T }
    class Other<T> { name: T }
    type Item<T> = { value: T };
  }`;
  const requests = `type Wrapped<T> = Api.Item<T>;
    interface Build<T extends typeof Api.Builder<Wrapped<T>>> { a: T }
    interface Build<T extends typeof Api.Builder<Wrapped<T>>> { b: T }
    interface Same { load: typeof Api.Builder<Api.Item<string>> }
    interface Same { load: typeof Api.Builder<Wrapped<string>> }
    interface Broken { load: typeof Api.Builder<Wrapped<string>> }
    interface Broken { load: typeof Api.Builder<Wrapped<number>> }
    interface Change { load: typeof Api.Builder<string> }
    interface Change { load: typeof Api.Other<string> }
    declare const Klass: typeof Api.Builder<number>;
    const n: number = new Klass().value;
    const s: string = new Klass().value;`;
  for (const order of [[api, requests], [requests, api]]) {
    sample(order.join('\n'), [2717, 2717, 2322]);
  }

  put('dotted.mts', [
    'export namespace Outer.Top.Leaf { export const n = 1; }',
    'export namespace Block { export namespace Nested.Inner { export const n = 2; } }',
  ].join('\n'));
  for (const [binary, dir] of [[cli, 'dotted'], [reference, 'ref-dotted']]) {
    if (!binary) continue;
    run(binary, ['--outDir', dir, 'dotted.mts']);
    const file = join(cwd, dir, 'dotted.mjs');
    const js = readFileSync(file, 'utf8');
    for (const expected of ['var Top;', 'var Leaf;', 'let Nested;', 'let Inner;']) {
      assert.ok(js.includes(expected), js);
    }
    const { Outer, Block } = await import(pathToFileURL(file));
    assert.equal(Outer.Top.Leaf.n, 1);
    assert.equal(Block.Nested.Inner.n, 2);
  }
  put('node_modules/factory/package.json', '{"name":"factory","main":"./index.cjs","types":"./index.d.cts"}');
  put('node_modules/factory/index.cjs', 'module.exports = Object.assign(x => x, { version:42 });');
  put('node_modules/factory/index.d.cts', `
declare function make(spec: make.Spec): make.Item;
declare namespace make {
  interface Spec { id:string }
  class Item { id:string; }
  const version:number;
  function parse(name:string): Spec;
}
export = make;
export as namespace Factory;
`);
  put('alias.d.cts', 'import F = require("factory"); export = F;');
  put('barrel.d.mts', 'export {default as build} from "./alias.cjs";');
  put('entry.mts', `import M = require("factory");
import D from "factory";
import type A = require("./alias.cjs");
import type {build} from "./barrel.mjs";
const __createRequire0 = "ok";
const spec: A.Spec = {id:__createRequire0};
const item: build.Item = M(spec);
export const result:string = D(item).id;
export const version:number = M.version;
`);
  check('entry.mts');
  for (const [dir, bin] of [['native',cli],['reference',reference]]) {
    if (!bin) continue;
    run(bin, ['--outDir',dir,'entry.mts']);
    const js = readFileSync(join(cwd,dir,'entry.mjs'), 'utf8');
    assert.doesNotMatch(js, /alias\.cjs|barrel\.mjs|import M =/);
    const api = await import(pathToFileURL(join(cwd,dir,'entry.mjs')));
    assert.equal(api.version, 42);
    assert.equal(api.result, 'ok');
  }
  sample(`import M = require("./alias.cjs");
import D from "factory";
import * as S from "factory";
import { parse, version, type Spec } from "factory";
import {build} from "./barrel.mjs";
const good: S.Spec = S.default({id:"x"});
const a:number = M({id:"a"}).id;
const b:number = D({id:"b"}).id;
const c:string = version;
const d:Spec = {id:false};
parse(1);
build({id:42});
S({id:"x"});
M.default;
D.default;`, [2322,2322,2322,2322,2345,2322,2349,2339,2339]);
  put('forward.mts', 'export import Factory = require("factory");');
  run(cli, ['-d','--outDir','forwarded','forward.mts']);
  const forwarded = await import(pathToFileURL(join(cwd,'forwarded','forward.mjs')));
  assert.equal(forwarded.Factory.version, 42);
  sample(`import { Factory } from "./forwarded/forward.mjs";
const ok:Factory.Spec = Factory({id:"x"});
const bad:number = ok.id;`, [2322]);
  sample('import M = require("factory"); M({id:"x"});', [1202], 'esnext');
  sample('import type M = require("factory"); M({id:"x"});', [1361]);
  sample('export * from "factory";', [2498]);
  sample('declare const a: number; export = a;', [1203]);
  put('conflict.d.cts', 'export const version:number; declare function f():void; export = f;');
  check('conflict.d.cts', [2309]);

  // A bundled .d.mts commonly forwards aliases declared later in the file.
  put('models.d.mts', `
declare namespace bundle {
  export { Model as User, value as version, lookup as default };
}
declare const value:number;
declare function lookup(key:string):number;
export interface Model<T> { value: Model.Types<T>; }
export declare namespace Model {
  interface Types<T> { prop:T; }
  function make<T>(arg:T): Types<T>;
}
export declare namespace Model {
  const version:number;
  namespace Inner {
    interface Nested { items: Types<string>[]; }
    const nested: Nested;
  }
}
export { bundle as api };
`);
  sample(`import {Model, api} from "./models.mjs";
const a: Model.Types<number> = Model.make(1);
const b: Model<number> = {value:a};
const c: api.User.Types<number> = b.value;
const n: Model.Inner.Nested = Model.Inner.nested;
const count:number = api.version + api.default("x") + Model.version;
const bad:string = b.value.prop;
const bad2:number = n.items[0].prop;
const bad3:string = api.default("x");
type Missing = api.Undeclared;`, [2322,2322,2322,2694]);
  put('types.d.mts', 'export namespace Family { interface Entry {key:string} }');
  sample(`import {Family} from "./types.mjs";
let a:Family;
const v = Family;
const m:Family.Entry = {key:false};`, [2709,2708,2322]);

  put('self.d.cts', `
declare namespace helper {
  interface Opt { label:string }
  const version:number;
  function expect(input:helper.Opt):boolean;
  const again:typeof helper;
}
export = helper;`);
  sample(`import M from "./self.cjs";
const ok:boolean = M.expect({label:"x"});
const bad:string = M.again.version;
M.again.expect({label:false});`, [2322,2322]);

  // Global augmentations also apply to roots visited before their
  // defining module. Namespace members stay inside their dotted path.
  put('globals.d.mts', `export interface External { name: string; }
declare global {
  interface Metadata { payload: External; }
  namespace App { const ready: boolean; interface Data { kind: string; } }
  function count<T>(value: T[]): number;
}
export declare namespace Tools.Models {
  interface Row<T> { value: T; }
  const key: string;
}
export declare namespace Tools.Models {
  interface Name { text: string; }
}
export import Alias = Tools.Models.Name;
`);
  sample(`import {Tools, Alias} from "./globals.mjs";
const a: App.Data = {kind:false};
const b: Tools.Models.Row<string> = {value:5};
const c: Alias = {text: 1};
const d: number = Tools.Models.key;
const e: number = App.ready;
const n: number = count([1]);
declare const m: Metadata;
const bad: number = m.payload.name;
`, [2322,2322,2322,2322,2322,2322]);
  put('earlier.mts', 'const good: App.Data = {kind: "s"}; const wrong: number = App.ready;');
  for (const files of [['earlier.mts', 'globals.d.mts'], ['globals.d.mts', 'earlier.mts']]) {
    const args = ['--noEmit', '--skipLibCheck', ...files];
    const actual = run(cli, args, [2322]);
    if (reference) assert.deepEqual(actual, run(reference, args, [2322]));
  }

  // Erased declarations leave the namespace responsible for its binding.
  put('merged.mts', `
declare class Source {}
namespace Source { export const a = 1; }
namespace Source { export const b = 2; }
namespace Before { export const n = 3; }
declare function Before(): void;
export declare function Lookup(value: number): number;
export declare function Lookup(value: string): string;
export namespace Lookup { export const tag = 4; }
export declare class External {}
export namespace External { export const tag = 5; }
export namespace Container {
  export declare class Widget {}
  export namespace Widget { export const tag = 6; }
  export declare function build(): string;
  export namespace build { export const tag = 7; }
}
export function local(x: number): number;
export function local(x: string): string;
export function local(x: any) { return x; }
export namespace local { export const tag = 8; }
export class Actual { static base = 1; }
export namespace Actual { export const tag = 9; }
export const total = Source.a + Source.b + Before.n;
`);
  put('missing.mts', `
declare var Legacy: any;
namespace Legacy { export const n = 1; }
function missing(): void;
namespace missing { export const n = 2; }
export const result = Legacy.n + missing.n;
`);
  check('missing.mts', [2300, 2300, 2391]);
  for (const [dir, bin] of [['runtime',cli],['oracle',reference]]) {
    if (!bin) continue;
    run(bin, ['--outDir',dir,'merged.mts']);
    const js = readFileSync(join(cwd,dir,'merged.mjs'), 'utf8');
    assert.equal(js.match(/\bvar Source;/g)?.length, 1);
    assert.doesNotMatch(js, /\bdeclare\b|\bvar (?:local|Actual);/);
    const api = await import(pathToFileURL(join(cwd,dir,'merged.mjs')));
    assert.equal(api.total, 6);
    assert.equal(api.Lookup.tag, 4);
    assert.equal(api.External.tag, 5);
    assert.equal(api.Container.Widget.tag, 6);
    assert.equal(api.Container.build.tag, 7);
    assert.equal(api.local(api.local.tag), 8);
    assert.equal(api.Actual.base + api.Actual.tag, 10);
    run(bin, ['--outDir',dir,'--noCheck','missing.mts']);
    const missing = await import(pathToFileURL(join(cwd,dir,'missing.mjs')));
    assert.equal(missing.result, 3);
  }

  // Generated declarations must retain both sides of the merged symbol.
  put('own.cts', `
interface Private { key:string }
declare function consume(input:consume.Input):Private;
declare namespace consume {
  type Input = { value:number };
  function parse(name:string):Private;
}
export = consume;
`);
  run(cli, ['-d','--emitDeclarationOnly','--outDir','generated','own.cts']);
  sample(`import consume from "./generated/own.cjs";
const input:consume.Input = {value:1};
const key:string = consume(input).key;
const bad:number = consume.parse("x").key;`, [2322]);
  sample(`
    declare namespace Outer {
      declare class C {}
      export declare enum E { A }
      declare namespace Inner { declare type T = number; }
      export interface Legal { x: string; };
      interface Next {};
      namespace Other { ; ; }
      export var callback = () => true;
    }
  `, [1038, 1038, 1038, 1038, 1036, 1036, 1039]);
  sample(`
    declare namespace Scope {
      export interface Item { name: string; }
      export type Id = string;
      export const version: number;
      namespace Child { function get(): Item; }
      class Ambient { declare name: string; static declare counter: number; }
    }
    declare abstract class Root { declare readonly id: number; }
    declare const count = 1;
    declare const label = "label";
    export const actual = 2;
  `, []);
  run(cli, ['--outDir', 'erased', 'use.mts']);
  const emitted = readFileSync(join(cwd, 'erased/use.mjs'), 'utf8');
  assert.doesNotMatch(emitted, /declare|namespace|count|label/);
  assert.match(emitted, /actual/);
  put('grammar.d.mts', `
    export declare class X { protected [id: string]: number; }
    export namespace N { declare interface C {}; }
  `);
  check('grammar.d.mts', [1071, 1038, 1036]);
  for (const bin of [cli, reference].filter(Boolean)) {
    run(bin, ['--noEmit', '--skipLibCheck', 'grammar.d.mts']);
  }
  // A reopening reserves fresh names for shadowing values only. A
  // nested reference, an erased interface and a property keep Shelf.
  put('names.mts', `const Shelf_1 = 9;
export namespace Shelf {
  export const amount = 5;
  export namespace Item { export const value = Shelf.amount; }
}
export namespace Shelf {
  export function add(Shelf: number) { return amount + Shelf; }
}
export namespace Shelf {
  export namespace Nested {
    const Shelf = 11;
    export const sum = amount + Shelf;
  }
}
export namespace Shelf {
  interface Shelf {}
  enum Codes { Shelf }
  export const copy = { Shelf: amount, code: Codes.Shelf };
}
export namespace Shelf {
  export const read = ({ value: Shelf }: { value: number }) => amount + Shelf + Shelf_1;
}
`);
  for (const [dir, bin] of [['names', cli], ['names-ref', reference]]) {
    if (!bin) continue;
    run(bin, ['--outDir', dir, 'names.mts']);
    const file = join(cwd, dir, 'names.mjs');
    const js = readFileSync(file, 'utf8');
    assert.deepEqual(Array.from(js.matchAll(/\(function \((Shelf(?:_\d+)?)\)/g), m => m[1]),
      ['Shelf', 'Shelf_2', 'Shelf_3', 'Shelf', 'Shelf_4']);
    const { Shelf } = await import(pathToFileURL(file));
    assert.equal(Shelf.Item.value, 5);
    assert.equal(Shelf.add(2), 7);
    assert.equal(Shelf.Nested.sum, 16);
    assert.deepEqual(Shelf.copy, { Shelf: 5, code: 0 });
    assert.equal(Shelf.read({ value: 4 }), 18);
  }

  // Reopening a namespace must not read an uninitialized export.
  put('meter.mts', `export let reads = 0;
export namespace Meter { export const base = 2; }
(Object as any).defineProperty(Meter, "value", { get() { ++reads; return 7; } });
export namespace Meter {
  export var value: number;
  export var guard = 0
  export let omitted: number;
  (guard++, guard++)
  export var head: number, first = base, gap: [number, number], second = first + 3, tail: string;
  export let a: number, b: number, [third] = [second + 1], c: string, d: boolean
  export let left: boolean, right: number
  export function read() { return value; }
}
`);
  for (const [dir, bin] of [['runtime',cli],['oracle',reference]]) {
    if (!bin) continue;
    run(bin, ['--outDir',dir,'meter.mts']);
    const meter = await import(pathToFileURL(join(cwd,dir,'meter.mjs')));
    assert.equal(meter.reads, 0);
    assert.equal(meter.Meter.read(), 7);
    assert.equal(meter.reads, 1);
    assert.equal(meter.Meter.guard, 2);
    assert.equal(meter.Meter.third, 6);
    const js = readFileSync(join(cwd,dir,'meter.mjs'), 'utf8');
    assert.doesNotMatch(js, /\bMeter\.(?:omitted|head|gap|tail|a|b|c|d|left|right)\b/);
  }
  // Only runtime references in this namespace keep the helper import alive.
  // An exported variable is shared by the originating block, later
  // reopenings, and direct assignments through the namespace value.
  put('helper.mts', 'export const offset = 2;');
  put('catalog.mts', `import { offset } from "./helper.mjs";
export namespace Catalog {
  interface Hidden { n: number }
  interface Unused { name: string }
  export interface Record { count: number }
  export const unit = 1;
  export let counter = 0, inc = offset;
  export function read(x: Hidden): Record { counter += x.n; return {count:counter}; }
  export enum Key { A, B = 3 }
  export class Row { count = counter; }
  export namespace Child { export const start = read({n:unit}).count; }
}
export namespace Catalog {
  const hidden = 99;
  export const row = new Row();
  export function next(counter: number) { return read({ n: counter + inc }); }
  export const snapshot = { counter };
}
export namespace Catalog.Child { export const second = start + counter; }
export function build(x: number) { return x + 1; }
export namespace build { export const flag = 4; }
export class Box { static version = 7; }
export namespace Box { export const sum = Box.version + 1; }
export enum Job { Ready = 1 }
export namespace Job { export const next = Job.Ready + 2; }
export namespace Extract {
  export let { a, b: alt, c = 1 } = {a:10, b:"x", c:2};
  export const [first, second] = [1,2], x = first;
  export function increment() { return ++a; }
}
export namespace Collide {
  export let Collide = 2;
  const Collide_1 = 3;
  export const sum = Collide + Collide_1;
}
export namespace Capture {
  export const field = 1;
  export function read(Capture: number) { return field + Capture; }
}
export namespace Outer {
  export let n = 1;
  export namespace Outer { export const k = n + 1; }
}
export namespace Empty { export interface T { s: string; } }
`);
  for (const [dir, bin] of [['runtime',cli],['oracle',reference]]) {
    if (!bin) continue;
    run(bin, ['--outDir',dir,'-d','catalog.mts']);
    const js = readFileSync(join(cwd,dir,'catalog.mjs'), 'utf8');
    assert.doesNotMatch(js, /\bnamespace\b|\bEmpty\b/);
    const types = readFileSync(join(cwd,dir,'catalog.d.mts'), 'utf8');
    assert.match(types, /interface Hidden/);
    assert.doesNotMatch(types, /interface Unused|counter \+=/);
    const {Catalog: api, build, Box, Job, Extract, Collide, Capture, Outer} = await import(pathToFileURL(join(cwd,dir,'catalog.mjs')));
    assert.match(js, /function \(Catalog\)/);
    assert.equal(Collide.sum, 5);
    assert.equal(Capture.read(4), 5);
    assert.equal(Outer.Outer.k, 2);
    assert.equal(api.hidden, undefined);
    assert.equal(api.Key[3], 'B');
    assert.equal(api.Child.start, 1);
    assert.equal(api.Child.second, 2);
    assert.equal(api.row.count, 1);
    assert.deepEqual(api.snapshot, {counter:1});
    api.counter = 7;
    assert.equal(api.next(3).count, 12);
    assert.equal(api.counter, 12);
    assert.equal(build(build.flag), 5);
    assert.equal(Box.sum, 8);
    assert.equal(Job.next, 3);
    assert.equal(Extract.increment(), 11);
    assert.equal(Extract.a, 11);
    assert.equal(Extract.alt, 'x');
    assert.equal(Extract.x, 1);
  }
  for (const file of ['catalog', 'runtime/catalog']) {
    sample(`import {Catalog, build, Box, Job, Empty} from "./${file}.mjs";
const v: Catalog.Record = Catalog.read({n:2});
const row: Catalog.Row = Catalog.row;
const key: Catalog.Key.B = Catalog.Key.B;
const typed: Empty.T = {s:"text"};
const bad: string = Catalog.Child.second;
const call: string = build(build.flag) + Box.sum + Job.next;
type Hidden = Catalog.Hidden;
Catalog.hidden;`, [2322,2322,2694,2339]);
  }
  // A private enum with the same spelling stays local. A receiver renamed
  // to avoid a shadow still updates the shared public object in place.
  put('codes.mts', `export namespace Registry {
  enum Code { Hidden = "hidden" }
  export const local = Code.Hidden;
}
export namespace Registry {
  const Registry = 40;
  export enum Code { Ready = 1 }
  export const count = Registry;
}
const old = Registry.Code;
export namespace Registry {
  export enum Code { Busy = 2, Idle = "idle" }
  export const earlier = Code.Ready;
}
type Key = Registry.Code;
const key: Key = Registry.Code.Busy;
const idle: Registry.Code.Idle = Registry.Code.Idle;
export const same = old === Registry.Code;`);
  for (const [dir, bin] of [['runtime',cli],['oracle',reference]]) {
    if (!bin) continue;
    run(bin, ['--outDir',dir,'codes.mts']);
    const {Registry: api, same} = await import(pathToFileURL(join(cwd,dir,'codes.mjs')));
    assert.equal(same, true);
    assert.deepEqual([api.local, api.count, api.earlier], ['hidden', 40, 1]);
    assert.deepEqual({...api.Code}, {1:'Ready', 2:'Busy', Ready:1, Busy:2, Idle:'idle'});
  }
  sample(`namespace Port { export enum Mode { Idle=1 } }
namespace Port { export enum Mode { Run=2 } }
const typo: Port.Mode = Port.Mode.Missing;
const wrong: Port.Mode.Run = Port.Mode.Idle;`, [2339,2322]);
  sample(`namespace Port { export enum Mode { Idle } }
namespace Port { export enum Mode { Run } }
namespace Bus { const tag=1; export enum Kind { Data=1 } }
namespace Bus { export enum Kind { Data=2 } }`, [2432,2300,2300]);

  sample(`namespace A {
  const hidden = 1;
  type Local = number;
  export const unit = 1;
  export interface Pair { x: number }
  export function read(p: Pair) { return p.x; }
}
namespace A {
  const n: Local = hidden;
  export const invalid: string = read({x:1});
  export const pair: Pair = {x:"x"};
}
A.unit = 2;
A = {};
A.hidden;`, [2304,2304,2322,2322,2540,2631,2339]);
  sample(`namespace Earlier { export const n = 1; }
class Earlier {}
export namespace Mixed { export const left = 1; }
namespace Mixed { export const right = 2; }
namespace Illegal { const local = 1; export {local}; }
function f() { namespace Local { export const x = 1; } }
module Legacy { export const a = 1; }`, [2434,2395,2395,1194,1235,1540]);
  // Scripts share the namespace object, including live writes, even
  // when a function was emitted before the exporting declaration.
  put('source.ts', `namespace Counter {
    export let next = 4;
    export function twice(n: number) { return n * 2; }
    export class Label { value = 5; }
    export namespace Details { export const tag = 3; }
    export namespace Other.Inner { export const label = 5; }
  }`);
  put('reader.ts', `const label = 10; namespace Counter {
    export function advance(Counter: number) {
      const current = { next };
      return twice(current.next) + Counter + next++ + new Label().value;
    }
    export function local(next: number) { return next; }
    namespace Other { export namespace Inner { export function read() { return label; } } }
    export const privateRead = Other.Inner.read;
  }
  namespace Counter.Details { export function read() { return tag + next; } }`);
  for (const [dir, bin] of [['scripts', cli], ['expected-scripts', reference]]) {
    if (!bin) continue;
    for (const files of [['reader.ts', 'source.ts'], ['source.ts', 'reader.ts']]) {
      for (const mode of [[], ['--noCheck']]) {
        run(bin, ['--moduleDetection', 'legacy', '--outDir', dir, ...mode, ...files], [], 'esnext');
        const context = {};
        for (const file of files) {
          const js = readFileSync(join(cwd, dir, file.replace(/\.ts$/, '.js')), 'utf8');
          runInNewContext(js, context);
        }
        const { Counter } = context;
        assert.equal(Counter.advance(2), 19);
        assert.equal(Counter.next, 5);
        assert.equal(Counter.local(7), 7);
        assert.equal(Counter.privateRead(), 10);
        assert.equal(Counter.Details.read(), 8);
      }
    }
  }

  // TS7 diagnoses the legacy spelling but still lowers it in emit-only
  // mode. An ordinary identifier before an operator remains an expression.
  sample('let module = "key"; module in {};', []);
  sample('namespace Scope { const obj = { [this.bar]: 0 }; }', [2331,2683]);
  put('legacy.mts', `export module Legacy { export const n = 1; }
export module Legacy.Child { export const m = n+1; }`);
  check('legacy.mts', [1540,1540,1540]);
  for (const [dir, bin] of [['runtime',cli],['oracle',reference]]) {
    if (!bin) continue;
    run(bin, ['--outDir',dir,'--noCheck','legacy.mts']);
    const { Legacy } = await import(pathToFileURL(join(cwd,dir,'legacy.mjs')));
    assert.equal(Legacy.Child.m, 2);
  }
  console.log('Runtime and ambient namespaces, merged exports, export assignments and Node ESM imports passed');
} finally {
  rmSync(cwd, {force:true, recursive:true});
}
