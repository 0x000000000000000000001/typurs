import assert from 'node:assert/strict';
import { mkdtempSync, rmSync, writeFileSync, readdirSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join, resolve } from 'node:path';
import { fileURLToPath } from 'node:url';
import { check } from '../tools/reference.mjs';

const cli = resolve(process.env.TYPURS || fileURLToPath(new URL('../bin/typurs', import.meta.url)));
const reference = process.argv[2] && resolve(process.argv[2]);
const sources = {
  'provider.ts': 'interface Item { id: number }\nfunction make(id: number): Item { return { id }; }\n',
  'use.ts': 'const line: Item = make(2);',
  'part.ts': 'const id: number = make(3).id;',
  'module.ts': 'export const line = make(1);',
};

function project(files, codes, { roots = Object.keys(files), force = false, emit = false } = {}) {
  const cwd = mkdtempSync(join(tmpdir(), 'typurs-script-'));
  try {
    for (const [file, text] of Object.entries(files)) writeFileSync(join(cwd, file), text);
    const compilerOptions = { strict: true, module: 'esnext', target: 'esnext',
      moduleDetection: force ? 'force' : 'legacy', types: [], skipLibCheck: true };
    writeFileSync(join(cwd, 'tsconfig.json'), JSON.stringify({ compilerOptions, files: roots }));
    const run = (path, dir) => {
      const flags = emit ? ['--outDir', dir] : ['--noEmit'];
      const args = ['--pretty', 'false', ...flags, '--project'];
      const result = check({ path, args }, cwd, 'tsconfig.json').result;
      if (emit) assert.deepEqual(readdirSync(join(cwd, dir)).sort(),
        Object.keys(files).map(file => file.replace(/\.ts$/, '.js')).sort());
      return result;
    };
    const actual = run(cli, 'out');
    if (reference) assert.deepEqual(actual, run(reference, 'expected'), JSON.stringify(files));
    assert.deepEqual(actual.diagnostics.map(d => Number(d.split(' TS')[1])).sort(), codes.toSorted(), JSON.stringify(files));
    assert.equal(actual.status, codes.length ? 2 : 0);
  } finally {
    rmSync(cwd, { force: true, recursive: true });
  }
}

// Some imports have already finished by the time the first declaration
// appears. Then a deferred consumer becomes an import itself, before
// another file contributes new globals and ambient module reopenings.
const rebind = {
  'source.ts': 'import { primary } from "theme"; export const first = primary;',
  'names.d.ts': 'declare module "theme" { export const primary: "blue" }',
  'adapter.ts': 'import { first } from "./source"; export const mixed = { first, second: fallback };',
  'consumer.ts': 'import { mixed } from "./adapter"; export const use: "blue" = mixed.first;',
  'palette.d.ts': 'declare const fallback: 42; declare module "theme" { export const accent: true }',
  'extra.d.ts': 'declare module "theme" { export const background: "green" }',
  'end.ts': 'import { mixed } from "./adapter"; import { accent, background } from "theme";\n' +
    'const tone: 42 = mixed.second; const flag: true = accent; const color: "green" = background;',
};
const late = Object.keys(rebind);
for (const roots of [late, late.toReversed(), [late[3], late[1], late[6], late[5], late[4]]]) {
  project(rebind, [], { roots });
  project({ ...rebind,
    'end.ts': rebind['end.ts'].replace('tone: 42', 'tone: 43').replace('flag: true', 'flag: false'),
    'consumer.ts': rebind['consumer.ts'].replace('use: "blue"', 'use: "red"'),
  }, [2322, 2322, 2322], { roots });
}

// A global namespace may gain an overload or a member after several
// ordinary modules have already consumed the first fragment.
const fragments = {
  'base.ts': 'declare namespace Commands { function run(x: number): number }',
  'before.ts': 'export const one: number = Commands.run(1);',
  'local.ts': 'const Commands = { run: true }; export const local: boolean = Commands.run;',
  'extend.ts': 'declare namespace Commands { function run(s: string): string; const active: boolean }',
  'after.ts': 'export const text: string = Commands.run("ok"); export const enabled: boolean = Commands.active;',
};
for (const roots of [Object.keys(fragments), Object.keys(fragments).reverse()]) {
  project(fragments, [], { roots });
  project({ ...fragments, 'after.ts': 'export const bad: string = Commands.run(2);' }, [2322], { roots });
}

project(sources, []);
project(sources, [], { roots: Object.keys(sources).reverse() });
project({ 'a.ts': 'function f(id: number) {}', 'b.ts': 'f(false);' }, [2345]);
project({ 'a.ts': 'function f(id: number) {}', 'b.ts': 'f(1);' }, [2304], { force: true });
const both = { 'a.ts': 'const item = 1;', 'b.ts': 'const item = 1;' };
project(both, [2451, 2451]);
project(both, [], { force: true });
project({ 'a.ts': 'let id = 1;', 'b.ts': 'var id = "s";' }, [2451, 2451]);
project({ 'a.ts': 'var n = 1;', 'b.ts': 'var n = 2;' }, []);
project({ 'z.ts': 'var n = 1;', 'b.ts': 'var n = false;', 'a.ts': 'var n = "wrong";' }, [2403, 2403]);
project({ 'a.ts': 'var a = 1; let b = 2; const c = 3;', 'b.ts': 'a = 3; b = "text"; c = 4;' }, [2322, 2588]);
project({ 'a.ts': 'interface Pair { x: number }',
  'b.ts': 'interface Pair { y: number } const p: Pair = { y: 1 };' }, [2741]);

// Both namespaces start at token 1. Their private type names stay distinct.
project({ 'a.ts': 'namespace Parts { export interface Wheel {} }',
  'b.ts': 'namespace Parts { ; } namespace Garage { export function get(): Parts.Wheel {return null;} }' }, [2322]);
project({ 'a.ts': 'declare namespace Parts { export interface Wheel {} }',
  'b.ts': 'declare namespace Parts { export interface Frame {} } export type T = Parts.Wheel;' }, [2694]);

// Only public declarations cross the lexical boundary of a reopening.
// Run the consumer both before and after the contributing scripts.
function reopen(first, second, consumer, codes) {
  const files = { 'first.ts': first, 'second.ts': second, 'consumer.ts': consumer };
  project(files, codes);
  project(files, codes, { roots: Object.keys(files).reverse() });
}
const catalog = 'namespace Shop.Catalog { export class Book { pages = 3 } export const size = 1; }';
const shelf = 'namespace Shop.Catalog { export function open() { return new Book(); } }';
reopen(catalog, shelf, 'import C = Shop.Catalog; const pages: number = C.open().pages + C.size;', []);
reopen(catalog, shelf, 'import C = Shop.Catalog; const pages: string = C.open().pages; const n: string = C.size;', [2322, 2322]);
reopen('namespace People { export interface User { id: number } }',
  'namespace People { export interface User { name: string } export const get = (u: User) => u.id; }',
  'declare const user: People.User; const result: string = People.get(user);', [2322]);
reopen('namespace Index { const secret = 1; export const tag = 1; }',
  'namespace Index { const tag = "s"; export const local = tag; export const hidden = secret; }',
  'const label: string = Index.local; const tag: number = Index.tag; Index.secret;', [2304, 2339]);
reopen('namespace Data { export const id = 1 }', 'namespace Data { export const total = id }',
  'namespace Data { export const own = 1 } export const x = Data.id;', [2339]);
reopen('function decode(n: number) { return n; }', 'declare namespace decode { const tag: string; }',
  'const n: number = decode.tag; const label: string = decode(1);', [2322, 2322]);

reopen('class Box { static capacity = 1; }', 'namespace Box { export const current = capacity; }',
  'const n: number = Box.capacity;', [2433, 2304]);
reopen('namespace Outer.Inner { export interface Row { page: number } }',
  'namespace Outer.Inner { export type Entry = Row }',
  'declare const e: Outer.Inner.Entry; const page: string = e.page;', [2322]);

// An inferred export may cross several blocks before its type is known.
const pipeline = {
  'source.ts': 'namespace Steps { export const start = 2; export function seed() { return 3; } }',
  'middle.ts': 'namespace Steps { export const middle = start; export function read() { return seed(); } }',
  'end.ts': 'namespace Steps { export const end = middle; export function finish() { return read(); } }',
  'use.ts': 'const a: string = Steps.end; const b: string = Steps.finish();',
};
for (const roots of [Object.keys(pipeline), Object.keys(pipeline).reverse(), ['end.ts', 'use.ts', 'middle.ts', 'source.ts']]) {
  project(pipeline, [2322, 2322], { roots });
  project({ ...pipeline, 'use.ts': 'const a: number = Steps.end; const b: number = Steps.finish();' }, [], { roots });
}

// Calls use every global signature. A local declaration of the same
// name in an external module still hides the entire global function.
const numeric = 'declare function read(n: number): number;';
const textual = 'declare function read(s: string): string;';
const validCalls = 'const width: number = read(2); const word: string = read("x");';
const badCalls = 'const width: string = read(2); const word: number = read("x"); read(false);';
const overloadExtension = 'export {}; declare global { function read(s: string): string; }';
reopen(numeric, textual, validCalls, []);
reopen(numeric, textual, badCalls, [2322, 2322, 2769]);
reopen(numeric + validCalls, textual, '', []);
reopen(numeric, overloadExtension + validCalls, '', []);
reopen(numeric, 'export {}; ' + textual + ' read(2);', 'read("x");', [2345, 2345]);
reopen('declare namespace Reader { function parse(n: number): number; }',
  'declare namespace Reader { function parse(s: string): string; }',
  'const n: number = Reader.parse(1); Reader.parse(false);', [2769]);
const declarationFiles = { 'z.d.ts': numeric, 'a.d.ts': overloadExtension, 'use.ts': badCalls };
const precedence = { 'z.ts': numeric, 'a.ts': 'declare function read(n: number): string;',
  'use.ts': 'const width: number = read(1); const word: string = read(1);' };
for (const files of [declarationFiles, precedence]) {
  const codes = files === precedence ? [2322] : [2322, 2322, 2769];
  project(files, codes);
  project(files, codes, { roots: Object.keys(files).reverse() });
}
reopen('declare global { const missing: number; }', '', 'missing;', [2304, 2669]);
reopen('declare let { size: total }: { size: number }; interface Reader { id: string }',
  'export { total, Reader };', 'const count: string = total;', [2322, 2661, 2661]);
reopen('export {}; declare global { let [count, text]: [number, string]; }',
  '', 'const n: string = count; const s: number = text;', [2322, 2322]);
project({ 'a.ts': 'declare let { value }: { other: number };' }, [2339]);
project({ 'a.ts': 'declare const [x]: number[];', 'b.ts': 'x = 2;' }, [2588]);

// Emitted namespaces must share a file with their class or function.
// A namespace erased by type checking does not need a runtime binding.
for (const primary of ['class Widget {}', 'function Widget() {}']) {
  const split = { 'one.ts': primary, 'two.ts': 'namespace Widget { export const id = 1; }' };
  project(split, [2433]);
  project(split, [2433], { roots: ['two.ts', 'one.ts'] });
  project(split, [], { force: true });
  project({ 'one.ts': primary, 'two.ts': 'namespace Widget { export interface Options {} }' }, []);
  project({ 'one.ts': primary, 'two.ts': 'declare namespace Widget { const id: number; }' }, []);
}
project({ 'a.ts': 'namespace UI { export class Button {} }',
  'b.ts': 'namespace UI { export namespace Button { export let count = 0; } }' }, [2433]);
project({ 'a.ts': 'namespace UI { class Button {} }',
  'b.ts': 'namespace UI { export namespace Button { export let count = 0; } }' }, []);
project({ 'a.d.ts': 'declare class Box {}',
  'b.ts': 'declare namespace Box { namespace prototype { function render(): void; } }' }, [2300]);
project({ 'a.d.ts': 'declare class Box {}',
  'b.ts': 'declare namespace Box { interface prototype {} }' }, []);
project({ 'a.ts': 'class Box { static slot = 0; }',
  'b.ts': 'namespace Box { export var slot = 1; }' }, [2300, 2433, 2300]);
project({ 'a.ts': 'class Box { slot = 0; }',
  'b.ts': 'namespace Box { export var slot = 1; }' }, [2433]);
const typeMerge = { 'a.ts': 'interface Key {} namespace Key {}', 'b.ts': 'type Key = number;' };
project(typeMerge, [2649]);
project(typeMerge, [2300, 2300, 2300], { roots: ['b.ts', 'a.ts'] });
project({ 'a.ts': 'interface Key {} namespace Key {}', 'b.ts': 'interface Key { id: string }' }, []);
project({ 'a.ts': 'namespace Key {}', 'b.ts': 'type Key = number;' }, []);

project({ 'a.ts': 'namespace Parts { export const id = 1; }',
  'b.ts': 'namespace Parts { export const id = 2; }' }, [2451, 2451]);
project({ 'a.ts': 'namespace Parts { const id = 1; }',
  'b.ts': 'namespace Parts { export const id = 2; }' }, []);
project({ 'a.ts': 'namespace Parts { export const id = 1; }', 'b.ts': 'var Parts = 1;' }, [2300, 2300]);
project({ 'a.ts': 'class Shape {}', 'b.ts': 'function Shape() {}' }, [2813, 2814]);
project({ 'a.ts': 'declare class Shape {}', 'b.ts': 'function Shape() {}' }, []);

// An augmentation shares the target's exported bindings, even when the
// spellings differ. Rechecking an earlier target must not duplicate errors.
const library = 'export const limit = 2;';
const block = 'declare module "./library" { export const limit = 3; }';
const extension = 'export {}; ' + block;
const alias = 'declare module "./library.js" { const limit: number; }';
const additions = { 'library.ts': library, 'augment.ts': extension + alias };
project(additions, [2451, 2451, 2451]);
project(additions, [2451, 2451, 2451], { roots: ['augment.ts', 'library.ts'] });
project({ 'library.ts': 'export {};', 'one.ts': extension, 'two.ts': 'export {}; ' + alias }, [2451, 2451]);
project({ 'library.ts': library, 'augment.ts': extension + block }, [2451, 2451, 2451]);

// Looking up an augmentation is not a dependency edge.
project(additions, [2664, 2664], { roots: ['augment.ts'] });
project({ 'library.ts': library, 'augment.ts': extension + block },
  [2664, 2451, 2451], { roots: ['augment.ts'] });
project({ 'library.ts': library, 'augment.ts': 'import "./library"; ' + extension },
  [2451, 2451], { roots: ['augment.ts'] });
project({ 'library.ts': 'const local = 1;', 'augment.ts': extension }, [2306]);

project({ 'library.ts': 'const limit = 1; export {};', 'augment.ts': extension }, []);
project({ 'library.ts': 'const local = 1; export {local as limit};', 'augment.ts': extension }, [2451, 2451]);
project({ 'library.ts': 'const limit = 1; export {limit as local};', 'augment.ts': extension }, []);
project({ 'library.ts': 'export interface limit {}', 'augment.ts': extension }, []);
project({ 'library.d.ts': 'export declare const limit: number;', 'augment.ts': extension }, [2451]);
project({ 'library.ts': library, 'augment.ts': extension.replace('limit', 'other') }, []);

// Global aliases and interfaces must be available to transitive imports
// regardless of where their files appear in a project's root list.
const linked = {
  'app.ts': 'import { data } from "./nested"; export const row: string = data.key;',
  'nested.ts': 'export const data: Details = { key: "x" };',
  'env.ts': 'interface Details { key: string }',
};
const merged = {
  'app.ts': 'export const point: Point = { x: 1, y: "x" };',
  'first.ts': 'interface Point { x: number }',
  'second.ts': 'interface Point { y: string }',
};
for (const reverse of [false, true]) {
  const order = files => reverse ? Object.keys(files).reverse() : Object.keys(files);
  project(linked, [], { roots: order(linked), emit: true });
  project({ ...linked, 'env.ts': 'type Details = { key: number }' }, [2322, 2322], { roots: order(linked) });
  project(merged, [], { roots: order(merged) });
  project({ ...merged, 'second.ts': 'interface Point { y: boolean }' }, [2322], { roots: order(merged) });
  const calls = {
    'use.ts': 'export const result: number = get();',
    'fn.ts': 'function get(): Id { return 1 }',
    'id.ts': 'type Id = string;',
  };
  project(calls, [2322, 2322], { roots: order(calls) });
}

// Merge extensions into the defining module. The inherited type
// parameters and recursive references stay bound to the same interface.
const box = {
  'box.ts': 'export interface Box<T> { value: T }',
  'extras.ts': 'import "./box"; declare module "./box.js" { interface Box<T> { read(): T; chain(): Box<T>; } }',
  'use.ts': 'import {Box as Container} from "./box"; declare const b: Container<number>;'
};
const consume = (files, body) => ({ ...files, 'use.ts': files['use.ts'] + body });
project(consume(box, 'const n: number = b.chain().value; const m: number = b.read();'), []);
project(consume(box, 'const n: string = b.chain().value; const m: string = b.read(); b.missing();'),
  [2322, 2322, 2339], { roots: ['use.ts', 'extras.ts', 'box.ts'] });
project(consume(box, 'const b2: Container<number> = {value: 1};'), [2739]);
project({ ...box, 'other.ts': 'export interface Box<T> { value: T }',
  'use.ts': 'import {Box} from "./other"; declare const b: Box<number>; b.read();' }, [2339]);
project({ ...box, 'extras.ts': 'import "./box"; declare module "./box" { interface Box<T> { value: string; } }' }, [2717]);

const widget = {
  'widget.ts': 'export class Widget { id = 1; }',
  'info.ts': 'export interface Info { title: string }',
  'plugin.ts': 'import {Info} from "./info"; import "./widget"; declare module "./widget" { interface Widget { info(): Info; } }',
  'use.ts': 'import {Widget} from "./widget"; const w = new Widget();'
};
project(consume(widget, 'const title: string = w.info().title; const id: number = w.id;'), []);
project(consume(widget, 'const title: number = w.info().title; w.info().missing();'), [2322, 2339]);
project(consume(widget, 'Widget.prototype.info = () => ({ title: "title" });'), []);
project(consume(widget, 'Widget.prototype.info = function () { return 1; };'), [2322]);
project(consume(widget, 'Widget.info(); Widget.prototype.unknown();'), [2339, 2339]);

const localInfo = {
  ...widget,
  'plugin.ts': 'import "./widget"; namespace Data { export interface Payload { code: number } } ' +
    'import Local = Data.Payload; declare module "./widget" { interface Widget { lookup(): Local; } }'
};
project(consume(localInfo, 'const code: number = w.lookup().code;'), []);
project(consume(localInfo, 'const code: string = w.lookup().code;'), [2322]);
const lexical = {
  ...widget,
  'plugin.ts': 'import "./widget"; interface Local { code: number } ' +
    'declare module "./widget" { interface Widget { lookup(): Local; } }'
};
project(consume(lexical, 'const code: string = w.lookup().code;'), [2322]);
const statics = {
  ...widget,
  'plugin.ts': 'import "./widget"; declare module "./widget" { namespace Widget { let version: string; } }'
};
project(consume(statics, 'const status: string = Widget.version;'), []);
project(consume(statics, 'const status: number = Widget.version; w.version;'), [2322, 2339]);
const libraryExtension = {
  'package.d.ts': 'declare module "shapes" { export class Circle { radius: number; } }',
  'extras.ts': 'import "shapes"; declare module "shapes" { interface Circle { area(): number; } }',
  'use.ts': 'import {Circle} from "shapes"; const c = new Circle();'
};
project(consume(libraryExtension, 'const area: number = c.area();'), []);
project(consume(libraryExtension, 'const area: string = c.area(); c.width;'), [2322, 2339]);

// A recheck must visit the referenced file even when it is absent from files.
const ref = '/// <reference path="value.ts"/>\nconst total: number = value;';
project({ 'value.ts': 'const value = 2;', 'root.ts': ref }, [], { roots: ['root.ts'], emit: true });
project({ 'value.ts': 'const value: number = "broken";', 'root.ts': ref }, [2322], { roots: ['root.ts'] });
console.log('Script globals, cross-file diagnostics, namespace isolation and referenced outputs passed');
