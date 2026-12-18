import assert from 'node:assert/strict';
import { spawnSync } from 'node:child_process';
import { readFileSync, mkdirSync, mkdtempSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { dirname, join, resolve } from 'node:path';
import { fileURLToPath } from 'node:url';
import { check } from '../tools/reference.mjs';

const cli = resolve(process.env.TYPURS || fileURLToPath(new URL('../bin/typurs', import.meta.url)));
const reference = process.argv[2] && resolve(process.argv[2]);
const cwd = mkdtempSync(join(tmpdir(), 'typurs-directives-'));
function put(name, source) {
  const file = join(cwd, name);
  mkdirSync(dirname(file), {recursive: true});
  writeFileSync(file, source);
}
function verify(files, codes = [], flags = []) {
  const args = ['--noEmit', '--pretty', 'false', '--strict', '--module', 'nodenext',
    '--target', 'esnext', ...flags, ...files.slice(0, -1)];
  const run = path => check({path, args}, cwd, files.at(-1)).result;
  const actual = run(cli);
  if (reference) assert.deepEqual(actual, run(reference), files.join(', '));
  assert.equal(actual.status, codes.length ? 2 : 0, JSON.stringify(actual));
  assert.deepEqual(actual.diagnostics.map(d => Number(d.split(' TS')[1])).sort(), codes.toSorted(), JSON.stringify(actual));
}

try {
  // Each reopening chooses its own implicit exports. A class exported
  // from a sibling block remains available through an assignment alias
  // and a derived class, including after a method returning this.
  const explicit = 'namespace Client { export { Client }; class Private {} }';
  const implicit = 'namespace Client { class Sender { finish(): number } }';
  const transport = parts => put('transport.d.ts', `declare module "transport" {
    class Client {}
    ${parts.join('\n')}
  export = Client;
}
declare module "bus" {
  import Transport = require("transport");
  export = Transport;
}
declare module "network" {
  import * as bus from "bus";
  class Socket extends bus.Sender { write(value: string): void }
}`);
  const methods = `import * as net from "network";
import * as bus from "bus";
interface Handler extends net.Socket { status(code: number): this }
declare const res: Handler;
const a: number = res.status(200).finish();
const b: number = res.finish();
declare const sink: bus.Sender;
const c: number = sink.finish();`;
  for (const parts of [[explicit, implicit], [implicit, explicit]]) {
    transport(parts);
    put('methods.ts', methods);
    verify(['transport.d.ts', 'methods.ts'], [], ['--skipLibCheck']);
    put('methods.ts', methods + `
declare const hidden: bus.Private;
const fail: string = res.status(404).finish();
res.status(500).invalid();`);
    verify(['transport.d.ts', 'methods.ts'], [2694, 2322, 2339], ['--skipLibCheck']);
  }

  put("node_modules/@types/runner/package.json", JSON.stringify({types: "./index.d.ts"}));
  put("packages/runner/package.json", JSON.stringify({types: "./index.d.ts"}));
  put('node_modules/@types/runner/index.d.ts', `/// <reference path="metadata.d.ts" />
declare module "engine" {
  export interface Task { id: string }
  function launch(count: number): Task;
}
declare module "runtime:engine" { export * from "engine"; }
`);
  put('node_modules/@types/runner/metadata.d.ts', 'declare const runtime: { id: number };');
  const source = `import {launch, type Task} from "runtime:engine";
const info: number = runtime.id;
const result: Task = launch(10);
const id: string = result.id;
`;
  put('main.mts', '/* header */\r\n/// <reference types="runner" />\r\n' + source);
  verify(['main.mts']);
  put('wrong.mts', "/// <reference types='runner' />\n" + source + `
launch(false);
const bad: Task = {id: 42};
const name: boolean = runtime.id;`);
  verify(['wrong.mts'], [2345, 2322, 2322]);
  put('consumer.mts', source);
  verify(['consumer.mts'], [], ['--types', 'runner']);
  put('base/config.json', JSON.stringify({compilerOptions: {types: ['runner'], typeRoots: ['../packages']}}));
  put('packages/runner/index.d.ts', '/// <reference path="../../node_modules/@types/runner/index.d.ts" />');
  put('project.json', JSON.stringify({extends: './base/config.json', files: ['consumer.mts']}));
  verify(['--project','project.json']);
  put('isolated.mts', `/*
/// <reference types="runner"/>
*/
const info = runtime.id;
/// <reference types="runner" />
`);
  put('isolated.json', JSON.stringify({extends:'./project.json', compilerOptions: { types: [] }, files:['isolated.mts']}));
  verify(['--project','isolated.json'], [2304]);
  put('missing.mts', `/// <reference types="missing-runtime" />
/// <reference path="missing.d.ts" />
/// <reference path="missing.mts" />
const bad: number = "wrong";`);
  verify(['missing.mts'], [2688, 6053, 1006, 2322]);
  put('first.d.ts', '/// <reference path="second.d.ts" />\ndeclare const start: number;');
  put('second.d.ts', '/// <reference path="first.d.ts" />\ndeclare const finish: number;');
  put('cycle.mts', '/// <reference path="first.d.ts" />\nconst sum: number = start + finish;');
  verify(['cycle.mts']);

  // A bodyless declaration permits arbitrary runtime bindings. It has
  // no named types, and export * cannot enumerate its unknown members.
  put('shorthand.d.ts', `declare module "legacy"
declare module "*.raw";
declare module "legacy";`);
  put('reexport.mts', `export { build as make, type Entry } from "legacy";
export * as raw from "./input.raw";
export * from "legacy";`);
  put('shorthand-use.mts', `import legacy, { build, type Entry } from "legacy";
import * as raw from "./input.raw";
import { make, raw as file } from "./reexport.mjs";
const value: typeof build = legacy(raw);
make(file.open());
const n: number = raw.convert(value);
type Read = typeof import("legacy");`);
  put('shorthand-errors.mts', `import type { Entry } from "legacy";
import { build, make } from "./reexport.mjs";
let x: Entry;
let y: make.Unknown;
type Missing = import("legacy").Unknown;
Entry();`);
  for (const files of [['shorthand.d.ts', 'shorthand-use.mts'], ['shorthand-use.mts', 'shorthand.d.ts']]) {
    verify(files);
    verify(files.map(s => s.replace('shorthand-use', 'shorthand-errors')), [2305, 2709, 2694, 2694, 1361]);
  }

  // The first ambient declaration determines whether the merged
  // module is untyped. A real block, including {}, has a finite surface.
  put('loose.d.ts', 'declare module "mode";');
  put('checked.d.ts', 'declare module "mode" { export const id: number; }');
  put('mode.mts', 'import { id, missing } from "mode"; const s: string = id; missing();');
  verify(['loose.d.ts', 'checked.d.ts', 'mode.mts']);
  verify(['mode.mts', 'checked.d.ts', 'loose.d.ts'], [2305, 2322]);

  put('paths.d.ts', `declare module "*.view";
declare module "app/*.view" { export interface Data { id: number } }
declare module "app/theme.view" { export const title: string; }`);
  put('paths.mts', `import unknown from "any.view";
import { title } from "app/theme.view";
import { id, type Data } from "app/a.view";
import { id as hidden } from "app/b.view";
declare module "app/a.view" { const id: number; interface Data { tag: string } }
declare const data: Data;
const valid: number = data.id + id;
const text: string = data.tag + title;
unknown();`);
  verify(['paths.d.ts', 'paths.mts'], [2305]);
  verify(['paths.mts', 'paths.d.ts'], [2305]);
  put('bad-pattern.d.ts', 'declare module "bad**name";');
  verify(['bad-pattern.d.ts'], [5061]);

  // The consumer may precede the fragment that publishes its binding.
  put('first-part.d.ts', 'declare module "pieces" { export const left: number; }');
  put('last-part.d.ts', 'declare module "pieces" { export const right: number; }');
  put('between.mts', 'import { left, right } from "pieces"; const n: number = left + right;');
  verify(['first-part.d.ts', 'between.mts', 'last-part.d.ts']);
  verify(['last-part.d.ts', 'between.mts', 'first-part.d.ts']);

  put('stubs.ts', 'declare module "events-legacy"\ndeclare module "*.data";');
  const stubs = spawnSync(cli, ['--module', 'esnext', '--moduleDetection', 'legacy', '-d',
    '--outDir', 'published', 'stubs.ts'], { cwd, encoding: 'utf8' });
  assert.equal(stubs.status, 0, stubs.stderr + stubs.stdout);
  assert.doesNotMatch(readFileSync(join(cwd, 'published/stubs.js'), 'utf8'), /declare module/);
  put('stub-user.mts', 'import send from "events-legacy"; import { tag } from "./a.data"; send(tag);');
  verify(['published/stubs.d.ts', 'stub-user.mts']);

  put('models.d.ts', `declare module "model" { interface Point { x: number } }
declare module "chart" {
  import { Point } from "model";
  function draw(point: Point): string;
}
declare module "*.label" { export const title: string; }
`);
  put('imports.mts', `import {draw} from "chart";
import {title} from "./chart.label";
const text: string = draw({x: 2}) + title;
draw({x: false});
const secret: Point = { x: 2 };`);
  for (const files of [['models.d.ts','imports.mts'],['imports.mts','models.d.ts']]) verify(files, [2322, 2304]);

  // Both the type and the value query must survive a private namespace
  // import across ambient modules, in either root order.
  put('unit.d.ts', `declare module "unit" {
  export namespace Rates { type Unit = number; const base: number; }
}
declare module "bridge" {
  import * as U from "unit";
  export type Cost = U.Rates.Unit;
  export type Base = typeof U.Rates.base;
}`);
  put('cost.mts', `import type {Cost, Base} from "bridge";
const ok: Cost = 1;
const wrong: Cost = "x";
const bad: Base = "x";`);
  for (const files of [['unit.d.ts','cost.mts'],['cost.mts','unit.d.ts']]) verify(files, [2322, 2322]);

  // Private declarations in an importing ambient module cannot change
  // which global interface the original generic refers to.
  put('global.d.ts', 'interface Entry { data: number; }');
  put('types.d.ts', `declare module "origin" {
  export type Holder<T> = { child: Entry, tag:T }
}
declare module "reader" {
  import { Holder } from "origin";
  type Entry = { data: string; }
  export type Result = Holder<boolean>;
}`);
  put('reader.mts', `import type { Result } from "reader";
declare const actual: Result;
const result: number = actual.child.data;
const mismatch: string = actual.child.data;
const valid: boolean = actual.tag;`);
  verify(['global.d.ts', 'types.d.ts', 'reader.mts'], [2322]);

  // An augmented library interface does not hide the global constructor.
  put('augment.d.ts', 'interface String { version: string; }');
  put('builtins.mts', 'const text: string = String(12);');
  verify(['augment.d.ts', 'builtins.mts']);

  // An imported type can shadow the interface name without changing
  // the global constructor or its standard call signatures.
  put('symbols.d.ts', 'export {}; declare global { interface SymbolConstructor { readonly token: symbol } }');
  put('local.d.mts', 'export interface SymbolConstructor { privateKey: string }');
  put('symbols.mts', `import type { SymbolConstructor } from "./local.mjs";
declare const other: SymbolConstructor;
const tag: symbol = Symbol.token;
const known: symbol = Symbol.for("key");
other.token;
Symbol.privateKey;
Symbol.for(false);`);
  verify(['symbols.d.ts', 'symbols.mts'], [2339, 2339, 2345], ['--skipLibCheck']);
  put('object-extensions.d.ts', 'export {}; declare global { interface ObjectConstructor { count: number } }');
  put('objects.mts', 'const count: string = Object.count; Object.keys({});');
  verify(['object-extensions.d.ts', 'objects.mts'], [2322]);

  // A reopened namespace still contributes all of its members once the
  // intermediate lexical lookup tables have been discarded.
  put('data.d.mts', `declare namespace Hidden { type Unit = number; }
export declare namespace Root.Inner {
  interface Box<T> { value: T }
  const enabled: boolean;
}
export declare namespace Root.Inner {
  interface Box<T> { extra: T }
}
export declare namespace Root.Inner.Further {
  type Label = Box<string>;
  type Count = Hidden.Unit;
}`);
  put('use.mts', `import {Root} from "./data.mjs";
declare const b: Root.Inner.Box<number>;
declare const named: Root.Inner.Further.Label;
const bad:string = b.value;
const bad2:boolean = b.extra;
const bad3:number = named.extra;
const bad4:Root.Inner.Further.Count = "x";
const active: boolean = Root.Inner.enabled;`);
  for (const flags of [[], ['--skipLibCheck']]) verify(['use.mts'], [2322,2322,2322,2322], flags);

  // Emission must use bindings from the final environment and edits from
  // the original parse, even when the global declaration is a later root.
  put('late.d.ts', 'interface Label { value: string }');
  put('label.mts', 'const item: Label = {value: "ok"}; export const output = item.value;');
  const snapshots = [];
  for (const files of [['late.d.ts','label.mts'],['label.mts','late.d.ts']]) {
    verify(files, [], ['--skipLibCheck']);
    const dir = 'emit' + snapshots.length;
    const run = spawnSync(cli, ['--module', 'nodenext', '--sourceMap', '--declaration',
      '--skipLibCheck', '--outDir', dir, ...files], {cwd, encoding: 'utf8'});
    assert.equal(run.status, 0, run.stderr + run.stdout);
    const read = ext => readFileSync(join(cwd, dir, 'label.' + ext), 'utf8');
    assert.match(read('d.mts'), /output: string/);
    assert.doesNotMatch(read('mjs'), /Label/);
    snapshots.push(['d.mts','mjs','mjs.map'].map(read));
  }
  assert.deepEqual(...snapshots);
  // Type declarations reopened by a different file have to retain their
  // original generic parameters, including under skipLibCheck.
  put('base.d.ts', `declare namespace Env {
  interface Parent { platform: string }
  interface Dict<T> { [name: string]: T | undefined }
}
declare var env: Env.Runtime;`);
  put('extra.d.ts', `declare module "runtime" {
  global {
    namespace Env {
      interface Variables extends Dict<string> {}
      interface Runtime extends Parent { variables: Variables }
    }
  }
}`);
  put('env.mts', `const value: string | undefined = env.variables.KEY;
const bad: number = env.variables.KEY;
const host: boolean = env.platform;`);
  for (const files of [['base.d.ts','extra.d.ts','env.mts'],['env.mts','extra.d.ts','base.d.ts']])
    verify(files, [2322,2322], ['--skipLibCheck']);

  // Declaration merging extends the standard APIs. A reference local to
  // an augmentation must resolve to the final, merged interface too.
  put('custom.d.ts', `export {};
interface Base {year: number}
declare global {
  function request(): Promise<Response>;
  interface Response extends Base { custom: string }
  const reply: Response;
  interface Array<T> { nextItem(): T; }
  interface Detail { x: number }
}`);
  put('detail.d.ts', 'interface Detail { y: boolean }');
  put('merged.mts', `declare const direct: Response, items: Array<string>, detail: Detail;
const response = await request();
const custom: boolean = response.custom;
const status: string = response.status;
const code: string = direct.status;
const message: string = reply.status;
const date: string = response.year;
const values = items.map(s => s.length);
const element: string = items.nextItem();
const invalid: number = items.nextItem();
const yes: boolean = detail.y;
const x: number = detail.x;`);
  for (const files of [['detail.d.ts','custom.d.ts','merged.mts'], ['merged.mts','custom.d.ts','detail.d.ts']])
    verify(files, Array(6).fill(2322), ['--skipLibCheck']);
  // The host chooses the web branch of this conditional. RequestInit
  // should include both the built-in fields and the module augmentation.
  put('condition.d.ts', `export {};
interface Local { agent: string }
type Init = typeof globalThis extends { onmessage: any } ? {} : Local;
declare global {
  function request(settings?: RequestInit): Promise<Response>;
  interface RequestInit extends Init { counter?: number }
}`);
  put('global.mts', `const yes: typeof globalThis extends {onmessage: unknown} ? true : false = true;
const res = await request({ method: "POST", redirect: "follow", counter: 1 });
const fail = await request({ redirect: "bad" });
const key: number = globalThis.Math.PI;
const prefix: string = globalThis.parseInt("10", 10);`);
  verify(['global.mts','condition.d.ts'], [2322,2322], ['--skipLibCheck']);

  put('bad.d.ts', 'declare module "./missing" { function run(): void }');
  verify(['bad.d.ts'], [2436]);

  const parts = Array.from({length: 12}, (_, i) => {
    const file = 'part' + i + '.d.ts';
    put(file, 'interface Hidden { tag: ' + i + ' }\nexport {};\ndeclare global { interface Slot' + i + ' { item: Hidden } }');
    return file;
  });
  put('use.mts', 'const one: Slot1 = {item: {tag: 1}}; const mix: Slot11 = one;');
  verify(['use.mts', ...parts], [2322]);
  // Nested ambient classes read the same imported type table, but their
  // lexical values, local aliases and typeof queries are independent.
  put('base.d.mts', `export declare class Box<T> { value: T; static serial: number; }
export declare const sample: { id: string };
export type Row = { id: string };`);
  put('spaces.d.mts', `import { Box, sample, type Row } from "./base.mjs";
export declare namespace Both {
  namespace First {
    class A extends Box<Row> { fromQuery: typeof sample; }
    namespace Nested { class C extends A {} }
  }
  namespace Second {
    type Row = { id: number };
    const sample: Row;
    class B extends Box<Row> { fromQuery: typeof sample; }
  }
}`);
  const reads = `import { Both } from "./spaces.mjs";
declare const a: Both.First.A;
declare const b: Both.Second.B;
declare const c: Both.First.Nested.C;
const i: string = a.value.id;
const j: number = b.value.id;
const k: string = c.value.id;
const x: string = a.fromQuery.id;
const y: number = b.fromQuery.id;
const z: number = Both.Second.B.serial;
`;
  for (const flags of [[], ['--skipLibCheck']]) {
    put('use.mts', reads);
    verify(['use.mts'], [], flags);
    put('use.mts', reads + 'const l: string = b.value.id; const m: number = a.fromQuery.id;');
    verify(['use.mts'], [2322, 2322], flags);
  }

  // Exercise both linear and indexed membership. Declared overrides
  // win without collapsing overloads, private identifiers or symbol keys.
  for (const width of [3, 19, 129]) {
    const fields = prefix => Array.from({ length: width }, (_, i) =>
      `${prefix}${i}: number;`).join('\n');
    put('wide.d.ts', `declare const token: unique symbol;
declare class Origin {
  ${fields('a')}
  ${fields('static p')}
  readonly kind: 'yes' | 'no';
  read(v: number): number;
  read(v: string): string;
  [token]: number;
  #id;
}
declare class Child extends Origin {
  ${fields('b')}
  ${fields('static q')}
  readonly kind: 'yes';
  [token]: 42;
  #id;
}
interface Child { ${fields('m')} }
interface First {
  ${fields('c')}
  readonly mode: 'direct' | 'indirect';
}
interface Second extends First {
  ${fields('d')}
  readonly mode: 'direct';
}
interface Second { ${fields('e')} }
declare const child: Child;
declare const second: Second;`);
    const last = width - 1;
    const source = `const total: number = child.a${last} + child.b${last} + child.m${last}
  + Child.p${last} + Child.q${last} + second.c${last} + second.d${last} + second.e${last};
const narrow: 'yes' = child.kind;
const exact: 42 = child[token];
const direct: 'direct' = second.mode;
const text: string = child.read('x');
const n: number = child.read(2);
`;
    for (const flags of [[], ['--skipLibCheck']]) {
      put('wide.ts', source);
      verify(['wide.d.ts', 'wide.ts'], [], flags);
      put('wide.ts', source + `const bad: 43 = child[token];
const wrong: string = child.m${last};
const other: 'indirect' = second.mode;`);
      verify(['wide.d.ts', 'wide.ts'], [2322, 2322, 2322], flags);
    }
    put('contracts.d.ts', `declare const key: unique symbol;
declare class Base { ${fields('a')} [key]: number; }
declare class Child extends Base {
  ${fields('b')}
  a${last}: string;
  [key]: string;
}
interface Needed { ${fields('p')} }
declare class Missing implements Needed { ${fields('q')} }
declare class Good extends Base implements Needed { ${fields('p')} }`);
    verify(['contracts.d.ts'], [2416, 2416, 2420]);
  }

  // A reopened ambient module merges an exported interface into an exported
  // class in either declaration order, including generic classes and methods.
  put('merge-class.d.ts', `declare module "merged-ctor" {
  export class Box<T> {
    constructor(v: T);
    read(): T;
  }
}`);
  put('merge-iface.d.ts', `declare module "merged-ctor" {
  export interface Box<T> {
    label(): string;
  }
}`);
  put('merge-use.ts', `import * as m from "merged-ctor";
const box = new m.Box(1);
const n: number = box.read();
const s: string = box.label();
const ref: m.Box<number> = box;
const n2: number = ref.read();
const s2: string = ref.label();
const bad: boolean = box.label();`);
  for (const files of [
    ['merge-class.d.ts', 'merge-iface.d.ts', 'merge-use.ts'],
    ['merge-iface.d.ts', 'merge-class.d.ts', 'merge-use.ts'],
  ]) verify(files, [2322], ['--skipLibCheck']);

  console.log('Ambient module imports, type roots, directive locations and global scope isolation passed');
} finally {
  rmSync(cwd, {recursive:true, force:true});
}
