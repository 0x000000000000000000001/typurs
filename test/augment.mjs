import assert from 'node:assert/strict';
import { spawnSync } from 'node:child_process';
import { mkdtempSync, readFileSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join, normalize, resolve } from 'node:path';
import { fileURLToPath } from 'node:url';

const cli = resolve(process.env.TYPURS || fileURLToPath(new URL('../bin/typurs', import.meta.url)));
const reference = process.argv[2] && resolve(process.argv[2]);
const cwd = mkdtempSync(join(tmpdir(), 'typurs-augment-'));
const put = (name, source) => writeFileSync(join(cwd, name), source);
const read = name => readFileSync(join(cwd, name), 'utf8');
function run(bin, files, flags = ['--noEmit'], codes = []) {
  const cmd = ['--ignoreConfig', '--pretty', 'false', '--strict', '--module', 'esnext',
    '--target', 'esnext', '--moduleDetection', 'legacy', '--rootDir', '.', ...flags, ...files];
  const p = spawnSync(bin, cmd, { cwd, encoding: 'utf8', timeout: 15000 });
  assert.ifError(p.error);
  const output = p.stdout + p.stderr;
  const found = [...output.matchAll(/(.+?\(\d+,\d+\)): error TS(\d+):/g)];
  assert.deepEqual(found.map(m => Number(m[2])).sort(), codes.toSorted(), output);
  assert.equal(p.status, codes.length ? 2 : 0, output);
  return found.map(m => normalize(m[1]) + ' TS' + m[2]).sort();
}
function verify(files, codes) {
  const diagnostics = run(cli, files, undefined, codes);
  if (reference) assert.deepEqual(diagnostics, run(reference, files, undefined, codes));
}
try {
  // Nested quoted blocks augment existing modules from the parent
  // declaration's lexical scope, without requiring an import of the plugin.
  put('models.d.ts', `declare module "records" { class Row<T> { value: T } }
declare module "counts" { class Counter { count: number } }`);
  put('extensions.d.ts', `declare module "extension" {
  import type { Counter as Imported } from "counts";
  interface Result<T> { current: T; counter: Imported }
  module "records" {
    interface Row<T> { next(): Row<T>; result(): Result<T>; inspect(): Imported }
  }
}
declare module "extension" {
  interface Result<T> { finished: boolean }
  module "records" { interface Row<T> { extra(): Result<T> } }
}`);
  const nested = `import { Row } from "records";
declare const row: Row<string>;
const next: string = row.next().value;
const result: string = row.extra().current;
const finished: boolean = row.result().finished;
const count: number = row.result().counter.count;`;
  put('nested-use.ts', nested);
  const plugins = ['models.d.ts', 'extensions.d.ts', 'nested-use.ts'];
  verify(plugins);
  verify(plugins.toReversed());
  // An importer after both files can already see the base declaration.
  // It still needs a retry when a previously unresolved patch attaches.
  verify(['extensions.d.ts', 'models.d.ts', 'nested-use.ts']);
  put('nested-use.ts', nested + `
const wrong: string = row.inspect().count;
const other: number = row.result().current;
row.next().extra().counter.missing;`);
  verify(plugins, [2322, 2322, 2339]);
  run(cli, plugins, ['--skipLibCheck', '--noEmit'], [2322, 2322, 2339]);

  put('absent.d.ts', 'declare module "plugin" { module "missing" { interface Foo { x: Unknown } } }');
  put('absent.ts', 'import {Foo} from "missing";');
  verify(['absent.d.ts', 'absent.ts'], [2304, 2307]);
  put('not-module.d.ts', 'declare namespace N { module "records" { interface Foo {} } }');
  verify(['not-module.d.ts'], [2435]);
  put('bad-plugin.d.ts', `declare module "plugin" {
  module "records" { import {Counter} from "counts"; interface Row<T> { value: number } }
}`);
  verify(['models.d.ts', 'bad-plugin.d.ts'], [2667, 2717]);
  put('relative.d.ts', 'declare module "plugin" { module "./base" { interface Row { added: number } } }');
  put('base.ts', 'export interface Row { value: string }');
  put('relative.ts', 'import {Row} from "./base"; declare const row: Row; row.added;');
  verify(['relative.d.ts', 'relative.ts'], [2339]);

  // An illegal export list still changes which interfaces are public.
  // An existing source file alone cannot resolve an import in an
  // augmentation. An enclosing import or an inline import type can.
  put('source.ts', 'export class A { n = 1 }');
  put('sibling.ts', 'export class B { m = 2 }');
  const augment = (body, extra = '') => put('extend.ts', `import { A } from "./source";
${extra}
declare module "./source" { ${body} }
declare const a: A;
a.foo();`);
  augment('export {}; interface A { foo(): string }');
  verify(['extend.ts'], [2666, 2339]);
  augment('import { B } from "./sibling"; interface A { foo(): B }');
  verify(['extend.ts'], [2667, 2307]);
  augment('export { B } from "./sibling"; export interface A { foo(): string }');
  verify(['extend.ts'], [2666, 2307]);
  augment('import { B } from "./sibling"; interface A { foo(): B }', 'import "./sibling";');
  verify(['extend.ts'], [2667]);
  augment('interface A { foo(): import("./sibling").B }');
  verify(['extend.ts']);

  put('store.ts', 'export interface Data<T> { value: T }');
  put('public.ts', 'export * from "./store";');
  put('renamed.ts', 'export { Data as Entry } from "./public";');
  put('first.ts', `export {};
declare module "./public" { interface Data<T> { next: Data<T> } }`);
  put('second.ts', `export {};
declare module "./public" { interface Data<T> { valid: boolean } }`);
  const consumer = path => `import { Data } from "${path}store";
import { Entry } from "${path}renamed";
declare const d: Data<number>, e: Entry<string>;
const ok: boolean = d.next.valid;
const item: string = e.next.value;`;
  put('use.ts', consumer('./'));
  const roots = ['use.ts', 'first.ts', 'second.ts'];
  verify(roots);
  verify(roots.toReversed());
  put('wrong.ts', consumer('./') + '\nconst fail: boolean = d.next.value;');
  verify(['wrong.ts', 'first.ts', 'second.ts'], [2322]);
  run(cli, roots, ['--declaration', '--noEmitOnError', '--outDir', 'out']);
  assert.match(read('out/first.d.ts'), /declare module ["']\.\/public/);
  assert.doesNotMatch(read('out/first.js'), /declare|interface/);
  put('consume.ts', consumer('./out/'));
  verify(['consume.ts', 'out/first.d.ts', 'out/second.d.ts']);

  put('renamed-patch.ts', `export {};
declare module "./renamed" { interface Entry<T> { next: Entry<T> } }`);
  put('direct.ts', `import { Data } from "./store";
import { Entry } from "./renamed";
declare const row: Data<number>;
const child: Entry<number> = row.next;
const value: number = child.next.value;`);
  verify(['direct.ts', 'renamed-patch.ts']);

  put('tree.ts', 'export namespace Tree { export interface Node { code: number } }');
  put('index.ts', 'export * from "./tree";');
  put('nested.ts', `import * as api from "./index";
declare module "./index" {
  export namespace Tree { export interface Node { parent: Node } }
}
declare const n: api.Tree.Node;
const id: number = n.parent.parent.code;`);
  verify(['nested.ts']);
  put('enum.ts', `import * as api from "./index";
declare module "./index" { export enum Tree { Root, Leaf } }
const kind: api.Tree = api.Tree.Leaf;
declare const node: api.Tree.Node;
const id: number = node.code;`);
  verify(['enum.ts']);

  put('schema.ts', 'interface Entry { id: string } export default Entry;');
  put('patch.ts', `export {};
declare module "./schema" { export default interface Entry { ready: boolean } }`);
  put('default.ts', `import Record from "./schema";
declare const row: Record;
const ready: boolean = row.ready;`);
  verify(['default.ts', 'patch.ts']);

  // Implementation-only imports still reach an augmentation from the
  // emitted owner. An unrelated dependency should not leak into its API.
  put('widget.ts', `import { attach } from "./plugin";
import { noise } from "./noise";
export class Widget implements Widget {
  read() { return this.label; }
}
attach(Widget.prototype);
noise();`);
  put('plugin.ts', `import { Widget } from "./widget";
declare module "./widget" { interface Widget { label: string } }
export function attach(target: Widget) { target.label = "ready"; }`);
  put('noise.ts', 'export function noise() {}');
  verify(['plugin.ts', 'widget.ts']);
  verify(['widget.ts', 'plugin.ts']);
  run(cli, ['widget.ts'], ['--declaration', '--noEmitOnError', '--outDir', 'public']);
  const owner = read('public/widget.d.ts');
  assert.match(owner, /import ["']\.\/plugin["'];/);
  assert.doesNotMatch(owner, /noise|attach/);
  assert.match(read('public/widget.js'), /attach\(Widget\.prototype\)/);
  put('client.ts', `import { Widget } from "./public/widget";
const instance = new Widget();
const text: string = instance.label;
const value: string = Widget.prototype.read();
const wrong: number = instance.label;`);
  verify(['client.ts'], [2322]);

  put('metric.ts', `import { install } from "./invalid";
export class Metric { size = 1 }
install(Metric.prototype);`);
  put('invalid.ts', `import { Metric } from "./metric";
declare module "./metric" { interface Metric { size: string } }
export function install(target: Metric) {}`);
  verify(['metric.ts'], [2717]);

  put('object.ts', 'export class Ticket {}');
  put('tickets.ts', 'export * from "./object";');
  put('bad.ts', 'export {}; declare module "./tickets" { export enum Ticket { New } }');
  verify(['tickets.ts', 'bad.ts'], [2567, 2567]);
  put('tickets.ts', 'export { Ticket } from "./object";');
  verify(['bad.ts', 'tickets.ts'], [2567, 2567]);
  put('conflict.ts', 'export {}; declare module "./public" { interface Data<T> { value: boolean } }');
  verify(['public.ts', 'conflict.ts'], [2717]);
  // An export assignment exposes the members of its own namespace.
  // Augment the class and function forms without replacing either value.
  const assigned = (kind, path = './assigned') => {
    put('assigned.d.ts', `${kind}
declare namespace service { let version: string; interface Current { initial: string } }
export = service;`);
    put('add.ts', `import * as api from "${path}";
declare module "${path}" {
  interface Current { code: number }
  interface Extra { topic: string }
  let size: number;
}
const count: number = api.size;`);
    put('more.ts', `import "${path}";
declare module "${path}" { interface Current { tag: boolean } }`);
    put('read.ts', `import * as api from "${path}";
import { Extra, Current, size } from "${path}";
declare const value: api.Current, other: Extra, item: Current;
const name: string = value.initial;
const id: number = item.code;
const label: string = other.topic;
const flag: boolean = value.tag;
const count: number = api.size + size;`);
  };
  const order = ['read.ts', 'add.ts', 'more.ts'];
  assigned('declare function service(): number;');
  verify(order);
  verify(order.toReversed());
  put('wrong.ts', read('read.ts') + `
const bad: string = value.code;
const typo: number = other.topic;
api.size = 3;`);
  verify(['wrong.ts', 'more.ts', 'add.ts'], [2322, 2322, 2540]);
  put('forward.d.ts', 'import forwarded = require("./assigned"); export = forwarded;');
  assigned('declare class service {}', './forward');
  verify(order);
  put('read.ts', read('read.ts').replaceAll('./forward', './assigned'));
  verify(order);
  put('clash.ts', 'import "./assigned"; declare module "./assigned" { interface Current { initial: number } }');
  verify(['clash.ts'], [2717]);
  put('assigned.d.ts', 'declare enum Result { Done, Failed } export = Result;');
  put('recursive.ts', `import * as api from "./assigned";
declare module "./assigned" { interface Node { next: Node; key: string } let length: number }
declare const node: api.Node;
const n: number = api.length;
const bad: number = node.next.key;`);
  verify(['recursive.ts'], [2322]);
  put('assigned.d.ts', 'declare class Widget { static x: number } export = Widget;');
  put('invalid.ts', `import "./assigned";
declare module "./assigned" { interface Extra { key: string } }
declare module "./assigned" { interface Another {} }`);
  verify(['invalid.ts'], [2671]);
  put('assigned.d.ts', 'declare function plain(): string; export = plain;');
  verify(['invalid.ts'], [2671]);
  console.log('Re-exported module augmentations, conflicts and declaration consumers passed');
} finally {
  rmSync(cwd, { recursive: true, force: true });
}
