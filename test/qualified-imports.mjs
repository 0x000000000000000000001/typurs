import assert from 'node:assert/strict';
import { spawnSync } from 'node:child_process';
import { mkdtempSync, readFileSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join, resolve } from 'node:path';
import { fileURLToPath, pathToFileURL } from 'node:url';

const cli = resolve(process.env.TYPURS || fileURLToPath(new URL('../bin/typurs', import.meta.url)));
const reference = process.argv[2] && resolve(process.argv[2]);
const cwd = mkdtempSync(join(tmpdir(), 'typurs-qualified-'));
const put = (file, source) => writeFileSync(join(cwd, file), source);
const read = file => readFileSync(join(cwd, file), 'utf8');
function run(bin, args, expected = []) {
  const cmd = ['--ignoreConfig', '--pretty', 'false', '--strict', '--module', 'esnext', '--target', 'esnext', ...args];
  const p = spawnSync(bin, cmd, { cwd, encoding:'utf8', timeout:15000 });
  assert.ifError(p.error);
  assert.equal(p.signal, null);
  const output = p.stdout + p.stderr;
  const found = [...output.matchAll(/^.+?\((\d+),(\d+)\): error TS(\d+): (.*)$/gm)];
  assert.deepEqual(found.map(m => Number(m[3])), expected, output);
  assert.equal(p.status === 0, expected.length === 0, output);
  return found.map(([,row,col,code,message]) => [row,col,code,...(code === '2322' ? [] : [message])]);
}
function sample(source, codes) {
  put('probe.mts', source);
  const args = ['--noEmit','probe.mts'];
  const actual = run(cli, args, codes);
  if (reference) assert.deepEqual(actual, run(reference, args, codes), source);
}
try {
  // Lookups must stay local when a barrel re-exports two modules with
  // identical private names and the caller uses one as a type parameter.
  const identifiers = ['A', 'a', 'constructor', 'hasOwnProperty', '__proto__',
    ...Array.from({ length: 256 }, (_, i) => 'Shape' + i)];
  for (const [file, kind] of [['left', 'string'], ['right', 'number']]) {
    const order = file === 'left' ? identifiers : identifiers.toReversed();
    put(file + '.mts', [
      ...order.map((name, i) => `type ${name} = { tag: ${i}, value: ${kind} };`),
      'export interface Store {',
      ...identifiers.map((name, i) => `  get${i}: ${name};`),
      '}',
      'export interface Item<Shape0> { param: Shape0, outer: Shape1 }',
    ].join('\n'));
  }
  put('both.mts', 'export type { Store as First, Item } from "./left.mjs";\n' +
    'export type { Store as Second } from "./right.mjs";');
  const useStores = [
    'import type { First, Second, Item } from "./both.mjs";',
    'type Shape1 = { value: boolean };',
    'declare const left: First, right: Second, nested: Item<boolean>;',
    'const parameter: boolean = nested.param;',
    'const original: string = nested.outer.value;',
    ...[0, 1, 2, 3, 4, 5, 37, 127, 260].flatMap(i => [
      `const fromLeft${i}: {tag: ${i}, value: string} = left.get${i};`,
      `const fromRight${i}: {tag: ${identifiers.length - 1 - i}, value: number} = right.get${i};`,
    ]),
  ].join('\n');
  sample(useStores, []);
  sample(useStores + '\nconst a: string = right.get5.value;\nconst b: boolean = nested.outer.value;', [2322, 2322]);

  // The barrel must preserve lexical references in computed and
  // indexed fields, getter and setter pairs, and conditional results.
  put('library.mts', `
    type Hidden = { source: "library"; id: number };
    declare const defaults: { size: 2 };
    export declare const token: unique symbol;
    export declare function read(): {
      stable: { ok: true; inspect<T>(x: T): [T, boolean] };
      nested: { [token]: Hidden; config: typeof defaults };
      select<T>(k: T): T extends true ? Hidden : { kind: "empty" };
      channel: { get value(): number; set value(data: Hidden) };
      assign: { [key: string]: Hidden };
    };
  `);
  put('barrel.mts', 'export { read as load, token } from "./library.mjs";');
  sample(`
    import { load, token as key } from "./barrel.mjs";
    type Hidden = { source: "client"; id: string };
    declare const defaults: {size: "n"};
    declare const token: unique symbol;
    const state = load();
    const stable: [number, boolean] = state.stable.inspect(3);
    const id: number = state.nested[key].id;
    const size: 2 = state.nested.config.size;
    const hidden: number = state.select(true as const).id;
    const badSize: "n" = state.nested.config.size;
    const wrong: string = state.nested[key].id;
    state.channel.value = {source:"library",id:2};
    state.channel.value = {source:"client",id:"x"};
    const source: "client" = state.assign["a"].source;
    const wrongId: string = state.select(true as const).id;
  `, [2322, 2322, 2322, 2322, 2322, 2322]);

  // A closed subtree can share storage while a sibling needs a new
  // symbol key, setter input, constructor owner or private type alias.
  put('model.mts', `
    type Details = { origin: 'catalog'; code: number };
    export declare const pick: unique symbol;
    export declare const spec: { value: 'ready' };
    export declare function read(): {
      plain: { ok: true; inspect<T>(x: T): [T, boolean] };
      nested: { get [pick](): number; set [pick](v: Details) };
      options: { mode: typeof spec };
      tuple: readonly [Details, { owner: Details }];
    };
    export declare abstract class Root {
      protected constructor(n: number);
      abstract tag(): string;
    }
    export declare class Branch extends Root { tag(): string; }
  `);
  put('star.mts', 'export * from "./model.mjs";');
  sample(`
    import { read, pick as key, Root as Parent, Branch as Child } from "./star.mjs";
    type Details = { origin: 'app'; code: string };
    declare const pick: unique symbol;
    declare const spec: {value:'client'};
    class Root { constructor() {} }
    const obj = read();
    obj.nested[key] = {origin:'catalog', code: 2};
    const good: number = obj.nested[key];
    const stable: [number, boolean] = obj.plain.inspect(5);
    const mode: 'ready' = obj.options.mode.value;
    const local: Details = obj.tuple[1].owner;
    const bad: string = obj.nested[key];
    const invalid: 'client' = obj.options.mode.value;
    obj.nested[key] = {origin:'app', code:'two'};
    new Child(1);
    class Derived extends Child { constructor() {super(3)} }
    const asParent: Parent = new Derived();
  `, [2719, 2322, 2322, 2322, 2322, 2674]);

  // The write type of a class accessor belongs to its declaring module.
  // A re-export must preserve it even if the caller shadows its name.
  put('access.mts', `
    interface Entry { key: number; }
    export class Box {
      get current(): number { return 1; }
      set current(v: Entry) {}
      static get record(): number { return 0; }
      static set record(v: Entry) {}
    }
    export class Table<T> {
      get input(): number { return 1; }
      set input(v: Entry | T) {}
    }
  `);
  put('forward.mts', 'export { Box as Container, Table } from "./access.mjs";');
  // The method closes over the private interface. The generic
  // property binds a new Entry and keeps the intrinsic NoInfer.
  put('callbacks.mts', `
    interface Entry { key: number }
    export interface API {
      readonly choose: <Entry>(pair: [Entry, Entry], fallback: NoInfer<Entry>) => Entry;
      subscribe(handler: (rows: readonly Entry[]) => Entry): void;
    }
    export declare const api: API;
  `);
  sample(`
    import { api } from "./callbacks.mjs";
    interface Entry { other: number }
    api.subscribe(rows => { const n: number = rows[0].key; return {key: n}; });
    const good: number = api.choose([1, 2], 3);
    const wrong: string = api.choose([1, 2], 3);
    const invalidFallback = api.choose([1, 2], "wrong");
  `, [2322, 2345]);

  const imports = 'import { Container, Table } from "./forward.mjs";';
  sample(imports + `
    interface Entry { other: string; }
    const b = new Container();
    const t = new Table<string>();
    const local: Entry = { other: "invalid" };
    const accepted = { key: 1 };
    b.current = accepted;
    Container.record = accepted;
    t.input = accepted;
    t.input = "item";
    const n: number = b.current;
    b.current = local;
    Container.record = local;
    t.input = local;
    b.current = 1;
  `, [2741, 2741, 2322, 2322]);
  sample(imports + `
    const b = new Container();
    b.current = { key: 2 };
    Container.record = { key: 3 };
    b.current = "invalid";
  `, [2322]);
  // Follow each namespace edge as many times as it occurs in the type.
  // Expanding a fixed number of rounds misses longer paths or loops.
  const sides = [
    'declare namespace Left { export { Right as next, Name }; }',
    'declare namespace Right { export { Left as back, Box }; }',
  ];
  const head = 'type Name = string; interface Box<T> { value: T }\n';
  const deep = 'Start' + '.next.back'.repeat(12);
  for (const order of [sides, [...sides].reverse()]) {
    put('cycle.mts', head + order.join('\n') + '\nexport { Left };');
    put('cycle-barrel.mts', 'export { Left as Root } from "./cycle.mjs";');
    put('cycle-user.mts', [
      'import { Root as Start } from "./cycle-barrel.mjs";',
      'import * as other from "./cycle.mjs";',
      'export const text: ' + deep + '.Name = "text";',
      'export const box: other.Left.next.back.next.Box<number> = { value: 1 };',
    ].join('\n'));
    run(cli, ['-d', '--emitDeclarationOnly', '--rootDir', '.', '--outDir', 'cycle-types', 'cycle-user.mts']);
    if (reference) {
      run(reference, ['--noEmit', 'cycle-user.mts']);
      run(reference, ['--noEmit', 'cycle-types/cycle-user.d.mts']);
    }
    sample([
      'import { Root as Start } from "./cycle-barrel.mjs";',
      'type Wrong = ' + deep + '.Secret;',
      'const invalid: Start.next.back.next.Box<string> = { value: 1 };',
      'const number: ' + deep + '.Name = 1;',
    ].join('\n'), [2694, 2322, 2322]);
  }

  put('world.mts', [
    'import world = globalThis;',
    'import root = world;',
    'import List = root.Array;',
    'export const values: List<number> = [root.Math.PI];',
    'export { world as environment };',
  ].join('\n'));
  put('facade.mts', 'export { environment as globalThis } from "./world.mjs";');
  run(cli, ['--rootDir', '.', '--outDir', 'world-out', '--declaration', 'facade.mts']);
  assert.match(read('world-out/world.mjs'), /var\s+world\s*=\s*globalThis/);
  assert.match(read('world-out/world.d.mts'), /import world\s*=\s*globalThis/);
  if (reference) {
    run(reference, ['--noEmit', 'facade.mts']);
    run(reference, ['--noEmit', 'world-out/facade.d.mts']);
  }
  // An inferred query keeps the global environment, even if a consumer
  // declares its own value with the same spelling.
  put('platform.mts', [
    'export const platform = globalThis;',
    'export const getRoot = () => globalThis;',
    'export const shadow = (globalThis: number) => globalThis;',
  ].join('\n'));
  run(cli, ['--outDir', 'platform-out', '--declaration', 'platform.mts']);
  assert.match(read('platform-out/platform.d.mts'), /platform: typeof globalThis;/);
  for (const dir of ['.', './platform-out']) {
    sample([
      'import { platform, getRoot, shadow } from "' + dir + '/platform.mjs";',
      'const globalThis = { other: false };',
      'const ok: number = platform.Math.PI;',
      'const user: number = shadow(3);',
      'const bad: string = getRoot().Math.PI;',
    ].join('\n'), [2322]);
  }
  sample('import browser = globalThis; type Invalid = browser;', [2709]);
  sample('import resource = globalThis.unknownResource;', [2694]);
  sample('import entry = globalThis.Math.missing;', [2713]);
  sample('import world = globalThis; const n: string = world.Math.PI;', [2322]);
  put('catalog.mts', 'export interface Details { value:number; } export const marker = 9; type Secret = string;');
  sample(`import * as C from "./catalog.mjs";
type A = C.Detals;
type B = C.markr;
type D = C.Unknown;
type E = C.marker;
type F = C.Secrt;`, [2724,2724,2694,2749,2694]);
  sample(`namespace Shipping.Rates { export type Currency = number; type Hidden = 1; }
type A = Shipping.Rates.Curreny;
type B = Shipping.Rats.Currency;
type C = Shipping.Nope.Currency;
type D = Shipping.Rates.Hiddden;
import Prices = Shipping.Rates;
type E = Prices.Curreny;`, [2724,2724,2694,2694,2724]);
  sample('namespace Clock { export const ticks=1; } import T=Clock.tick;', [2724]);
  sample('namespace Clock { export type Unit=number; } import type U=Clock.Unit;', [1392]);
  sample('import A=Missing; interface Data {} import B=Data;', [2503,2702]);
  sample('import A=Missing; export const mark=A.token;', [2304,2503]);
  sample('import A=Missing; export type T=A;', [2503]);
  sample('import A=B; import B=A;', [2303,2303]);
  sample('import type * as C from "./catalog.mjs"; import A=C; export const mark=A.marker;', [1380,1361]);
  sample('namespace Recordings { export type Time=number; } import T=Recordings.Time; const t:T="late";', [2322]);
  put('bridge.mts', `import * as C from "./catalog.mjs";
import Lookup=C;
import NeverRead=C.marker;
export import Stamp=Lookup.marker;
export import Data=C.Details;
export namespace Metrics {
  export const unit = 5;
  export type Count = number;
}
export import Sizes=Metrics;
export namespace Area { export import Units=Metrics; export const count=Units.unit; }
import TypeUse=Sizes.Count;
export const result:TypeUse = Stamp + Sizes.unit + Area.count;`);
  sample('import {Lookup} from "./bridge.mjs";', [2459]);
  sample('import {Sizes, Area} from "./bridge.mjs"; const x:Sizes.Count=Area.Units.unit;', []);
  put('script.ts', 'namespace Clock { export const ticks=2; } import Kept=Clock;');
  put('isolated.mts', 'namespace Clock { export const ticks=2; } import Removed=Clock;');
  for (const [label,bin] of [['actual',cli],['oracle',reference]]) {
    if (!bin) continue;
    run(bin, ['--moduleDetection','auto','--declaration','--outDir',label,'bridge.mts','script.ts','isolated.mts']);
    const js = read(label+'/bridge.mjs');
    assert.doesNotMatch(js, /NeverRead|TypeUse|import\s+Data\b/);
    assert.match(js, /var\s+Lookup\s*=\s*C\b/);
    assert.match(read(label+'/script.js'), /var\s+Kept\s*=\s*Clock\b/);
    assert.doesNotMatch(read(label+'/isolated.mjs'), /Removed/);
    const api = await import(pathToFileURL(join(cwd,label,'bridge.mjs')));
    assert.equal(api.result, 19);
    assert.equal(api.Metrics, api.Sizes);
    assert.equal(api.Area.Units, api.Metrics);
    assert.match(read(label+'/bridge.d.mts'), /export import Data\s*=\s*C\.Details/);
    put('use.mts', `import {Data, Stamp, Sizes, Area, result} from "./${label}/bridge.mjs";
const payload:Data={value:Stamp};
const total:Sizes.Count=result;
const other:Area.Units.Count=payload.value+total;`);
    run(reference || cli, ['--noEmit','use.mts']);
  }
  console.log('Qualified suggestions, alias visibility, runtime bindings and declaration consumption passed');
} finally { rmSync(cwd, {recursive:true, force:true}); }
