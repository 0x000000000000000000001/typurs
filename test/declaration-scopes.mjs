import assert from 'node:assert/strict';
import { spawnSync } from 'node:child_process';
import { mkdtempSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join, resolve } from 'node:path';
import { fileURLToPath } from 'node:url';

const cli = resolve(process.env.TYPURS || fileURLToPath(new URL('../bin/typurs', import.meta.url)));
const reference = process.argv[2] && resolve(process.argv[2]);
const cwd = mkdtempSync(join(tmpdir(), 'typurs-scopes-'));
const put = (file, value) => writeFileSync(join(cwd, file), value);
function check(tool, skip, errors) {
  const args = ['--ignoreConfig', '--noEmit', '--strict', '--module', 'esnext', '--target', 'esnext',
    '--pretty', 'false', '--skipLibCheck', String(skip), 'main.ts'];
  const run = spawnSync(tool, args, { cwd, encoding: 'utf8', timeout: 15000 });
  assert.ifError(run.error);
  const output = run.stdout + run.stderr;
  const observed = [...output.matchAll(/^(.+?)\((\d+),(\d+)\): error TS(\d+):/gm)].map(m => m.slice(1));
  assert.equal(run.status === 0, !errors.length, output);
  assert.deepEqual(observed.map(m => Number(m[3])).sort(), errors.toSorted(), output);
  assert.ok(observed.every(m => m[0] === 'main.ts'), output);
  return observed.sort();
}
function run(skip, errors = []) {
  const actual = check(cli, skip, errors);
  if (reference) assert.deepEqual(actual, check(reference, skip, errors));
}
try {
  put('source.d.ts', [
    'export interface Id { value: number }',
    'export declare class Base { id: Id; }',
    'export declare const tag: "actual";',
    'export interface Local { value: boolean }',
  ].join('\n'));
  const imports = 'import { Base, Id, tag, Local } from "./source";';
  const user = 'import { API } from "./types";';
  // Large sibling lists with local shadowing, qualified and imported types.
  for (const width of [1, 48]) {
    const groups = Array.from({ length: width }, (_, i) =>
      `namespace Part${i} {
        interface Local { value: string }
        class Entry { local: Local; id: Id; key: typeof tag; }
        namespace Inner { type Index = Id; const count: number; }
      }`);
    put('types.d.ts', [imports, 'export declare namespace API {', ...groups, '}'].join('\n'));
    const name = 'API.Part' + (width - 1);
    const valid = [user, `declare const entry: ${name}.Entry;`, 'const local: string = entry.local.value;',
      'const id: number = entry.id.value;', 'const key: "actual" = entry.key;',
      `const row: ${name}.Inner.Index = entry.id;`, `const count: number = ${name}.Inner.count;`].join('\n');
    for (const skip of [true, false]) {
      put('main.ts', valid);
      run(skip);
      put('main.ts', valid + '\nconst fail: boolean = entry.local.value;\nconst invalid: string = row.value;');
      run(skip, [2322, 2322]);
    }
  }
  // Static inheritance reads the root of a qualified name. The instance
  // type can depend on other aliases. Keep query roots and overloads live
  // even when a declaration imports many unrelated values.
  const globals = Array.from({length: 32}, (_, n) => `declare const n${n}: ${n};`).join('\n');
  put('globals.d.ts', globals);
  put('parent.d.ts', [
    'import type { Id } from "./source";',
    'export declare class Box<T> { value: T; static description: string }',
    'export type Row = Id;',
  ].join('\n'));
  put('types.d.ts', [
    '/// <reference path="globals.d.ts" />',
    'import * as parent from "./parent";',
    'import { tag } from "./source";',
    'export declare class Child extends parent.Box<parent.Row> { key: typeof n7 }',
    'export declare function read(kind: "id"): parent.Row;',
    'export declare function read(kind: "tag"): typeof tag;',
    'export declare const label = "fixed";',
  ].join('\n'));
  const inherited = [
    'import { Child, read, label } from "./types";',
    'declare const child: Child;',
    'const n7 = "shadow"; type Local = typeof n7;',
    'const a: number = child.value.value;',
    'const b: string = Child.description;',
    'const c: 7 = child.key;',
    'const d: "actual" = read("tag");',
    'const e: "fixed" = label;',
  ].join('\n');
  for (const skip of [true, false]) {
    put('main.ts', inherited);
    run(skip);
    put('main.ts', inherited + '\nconst bad: 6 = child.key; const wrong: string = read("id").value;');
    run(skip, [2322, 2322]);
  }
  // Inheritance and overloads must work inside a namespace as well.
  put('types.d.ts', [imports,
    'export declare namespace API {',
    '  class Child extends Base { own: string }',
    '  function select(kind: "id"): Id;',
    '  function select(kind: "tag"): typeof tag;',
    '}',
  ].join('\n'));
  const valid = [user, 'declare const child: API.Child;', 'const a: number = child.id.value;',
    'const b: string = child.own;', 'const c: number = API.select("id").value;',
    'const d: "actual" = API.select("tag");'].join('\n');
  for (const skip of [true, false]) {
    put('main.ts', valid);
    run(skip);
    put('main.ts', valid + '\nconst fail: string = child.id.value;\nconst bad: false = API.select("tag");');
    run(skip, [2322, 2322]);
  }
  // One private binding reaches the user via type aliases, public
  // values and a type query. Keep the declaring file's local names.
  put('types.d.ts', [
    'interface Private { code: number }',
    'interface Box<T> { value: T; info: Private }',
    'declare const tag: Box<string>;',
    'export type Snapshot = typeof tag;',
    'export { Box as Left, Box as Right, tag, tag as alias };',
  ].join('\n'));
  const exports = [
    'import { Left, Right, tag, alias, Snapshot } from "./types";',
    'interface Private { code: string }',
    'const left: Left<string> = tag;',
    'const right: Right<string> = alias;',
    'const copy: Snapshot = left;',
    'const ok: number = copy.info.code;',
  ].join('\n');
  for (const skip of [true, false]) {
    put('main.ts', exports);
    run(skip);
    put('main.ts', exports + '\nconst bad: Private = right.info;\nconst key: boolean = alias.value;');
    run(skip, [2322, 2719]);
  }
  // An exported name gives the diagnostic a path to disambiguate
  // otherwise identical local spellings, including renamed exports.
  for (const specifier of ['Private', 'Private as Details']) {
    put('types.d.ts', [
      'interface Private { code: number }',
      'export interface Box { info: Private }',
      'export { ' + specifier + ' };',
    ].join('\n'));
    put('main.ts', [
      'import { Box } from "./types";',
      'interface Private { code: string }',
      'declare const box: Box;',
      'const wrong: Private = box.info;',
    ].join('\n'));
    for (const skip of [true, false]) run(skip, [2322]);
  }

  // Reopening Row across blocks needs A.Id to merge both overloads.
  put('types.d.ts', [
    'export declare namespace A { type Id = number }',
    'export declare namespace B { interface Row<T extends A.Id> { read(k: "a"): string } }',
    'export declare namespace B { class Row<T extends number> {} }',
    'export declare namespace B { interface Row<T extends number> { read(k: "b"): number } }',
  ].join('\n'));
  const row = ['import { B } from "./types";', 'declare const x: B.Row<1>;',
    'const ok: number = x.read("b");', 'const other: string = x.read("a");'].join('\n');
  for (const skip of [true, false]) {
    put('main.ts', row);
    run(skip);
    put('main.ts', row + '\nconst bad: string = x.read("b");');
    run(skip, [2322]);
  }
  // Preliminary heritage lookup only binds the class. The later check
  // must still suggest an existing name when the qualified root is wrong.
  const base = 'namespace StorageArea { export class Base { static id = 1 } }';
  for (const skip of [true, false]) {
    put('main.ts', [base, 'class Valid extends StorageArea.Base {}',
      'const id: number = Valid.id;'].join('\n'));
    run(skip);
    put('main.ts', [base, 'class Bad extends StorageAre.Base {}'].join('\n'));
    run(skip, [2552]);
  }
  // The condition reports an unknown constructor even though each flow
  // branch consults its type without issuing another suggestion.
  put('main.ts', [
    'class Parcel { tag = "parcel" }',
    'declare const item: unknown;',
    'if (item instanceof Parce) {}',
    'if (item instanceof Parcel) { const text: string = item.tag; }',
  ].join('\n'));
  run(false, [2552]);
  console.log('Declaration scopes preserve imported types, shadowing, nested namespaces, inheritance and overloads');
} finally {
  rmSync(cwd, { force: true, recursive: true });
}
