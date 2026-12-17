import assert from 'node:assert/strict';
import { mkdtempSync, readFileSync, readdirSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join, resolve } from 'node:path';
import { fileURLToPath } from 'node:url';
import { check } from '../tools/reference.mjs';

const cli = resolve(process.env.TYPURS || fileURLToPath(new URL('../bin/typurs', import.meta.url)));
const reference = process.argv[2] && resolve(process.argv[2]);
const api = 'export as namespace Desk; export const tag: string; export var version: number; ' +
  'export function get(id: number): string; export interface Row { id: number }';
const other = 'export as namespace Desk; export const alt: boolean;';
const callable = 'declare function save(id: number): string; declare namespace save { const tag: string; ' +
  'interface Row { id: number } } export = save; export as namespace Desk;';
const cls = 'declare class Box { id: number } export = Box; export as namespace Desk;';
const cwd = mkdtempSync(join(tmpdir(), 'typurs-umd-'));
function verify(use, codes = [], {lib = api, libs = {'lib.d.ts': lib}, first = false,
    allow = false, skipLibCheck = true, flags = [], emit = false} = {}) {
  const sources = first ? {'use.ts': use, ...libs} : {...libs, 'use.ts': use};
  const compilerOptions = {strict: true, module: 'esnext', moduleDetection: 'legacy',
    moduleResolution: 'bundler', target: 'esnext', types: [], skipLibCheck, allowUmdGlobalAccess: allow};
  for (const [file, text] of Object.entries(sources)) writeFileSync(join(cwd, file), text);
  writeFileSync(join(cwd, 'base.json'), JSON.stringify({compilerOptions}));
  writeFileSync(join(cwd, 'tsconfig.json'), JSON.stringify({extends: './base.json', files: Object.keys(sources)}));
  const run = (path, dir) => {
    const args = ['--pretty', 'false', ...(emit ? ['--outDir', dir] : ['--noEmit']), ...flags, '--project'];
    const result = check({path, args}, cwd, 'tsconfig.json').result;
    if (emit) {
      assert.deepEqual(readdirSync(join(cwd, dir)), ['use.js']);
      assert.match(readFileSync(join(cwd, dir, 'use.js'), 'utf8'), /^\s*(?:"use strict";\s*)?Desk\.get\(1\);\s*$/);
    }
    return result;
  };
  const actual = run(cli, 'out');
  if (reference) assert.deepEqual(actual, run(reference, 'expected'), use);
  assert.equal(actual.status, codes.length ? 2 : 0, use);
  assert.deepEqual(actual.diagnostics.map(d => Number(d.split(' TS')[1])).sort(), codes.toSorted(), use);
}

try {
  verify('Desk.get(1);', [], {emit: true});
  for (const first of [true, false]) {
    verify('const r: Desk.Row = {id: 1}; const t: string = Desk.get(r.id);', [], {first});
    verify('Desk.get(false); const n: number = Desk.tag; Desk.missing;', [2345, 2322, 2339], {first});
    verify('export const row: Desk.Row = {id: 1}; export const r = Desk.get(1);', [2686], {first});
  }
  verify('Desk.version = 2; Desk.tag = "x"; Desk = {};', [2540, 2632]);
  verify('export {}; Desk.get(false); Desk.missing;', [2686, 2345, 2686, 2339]);
  verify('export type M = typeof Desk.get; export {Desk};', [2686, 2686]);
  verify('export {}; function f(Desk: {value: string}) { return Desk.value }');
  verify('export const Desk = {own: 1}; Desk.get(1);', [2339]);
  verify('import * as Desk from "./lib"; Desk.get(false);', [2345]);
  verify('const Desk = 0; Desk.get(1);', [2451, 2339]);
  verify('namespace Desk {export const local = 1} Desk.local; Desk.get(1);');
  verify('namespace Desk {export const tag = 1}', [2451]);
  verify('namespace Desk {export const tag = 1}', [2451, 2451], {skipLibCheck: false});
  verify('class C extends Desk.Unknown {} export {};', [2686, 2339]);
  verify('export {}; import Alias = Desk; Alias.get(1);', [2686]);
  verify('import type * as Desk from "./lib"; Desk.get(1);', [1361]);
  verify('var Desk = 0; Desk.get(1);', [2300, 2339]);
  verify('export const a = Desk.get(1);', [], {allow: true});
  verify('export const a = Desk.get(1);', [], {flags: ['--allowUmdGlobalAccess']});
  verify('export const a = Desk.get(1);', [2686], {allow: true, flags: ['--allowUmdGlobalAccess', 'false']});
  verify('Desk(false); const row: Desk.Row = {id: false}; const n: number = Desk.tag;', [2345, 2322, 2322], {lib: callable});
  verify('const x: Desk = new Desk(); const text: string = x.id;', [2322], {lib: cls});
  verify('Desk.get(1); Desk.alt;', [2339], {libs: {'a.d.ts': api, 'b.d.ts': other}});
  verify('Desk.get(1); Desk.alt;', [2339], {libs: {'b.d.ts': other, 'a.d.ts': api}});
  // The consumer and the barrel never spell the UMD name. The API
  // declaration that uses it must still publish the qualified type.
  const libs = {
    'library.d.ts': api,
    'wrapper.d.ts': 'export declare function current(): Desk.Row;',
    'barrel.d.ts': 'export { current as load } from "./wrapper";',
    'extra.d.ts': 'export as namespace Tool; export interface Row { id: string }',
  };
  for (const skipLibCheck of [true, false]) {
    const read = 'import { load } from "./barrel"; const id: number = load().id;';
    verify(read, [], {libs, skipLibCheck});
    verify(read + ' const fail: string = load().id;', [2322], {libs, skipLibCheck});
    verify('import { load } from "./barrel"; const wrong: Tool.Row = load();', [2322], {libs, skipLibCheck});
  }
  console.log('UMD globals OK');
} finally {
  rmSync(cwd, {force: true, recursive: true});
}
