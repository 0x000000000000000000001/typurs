import assert from 'node:assert/strict';
import { spawnSync } from 'node:child_process';
import { mkdtempSync, readFileSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { basename, join, resolve } from 'node:path';
import { fileURLToPath } from 'node:url';

const cli = resolve(process.env.TYPURS || fileURLToPath(new URL('../bin/typurs', import.meta.url)));
const reference = process.argv[2] && resolve(process.argv[2]);
const cwd = mkdtempSync(join(tmpdir(), 'typurs-specifiers-'));
const put = (name, source) => writeFileSync(join(cwd, name), source + '\n');

function check(file, source, expected = [], extra = ['--noEmit']) {
  put(file, source);
  function run(bin) {
    const flags = ['--ignoreConfig', '--pretty', 'false', '--strict', '--moduleDetection', 'legacy',
      '--target', 'esnext', '--module', 'esnext', ...extra, file];
    const p = spawnSync(bin, flags, { cwd, encoding: 'utf8', timeout: 15000 });
    assert.ifError(p.error);
    assert.equal(p.signal, null);
    const text = p.stdout + p.stderr;
    const diagnostics = [...text.matchAll(/^(.+?)\((\d+),(\d+)\): error TS(\d+):/gm)]
      .map(([,name,line,col,code]) => [basename(name), Number(line), Number(col), Number(code)]);
    assert.deepEqual(diagnostics.map(d => d[3]).sort(), expected.toSorted(), source + '\n' + text);
    assert.equal(p.status === 0, expected.length === 0, text);
    return diagnostics.sort();
  }
  const actual = run(cli);
  if (reference) assert.deepEqual(actual, run(reference), source);
}

try {
  put('source.ts', 'export class Row {} export interface Info { title:string } export const size = 8;');
  check('invalid.ts', `export import { size as count } from "./source";
export import * as items from "./source";
export var total: number = count;
export var total: number = items.size;
export var total: number = 9;
export import { missing } from "./source";
export import "./absent";`, [1191,1191,2323,2323,2323,1191,2305,1191,2882]);
  check('private.ts', 'export import { size } from "./source"; export const copy = size;', [1191]);
  check('consumer.ts', 'import { size, copy } from "./private";', [1191,2459]);
  check('ordinary.ts', 'var a = 1; var a = 2; export { a };');
  put('primary.ts', 'export default class Primary {}');
  check('mixed.ts', 'import type X, * as items from "./primary";', [1363]);
  check('declarations.ts', 'declare import {size} from "./source"; export const n:number = size;', [1079]);
  check('declarations.ts', 'declare import {size} from "./source"; export const n:number = size;', [],
    ['--noCheck', '--outDir', 'out']);
  assert.doesNotMatch(readFileSync(join(cwd, 'out/declarations.js'), 'utf8'), /declare|import/);
  check('unfinished.ts', 'export { size, from\n "./source";', [1005]);
  check('unfinished.ts', 'import * from items from "./source";', [1005,1005,1005]);
  check('assignment.ts', 'let value: string; export = value;', [1203,2454]);
  check('early.ts', 'export = Widget; class Widget {}', [1203]);
  check('valid.ts', 'namespace Lib { export const tag = 1; } export import token = Lib.tag;');
  put('forward.ts', 'import type { Row as Item } from "./source"; export { Item };');
  put('forward-again.ts', 'export { Item as Entry } from "./forward";');
  check('imported.ts', 'import { Entry } from "./forward-again"; new Entry();', [1361]);
  put('only.ts', 'export type { Row as Model, Info } from "./source";');
  check('query.ts', `import * as API from "./only";
type Ctor = typeof API.Model;
interface Extended extends API.Model {}
class Invalid extends API.Model {}
API.Model;`, [2339,2339]);
  check('alias.ts', `import * as API from "./only";
import Item = API.Model;
import Shape = API.Info;
new Item();`, [1379,1379,1362]);
  check('ambient.ts', `import type {Row} from "./source";
declare class A extends Row {}
declare namespace N { class B extends Row {} }
class Invalid extends Row {}`, [1361]);
  put('types.ts', 'export type {Info} from "./source";');
  put('both.ts', 'import {Info} from "./types"; const Info = 7; export {Info};');
  check('merged.ts', 'import {Info} from "./both"; const n: number = Info; const i: Info = {title:"hi"};');
  console.log('Import modifiers, export assignments, restricted re-exports and namespace queries passed');
} finally {
  rmSync(cwd, { force: true, recursive: true });
}
