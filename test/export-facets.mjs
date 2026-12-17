import assert from 'node:assert/strict';
import { spawnSync } from 'node:child_process';
import { mkdtempSync, readFileSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join, resolve } from 'node:path';
import { fileURLToPath, pathToFileURL } from 'node:url';

const cli = resolve(process.env.TYPURS || fileURLToPath(new URL('../bin/typurs', import.meta.url)));
const reference = process.argv[2] && resolve(process.argv[2]);
const cwd = mkdtempSync(join(tmpdir(), 'typurs-export-facets-'));
const put = (name, source) => writeFileSync(join(cwd, name), source);
const read = name => readFileSync(join(cwd, name), 'utf8');
const load = name => import(pathToFileURL(join(cwd,name)));
function run(bin, args, expected = []) {
  const cmd = ['--ignoreConfig','--pretty','false','--strict','--module','esnext','--target','esnext',...args];
  const p = spawnSync(bin, cmd, { cwd, encoding:'utf8', timeout:15000 });
  assert.ifError(p.error);
  assert.equal(p.signal, null);
  const output = p.stdout + p.stderr;
  const found = [...output.matchAll(/\((\d+),(\d+)\): error TS(\d+):/g)];
  assert.deepEqual(found.map(m => Number(m[3])), expected, output);
  assert.equal(p.status === 0, expected.length === 0, output);
  return found.map(m => m[0]);
}
try {
  // Declaration spaces determine which sites conflict. Exporting an
  // expression separately leaves the merged local declaration intact.
  for (const [source, codes] of [
    ['export default class A {} interface A {}', [2652, 2652]],
    ['export default class A {} const A = 1;', [2652, 2652]],
    ['export default function f() {} interface f {}', []],
    ['export default interface A {} const A = 1;', []],
    ['export default interface A {} interface A {}', [2652, 2652]],
    ['export default function f() {} declare namespace f { const x: number }', [2652, 2652]],
    ['export default class A {} namespace A { export interface I {} }', []],
    ['export default class A {} namespace A { export const x = 1 }', [2652, 2652]],
    ['class A {} interface A {} export default A;', []],
    ['export default function f(x: string): number; export default function f(x: string) { return 1 }', []],
  ]) {
    put('merge.mts', source);
    const args = ['--noEmit', 'merge.mts'];
    const diagnostics = run(cli, args, codes);
    if (reference) assert.deepEqual(diagnostics, run(reference, args, codes), source);
  }

  // A default assignment reads a global when there is no lexical
  // binding. Named exports of those same globals are invalid.
  put('lib.mts', 'export default Array;');
  put('obj.mts', 'export default Math;');
  put('global.d.ts', 'declare const VERSION: number;');
  put('major.mts', 'export default VERSION;');
  put('shadow.mts', 'const Math = { PI: "ok" }; export default Math;');
  put('use.mts', `import A from "./lib.mjs";
import M from "./obj.mjs";
import version from "./major.mjs";
import shadow from "./shadow.mjs";
const ok: boolean = A.isArray([]);
const good: number = M.PI;
const v: number = version;
const yes: string = shadow.PI;
const fail: string = A.isArray([]);
const pi: string = M.PI;
const bad: string = version;
const wrong: number = shadow.PI;`);
  put('named.mts', `export default Array; export { Array };
export { Math };`);
  for (const bin of [cli, reference].filter(Boolean)) {
    const dir = bin === cli ? 'default-out' : 'reference-out';
    const args = ['--declaration', '--outDir', dir, 'global.d.ts', 'use.mts'];
    assert.deepEqual(run(bin, args, [2322,2322,2322,2322]),
      [9,10,11,12].map(line => `(${line},7): error TS2322:`));
    assert.equal(read(dir + '/lib.d.mts').trim(), 'export default Array;');
    assert.deepEqual(run(bin, ['--noEmit', 'named.mts'], [2661,2661]),
      ['(1,32): error TS2661:', '(2,10): error TS2661:']);
  }

  const files = {
    'values.mts': 'type Badge = string; export const Badge = 1; export default Badge;',
    'types.mts': 'export type Stamp = string; const Stamp = 2; export default Stamp;',
    'local.mts': 'type Serial = number; const Serial = 3; export default Serial;',
    'dual.mts': 'export type Code = number; export const Code = 4; export default Code;',
    'models.mts': 'namespace Models { export interface Item { id: number } } export default Models;',
    'barrel.mts': 'export { Badge as Ticket } from "./values.mjs"; export * from "./types.mjs";',
    'api.mts': `export namespace Catalog.Section {
  export type Detail = string;
  const Detail = 5;
  export const score = Detail;
}
type Country = string;
export const Country = 6;
export const home: Country = "fr";
export type Unit = number;
const Unit = 7;
interface compute { score: number; }
export function compute():number { return Unit; }
type Result = number;
export const spare = 8, Result = 9;`,
  };
  for (const [file,source] of Object.entries(files)) put(file, source);
  // A local pair keeps both meanings in an export assignment. When
  // only one side is directly exported, its local value is the default.
  const consumer = path => `import BadgeValue, { Badge } from "${path}values.mjs";
import StampValue, { Stamp } from "${path}types.mjs";
import Serial from "${path}local.mjs";
import Code, { Code as NamedCode } from "${path}dual.mjs";
import Models from "${path}models.mjs";
import { Ticket, Stamp as Label } from "${path}barrel.mjs";
import { Catalog, Country, home, Unit, compute, Result } from "${path}api.mjs";
const total: Unit = BadgeValue + Badge + StampValue + Serial + Code + Country + Ticket + compute() + Result;
const id: Serial = total;
const key: Code = id;
const code: NamedCode = key;
const item: Models.Item = {id:code};
const stamp: Stamp = home;
const label: Label = stamp;
const detail: Catalog.Section.Detail = label;`;
  const errors = `
type A = Badge;
type B = BadgeValue;
type C = StampValue;
const v = Stamp;
type D = Ticket;
const w = Label;
type E = Country;
const x = Unit;
type F = compute;
type G = Result;
const y = Catalog.Section.Detail;`;
  const codes = [2749,2749,2749,2693,2749,2693,2749,2693,2749,2749,2339];
  function check(path, bin) {
    put('use.mts', consumer(path));
    run(bin, ['--noEmit','use.mts']);
    put('use.mts', consumer(path) + errors);
    return run(bin, ['--noEmit','use.mts'], codes);
  }
  const expected = check('./', reference || cli);
  assert.deepEqual(check('./', cli), expected);
  for (const [dir,bin] of [['actual',cli],['oracle',reference]]) {
    if (!bin) continue;
    run(bin, ['--declaration','--outDir',dir,...Object.keys(files)]);
    const values = read(dir + '/values.d.mts');
    const types = read(dir + '/types.d.mts');
    assert.match(values, /export default Badge;/);
    assert.doesNotMatch(values, /export type Badge|export \{\};/);
    assert.match(types, /export type Stamp/);
    assert.doesNotMatch(types, /export declare const Stamp/);
    assert.match(read(dir + '/models.d.mts'), /export default Models;/);
    const api = read(dir + '/api.d.mts');
    assert.match(api, /type Country = string/);
    assert.doesNotMatch(api, /export type Country|const Unit\b|interface compute\b|type Result\b/);
    assert.deepEqual(check('./' + dir + '/', reference || cli), expected);
    const js = await load(dir + '/api.mjs');
    assert.equal(js.Catalog.Section.score, 5);
    assert.equal('Detail' in js.Catalog.Section, false);
    assert.equal('Unit' in js, false);
    assert.equal(js.compute(), 7);
    assert.equal((await load(dir + '/types.mjs')).default, 2);
    assert.equal('Stamp' in await load(dir + '/barrel.mjs'), false);
  }
  console.log('Separate type and value exports, default identifiers, namespace objects and declaration consumers passed');
} finally { rmSync(cwd, {recursive:true, force:true}); }
