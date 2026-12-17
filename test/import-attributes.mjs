import assert from 'node:assert/strict';
import { spawnSync } from 'node:child_process';
import { mkdtempSync, readFileSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { basename, join, resolve } from 'node:path';
import { fileURLToPath } from 'node:url';

const cli = resolve(process.env.TYPURS || fileURLToPath(new URL('../bin/typurs', import.meta.url)));
const reference = process.argv[2] && resolve(process.argv[2]);
const cwd = mkdtempSync(join(tmpdir(), 'typurs-attributes-'));
const put = (name, source) => writeFileSync(join(cwd, name), source);
const read = file => readFileSync(join(cwd,file),'utf8');

function check(source, codes, { roots = ['use.ts'], mode = 'esnext', emit = false } = {}) {
  put('use.ts', source);
  function run(bin) {
    const dir = bin === cli ? 'actual' : 'reference';
    const flags = emit ? ['--declaration', '--outDir', dir] : ['--noEmit'];
    const process = spawnSync(bin, ['--ignoreConfig', '--pretty', 'false', '--strict',
      '--target', 'esnext', '--module', mode, ...flags, ...roots], { cwd, encoding:'utf8', timeout:15000 });
    assert.ifError(process.error);
    assert.equal(process.signal, null);
    const output = process.stdout + process.stderr;
    const diagnostics = [...output.matchAll(/^(.+?)\((\d+),(\d+)\): error TS(\d+):/gm)]
      .map(([,name,line,col,code]) => [basename(name),line,col,Number(code)]);
    assert.deepEqual(diagnostics.map(d => d[3]).sort(), codes.toSorted(), source+'\n'+output);
    assert.equal(process.status === 0, !codes.length, output);
    return diagnostics.sort();
  }
  const actual = run(cli);
  if (reference) assert.deepEqual(actual, run(reference), source);
}
try {
  put('store.ts', 'export interface Box { width: number } export const width = 8;');
  check(`import "./store" with {};
import { width, type Box } from "./store" with { driver: /* keep */ "custom", "revision": "two", };
export const box: Box = { width };
export { width as size, type Box as Parcel } from "./store" with { driver: "named" };
export * as store from "./store" with { driver: "star" };`, [], {emit:true});
  const js = read('actual/use.js'), dts = read('actual/use.d.ts');
  for (const text of [js,dts]) {
    assert.match(text, /import "\.\/store" with \{\}/);
    assert.match(text, /driver: \/\* keep \*\/ "custom", "revision": "two"/);
    assert.match(text, /driver: "named"/);
    assert.match(text, /driver: "star"/);
  }
  assert.doesNotMatch(js, /Box|Parcel/);
  assert.match(dts, /type Box as Parcel/);
  check('import { box, type Parcel } from "./actual/use"; const p: Parcel = box;', []);
  check('import type {Box} from "./store" with { fmt:"a", "resolution-mode":"import" }; export type B = Box;', [], {emit:true});
  assert.match(read('actual/use.d.ts'), /import type .*"resolution-mode":"import"/);
  assert.doesNotMatch(read('actual/use.js'), /resolution-mode/);
  check('import "./store" assert { mode:"x" }; export * from "./store" assert { mode:"x" };', [2880,2880]);
  check('import "./store" with { id: 2, flag: false };', [2322,2858,2858]);
  check('export type {Box} from "./store" with { other:"a", "resolution-mode":"bad" };', [1453]);
  check('export * from "./store" with { "resolution-mode":"require" };', [1454]);
  check('import "./store" with {};', [2823], {mode:'node16'});
  check('import "./store" with {};', [2856], {mode:'nodenext'});

  put('assets.d.ts', `declare module "*.packet" with { encoding:"raw" } { const size: number; export default size; }
declare module "*.packet" with { encoding:"text" } { const content: string; export default content; }`);
  const roots = ['assets.d.ts', 'use.ts'];
  check(`import size from "./x.packet" with { encoding:"raw", codec:"fast" };
import text from "./x.packet" with { encoding:"text" };
const sizeCheck: number = size; const wrong: number = text;`, [2322], {roots});
  check('import missing from "./x.packet" with { encoding:"other" };', [2307], {roots});
  check('import missing from "./x.packet";', [2307], {roots});
  put('assets.d.ts', 'declare module "*.packet" { export interface Box {} }');
  check('export {}; declare module "data.packet" with { encoding: "text" } {}', [1551], {roots});
  put('assets.d.ts', `declare module "*.alpha" with { readonly kind:"raw" } {}
declare module "*.beta" with { kind?: "text" } {}
declare module "*.gamma" with { "resolution-mode":"import" } {}
declare module "*.delta" with { kind: number } {}`);
  check('export {};', [1558,1556,1557,1555,2322], {roots});
  console.log('Import attributes, re-exports, ambient patterns and declaration consumers passed');
} finally {
  rmSync(cwd, { force:true, recursive:true });
}
