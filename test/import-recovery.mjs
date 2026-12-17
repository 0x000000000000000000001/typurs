import assert from 'node:assert/strict';
import { spawnSync } from 'node:child_process';
import { existsSync, mkdtempSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { basename, join, resolve } from 'node:path';
import { fileURLToPath } from 'node:url';

const cli = resolve(process.env.TYPURS || fileURLToPath(new URL('../bin/typurs', import.meta.url)));
const reference = process.argv[2] && resolve(process.argv[2]);
const cwd = mkdtempSync(join(tmpdir(), 'typurs-import-recovery-'));
const put = (name, body) => writeFileSync(join(cwd, name), body);
function check(source, expected, options = {}, entry = 'main.mts') {
  put('tsconfig.json', JSON.stringify({
    compilerOptions: { strict: true, module: 'esnext', target: 'esnext', noEmit: true, types: [], ...options },
    files: [entry]
  }));
  put(entry, source);
  function run(bin) {
    const proc = spawnSync(bin, ['--pretty', 'false', '--project', '.'], { cwd, encoding: 'utf8', timeout: 15000 });
    assert.ifError(proc.error);
    assert.equal(proc.signal, null);
    const output = proc.stdout + proc.stderr;
    const diagnostics = [...output.matchAll(/^(.+?)\((\d+),(\d+)\): error TS(\d+): (.*)$/gm)];
    assert.deepEqual(diagnostics.map(m => Number(m[4])), expected, output);
    assert.equal(proc.status === 0, expected.length === 0, output);
    return diagnostics.map(([,file,row,col,code,message]) =>
      [basename(file),row,col,code,...(code === '2846' ? [message] : [])]);
  }
  const actual = run(cli);
  if (reference) assert.deepEqual(actual, run(reference));
}
try {
  const unrelated = '\nconst unrelated: number = "broken";';
  put('both.ts', 'export const rate = 1; const hidden = 1;');
  put('both.d.ts', 'export declare const rate: 2;');
  put('types.d.ts', 'export declare const rate: 3;');
  put('es.mts', 'export const rate = 1;');
  for (const [name, options] of [['./both.d.ts', {}], ['both.d.ts', { paths: { '*': ['./*'] } }]]) {
    check('import {rate} from "' + name + '";\nconst n:2=rate;' + unrelated, [2846, 2322, 2322], options);
  }
  check('import {rate} from "./types.ts"; export const n:1=rate;', [5097, 2322]);
  check('import {rate} from "./es.mjs"; const n:2=rate;', [1479, 2322], { module: 'node16' }, 'main.cts');
  check('import "./missing.js";' + unrelated, [2882, 2322]);
  check('export {notHere} from "./missing.js"; notHere;' + unrelated, [2307, 2304, 2322]);
  check('import {absent as key, rate} from "./both.js"; const n:string=rate; key();' + unrelated, [2305, 2322, 2322]);
  check('import {hidden} from "./both.js"; hidden();' + unrelated, [2459, 2322]);
  put('keywords.ts', 'export class Token {} export { Token as default, Token as await, Token as yield };');
  check('import {await as get, yield as set} from "./keywords.js"; export {get as await, set as yield};', []);
  check('export {await, yield as private} from "./keywords.js";', []);
  check('import {Token as eval, yield as arguments} from "./keywords.js";', []);
  check('import {await, yield} from "./keywords.js";', [1262, 1214]);
  check('import await, {Token as private} from "./keywords.js";', [1262, 1214]);
  check('import * as await from "./keywords.js";', [1262]);
  check('import type {Token as await} from "./keywords.js";', [1262]);
  check('import {type Token as interface} from "./keywords.js";', [1214]);
  check('import await = require("./keywords.js");', [1202, 1262]);
  check('export * as yield from "./keywords.js";', [1214]);
  check('import {Token as await} from "./keywords.js";' + unrelated, [1262, 2322]);
  check('import {Token as await} from "./keywords.js";', [], { noCheck: true });
  const owner = 'namespace Owner { export const value = 1; } ';
  check(owner + 'import await = Owner.value; export {};', [1262]);
  check(owner + 'namespace Inner { import await = Owner.value; } export {};', []);
  check(owner + 'import await = Owner.value;', [], { moduleDetection: 'legacy' }, 'main.ts');
  check(owner + 'import yield = Owner.value;', [1212], { moduleDetection: 'legacy' }, 'main.ts');
  check(owner + 'import yield = Owner.value; export {};', [1214], { moduleDetection: 'legacy' }, 'main.ts');
  put('as.ts', 'export class Token {} export { Token as type, Token as as };');
  check('import {type as} from "./as.js"; const value = as;', [1361]);
  check('import {type as as} from "./as.js"; const value = as;', []);
  check('import {type as as await} from "./as.js";', [1262]);
  check('import type = require("./as.js");', [1202]);
  check(owner + 'import type = Owner.value; export {};', []);
  check('import type {type as as local} from "./as.js";', [2206]);
  check('export type {type Token} from "./as.js";', [2207]);
  const missing = 'import {absent as item} from "./missing.js";\n';
  check(missing + 'type T=item<string>; type U=item.Child; item[0].method<string>();' + unrelated, [2307, 2322]);
  check(missing + 'type T=item<Unknown>; const n=missingName;' + unrelated, [2307, 2304, 2304, 2322]);
  check(missing + 'function f(item: string) { const n: number = item; } item=3;', [2307, 2322, 2632]);
  check('import type * as item from "./missing.js"; type T=item.X<number>; item.method();' + unrelated, [2307, 1361, 2322]);
  check('import * as item from "./missing.js"; import Alias=item.Inner; type T=Alias;' + unrelated, [2307, 2322]);
  check('type T=import("./both.js").Absent<number>;' + unrelated, [2694, 2322]);
  check('declare const item:any; item.method<string>();', [2347]);
  check(missing + unrelated, [], { noCheck: true });
  check(missing + unrelated, [2307, 2322], { noEmit: false, noEmitOnError: true, outDir: 'out' });
  assert.ok(!existsSync(join(cwd, 'out', 'main.mjs')));
  console.log('Import errors preserve resolved names and independent type diagnostics');
} finally {
  rmSync(cwd, { recursive: true, force: true });
}
