import assert from 'node:assert/strict';
import { spawnSync } from 'node:child_process';
import { mkdtempSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { basename, join, resolve } from 'node:path';
import { fileURLToPath } from 'node:url';

const cli = resolve(process.env.TYPURS || fileURLToPath(new URL('../bin/typurs', import.meta.url)));
const reference = process.argv[2] && resolve(process.argv[2]);
const cwd = mkdtempSync(join(tmpdir(), 'typurs-import-visibility-'));
const put = (name, body) => writeFileSync(join(cwd, name), body);
const flags = ['--ignoreConfig', '--noEmit', '--strict', '--module', 'esnext', '--target', 'esnext', '--skipLibCheck'];
function check(args, expected) {
  function run(bin) {
    const child = spawnSync(bin, ['--pretty', 'false', ...args], { cwd, encoding:'utf8', timeout:15000 });
    assert.ifError(child.error);
    assert.equal(child.signal, null);
    const output = child.stdout + child.stderr;
    const diagnostics = [...output.matchAll(/^(.+?)\((\d+),(\d+)\): error TS(\d+): (.*)$/gm)];
    assert.deepEqual(diagnostics.map(m => Number(m[4])), expected, output);
    assert.equal(child.status === 0, expected.length === 0, output);
    return diagnostics.map(([,file,row,col,code,message]) =>
      [basename(file),row,col,code,...(['2459','2460','2595','2724'].includes(code) ? [message] : [])]);
  }
  const actual = run(cli);
  if (reference) assert.deepEqual(actual, run(reference), args.join(' '));
}
function sample(source, codes = []) {
  put('entry.mts', source);
  check([...flags,'entry.mts'], codes);
}

try {
  // A file without module syntax may still be a module. Exercise both
  // project traversal orders and a command-line override of the project.
  put('local.ts', 'const stamp = 1;');
  put('consumer.ts', 'import { stamp as version } from "./local.js";');
  for (const files of [['local.ts','consumer.ts'],['consumer.ts','local.ts']]) {
    put('tsconfig.json', JSON.stringify({compilerOptions: {
      noEmit: true, module: 'esnext', moduleDetection: 'force', strict: true, skipLibCheck: true,
    }, files}));
    check(['-p','tsconfig.json'], [2459]);
    for (const mode of ['legacy','auto']) check(['-p','tsconfig.json','--moduleDetection',mode], [2306]);
  }
  put('local.mts', 'const stamp = 1;');
  put('entry.mts', 'import {stamp} from "./local.mjs";');
  check([...flags,'--moduleDetection','legacy','entry.mts'], [2306]);
  check([...flags,'--moduleDetection','auto','entry.mts'], [2459]);

  put('vault.mts', `const {key: token} = {key:42};
interface Internal { id: number }
type Handle = Internal;
const cost = 1;
namespace Store { export const id = 1; }
export { cost as price, type Handle as Item };`);
  sample('import { token as secret, type Internal, Store, cost, Handle, absent } from "./vault.mjs";',
    [2459,2459,2459,2460,2460,2305]);
  sample('export { cost as label, token } from "./vault.mjs";', [2460,2459]);
  sample('import {price, type Item} from "./vault.mjs"; const item: Item = {id:price};');
  sample('type X = import("./vault.mjs").Internal;', [2694]);
  put('barrel.mts', 'export * from "./vault.mjs";');
  sample('import {token, cost} from "./barrel.mjs";', [2305,2305]);
  put('renamed.mts', 'export {price as fee} from "./vault.mjs";');
  sample('import {price} from "./renamed.mjs";', [2305]);
  put('renamed.mts', 'import {price as raw} from "./vault.mjs"; export {price as fee} from "./vault.mjs";');
  sample('import {raw} from "./renamed.mjs";', [2460]);
  put('renamed.mts', 'import type {Item as Local} from "./vault.mjs";');
  sample('import type {Local} from "./renamed.mjs";', [2459]);
  put('renamed.mts', 'const count = 1; export {count as counts}; export default function value() {}');
  sample('import {count, UNKNOWN} from "./renamed.mjs";', [2724,2614]);

  put('ambient.d.ts', 'declare module "room" { const tag: string; type Row = number; export { Row as Seat }; }');
  sample('/// <reference path="./ambient.d.ts" />\nimport {tag, Row} from "room";', [2459,2460]);
  put('factory.d.cts', 'declare function build():void; interface Hidden {} export = build;');
  sample('import { build, Hidden } from "./factory.cjs";', [2595,2305]);
  put('a.mts', 'export { x } from "./b.mjs";');
  put('b.mts', 'export { x } from "./a.mjs";');
  check([...flags,'a.mts'], [2303,2303]);
  put('a.mts', 'import type {Hidden} from "./b.mjs"; export interface A { name:string }');
  put('b.mts', 'import type {A} from "./a.mjs"; interface Hidden { parent:A }');
  for (const root of ['a.mts','b.mts']) check([...flags,root], [2459]);
  console.log('Private imports, renamed exports, module detection, ambient modules and cycles passed');
} finally {
  rmSync(cwd, { force:true, recursive:true });
}
