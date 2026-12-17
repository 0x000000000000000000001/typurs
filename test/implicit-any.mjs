import assert from 'node:assert/strict';
import { mkdtempSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join, resolve } from 'node:path';
import { fileURLToPath } from 'node:url';
import { check } from '../tools/reference.mjs';

const cli = resolve(process.env.TYPURS || fileURLToPath(new URL('../bin/typurs', import.meta.url)));
const reference = process.argv[2] && resolve(process.argv[2]);
const cwd = mkdtempSync(join(tmpdir(), 'typurs-implicit-'));
const put = (name, source) => writeFileSync(join(cwd, name), source);

function verify(file, codes = [], extra = [], mode = 'esnext') {
  const args = ['--noEmit', '--strict', '--pretty', 'false', '--target', 'esnext',
    '--module', mode, '--moduleDetection', 'legacy', ...extra];
  const run = path => check({path, args}, cwd, file).result;
  const actual = run(cli);
  if (reference) assert.deepEqual(actual, run(reference), file);
  assert.equal(actual.status, codes.length ? 2 : 0, JSON.stringify(actual));
  assert.deepEqual(actual.diagnostics.map(d => Number(d.split(' TS')[1])).sort(), codes.toSorted(), JSON.stringify(actual));
}

try {
  put('ambient.ts', `declare var id;
declare var id;
declare var fixed: any;
declare var fixed;
declare namespace Legacy {
  var key, count: number;
  let value;
  const mode;
}
declare module "unknown-source" {
  var payload;
  export = payload;
}`);
  verify('ambient.ts', [7005, 7005, 7005, 7005, 7005]);

  put('extern.d.ts', 'export declare var raw;\nexport declare const verified: any;');
  put('consumer.ts', 'import {raw, verified} from "./extern";\n[raw, verified];');
  verify('consumer.ts', [7005]);
  verify('consumer.ts', [], ['--skipLibCheck']);

  put('data.ts', `let mutable;
mutable = 1;
const entries = [];
var declared: any;
var asserted = null as any;
export let fixed = null;
export { mutable, entries, declared, asserted };`);
  put('bridge.ts', 'export { mutable as key, entries } from "./data";');
  put('read.ts', `import { key as renamed, entries as entries } from "./bridge";
function shadow(renamed: number) { return renamed; }
const first = entries[0];
renamed;
type Reading = typeof renamed;`);
  verify('read.ts', [7034, 7034, 7005, 7005, 7005]);
  put('typed.ts', `import type { mutable as source } from "./data";
type Probe = typeof source;`);
  verify('typed.ts', [7034, 7005]);
  put('safe.ts', `import { mutable, declared, asserted, fixed } from "./data";
import * as ns from "./data";
function shadow(mutable: number) { return mutable; }
[declared, asserted, fixed, ns.mutable];`);
  verify('safe.ts');
  put('default.ts', 'var value; export default value;');
  put('use.ts', 'import input from "./default"; input; input;');
  verify('use.ts', [7034, 7005, 7005]);
  put('item.ts', 'var pending; export = pending;');
  put('require.ts', 'import local = require("./item"); local;');
  verify('require.ts', [7034, 7005], [], 'nodenext');
  put('fixed.ts', 'export let result = null; result = 1;');
  verify('fixed.ts', [2322]);

  put('captures.ts', `function build() {
  let phase;
  phase = "idle";
  const early = () => phase;
  phase = "done";
  const late = () => phase;
  var key;
  key = 123;
  function read() { type Pending = typeof key; return key; }
  return [early, late, read];
}`);
  verify('captures.ts', [7034, 7005, 7034, 7005, 7005]);
  put('stable.ts', `function build() {
  let empty;
  let declared: any;
  let asserted = "ok" as any;
  var shared;
  const now = (() => shared)();
  shared = 1;
  return () => [empty, declared, asserted, now];
}`);
  verify('stable.ts');
} finally {
  rmSync(cwd, {recursive: true, force: true});
}
