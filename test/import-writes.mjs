import assert from 'node:assert/strict';
import { spawnSync } from 'node:child_process';
import { mkdtempSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join, resolve } from 'node:path';
import { fileURLToPath } from 'node:url';

const cli = resolve(process.env.TYPURS || fileURLToPath(new URL('../bin/typurs', import.meta.url)));
const reference = process.argv[2] && resolve(process.argv[2]);
const cwd = mkdtempSync(join(tmpdir(), 'typurs-import-writes-'));
const put = (file, source) => writeFileSync(join(cwd, file), source + '\n');

function check(file, source, expected = [], mode = 'nodenext') {
  put(file, source);
  function run(bin) {
    const p = spawnSync(bin, ['--ignoreConfig', '--noEmit', '--pretty', 'false', '--strict',
      '--moduleDetection', 'legacy', '--module', mode, '--target', 'esnext', file],
      { cwd, encoding: 'utf8', timeout: 15000 });
    assert.ifError(p.error);
    assert.equal(p.signal, null);
    const text = p.stdout + p.stderr;
    const diagnostics = [...text.matchAll(/^(.+?)\((\d+),(\d+)\): error TS(\d+):/gm)]
      .map(([,name,line,col,code]) => [name, Number(line), Number(col), Number(code)]);
    assert.deepEqual(diagnostics.map(d => d[3]).sort(), expected.toSorted(), source + '\n' + text);
    assert.equal(p.status === 0, expected.length === 0, text);
    return diagnostics.sort();
  }
  const actual = run(cli);
  if (reference) assert.deepEqual(actual, run(reference), source);
}

try {
  put('store.ts', `export let count = 0;
export var total = 0;
export const limit: number = 4;
export const box = { value: 1 };
export default { value: 2 };`);
  put('barrel.ts', `export * from "./store";
export * as all from "./store";
export { limit as renamed } from "./store";`);

  // The value's type and the binding used to access it have distinct rules.
  check('mutable.ts', `import * as ns from "./store";
import direct = require("./store");
import data, { box } from "./store";
import { all } from "./barrel";
import * as barrel from "./barrel";
const copy = ns;
let saved: typeof ns = ns;
direct.count++;
copy.total += 1;
saved.count++;
(ns as typeof ns).count++;
ns!.count++;
ns.box.value++; box.value++; data.value++;
all.count++; barrel.all.count++;
const other = barrel;
other.renamed++;
function shadow(ns: typeof direct) { ns.count++; }
namespace Local { const ns = { count: 3 }; ns.count++; }`);

  check('updates.ts', `import * as ns from "./store";
import direct = require("./store");
import { count } from "./store";
import * as barrel from "./barrel";
const copy = ns;
const other = barrel;
const key = "limit";
++((direct.limit));
direct[key] = 2;
direct.limit >>>= 1;
direct.limit ??= 4;
copy.limit--;
other.limit += 1;
ns["count"]++;
({ value: ns.total } = { value: 1 });
for (ns.count of [1]) {}
function nested() { ns.count++; }
namespace Local { ns.total++; }
count++;
direct = direct;
ns = ns;
direct.missing = 2;
copy.count = "bad";`, [...Array(11).fill(2540), 2632, 2632, 2632, 2339, 2322]);

  check('dynamic.ts', `import defer * as ns from "./store";
const lazy = await import("./store");
const copy = ns;
lazy.count++;
copy.count++;
ns.count++;
lazy.limit++;
delete ns.count;
delete ns.limit;`, [2540, 2540, 2790, 2704], 'esnext');

  put('settings.d.cts', `interface Settings {
  count: number;
  readonly limit: number;
  readonly label?: string;
}
declare const settings: Settings;
export = settings;`);
  put('values.d.cts', `declare namespace Values {
  let count: number;
  const limit: number;
}
export = Values;`);
  check('assigned.cts', `import * as ns from "./settings.cjs";
import direct = require("./settings.cjs");
import data from "./settings.cjs";
import values = require("./values.cjs");
const copy = ns;
copy.count++; data.count++; direct.count++; values.count++;
ns.count++;
copy.limit++;
direct.limit++;
data.limit++;
values.limit++;
delete copy.label;`, [2540, 2540, 2540, 2540, 2540, 2704]);

  // Node ESM wraps a concrete CommonJS module. A require-style import
  // sees the declared object, and the inline import type stays unchanged.
  const interop = `import * as ns from "./settings.cjs";
import direct = require("./settings.cjs");
const copy = ns;
copy.default.limit++;
copy.limit++;
copy.count++;
ns.limit++;
ns.count++;
direct.limit++;
const declared: typeof import("./settings.cjs") = copy;
declared.limit++;
declared.default.limit++;`;
  check('interop.mts', interop, [2540, 2540, 2540, 2540, 2540, 2339]);
  check('interop.cts', interop, [2339, 2540, 2540, 2540, 2540, 2540, 2339]);

  put('package.d.ts', `declare module "ambient-options" {
  const values: { readonly limit: number; count: number };
  export = values;
}`);
  check('ambient.mts', `/// <reference path="package.d.ts" />
import * as ns from "ambient-options";
const copy = ns;
copy.default.limit++;
copy.limit++;
copy.count++;
ns.count++;`, [2339, 2540, 2540]);
  put('callable.d.cts', `declare function run(): number;
declare namespace run { const limit: number; let count: number; }
export = run;`);
  check('invoke.cts', `import * as ns from "./callable.cjs";
const copy = ns;
copy.default();
copy.limit++;
ns.count++;
copy.default.limit++;`, [2540, 2540]);
} finally {
  rmSync(cwd, { recursive: true, force: true });
}
