import assert from 'node:assert/strict';
import { spawnSync } from 'node:child_process';
import { mkdtempSync, readFileSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { basename, join, resolve } from 'node:path';
import { fileURLToPath } from 'node:url';

const cli = resolve(process.env.TYPURS || fileURLToPath(new URL('../bin/typurs', import.meta.url)));
const reference = process.argv[2] && resolve(process.argv[2]);
const cwd = mkdtempSync(join(tmpdir(), 'typurs-defer-'));
const put = (name, source) => writeFileSync(join(cwd, name), source + '\n');
const read = file => readFileSync(join(cwd, file), 'utf8');

function check(file, source, expected = [], { mode = 'esnext', emit = false, extra = [] } = {}) {
  put(file, source);
  function run(bin) {
    const dir = bin === cli ? 'out' : 'reference';
    const args = ['--ignoreConfig', '--pretty', 'false', '--strict', '--moduleDetection', 'legacy',
      '--target', 'esnext', '--module', mode, ...(emit ? ['--declaration', '--outDir', dir] : ['--noEmit']),
      ...extra, file];
    const p = spawnSync(bin, args, { cwd, encoding: 'utf8', timeout: 15000 });
    assert.ifError(p.error);
    assert.equal(p.signal, null);
    const text = p.stdout + p.stderr;
    const diagnostics = [...text.matchAll(/^(.+?)\((\d+),(\d+)\): (error|message) TS(\d+):/gm)]
      .map(([,name,line,col,kind,code]) => [basename(name), Number(line), Number(col), kind, Number(code)]);
    assert.deepEqual(diagnostics.map(d => d[4]).sort(), expected.toSorted(), source + '\n' + text);
    assert.equal(p.status === 0, expected.length === 0, text);
    return diagnostics.sort();
  }
  const actual = run(cli);
  if (reference) assert.deepEqual(actual, run(reference), source);
}

try {
  put('store.ts', 'export interface Row { title: string }\nexport const size = 8;\nexport default class Store {}');
  check('api.ts', `import /* keep */ defer * as catalog from "./store.js" with { driver: "disk" };
export type Item = catalog.Row;
export const read = () => catalog.size;
export const lazy = import.defer("./store.js", { with: { driver: "disk" } });`, [], { emit: true });
  for (const dir of reference ? ['out','reference'] : ['out']) {
    const js = read(dir + '/api.js');
    assert.match(js, /import \/\* keep \*\/ defer \* as catalog from "\.\/store.js" with/);
    assert.match(js, /import\.defer\("\.\/store.js",/);
    const dts = read(dir + '/api.d.ts');
    assert.match(dts, /import \* as catalog from "\.\/store.js" with/);
    assert.match(dts, /Promise<typeof import\("\.\/store.js"\)>/);
    assert.doesNotMatch(dts, /defer/);
  }
  check('consumer.ts', `import { lazy, type Item } from "./out/api.js";
const row: Item = { title: "title" };
lazy.then(m => {
  const size: number = m.size;
  m.missing;
});`, [2339]);
  check('types.ts', 'import defer * as cache from "./store.js"; export type Row = cache.Row;', [], { emit: true });
  assert.doesNotMatch(read('out/types.js'), /store/);
  assert.match(read('out/types.d.ts'), /import \* as cache/);
  check('script.ts', 'import.defer("./store.js").then(m => m.size);', [], { emit: true });
  assert.match(read('out/script.js'), /^"use strict";/);
  assert.doesNotMatch(read('out/script.js'), /export/);
  check('bindings.ts', `import defer, {size} from "./store.js";
import type from "./store.js";
const values = [defer, type, size];`, [], { emit: true });
  assert.match(read('out/bindings.js'), /import type from/);
  check('types-only.ts', 'import type from from "./store.js"; export type S = from;', [], { emit: true });
  assert.match(read('out/types-only.d.ts'), /import type from from/);
  check('equals.ts', 'import type from = require("./store.js"); export type K = from.Row;', [], { emit: true });
  assert.match(read('out/equals.d.ts'), /import type from = require/);
  check('bad-type.ts', 'import type from from "./store.js"; new from();', [1361]);
  put('value.ts', 'export = "init";');
  check('require.ts', 'import defer = require("./value.js"); const t: string = defer;', [1202, 1203]);
  check('value.cts', 'export = {key:42, state:"ok"};',
    [], { mode: 'nodenext', emit: true, extra: ['--emitDeclarationOnly'] });
  check('consume.cts', `import defer = require("./out/value.cjs");
const count: number = defer.key;
const invalid: boolean = defer.key;`, [2322], { mode: 'nodenext' });
  check('side-effect.ts', 'import defer "./store.js";', [], { emit: true });
  assert.match(read('out/side-effect.js'), /import\s+"\.\/store.js"/);
  check('invalid.ts', `import defer value from "./store.js";
import defer { size } from "./store.js";
import defer from from "./store.js";
import defer * as cache from "./store.js";
cache.missing;
import.defer("./missing.js");
import.defer?.("./store.js").then(m => m.fake);
import.defer(3);
import.defer<string>("./store.js");
import.defer();
import.defer("./store.js", {with:{driver:3}});`, [18058,18059,18058,2339,2307,2339,7036,1326,1450,2322]);
  check('syntax.ts', `import.defer /* comment */;
(import.defer)("bad");
Function(import.defer);
import.defer.unknown;
import.other();
import.other;`, [1005,1005,1005,1005,18061,17012]);
  check('broken.ts', 'import type defer * as records from "./store.js";', [1005,1005,1434]);
  check('broken.ts', 'import defer type * as records from "./store.js";', [1005,1005,1434]);
  check('broken.ts', 'export defer * as records from "./store.js";', [1128,1005,1434]);
  check('broken.ts', 'type R = typeof import.defer("./store.js").Row;', [1005,1005]);
  for (const mode of ['node16', 'nodenext']) {
    const source = `import defer * as archive from "./store.js";
const path = "./store.js";
import.defer(path);
import.defer("./store.js").then(m => m.missing);`;
    check('node.ts', source, [18060,18060,18060,2339], { mode });
    check('node.ts', source, [], { mode, extra: ['--noCheck'] });
  }
  console.log('Deferred imports, contextual bindings, grammar, module modes and declaration consumers passed');
} finally {
  rmSync(cwd, { force: true, recursive: true });
}
