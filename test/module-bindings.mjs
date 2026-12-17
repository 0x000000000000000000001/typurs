import assert from 'node:assert/strict';
import { spawnSync } from 'node:child_process';
import { mkdirSync, mkdtempSync, readFileSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { basename, join, resolve } from 'node:path';
import { fileURLToPath } from 'node:url';

const cli = resolve(process.env.TYPURS || fileURLToPath(new URL('../bin/typurs', import.meta.url)));
const reference = process.argv[2] && resolve(process.argv[2]);
const cwd = mkdtempSync(join(tmpdir(), 'typurs-module-bindings-'));
const put = (file, source) => writeFileSync(join(cwd, file), source);

function check(source, codes, { files = ['use.ts'], flags = [], emit = false } = {}) {
  put('use.ts', source);
  function run(bin, out) {
    const p = spawnSync(bin, ['--ignoreConfig', '--pretty', 'false', '--strict',
      '--target', 'esnext', '--module', 'esnext', '--moduleResolution', 'bundler',
      ...flags, ...(emit ? ['--declaration', '--outDir', out] : ['--noEmit']), ...files],
    { cwd, encoding: 'utf8', timeout: 15000 });
    assert.ifError(p.error);
    assert.equal(p.signal, null);
    const output = p.stdout + p.stderr;
    const diagnostics = [...output.matchAll(/^(.+?)\((\d+),(\d+)\): error TS(\d+):/gm)]
      .map(([, file, line, col, code]) => [basename(file), Number(line), Number(col), Number(code)])
      .sort();
    assert.deepEqual(diagnostics.map(d => d[3]).sort(), [...codes].sort(), source + '\n' + output);
    assert.equal(p.status, codes.length ? 2 : 0, output);
    return diagnostics;
  }
  const actual = run(cli, 'out');
  if (reference) assert.deepEqual(actual, run(reference, 'reference'), source);
}

try {
  put('lib.ts', `const amount = 42;
interface Row { id: string }
export { amount as "item-count", type Row as "row data", amount as "*", amount as "=" };`);
  put('bridge.ts', String.raw`export { "item-count" as "item total", type "row\u0020data" as "the row" } from "./lib";`);
  check(`import { "item total" as count, type "the row" as Item } from "./bridge";
export const record: Item = { id: "ok" };
export const value: number = count;`, [], { emit: true });
  for (const [file, name] of [['lib', '"item-count"'], ['bridge', '"item total"'], ['use', '"item total"']]) {
    const js = readFileSync(join(cwd, 'out', file + '.js'), 'utf8');
    assert.ok(js.includes(name), js);
    assert.doesNotMatch(js, /row|Row|Item/);
  }
  // Check the emitted declarations as an independent consumer.
  check(`import { value, record } from "./out/use";
const wrong: string = value;
record.missing;`, [2322, 2339]);
  check(`import { "*" as star, "=" as eq } from "./lib";
import * as store from "./lib";
const valid: number = store["item-count"];
const wrong: string = star;
const invalid: string = eq;`, [2322, 2322]);
  check('export { "missing name" as item } from "./lib";', [2305]);
  check('const item = 1; export { "item" as other };', [1003]);

  put('bad.ts', 'export const incorrect: number = "bad";');
  // A syntax error in one file suppresses semantic checks across the program.
  check('import { class, default } from "./lib";', [1003, 1003], { files: ['bad.ts', 'use.ts'] });
  check('import { "item-count" as "invalid" } from "./lib";', [1003], { flags: ['--noCheck'] });
  check('import\nimport {} from "./lib";', [1109], { files: ['use.ts', 'bad.ts'] });
  check('import { 4 as bad } from "./lib";', [1003, 1128, 1434], { files: ['use.ts', 'bad.ts'] });
  check('export { amount as 7n };', [1003, 1128]);
  check('var export; var class;', [1389, 1389, 1005]);
  put('umd.d.ts', 'export const value: number; declare export as namespace Global;');
  check('', [1184], { files: ['umd.d.ts'] });
  put('umd.d.ts', 'export const value: number; static export as namespace Global; const export as namespace Next;');
  check('', [1389], { files: ['umd.d.ts', 'bad.ts'] });
  check('type Item<T> = import(T).Item;', [1141, 2322], { files: ['use.ts', 'bad.ts'] });
  check('type Item<T> = import(T).Item;', [], { flags: ['--noCheck'] });
  check('type Root = import("./missing");', [2307]);
  check('type Root = import("./lib"); type Module = typeof import("./lib");', [1340]);

  put('spaces.ts', 'export const count = 1; export type Name = string;');
  check(`type A = import("./spaces").count;
type B = typeof import("./spaces").Name;
type C = typeof import("./spaces").count;
type D = import("./spaces").Name;`, [2694, 2694]);

  put('box.ts', 'export = class { value = 1 };');
  check(`type Box = import("./box");
declare const instance: Box;
const wrong: string = instance.value;`, [1203, 2322]);
  check('const snapshot = void snapshot;', [2448]);
  check('const snapshot = void snapshot.key;', [2448, 18048]);

  mkdirSync(join(cwd, 'folder'));
  put('folder.ts', 'export const outside = 0;');
  put('folder/index.ts', 'export const inside = 1;');
  put('folder/entry.ts', 'import { inside } from "."; import { inside as value } from "../folder/";');
  check('import { outside } from "./folder";', [], { files: ['use.ts', 'folder/entry.ts'] });
} finally {
  rmSync(cwd, { recursive: true, force: true });
}
