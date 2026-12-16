import assert from 'node:assert/strict';
import { spawnSync } from 'node:child_process';
import { mkdtempSync, readFileSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join, resolve } from 'node:path';
import { fileURLToPath, pathToFileURL } from 'node:url';

const cli = resolve(process.env.TYPURS || fileURLToPath(new URL('../bin/typurs', import.meta.url)));
const reference = process.argv[2] && resolve(process.argv[2]);
const cwd = mkdtempSync(join(tmpdir(), 'typurs-modules-'));
const put = (file, text) => writeFileSync(join(cwd, file), text);
const read = file => readFileSync(join(cwd, file), 'utf8');
const opts = ['--ignoreConfig', '--strict', '--module', 'esnext', '--target', 'esnext', '--pretty', 'false', '--skipLibCheck'];
function run(bin, args, expected) {
  const proc = spawnSync(bin, args, { cwd, encoding: 'utf8', timeout: 10000 });
  assert.ifError(proc.error);
  assert.equal(proc.signal, null);
  const text = proc.stderr + proc.stdout;
  if (expected) {
    assert.notEqual(proc.status, 0, args.join(' '));
    assert.match(text, expected);
  } else {
    assert.equal(proc.status, 0, text);
    assert.equal(text, '');
  }
}
function check(file, error) {
  run(cli, ['--noEmit', file], error);
  if (reference) run(reference, [...opts, '--noEmit', file], error);
}
try {
  put('source.mts', [
    'interface Private { value: number }',
    'export interface Box extends Private {}',
    'export default function read(box: Box): number { return box.value; }',
    'const unit = 1;',
    'export { unit as step };',
  ].join('\n'));
  put('public.mts', [
    'export { type Box as Entry, default as get } from "./source.mjs";',
    'export type { Box } from "./source.mjs";',
    'import { step as increment } from "./source.mjs";',
    'export { increment };',
    'export default increment;',
  ].join('\n'));
  put('main.mts', [
    'import delta, { Entry, get, increment } from "./public.mjs";',
    'interface Private { value: string }',
    'const data: Entry = { value: 40 };',
    'export const total = get(data) + increment + delta;',
  ].join('\n'));
  check('main.mts');
  run(cli, ['-d', '--outDir', 'build', 'main.mts']);
  assert.doesNotMatch(read('build/public.mjs'), /Box|Entry/);
  assert.doesNotMatch(read('build/main.mjs'), /Entry/);
  assert.equal((await import(pathToFileURL(join(cwd, 'build/main.mjs')))).total, 42);
  if (reference) {
    put('consumer.mts', 'import delta, { Entry, get } from "./build/public.mjs"; const n: number = get({value: delta}); const x: Entry = {value: n};');
    run(reference, [...opts, '--noEmit', 'consumer.mts']);
  }
  put('bad.mts', 'import { get } from "./public.mjs"; get({value: "wrong"});');
  check('bad.mts', /TS2322/);
  put('missing.mts', 'export { notHere };');
  check('missing.mts', /TS2304/);
  put('bad.mts', 'export { Missing } from "./public.mjs";');
  check('bad.mts', /TS2614/);
  put('bad.mts', 'import missing from "./main.mjs";');
  check('bad.mts', /TS1192/);
  put('a0.ts', 'export interface Tag { n: number }');
  put('b0.ts', 'export interface Tag { n: string }');
  // Each pair shares both dependencies. A type belongs to its defining module
  // regardless of the number of paths from the entry point to that module.
  for (let i = 1; i <= 20; i++) {
    for (const id of ['a','b']) {
      put(id+i+'.ts', `import type { Tag as A } from "./a${i-1}.js"; import type { Tag as B } from "./b${i-1}.js"; export type Tag = ${id.toUpperCase()};`);
    }
  }
  const graph = 'import type { Tag as L } from "./a20.js"; import type { Tag as R } from "./b20.js"; const x: L = { n: 1 }; const y: R = { n: ';
  put('graph.ts', graph + '"ok" };');
  check('graph.ts');
  put('graph.ts', graph + '2 };');
  check('graph.ts', /TS2322/);
  console.log('Module aliases, default exports, re-exports and shared type dependencies passed');
} finally {
  rmSync(cwd, { recursive: true, force: true });
}
