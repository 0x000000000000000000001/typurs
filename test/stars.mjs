import assert from 'node:assert/strict';
import { spawnSync } from 'node:child_process';
import { mkdtempSync, readFileSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join, resolve } from 'node:path';
import { fileURLToPath, pathToFileURL } from 'node:url';

const cli = resolve(process.env.TYPURS || fileURLToPath(new URL('../bin/typurs', import.meta.url)));
const reference = process.argv[2] && resolve(process.argv[2]);
const cwd = mkdtempSync(join(tmpdir(), 'typurs-stars-'));
const put = (name, body) => writeFileSync(join(cwd, name), body);
const read = name => readFileSync(join(cwd, name), 'utf8');
function run(bin, args, expected = []) {
  const cmd = ['--ignoreConfig', '--module', 'nodenext', '--pretty', 'false', ...args];
  const proc = spawnSync(bin, cmd, { cwd, encoding: 'utf8', timeout: 15000 });
  assert.ifError(proc.error);
  assert.equal(proc.signal, null);
  const output = proc.stdout + proc.stderr;
  const diagnostics = [...output.matchAll(/\(\d+,\d+\): error TS(\d+):/g)];
  assert.deepEqual(diagnostics.map(m => Number(m[1])), expected, output);
  assert.equal(proc.status === 0, !expected.length, output);
  return diagnostics.map(m => m[0]);
}
function check(file, codes = []) {
  const args = ['--noEmit', file];
  const positions = run(cli, args, codes);
  if (reference) assert.deepEqual(positions, run(reference, args, codes), file);
}
function sample(text, codes) {
  put('use.mts', text);
  check('use.mts', codes);
}

try {
  put('source.mts', [
    'interface Secret { n: number }',
    'export interface Box extends Secret {}',
    'export const value = 20;',
    'export function read(input:Box):number { return input.n; }',
    'export default function extra():number { return 2; }',
  ].join('\n'));
  put('left.mts', 'export * from "./source.mjs";');
  put('right.mts', 'export {value, type Box, read} from "./source.mjs";');
  put('types.mts', 'export type * from "./source.mjs";');
  put('names.mts', 'export type {read as fn} from "./source.mjs";');
  put('api.mts', [
    'export type * from "./types.mjs";',
    'export * from "./left.mjs";',
    'export * from "./right.mjs";',
    'export * as library from "./source.mjs";',
    'export type * as shapes from "./source.mjs";',
    'export {fn} from "./names.mjs";',
  ].join('\n'));
  put('main.mts', [
    'import {Box, value, read, library as lib, shapes, fn} from "./api.mjs";',
    'const input:shapes.Box = { n: value };',
    'const other:lib.Box = input;',
    'const last:Box = other;',
    'const get:typeof fn = read;',
    'export const answer = get(last) + lib.value + lib.default();',
  ].join('\n'));
  check('main.mts');
  for (const [out, bin] of [['native', cli], ['reference', reference]]) {
    if (!bin) continue;
    run(bin, ['--declaration', '--outDir', out, 'main.mts']);
    const js = read(out + '/api.mjs');
    assert.match(js, /export \* as library/);
    assert.doesNotMatch(js, /shapes|types\.mjs|names\.mjs/);
    assert.match(read(out + '/types.d.mts'), /export type \* from/);
    assert.match(read(out + '/api.d.mts'), /export type \* as shapes/);
    const entry = await import(pathToFileURL(join(cwd, out, 'main.mjs')));
    assert.equal(entry.answer, 42);
    const library = await import(pathToFileURL(join(cwd, out, 'api.mjs')));
    assert.deepEqual(Object.keys(library), ['library', 'read', 'value']);
  }
  for (const path of ['./', './native/']) {
    const source = 'import {value,read,Box,library as lib,shapes,fn} from "' + path + 'api.mjs";\n';
    sample(source + 'const x:lib.Box = {n:value}; const y:shapes.Box = x; const r:typeof fn = read;', []);
    sample(source + 'const bad:Box = {n:"wrong"};', [2322]);
    sample(source + 'fn({n:1}); shapes.value;', [1362, 1362]);
    sample('import missing from "' + path + 'left.mjs";', [1192]);
    sample('import {Secret} from "' + path + 'left.mjs";', [2305]);
  }
  sample('import type {value} from "./types.mjs"; value;', [1361]);
  sample('import {value} from "./types.mjs"; const n:typeof value = 1;', [2322]);
  sample('type X = import("./left.mjs").Unknown;', [2694]);
  sample('export * from "./missing.mjs";', [2307]);
  sample('export * from "./source.mjs"; const wrong = value;', [2304]);

  // A repeated dependency is not a second conflicting declaration. Direct
  // exports win whether they precede or follow the wildcard declarations.
  put('other.mts', 'export const value = "text"; export interface Box {s:string}');
  put('conflict.mts', [
    'export * from "./source.mjs";',
    'export * from "./other.mjs";',
    'export * from "./other.mjs";',
  ].join('\n'));
  check('conflict.mts', [2308, 2308]);
  put('explicit.mts', 'export {value} from "./other.mjs";\n' + read('conflict.mts') + '\nexport type {Box} from "./source.mjs";');
  sample('import {value,Box} from "./explicit.mjs"; const a:string=value; const b:Box={n:1};', []);
  sample('import {value} from "./explicit.mjs"; const a:number=value;', [2322]);
  console.log('Star exports, type-only and namespace re-exports, diamonds and conflicts passed');
} finally {
  rmSync(cwd, { recursive: true, force: true });
}
