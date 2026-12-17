import assert from 'node:assert/strict';
import { spawnSync } from 'node:child_process';
import { mkdirSync, mkdtempSync, readFileSync, realpathSync, rmSync, writeFileSync } from 'node:fs';
import { SourceMap } from 'node:module';
import { tmpdir } from 'node:os';
import { dirname, join, resolve } from 'node:path';
import { fileURLToPath, pathToFileURL } from 'node:url';

const cli = resolve(process.env.TYPURS || fileURLToPath(new URL('../bin/typurs', import.meta.url)));
const compilers = [cli];
if (process.argv[2]) compilers.push(resolve(process.argv[2]));
const cwd = mkdtempSync(join(tmpdir(), 'typurs-dynamic-'));
function put(name, lines) {
  const file = join(cwd, name);
  mkdirSync(dirname(file), { recursive: true });
  writeFileSync(file, lines.join('\n') + '\n');
}
function compile(binary, input, expected = [], extra = ['--noEmit'], mode = 'nodenext') {
  const flags = ['--ignoreConfig', '--target', 'esnext', '--module', mode, '--pretty', 'false', '--strict', '--skipLibCheck'];
  const proc = spawnSync(binary, [...flags, ...extra, input], { cwd, encoding: 'utf8', timeout: 15000 });
  assert.ifError(proc.error);
  assert.equal(proc.signal, null);
  const text = proc.stderr + proc.stdout;
  const actual = [...text.matchAll(/^(.+?)\((\d+),(\d+)\): (error|message) TS(\d+):/gm)].map(([,file,line,column,kind,code]) => {
    assert.equal(file, input, text);
    assert.equal(kind, code === '1450' ? 'message' : 'error', text);
    return [+line, +column, +code];
  });
  assert.equal(proc.status === 0, expected.length === 0, text);
  assert.deepEqual(actual, expected, binary + ' ' + input + '\n' + text);
  if (!expected.length) assert.equal(text, '');
}

try {
  put('api.mts', [
    'export interface Box { title: string }',
    'export const answer = 42;',
    'export function get(item: Box): string {return item.title;}',
    'export default "ok";',
    'export let counter = 0;',
  ]);
  put('use.mts', [
    'export const metadata = import.meta;',
    'export const url = import.meta.url;',
    'export const path = import.meta.resolve("./api.mjs");',
    'export const pending = import("./api.mjs");',
    'export async function fetch() {',
    '  const values = await import("./api.mjs");',
    '  const count: number = values.answer;',
    '  const text: string = values.get({title:"abc"});',
    '  return values;',
    '}',
    'export const load = () => import(`./api.mjs`).then(({ answer }) => answer);',
    'export const delayed = (file: string) => import(file);',
    'import("./api.mjs").then(({ get }) => get({ title: "test" }));',
  ]);
  put('bad.mts', [
    'const action = async () => {',
    '  const { answer, get, missing } = await import("./api.mjs");',
    '  const id: string = answer;',
    '  get({title: 22});',
    '  (await import("./api.mjs")).Box;',
    '  import("./api.mjs").then(m => m.missing);',
    '  return import("./absent.mjs");',
    '};',
    'const a = import();',
    'const b = import(123);',
    'const c = import(null);',
    'const d = import(true, true);',
    'const e = import("./api.mjs", {bad:1});',
    'const f = import("./api.mjs", {with:{type: 7}});',
    'const g = import.meta.unknown;',
    'const h: number = import.meta;',
    'const i = import.meta.resolve(0);',
    'const j = import("./api.mjs",{},3);',
    'const k = import<string>("./api.mjs");',
    'const l = import.other;',
  ]);
  put('namespace.mts', [
    'export { answer as renamed, counter } from "./api.mjs";',
    'export * from "./api.mjs";',
    'const local = 1;',
    'export {local, local as alt};',
  ]);
  put('writes.mts', [
    'import * as other from "./namespace.mjs";',
    'const mod = await import("./namespace.mjs");',
    'mod.counter = 7;',
    'mod.answer = 42;',
    'mod.renamed = 42;',
    'other.counter = 7;',
    'mod.local = 1;',
    'mod.alt = 1;',
    'mod.alt = 7;',
  ]);
  put('options.mts', [
    'const s = import(..."a");',
    'const d = import("./api.mjs", ...[]);',
    'const e = import("./api.mjs", { assert: {type:"x"} });',
    'const g = import("./api.mjs", { with: {type:"x"} });',
    'const k = import("./api.mjs", { with: false });',
    'const u = import("./api.mjs", undefined);',
    'const w = import("./api.mjs", { with: {}, extra: true });',
  ]);
  put('augment.mts', [
    'declare global { interface ImportMeta { env: {flag:boolean} } }',
    'const b: boolean = import.meta.env.flag;',
    'const c: string = import.meta.url;',
    'export const d = import.meta;',
  ]);
  put('local.mts', [
    'interface ImportMeta { error: number }',
    'const b: number = import.meta.error;',
    'const c: string = import.meta.url;',
    'export const d = import.meta;',
  ]);
  put('require.cts', [
    'const esm = import("./api.mjs");',
    'const fail = import("./api");',
    'const file = import.meta.url;',
    'esm.then(m => m.missing);',
  ]);
  put('consumer.mts', [
    'import { pending, fetch, load } from "./out/use.mjs";',
    'const one = await pending;',
    'const two = await fetch();',
    'const value: "ok" = one.default;',
    'const good: string = two.get({ title: "hey" });',
    'const bad: string = await load();',
    'const missing = one.fake;',
  ]);

  // A dynamic call resolves the import condition even in a CommonJS source.
  put('node_modules/split/package.json', [
    '{"name":"split","exports":{"import":"./esm.d.mts","require":"./cjs.d.cts"}}',
  ]);
  put('node_modules/split/esm.d.mts', ['export declare const mode: "esm";']);
  put('node_modules/split/cjs.d.cts', ['export declare const mode: "cjs";']);
  put('split.cts', [
    'import { mode } from "split";',
    'const sync: "cjs" = mode;',
    'import("split").then(m => { const wait: "esm" = m.mode; });',
  ]);
  put('syntax.mts', ['const invalid = import;']);
  put('env.d.ts', ['interface ImportMeta { env: {debug: boolean} }']);
  put('extend.mts', [
    '/// <reference path="./env.d.ts" />',
    'const url: string = import.meta.url;',
    'const dev: boolean = import.meta.env.debug;',
    'const bad: string = import.meta.env.debug;',
  ]);
  put('script.ts', [
    '#!/usr/bin/env node',
    'type Config = import("./api.mjs").Box;',
    'const configured: Config = { title: "title" };',
    'const request = import("./api.mjs");',
  ]);
  put('meta.ts', ['const file = import.meta.url;']);

  for (const [i, binary] of compilers.entries()) {
    const dir = i ? 'reference' : 'out';
    compile(binary, 'use.mts', [], ['--declaration', '--outDir', dir]);
    const file = pathToFileURL(realpathSync(join(cwd, dir, 'use.mjs')));
    const output = await import(file.href);
    assert.equal(output.url, file.href);
    assert.equal(output.path, new URL('./api.mjs', file).href);
    assert.equal((await output.pending).answer, 42);
    assert.equal((await output.fetch()).default, 'ok');
    assert.equal(await output.load(), 42);
    assert.equal((await output.delayed('./api.mjs')).get({ title: 'test' }), 'test');
    const dts = readFileSync(join(cwd, dir, 'use.d.mts'), 'utf8');
    assert.match(dts, /const metadata: ImportMeta/);
    assert.match(dts, /const pending: Promise<typeof import\("\.\/api\.mjs"\)>/);
    assert.match(dts, /function fetch\(\): Promise<typeof import\("\.\/api\.mjs"\)>/);
    assert.match(dts, /const delayed: .*=> Promise<any>/);
    // Both compilers consume typurs declarations and detect invalid uses.
    compile(binary, 'consumer.mts', [[6, 7, 2322], [7, 21, 2339]]);
    compile(binary, 'bad.mts', [
      [2, 24, 2339], [3, 9, 2322], [4, 8, 2322], [5, 31, 2339], [6, 35, 2339],
      [7, 17, 2307], [9, 11, 1450], [10, 18, 7036], [11, 18, 7036], [12, 18, 7036],
      [12, 24, 2559], [13, 32, 2353], [14, 31, 2322], [15, 23, 2339], [16, 7, 2322],
      [17, 31, 2345], [18, 11, 1450], [19, 11, 1326], [20, 18, 17012],
    ]);
    compile(binary, 'writes.mts', [[4, 5, 2540], [6, 7, 2540], [9, 1, 2322]]);
    compile(binary, 'options.mts', [
      [1, 18, 1325], [2, 31, 1325], [3, 33, 2880], [5, 31, 2322], [7, 43, 2353],
    ]);
    compile(binary, 'augment.mts');
    compile(binary, 'local.mts', [[2, 31, 2339]]);
    compile(binary, 'syntax.mts', [[1, 17, 1109]]);
    compile(binary, 'extend.mts', [[4, 7, 2322]]);
    // Dynamic calls and inline types leave a script global. import.meta
    // makes the file a module even when no export survives erasure.
    const build = ['--declaration', '--sourceMap', '--outDir', dir];
    compile(binary, 'script.ts', [], build, 'esnext');
    compile(binary, 'meta.ts', [], build, 'esnext');
    const read = name => readFileSync(join(cwd, dir, name), 'utf8');
    assert.match(read('script.js'), /^#!\/usr\/bin\/env node\n"use strict";/);
    assert.doesNotMatch(read('script.js'), /export/);
    const sourceMap = new SourceMap(JSON.parse(read('script.js.map')));
    const line = read('script.js').split('\n').findIndex(s => s.startsWith('const request'));
    const token = sourceMap.findEntry(line, 6);
    assert.deepEqual([token.originalLine, token.originalColumn], [3, 6]);
    assert.match(read('script.d.ts'), /^#!\/usr\/bin\/env node/);
    assert.match(read('script.d.ts'), /declare const request: Promise<typeof import\("\.\/api\.mjs"\)>/);
    assert.match(read('script.d.ts'), /declare const configured: Config/);
    assert.match(read('meta.js'), /export \{\};/);
    assert.equal(read('meta.d.ts').trim(), 'export {};');
    for (const mode of ['nodenext', 'node16']) {
      compile(binary, 'require.cts', [[2, 21, 2835], [3, 14, 1470], [4, 17, 2339]], ['--noEmit'], mode);
      compile(binary, 'split.cts', [], ['--noEmit'], mode);
    }
  }
  console.log('Dynamic import types, Node conditions, import.meta, declaration consumers and JavaScript execution passed');
} finally {
  rmSync(cwd, { force: true, recursive: true });
}
