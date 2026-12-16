import assert from 'node:assert/strict';
import { spawnSync } from 'node:child_process';
import { existsSync, mkdirSync, mkdtempSync, readFileSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { dirname, join, resolve } from 'node:path';
import { fileURLToPath, pathToFileURL } from 'node:url';

const cli = resolve(process.env.TYPURS || fileURLToPath(new URL('../bin/typurs', import.meta.url)));
const reference = process.argv[2] && resolve(process.argv[2]);
const cwd = mkdtempSync(join(tmpdir(), 'typurs-packages-'));
const project = join(cwd, 'nested project');
const path = name => join(project, name);
function put(name, text) {
  mkdirSync(dirname(path(name)), { recursive: true });
  writeFileSync(path(name), typeof text === 'string' ? text : JSON.stringify(text));
}
const pkg = (name, metadata) => put('node_modules/' + name + '/package.json', metadata);
const lib = (name, source = 'export const value: number;') => put('node_modules/' + name, source);
function run(bin, args, expected = []) {
  const proc = spawnSync(bin, args, { cwd, encoding: 'utf8', timeout: 10000 });
  assert.ifError(proc.error);
  assert.equal(proc.signal, null);
  const output = proc.stdout + proc.stderr;
  const diagnostics = [...output.matchAll(/\((\d+),(\d+)\): error TS(\d+):/g)];
  assert.deepEqual(diagnostics.map(m => Number(m[3])), expected, output);
  assert.equal(proc.status === 0, expected.length === 0, output);
  if (!expected.length) assert.equal(output, '');
  return diagnostics.map(m => m[0]);
}
function check(file, codes = [], flags = []) {
  const args = ['--noEmit', ...flags, ...(file
    ? ['--ignoreConfig', '--module', 'esnext', '--strict', '--pretty', 'false', path(file)]
    : ['-p', project])];
  const positions = run(cli, args, codes);
  if (reference) assert.deepEqual(positions, run(reference, args, codes), file || 'project');
}
function sample(source, codes, flags) {
  put('src/deep/sample.ts', source);
  check('src/deep/sample.ts', codes, flags);
}

try {
  put('tsconfig.json', {
    compilerOptions: { strict: true, module: 'esnext', target: 'esnext', rootDir: 'src', outDir: 'dist', pretty: false },
    files: ['src/deep/main.mts'],
  });
  // The package name and the spelling of the exported subpath must survive emit.
  pkg('@demo/price', {
    type: 'module', types: './hidden.d.ts',
    dependencies: { types: 'nested metadata', other: '1' },
    exports: {
      '.': { require: './hidden.d.ts', import: { types: './dist/api.d.mts', default: './dist/api.mjs' } },
      './*': './hidden.d.ts',
      './units/*': './units/*.js',
      './units/private': null,
      './rate': ['./missing.js', './rate.cjs'],
      './escape': './../outside.d.ts',
    },
  });
  lib('@demo/price/hidden.d.ts', 'export const amount: string;');
  lib('@demo/price/dist/api.d.mts', [
    'import type { Item } from "./model.mjs";',
    'export type { Item } from "./model.mjs";',
    'export function price(input: Item): number;',
  ].join('\n'));
  lib('@demo/price/dist/model.d.mts', 'export interface Item { amount: number }');
  lib('@demo/price/dist/api.mjs', 'export function price(item) { return item.amount * 2; }');
  lib('@demo/price/units/kg.d.ts');
  lib('@demo/price/units/private.d.ts');
  lib('@demo/price/rate.d.cts');
  lib('@demo/outside.d.ts');
  lib('external-source/index.ts', 'export const source = 1;');
  put('src/deep/main.mts', [
    'import { Item, price } from "@demo/price";',
    'import type { value as Rate } from "@demo/price/rate";',
    'import { source } from "external-source";',
    'const input: Item = { amount: 21 };',
    'export const total = price(input);',
  ].join('\n'));
  check('src/deep/main.mts');
  check();
  run(cli, ['-p', project, '-d']);
  const emitted = readFileSync(path('dist/deep/main.mjs'), 'utf8');
  assert.match(emitted, /from "@demo\/price"/);
  assert.doesNotMatch(emitted, /\bItem\b|\bRate\b|external-source/);
  assert.equal((await import(pathToFileURL(path('dist/deep/main.mjs')))).total, 42);
  assert.ok(!existsSync(path('node_modules/external-source/index.js')));
  assert.ok(!existsSync(path('node_modules/external-source/index.d.ts')));

  sample('import {price} from "@demo/price"; price({ amount: "no" });', [2322]);
  sample('import {value} from "@demo/price/units/kg"; const x: number = value;');
  sample('import {value} from "@demo/price/units/private";', [2307]);
  sample('import {value} from "@demo/price/escape";', [2307]);
  sample('import {unknown} from "@demo/price";', [2305]);
  sample('import price from "@demo/price";', [2613]);
  sample('import absent from "external-source";', [1192]);

  // Legacy fields, directory entry points, JS substitution and nearer packages.
  pkg('fields', { types: './wrong.d.ts', typings: './decl' });
  lib('fields/wrong.d.ts', 'export const value: string;');
  lib('fields/decl/index.d.ts');
  pkg('fields/sub', { types: './inner.d.ts' });
  lib('fields/sub/inner.d.ts');
  pkg('legacy', { main: './built.js' });
  lib('legacy/built.d.ts');
  lib('plain/index.d.ts');
  lib('plain/math.d.ts');
  lib('shadow/index.d.ts', 'export const value: string;');
  put('src/node_modules/shadow/index.d.ts', 'export const value: number;');
  put('src/node_modules/plain/index.js', 'export const value = "untyped";');
  put('src/deep/directory/package.json', { types: './lib.d.ts' });
  put('src/deep/directory/lib.d.ts', 'export const value: number;');
  lib('untyped/index.js', 'export const value = 42;');
  lib('@types/untyped/index.d.ts');
  lib('@types/team__tool/index.d.ts');
  lib('@types/team__tool/sub.d.ts');
  const imports = ['fields', 'fields/sub', 'legacy', 'plain', 'plain/math.js', 'shadow',
    'untyped', '@team/tool', '@team/tool/sub', './directory', '@demo/price/rate'];
  sample(imports.map((name, i) =>
    'import {value as v' + i + '} from "' + name + '"; const n' + i + ': number = v' + i + ';'
  ).join('\n'));
  sample('import {value} from "@types/untyped";', [6137]);
  sample('import common from "fields"; const wrong: string = common.value;', [2322]);
  sample('import {default as c} from "@demo/price/rate"; const n: number = c.value;');
  pkg('esm', { type: 'module', types: './dist/index.d.ts' });
  lib('esm/dist/index.d.ts');
  sample('import missing from "esm";', [1192]);
  lib('marker/index.d.ts', 'export const __esModule: boolean; export const value: number;');
  sample('import missing from "marker";', [1192]);
  lib('constants/index.d.ts', 'export const x = 1; export declare const y = "hi";');
  sample('import {x,y} from "constants"; const a:number = x; const b:number = y;', [2322]);

  // The types search also resolves a dependency's private node_modules.
  lib('outer/index.d.ts', 'export {value} from "inner";');
  lib('outer/node_modules/inner/index.d.ts');
  lib('inner/index.d.ts', 'export const value: string;');
  sample('import {value} from "outer"; const wrong: string = value;', [2322]);
  pkg('locked', { exports: { '.': { import: './dist.js', types: './types.d.ts' } } });
  lib('locked/dist.js', 'export const value = 42;');
  lib('locked/types.d.ts');
  lib('locked/hidden.d.ts');
  sample('import {value} from "locked"; const wrong: string = value;', [2322]);
  sample('import {value} from "locked/hidden";', [2307]);
  lib('global/index.d.ts', 'declare const value: number;');
  lib('only-js/index.js', 'export const value = 42;');
  sample('import "only-js";');
  sample([
    'import {a} from "missing-package";',
    'import "missing-package";',
    'import {b} from "only-js";',
    'import {value} from "global";',
  ].join('\n'), [2307, 2882, 7016, 2306]);
  sample('import {a} from "missing-package";', [], ['--noCheck']);
  console.log('Package declarations, exports, @types, diagnostics and emit passed');
} finally {
  rmSync(cwd, { recursive: true, force: true });
}
