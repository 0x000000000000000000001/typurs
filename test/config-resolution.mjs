import assert from 'node:assert/strict';
import { spawnSync } from 'node:child_process';
import { existsSync, mkdirSync, mkdtempSync, readFileSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { basename, dirname, join, resolve } from 'node:path';
import { fileURLToPath } from 'node:url';

const cli = resolve(process.env.TYPURS || fileURLToPath(new URL('../bin/typurs', import.meta.url)));
const reference = process.argv[2] && resolve(process.argv[2]);
const cwd = mkdtempSync(join(tmpdir(), 'typurs-config-'));
const path = name => join(cwd, name);
function put(name, value) {
  mkdirSync(dirname(path(name)), { recursive: true });
  writeFileSync(path(name), typeof value === 'string' ? value : JSON.stringify(value, null, 2));
}
function run(bin, args, expected) {
  const proc = spawnSync(bin, ['--pretty', 'false', '-p', 'app', ...args], { cwd, encoding: 'utf8', timeout: 15000 });
  assert.ifError(proc.error);
  assert.equal(proc.signal, null);
  const output = proc.stdout + proc.stderr;
  const diagnostics = [...output.matchAll(/^(?:(.+)\((\d+),(\d+)\): )?error TS(\d+):/gm)];
  assert.deepEqual(diagnostics.map(m => Number(m[4])), expected, output);
  assert.equal(proc.status === 0, expected.length === 0, output);
  return diagnostics.map(([,file,row,col,code]) => [basename(file || ''),row,col,code]);
}
const options = { strict: true, module: 'esnext', target: 'esnext', rootDir: '..', types: [], noEmit: true };
const entry = 'app/source/src/main.mts';
const pkg = 'app/node_modules/@scope/preset/';
function config(bases, extra = {}) {
  put('app/tsconfig.json', { extends: bases, compilerOptions: { ...options, ...extra }, files: ['source/src/main.mts'] });
}
function verify(expected = [], args = []) {
  const actual = run(cli, args, expected);
  if (reference) assert.deepEqual(actual, run(reference, args, expected));
}
function use(specifier, value) {
  put(entry, 'import { value } from "' + specifier + '";\nconst selected: ' + value + ' = value;');
}
const marker = n => ({ compilerOptions: { paths: { marker: ['${configDir}/data/value' + n] } } });
try {
  for (let i = 1; i <= 5; i++) put('app/data/value' + i + '.ts', 'export const value = ' + i + ';');
  put(pkg + 'tsconfig.json', marker(1));
  put(pkg + 'base.json', marker(2));
  put(pkg + 'nested/template.json', marker(3));
  put(pkg + 'nested/tsconfig.json', marker(4));
  put(pkg + 'child.json', { extends: './base' });
  put(pkg + 'node_modules/common/tsconfig.json', marker(5));
  put(pkg + 'shared.json', { extends: 'common' });
  put(pkg + 'package.json', { tsconfig: './base' });

  function select(base, value) {
    config(base);
    use('marker', value);
    verify();
  }
  select('@scope/preset', 2);
  select('@scope/preset/child.json', 2);
  select('@scope/preset/shared', 5);
  select('@scope/preset/nested', 4);
  select(['@scope/preset/nested', '@scope/preset/nested/template'], 3);
  put(pkg + 'package.json', { tsconfig: './missing.json', main: './base.json' });
  select('@scope/preset', 1);

  // Exports take priority over the tsconfig field. The first matching
  // condition with an available file wins, regardless of app.module.
  put(pkg + 'package.json', { tsconfig: './base.json', exports: {
    '.': { import: './base.json', node: { require: './nested/template.json' }, default: './tsconfig.json' },
    './templates/*': ['./missing/*.json', './nested/*.json'],
    './version': { 'types@>=8': './base.json', 'types@>=7': './nested/tsconfig.json', default: './tsconfig.json' },
    './hidden': null
  } });
  select('@scope/preset', 3);
  select('@scope/preset/templates/template', 3);
  select('@scope/preset/version', 4);
  put(entry, 'export const ok = true;');
  for (const hidden of ['@scope/preset/base.json', '@scope/preset/hidden']) {
    config(hidden);
    verify([6053]);
  }
  put('node_modules/@scope/preset/base.json', marker(5));
  select('@scope/preset/base.json', 5);
  put('app/package.json', { name: 'local', exports: { './config': './local.json' }, imports: { '#config': './local.json' } });
  put('app/local.json', marker(4));
  select('local/config', 4);
  select('#config', 4);
  put('app/node_modules/chain/tsconfig.json', { extends: 'missing' });
  put(entry, 'export const ok = true;');
  for (const [base, errors] of [
    ['chain', [6053]], [['absent', false, '@scope/preset', 'missing'], [6053, 5024, 6053]],
    ['', [18051]], [true, [5024]], ['./absent', [6053]], ['./absent.json', [5083]]
  ]) {
    config(base);
    verify(errors);
  }
  put('app/node_modules/chain/tsconfig.json', { extends: 'chain' });
  config('chain');
  verify([18000]);

  // A virtual directory tree changes lookup without expanding the file list.
  put('app/generated/src/item.ts', 'export const value = 1;');
  put('app/generated/item.ts', 'export const value = 2;');
  put('app/generated/src/unused.ts', 'const invalid: number = "skip";');
  put('app/other/src/item.ts', 'export const value = 3;');
  put('app/node_modules/shared/tsconfig.json', { compilerOptions: {
    rootDirs: ['${configDir}/source', '${configDir}/generated', '${configDir}/other']
  } });
  config('shared');
  use('./item.js', 1);
  verify();
  verify([2307], ['--rootDirs', 'null']);
  verify([6064], ['--rootDirs', 'source,generated']);
  config('shared', { rootDirs: ['source', 'other', 'generated'] });
  use('./item.js', 3);
  verify();
  config('shared', { rootDirs: ['source', 'generated', 'source/src'] });
  use('./item.js', 2);
  verify();
  config('shared', { rootDirs: null });
  verify([2307]);
  config('shared', { rootDirs: ['source', 42, 'generated'] });
  use('./item.js', 1);
  verify([5024]);
  config('shared', { module: 'nodenext' });
  verify();
  use('./item', 1);
  verify([2834]);
  put('app/source/src/item.ts', 'export const value = 4;');
  config('shared');
  use('./item.js', 4);
  verify();

  put(entry, 'export {value} from "./feature.js";');
  put('app/generated/src/feature.ts', 'export const value = 1;');
  config('shared', { rootDir: '.', noEmit: false, declaration: true });
  for (const [bin, dir] of [[cli, 'out'], [reference, 'expected']]) {
    if (!bin) continue;
    run(bin, ['--outDir', dir], []);
    for (const file of ['source/src/main.mjs', 'source/src/main.d.mts']) {
      assert.match(readFileSync(path(dir + '/' + file), 'utf8'), /['"]\.\/feature\.js['"]/);
    }
    assert.ok(existsSync(path(dir + '/generated/src/feature.js')));
    assert.ok(!existsSync(path(dir + '/generated/src/unused.js')));
  }
  console.log('Package configs, inheritance diagnostics, virtual directories and emitted specifiers passed');
} finally {
  rmSync(cwd, { recursive: true, force: true });
}
