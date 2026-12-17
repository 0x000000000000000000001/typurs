// Run from outside the configured project to distinguish paths anchored at
// the cwd, the declaring config, the final config and the importing file.
import assert from 'node:assert/strict';
import { spawnSync } from 'node:child_process';
import { existsSync, mkdirSync, mkdtempSync, readFileSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { basename, dirname, join, resolve } from 'node:path';
import { fileURLToPath } from 'node:url';

const cli = resolve(process.env.TYPURS || fileURLToPath(new URL('../bin/typurs', import.meta.url)));
const reference = process.argv[2] && resolve(process.argv[2]);
const cwd = mkdtempSync(join(tmpdir(), 'typurs-paths-'));
const path = name => join(cwd, name);
function put(name, value) {
  mkdirSync(dirname(path(name)), { recursive: true });
  writeFileSync(path(name), typeof value === 'string' ? value : JSON.stringify(value, null, 2));
}
function run(bin, args, expected) {
  const proc = spawnSync(bin, ['--pretty', 'false', '-p', 'app', ...args], {cwd, encoding: 'utf8', timeout: 15000});
  assert.ifError(proc.error);
  assert.equal(proc.signal, null);
  const output = proc.stdout + proc.stderr;
  const diagnostics = [...output.matchAll(/^(?:(.+)\((\d+),(\d+)\): )?error TS(\d+):/gm)];
  assert.deepEqual(diagnostics.map(m => Number(m[4])), expected, output);
  assert.equal(proc.status === 0, expected.length === 0, output);
  return diagnostics.map(([, file, line, column, code]) => [basename(file || ''), line, column, code]);
}
function verify(expected = [], args = []) {
  const actual = run(cli, args, expected);
  if (reference) assert.deepEqual(actual, run(reference, args, expected));
}
const options = { strict: true, module: 'esnext', target: 'esnext', noEmit: true, rootDir: '..' };
function config(paths, extra = {}, bases, files = ['src/main.mts']) {
  put('app/tsconfig.json', { extends: bases, compilerOptions: { ...options, paths, ...extra }, files });
}
const sample = (name, value) => 'import { id } from "' + name + '"; const n: ' + value + ' = id;';
const main = (name, value) => put('app/src/main.mts', sample(name, value));
try {
  put('app/lib/value.ts', 'export const id = 1;');
  put('app/lib/nested/data.ts', 'export const id = 2;');
  put('app/src/value.ts', 'export const id = 3;');
  put('app/lib/dir/index.ts', 'export const id = 4;');
  put('app/lib/dir.ts', 'export const id = 5;');
  put('app/node_modules/local-pkg/package.json', { types: 'index.d.ts' });
  put('app/node_modules/local-pkg/index.d.ts', 'export declare const id: 6;');
  put('base/lib/value.ts', 'export const id = 7;');

  config({
    '*': ['./src/value'],
    '@data/*': ['./missing/*', './lib/*'],
    '@data/ref/*/key': ['./lib/*'],
    '@data/value': ['./lib/nested/data.ts'],
    '@alias/*': ['./lib/value'],
    '@alias/*post': ['./src/value'],
    '@dir': ['./lib/dir/'],
    'local-pkg': ['./missing'],
    '#value': ['./lib/value.js'],
    './value': ['./lib/value']
  });
  for (const [name, value] of [
    ['@data/value', 2], ['@data/nested/data', 2], ['@data/ref/value/key', 1],
    ['@alias/post', 1], ['#value', 1], ['@dir', 4], ['local-pkg', 6], ['./value', 3]
  ]) {
    main(name, value);
    verify();
  }
  main('@data/missing', 1);
  verify([2307]); // A miss must not try the less specific "*" pattern.
  main('local-pkg', 1);
  config({ 'local-pkg': ['./lib/value'] });
  verify();
  main('value', 1);
  config({ value: ['./lib/value'] }, { module: 'nodenext' });
  verify([2307]);
  put('app/src/main.cts', sample('value', 1));
  config({ value: ['./lib/value'] }, { module: 'nodenext' }, undefined, ['src/main.cts']);
  verify();
  config({ value: ['./lib/value.js'] }, { module: 'nodenext' });
  verify();
  config({ '*': ['./lib/*'] });
  main('value.ts', 1);
  verify([5097]);
  main('value.d.ts', 1);
  verify([2846]);
  config({ '*.d.ts': ['./lib/*.d.ts'] });
  verify();

  put('base/root.json', { compilerOptions: { paths: { shared: ['./lib/value'], app: ['${configDir}/lib/value'] } } });
  put('base/other.json', { compilerOptions: { paths: { other: ['./lib/value'] } } });
  put('base/layer.json', { extends: './root' });
  const bases = ['../base/other', '../base/layer'];
  config(undefined, {}, bases);
  main('shared', 7);
  verify();
  verify([2307], ['--paths', 'null']);
  main('app', 1);
  verify();
  main('other', 7);
  verify([2307]);
  main('shared', 1);
  config({ shared: ['./lib/value'] }, {}, bases);
  verify();
  for (const cleared of [{}, null]) {
    config(cleared, {}, bases);
    verify([2307]);
  }
  put('app/tsconfig.json', `{
    // Path patterns and substitutions accept trailing commas.
    "compilerOptions": {"module":"esnext","noEmit":true,"paths":{"shared":["./lib/value",],}},
    "files": ["src/main.mts"]
  }`);
  verify();

  put('app/src/main.mts', 'export const n = 1;');
  for (const [paths, expected] of [
    [true, [5024]], [[], [5024]], [{ a: 'str' }, [5063]], [{ a: [] }, [5066]],
    [{ 'x**': ['./v**', 'lib/*'] }, [5061, 5062, 5090]], [{ a: [12] }, [5066]]
  ]) {
    config(paths);
    verify(expected);
  }
  config({}, { baseUrl: [] });
  verify([5024]);
  config({ a: ['lib/value'] }, { baseUrl: '.', ignoreDeprecations: '6.0' });
  verify([5090, 5102]);
  config({}, { baseUrl: '.' });
  verify([], ['--baseUrl', 'null']);
  verify([6064], ['--paths', '{}']);
  put('base/invalid.json', { compilerOptions: { paths: { a: ['lib/x'] } } });
  config(undefined, {}, '../base/invalid');
  verify([5090]);
  config({}, {}, '../base/invalid');
  verify();
  put('base/invalid.json', { compilerOptions: { paths: true } });
  verify([5024]);

  // Invalid effective mappings block semantic diagnostics, whereas a
  // malformed option keeps ordinary type checking enabled.
  put('app/src/main.mts', 'export const n: string = 1;');
  config({ a: ['bad'] }, { noEmit: false, noEmitOnError: true, rootDir: '.' });
  verify([5090], ['--outDir', 'invalid']);
  assert.ok(!existsSync(path('invalid/src/main.mjs')));
  config(true);
  verify([2322, 5024]);

  // Record both the graph loaded by resolution and the emitted specifiers.
  put('app/src/main.mts', 'export { id } from "@app/value";');
  config({ '@app/*': ['./lib/*'] }, { rootDir: '.', noEmit: false, declaration: true });
  for (const [bin, dir] of [[cli, 'out'], [reference, 'expected']]) {
    if (!bin) continue;
    run(bin, ['--outDir', dir], []);
    for (const file of ['src/main.mjs', 'src/main.d.mts']) {
      assert.match(readFileSync(path(dir + '/' + file), 'utf8'), /['"]@app\/value['"]/);
    }
    for (const file of ['lib/value.js', 'lib/value.d.ts']) assert.ok(existsSync(path(dir + '/' + file)), file);
  }
  console.log('Project path mappings, inheritance, diagnostics and emit passed');
} finally {
  rmSync(cwd, { recursive: true, force: true });
}
