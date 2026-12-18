import assert from 'node:assert/strict';
import { existsSync, mkdtempSync, readFileSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join, resolve } from 'node:path';
import { fileURLToPath, pathToFileURL } from 'node:url';
import { check } from '../tools/reference.mjs';

const cli = resolve(process.env.TYPURS || fileURLToPath(new URL('../bin/typurs', import.meta.url)));
const reference = process.argv[2] && resolve(process.argv[2]);
const cwd = mkdtempSync(join(tmpdir(), 'typurs-scanner-'));
const options = ['--ignoreConfig', '--pretty', 'false', '--strict',
  '--module', 'esnext', '--target', 'esnext', '--moduleDetection', 'force'];
const run = (path, file, ...args) => check({ path, args: [...options, ...args] }, cwd, file).result;
function verify(source, errors) {
  writeFileSync(join(cwd, 'use.ts'), source);
  const expected = {
    status: errors.length ? 2 : 0,
    diagnostics: errors.map(([line, column, code]) => `use.ts(${line},${column}) TS${code}`).sort(),
  };
  if (reference) assert.deepEqual(run(reference, 'use.ts', '--noEmit'), expected, source);
  assert.deepEqual(run(cli, 'use.ts', '--noEmit'), expected, source);
  if (errors.length) {
    assert.deepEqual(run(cli, 'use.ts', '--noCheck'), expected, source);
    assert.ok(!existsSync(join(cwd, 'use.js')));
  }
}

try {
  verify('const z = super;', [[1, 16, 1034]]);
  verify('const z = super?.x;', [[1, 16, 1034]]);
  verify('super<T>();', [[1, 6, 2754]]);
  verify('function f(a = super, b = () => super) { return super; }',
    [[1, 21, 1034], [1, 38, 1034], [1, 54, 1034]]);
  verify('class A { super = 1; f() { return this.super; } }\n' +
    'class B extends A { constructor(){super()} g(){ return super.f() + super["f"]() } }', []);
  verify('/* no end', [[1, 10, 1010]]);
  verify('"\\', [[1, 3, 1126]]);
  verify('`\\', [[1, 3, 1126]]);
  verify('"\\u{abcd', [[1, 9, 1126]]);
  verify('"\\u{abcd"', [[1, 9, 1199]]);
  verify('value.\r\n', [[1, 7, 1003]]);
  verify('const x =  \n', [[1, 10, 1109]]);
  verify('🦀 🦀\\ ; \\', [[1, 1, 1127], [1, 4, 1127], [1, 6, 1127], [1, 10, 1127]]);
  verify('f(1, \\', [[1, 6, 1127], [1, 7, 1005]]);
  verify('f(1 \\', [[1, 5, 1127], [1, 6, 1005]]);
  verify('import {x \\', [[1, 11, 1127], [1, 12, 1005]]);
  verify('var v: X<T \\', [[1, 12, 1127]]);
  verify('value = \\;', [[1, 9, 1127]]);
  verify('var arg\\u003', [[1, 8, 1127]]);

  // The unselected sections do not contribute tokens, even if they
  // contain an unfinished comment, a nested quote or an extra brace.
  verify('class A {\r\n<<<<<<< left\r\nx = 1;\r\n=======\r\n/*\r\n>>>>>>> right\r\n}',
    [[2, 1, 1185], [4, 1, 1185], [6, 1, 1185]]);
  verify('<<<<<<< ours\nconst x = ;\n||||||| base\n"\n=======\n}\n>>>>>>> theirs',
    [[1, 1, 1185], [2, 11, 1109], [3, 1, 1185], [5, 1, 1185], [7, 1, 1185]]);
  verify('const x = \r\n<<<<<<< HEAD', [[1, 10, 1109], [2, 1, 1185]]);
  verify('=======\n', [[1, 1, 1185]]);
  verify('const text = `first\n<<<<<<< ours\n=======\n>>>>>>> theirs`;', []);
  verify('/*\n<<<<<<< ignored\n=======\n>>>>>>> ignored\n*/ const x = 1;', []);

  const nel = '\u0085';
  writeFileSync(join(cwd, 'runtime.mts'), `// ${nel} in a comment
export const raw = "${nel}";
export const value = ${nel}42;
export const text = \`a${nel}b\`;
export function test() { return${nel}/${nel}/.test(raw); }
const object = { if() { return 12; } };
export const quotient = object.if() / 4;
export const divided = (value + 2) / 4;
export let ok = 0;
if ((value + 1) === 43) /foo/.test("foo") && ok++;
while (false) /foo/.test("foo");
for (let i = 0; i < 1; i++) /bar/.test("bar") && ok++;`);
  for (const [tool, dir] of [[cli, 'ours'], [reference, 'theirs']]) {
    if (!tool) continue;
    assert.deepEqual(run(tool, 'runtime.mts', '--outDir', dir, '--sourceMap'), { status: 0, diagnostics: [] });
    const output = join(cwd, dir, 'runtime.mjs');
    assert.ok(readFileSync(output, 'utf8').includes('// ' + nel + ' in a comment'));
    const mod = await import(pathToFileURL(output));
    assert.deepEqual([mod.raw, mod.value, mod.text, mod.test(), mod.quotient, mod.divided, mod.ok],
      [nel, 42, 'a' + nel + 'b', true, 3, 11, 2]);
  }
  console.log('Scanner recovery, missing operands, control headers and emitted whitespace passed');
} finally {
  rmSync(cwd, { force: true, recursive: true });
}
