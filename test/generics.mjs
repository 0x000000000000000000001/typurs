import assert from 'node:assert/strict';
import { spawnSync } from 'node:child_process';
import { copyFileSync, mkdtempSync, readFileSync, rmSync, writeFileSync } from 'node:fs';
import { join, resolve } from 'node:path';
import { tmpdir } from 'node:os';
import { fileURLToPath } from 'node:url';

const cli = resolve(process.env.TYPURS || fileURLToPath(new URL('../bin/typurs', import.meta.url)));
const reference = process.argv[2] && resolve(process.argv[2]);
const cwd = mkdtempSync(join(tmpdir(), 'typurs-generics-'));
function run(bin, args, expected = 0) {
  const cmd = spawnSync(bin, args, { cwd, encoding: 'utf8', timeout: 10000 });
  assert.ifError(cmd.error);
  const text = cmd.stdout + cmd.stderr;
  assert.equal(cmd.status, expected, text);
  return [...text.matchAll(/\((\d+),(\d+)\): error TS(\d+):/g)].map(m => m.slice(1).map(Number));
}
try {
  for (const file of ['core.mts','consumer.mts']) {
    copyFileSync(new URL('./generics/' + file, import.meta.url), join(cwd, file));
  }
  run(cli, ['-d', '--outDir', 'lib', 'core.mts']);
  const decl = readFileSync(join(cwd, 'lib/core.d.mts'), 'utf8');
  assert.match(decl, /^interface Entity /);
  assert.match(decl, /class Holder<T extends Entity = Entity>/);
  assert.match(decl, /get<U extends T = T>\(other: U\): U/);
  const js = readFileSync(join(cwd, 'lib/core.mjs'), 'utf8');
  assert.doesNotMatch(js, /interface|extends|: T|<T|<U/);
  // Only the declaration with the right stem is visible when loading ./lib/core.mjs.
  const ref = ['--noEmit','--ignoreConfig','--strict','--target','esnext','--module','esnext','--pretty','false'];
  run(cli, ['--noEmit', 'consumer.mts']);
  if (reference) run(reference, [...ref, 'consumer.mts']);
  for (const file of ['core', 'lib/core']) {
    const source = [
      `import { type Container, Holder, identify, type List, type Builder, type Transform, type Cache, read } from "./${file}.mjs";`,
      'interface Entity { label: number }',
      'const wrong: Container<number> = {value: 1};',
      'const badList: List<boolean> = [];',
      'const badCall = identify(123);',
      'const badClass = new Holder({ label: 1 });',
      'declare const build: Builder;',
      'declare const transform: Transform;',
      'const things: Cache<string> = { package: 2 };',
      'const item = new build(3);',
      'const noKey = read(item, "missing");',
      'const wrongType: number = transform(read(item, "label"));',
    ].join('\n');
    writeFileSync(join(cwd, 'invalid.mts'), source);
    const issues = run(cli, ['--noEmit', 'invalid.mts'], 2);
    assert.deepEqual(issues.map(x => x[2]), [2344,2344,2345,2322,2322,2345,2345,2322]);
    if (reference) assert.deepEqual(issues, run(reference, [...ref, 'invalid.mts'], 2));
  }
  // An inferred projection of a private interface should emit its resolved public type.
  writeFileSync(join(cwd, 'api.mts'), [
    'import { type Builder, type Transform, read } from "./lib/core.mjs";',
    'declare const build: Builder;',
    'declare const transform: Transform;',
    'const item = new build("ts");',
    'export const label = transform(read(item, "label"));',
    'export const direct = read({a: true, b: "foo"}, "a");',
  ].join('\n'));
  run(cli, ['-d', '--outDir', 'api', 'api.mts']);
  const emitted = readFileSync(join(cwd, 'api/api.d.mts'), 'utf8');
  assert.match(emitted, /const label: string;/);
  assert.match(emitted, /const direct: boolean;/);
  if (reference) run(reference, [...ref, 'api/api.d.mts']);
  console.log('Generic constraints and dependent defaults survive module and declaration boundaries');
} finally {
  rmSync(cwd, { force: true, recursive: true });
}
