// Only run the enum modules stored in the pinned TypeScript commit. Read
// blobs directly so local edits and untracked files cannot enter the test.
import assert from 'node:assert/strict';
import { execFileSync } from 'node:child_process';
import { copyFileSync, mkdirSync, mkdtempSync, readdirSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { pathToFileURL } from 'node:url';
import { check, checkout, compilers, revision, verifyCheckout } from './reference.mjs';

verifyCheckout();
const pair = compilers();
const nativeVersion = execFileSync(pair.typurs.path, ['--version'], { encoding: 'utf8' });
assert.match(nativeVersion, /^typurs /, 'TYPURS must name a native typurs executable');
const tree = revision + ':packages/typescript/src/enums';
const git = (...args) => execFileSync('git', ['--no-replace-objects', ...args], { cwd: checkout });
const sources = git('ls-tree', '--name-only', '-z', tree).toString().split('\0')
  .filter(name => name.endsWith('.enum.ts')).sort();
assert.equal(sources.length, 35, 'Unexpected enum fixture count for ' + revision);
const modules = sources.map(name => name.slice(0, -3));
const outputs = modules.flatMap(name => [name + '.js', name + '.d.ts']).sort();
const flags = ['--ignoreConfig', '--strict', '--pretty', 'false', '--target', 'esnext', '--module', 'esnext'];
const clean = { status: 0, diagnostics: [] };
const dir = mkdtempSync(join(tmpdir(), 'typurs-upstream-enums-'));

function run(tool, cwd, ...args) {
  const file = args.pop();
  return check({ path: pair[tool].path, args: [...flags, ...args] }, cwd, file).result;
}

try {
  mkdirSync(join(dir, 'src'));
  writeFileSync(join(dir, 'package.json'), '{"type":"module"}');
  for (const name of sources) {
    writeFileSync(join(dir, 'src', name), git('cat-file', 'blob', tree + '/' + name));
  }
  let report;
  if (process.argv[2] === '--bench') {
    const { measureEnums } = await import('../bench/enums.mjs');
    report = measureEnums({pair, dir, sources, outputs, flags, rounds: Number(process.argv[3] ?? 10)});
  } else for (const tool of Object.keys(pair)) {
    const result = run(tool, dir, '--declaration', '--noEmitOnError', '--outDir', tool,
      '--rootDir', 'src', ...sources.map(name => join('src', name)));
    assert.deepEqual(result, clean, tool + ' failed to compile the upstream enum sources');
    assert.deepEqual(readdirSync(join(dir, tool)).sort(), outputs, tool + ' output tree');
  }

  // Use the reference values for both consumers. The full object comparison
  // includes numeric reverse mappings, even when aliases share a value.
  const valid = [];
  const invalid = [];
  const diagnostics = [];
  let members = 0;
  for (const file of modules) {
    const load = tool => import(pathToFileURL(join(dir, tool, file + '.js')).href);
    const expected = await load('tsc');
    const actual = await load('typurs');
    assert.deepEqual({ ...actual }, { ...expected }, file + ' runtime exports');
    assert.equal(Object.keys(expected).length, 1, file + ' must export one enum');
    const [[name, values]] = Object.entries(expected);
    assert.deepEqual(Object.keys(actual[name]), Object.keys(values), name + ' enumeration order');
    const statement = `import { ${name} } from "./${file}.js";`;
    valid.push(statement);
    invalid.push(statement);
    const forward = Object.entries(values).filter(([key]) => String(Number(key)) !== key);
    assert.ok(forward.length > 0, name + ' has no members');
    for (const [key, value] of forward) {
      const access = name + '.' + key;
      const literal = JSON.stringify(value);
      valid.push(`const member${members}: ${name} = ${access};`);
      // Numeric enum members accept their own value. A string enum member
      // is assignable to its string literal in the opposite direction.
      valid.push(typeof value === 'number'
        ? `const value${members}: ${access} = ${literal};`
        : `const value${members}: ${literal} = ${access};`);
      members++;
    }
    const [key, value] = forward[0];
    const wrong = typeof value === 'number' ? 'string' : 'number';
    invalid.push(`const bad${members}: ${wrong} = ${name}.${key};`);
    diagnostics.push(`invalid.ts(${invalid.length},7) TS2322`);
  }

  // Resolve imports against only the emitted .d.ts files. Check each
  // compiler's declarations with both compilers, including an invalid use
  // per enum so a declaration that degenerates to 'any' cannot pass.
  const errors = { status: 2, diagnostics: diagnostics.sort() };
  for (const producer of Object.keys(pair)) {
    const api = join(dir, producer + '-api');
    mkdirSync(api);
    for (const file of modules) {
      copyFileSync(join(dir, producer, file + '.d.ts'), join(api, file + '.d.ts'));
    }
    writeFileSync(join(api, 'valid.ts'), valid.join('\n') + '\n');
    writeFileSync(join(api, 'invalid.ts'), invalid.join('\n') + '\n');
    for (const consumer of Object.keys(pair)) {
      const label = consumer + ' consuming ' + producer;
      assert.deepEqual(run(consumer, api, '--noEmit', 'valid.ts'), clean, label + ' valid use');
      assert.deepEqual(run(consumer, api, '--noEmit', 'invalid.ts'), errors, label + ' invalid use');
    }
  }
  if (report) console.log(JSON.stringify({ ...report, verifiedMembers: members,
    checkedInvalidAssignments: modules.length }, null, 2));
  else console.log(`${modules.length} upstream enum modules and ${members} members match TypeScript 7 at runtime and through declarations`);
} finally {
  rmSync(dir, { recursive: true, force: true });
}
