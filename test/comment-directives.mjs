import assert from 'node:assert/strict';
import { mkdtempSync, readFileSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join, resolve } from 'node:path';
import { fileURLToPath } from 'node:url';
import { check } from '../tools/reference.mjs';

const cli = resolve(process.env.TYPURS || fileURLToPath(new URL('../bin/typurs', import.meta.url)));
const reference = process.argv[2] && resolve(process.argv[2]);
const bad = 'const value: number = "x";';
let count = 0;
function test(source, codes, { files = {}, args = ['--noEmit'], inspect } = {}) {
  const cwd = mkdtempSync(join(tmpdir(), 'typurs-directives-'));
  try {
    for (const [file, text] of Object.entries({ ...files, 'main.ts': source })) {
      writeFileSync(join(cwd, file), text);
    }
    const run = path => check({ path, args: ['--pretty', 'false', '--strict',
      '--skipLibCheck', '--target', 'esnext', '--module', 'esnext', ...args] }, cwd, 'main.ts').result;
    const result = run(cli);
    assert.deepEqual(result.diagnostics.map(d => Number(d.split('TS').at(-1))).sort(), codes.slice().sort(), source);
    assert.equal(result.status === 0, codes.length === 0, source);
    if (inspect) inspect(file => readFileSync(join(cwd, file), 'utf8'));
    if (reference) assert.deepEqual(result, run(reference), source);
    ++count;
  } finally {
    rmSync(cwd, { force: true, recursive: true });
  }
}

test('// @ts-ignore\n' + bad, []);
test('const before = 1; // @ts-ignore: next line\n' + bad, []);
test('/// @ts-expect-error explanation\r\n\t// reason\r\n \r\n' + bad + ' const other: boolean = 0;', []);
test('// @ts-expect-error\n// @ts-expect-error\n' + bad, [2578]);
test('// @ts-expect-error\n/* stops here */\n' + bad, [2578, 2322]);
test('// @ts-ignore\nconst before = 0;\n' + bad, [2322]);
test('/** @ts-expect-error */\n' + bad, []);
test('/* header\n * @ts-expect-error */\nconst n = 1;', [2578]);
test('/* header\n * @ts-expect-error\n */\n' + bad, [2322]);
test('/* @ts-expect-error */ /* @ts-ignore */\nconst n = 1;', []);
test('const s = "💡"; // @ts-expect-error', [2578]);
test('const s = "// @ts-expect-error";\nconst r = /[//] @ts-ignore/;\n' + bad, [2322]);
test('const s = `first\n// @ts-expect-error\nlast`;\n' + bad, [2322]);
test('// @ts-expect-error\nconst broken = ;', [1109]);
test('// @ts-expect-error\nconst re = /a/ii;', []);
test('// @ts-expect-error\n/// <reference path="absent.ts"/>\nconst ok = 0;', [2578]);
test('// @ts-expect-error\nimport { missing } from "./absent";\nexport const ok = 1;', [], {
  args: ['--noEmitOnError', '--outDir', 'out'],
  inspect: read => assert.match(read('out/main.js'), /export const ok\s*=\s*1/),
});
test('/// @TS-nocheck\n// @ts-expect-error\nconst n = 1;\n' + bad, []);
test('// @ts-nocheck\n// @ts-check\n' + bad, [2322]);
test('const before = 1;\n// @ts-nocheck\n' + bad, [2322]);
test('// @ts-nocheck\nconst broken = ;', [1109]);
test('import { value } from "./source";\nconst wrong: string = value;', [2322], {
  files: { 'source.ts': '// @ts-nocheck\nexport ' + bad },
});
test('// @ts-expect-error\nconst n = 1;', [], { args: ['--noEmit', '--noCheck'] });
// Global conflicts are reported after all scripts have been bound. A
// local expectation can cover a local and a project error on one line.
const scripts = { files: { 'first.ts': 'const shared = 1;' },
  args: ['--noEmit', '--moduleDetection', 'legacy', 'first.ts'] };
for (const directive of ['@ts-ignore', '@ts-expect-error', '@ts-nocheck']) {
  test('// ' + directive + '\nconst shared = 2;', [2451], scripts);
}
test('// @ts-expect-error\nconst shared = 2; ' + bad, [2451], scripts);
test('// @ts-expect-error\nconst distinct = 2;', [2578], scripts);
test('// @ts-expect-error\nconst distinct = 2;\nconst shared = 2;', [2451, 2451, 2578], scripts);
console.log('Comment directives passed on ' + count + ' inputs.');
