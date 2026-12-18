// Run the same PureScript scanner tests and compare both compiler hosts.
import assert from 'node:assert/strict';
import { spawnSync } from 'node:child_process';
import { mkdirSync, mkdtempSync, readdirSync, readFileSync, rmSync, symlinkSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join, resolve } from 'node:path';
import { fileURLToPath } from 'node:url';
import { main as checkScanner } from '../output/portable/ScannerTest/index.js';
import * as scanner from '../output/portable/Typurs.Scanner/foreign.js';
import { resolvePath } from '../output/portable/Typurs.Project/foreign.js';
import { offsets, position } from '../output/portable/Typurs.NameIndex/foreign.js';

checkScanner();
assert.equal(resolvePath('a')('../'), '');
assert.equal(resolvePath('a')('../../b'), join('..', 'b'));

// A retained prefix can be extended in two directions. Neither the
// tokens nor the sparse regular expression indices may leak across forks.
const raw = scanner.fromText('a\r😀\r\nb\u2028c\u2029');
const first = scanner.appendToken(raw)(0)(1)(1);
const left = scanner.appendToken(scanner.markRegex(first))(2)(4)(2);
const right = scanner.markRegex(scanner.appendToken(first)(6)(7)(3));
assert.equal(scanner.count(raw), 0);
assert.equal(scanner.tokenText(first)(1), '');
assert.equal(scanner.regexAt(first)(0), -1);
assert.equal(scanner.regexAt(left)(0), 1);
assert.equal(scanner.regexAt(right)(0), 2);
assert.equal(scanner.tokenText(left)(1), '😀');
assert.equal(scanner.tokenText(right)(1), 'b');
assert.equal(scanner.positionAt(left)(4), '2,3');
assert.equal(scanner.positionAt(right)(6), '3,1');
assert.equal(scanner.positionAt(raw)(10), '5,1');
assert.equal(scanner.codePoint(raw)(3), -1);
const stopped = scanner.stopAt(first)(2)(1002);
assert.equal(scanner.start(stopped)(1), 2);
assert.equal(scanner.issueCode(first), 0);
assert.equal(scanner.issueCode(stopped), 1002);
const index = offsets(['__proto__', 'x', '😀', 'x']);
assert.deepEqual(['__proto__', 'x', '😀', 'missing'].map(position(index)), [0, 3, 2, -1]);

const native = resolve(process.env.TYPURS || 'bin/typurs');
const portable = fileURLToPath(new URL('../tools/typurs-js.mjs', import.meta.url));
const cwd = mkdtempSync(join(tmpdir(), 'typurs portable '));
const out = join(cwd, 'out');
const write = (name, value) => writeFileSync(join(cwd, name), value);
function run(cli, args) {
  rmSync(out, { recursive: true, force: true });
  const result = spawnSync(cli, args, { cwd, encoding: 'utf8', timeout: 15000 });
  assert.ifError(result.error);
  const { signal, status, stdout, stderr } = result;
  assert.equal(signal, null);
  const files = {};
  if (readdirSync(cwd).includes('out')) {
    for (const name of readdirSync(out)) files[name] = readFileSync(join(out, name));
  }
  return { status, stdout, stderr, files };
}
function compare(args, error) {
  const result = run(native, args);
  assert.deepEqual(run(portable, args), result);
  if (error) {
    assert.notEqual(result.status, 0);
    assert.match(result.stdout + result.stderr, error);
    assert.deepEqual(result.files, {});
  } else {
    assert.equal(result.status, 0, result.stderr);
    assert.deepEqual(Object.keys(result.files).sort(),
      ['main', 'model'].flatMap(name => ['.d.ts', '.js', '.js.map'].map(ext => name + ext)));
  }
}
try {
  const options = { strict: true, module: 'esnext', target: 'esnext', outDir: 'out',
    declaration: true, sourceMap: true };
  write('tsconfig.json', JSON.stringify({ compilerOptions: options, include: ['*.ts'] }));
  write('model.ts', 'export interface Box { value: number }\nexport const box: Box = { value: 42 };');
  const use = "import { box } from './model.js';\r";
  write('main.ts', use + 'export const copy: number = box.value;');
  compare(['--project', '.']);
  write('main.ts', use + '/* 😀 */ const bad: string = box.value;');
  for (const flag of ['--noEmit', '--noEmitOnError']) {
    compare(['--project', 'tsconfig.json', flag], /main\.ts\(2,16\): error TS2322/);
  }
  const explicit = ['--ignoreConfig', '--outDir', 'out', '--module', 'esnext'];
  compare([...explicit, '--moduleResolution', 'node16', 'model.ts'], /TS5110/);
  compare([...explicit, '--emitDeclarationOnly', 'main.ts'], /TS5069/);
  if (process.platform !== 'win32') {
    // Normalize ../ in a reference before resolving the symlink.
    mkdirSync(join(cwd, 'other/nested'), { recursive: true });
    symlinkSync('other/nested', join(cwd, 'link'));
    write('other/types.d.ts', 'type Example = number;');
    write('types.d.ts', 'type Example = string;');
    write('ref.ts', '/// <reference path="link/../types.d.ts" />\nconst v: Example = 1;');
    compare([...explicit, '--noEmit', 'ref.ts'], /ref\.ts\(2,7\): error TS2322/);
    symlinkSync('loop', join(cwd, 'loop'));
    compare(['--project', 'loop'], /TS5058/);
  }
} finally { rmSync(cwd, { recursive: true, force: true }); }
console.log('Portable scanner, project diagnostics and native output bytes agree.');
