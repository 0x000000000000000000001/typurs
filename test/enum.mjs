import assert from 'node:assert/strict';
import { spawnSync } from 'node:child_process';
import { existsSync, mkdtempSync, readFileSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join, resolve } from 'node:path';
import { fileURLToPath, pathToFileURL } from 'node:url';

const cli = resolve(process.env.TYPURS || fileURLToPath(new URL('../bin/typurs', import.meta.url)));
const cwd = mkdtempSync(join(tmpdir(), 'typurs-enum-'));
function run(source, code, name = code ? 'invalid' : 'colors') {
  writeFileSync(join(cwd, name + '.mts'), source);
  const proc = spawnSync(cli, ['--noEmitOnError', '-d', name + '.mts'], { cwd, encoding: 'utf8', timeout: 10000 });
  assert.ifError(proc.error);
  assert.equal(proc.signal, null);
  const output = proc.stdout + proc.stderr;
  assert.equal(proc.status, code ? 1 : 0, output || source);
  if (code) {
    assert.match(output, new RegExp('TS' + code + ':'));
    assert.ok(!existsSync(join(cwd, 'invalid.mjs')));
  } else assert.equal(output, '');
}

try {
  run([
    'type Start = number;',
    'export enum Mode { Idle, Ready = 0xff, Next, Last = 255, }',
    'export enum Direction { Left = "left", Right = "right" }',
    'export enum Mixed { X = "x", Y = -2, Auto, F = +2.5, G, "quoted key" = 1_000 }',
    'export enum Bases { Hex = 0xAb, Octal = 0o57, Binary = 0b110, Scientific = 1e3 }',
    'export enum Empty {}',
    'enum Local { LocalKey = 9 };',
    'export const start: Start = Local.LocalKey;',
    'export const label: string = Mode[Mode.Ready];',
    'export const choice: Direction = Direction.Right;',
  ].join('\n'));
  const ns = await import(pathToFileURL(join(cwd, 'colors.mjs')));
  assert.deepEqual(ns.Mode, { Idle: 0, Ready: 255, Next: 256, Last: 255, 0: 'Idle', 255: 'Last', 256: 'Next' });
  assert.deepEqual(ns.Direction, { Left: 'left', Right: 'right' });
  assert.deepEqual(ns.Mixed, { X: 'x', Y: -2, Auto: -1, F: 2.5, G: 3.5, 'quoted key': 1000,
    '-2': 'Y', '-1': 'Auto', '2.5': 'F', '3.5': 'G', 1000: 'quoted key' });
  assert.deepEqual(ns.Bases, { Hex: 171, Octal: 47, Binary: 6, Scientific: 1000,
    171: 'Hex', 47: 'Octal', 6: 'Binary', 1000: 'Scientific' });
  assert.deepEqual(ns.Empty, {});
  assert.deepEqual([ns.start, ns.Local, ns.label, ns.choice], [9, undefined, 'Last', 'right']);

  const constants = readFileSync(new URL('./differential/enum-constants.ts', import.meta.url), 'utf8');
  run(constants, 0, 'constants');
  const { Access, Message } = await import(pathToFileURL(join(cwd, 'constants.mjs')));
  assert.deepEqual([Access.All, Access.WithoutWrite, Access.Alias, Access.Next, Access[5]], [7, 5, 5, 6, 'Alias']);
  assert.deepEqual([Access.Top, Access.Signed, Access.Unsigned, Access.Inverse],
    [-2147483648, -1073741824, 2147483648, 2147483647]);
  assert.deepEqual([Access.Wrapped, Access.Fraction, Access.Mixed, Access.Negative, Access.Divided,
    Access.Power, Access.Tiny], [2, 3, 3, -5, 2, 512, 0.125]);
  assert.deepEqual(Message, {
    Prefix: 'item', Item: 'item3', Alias: 'item3', Label: 'item:3', Escaped: 'line\n"quote"',
  });
  const types = readFileSync(join(cwd, 'constants.d.mts'), 'utf8');
  assert.match(types, /WithoutWrite = 5, Alias = 5, Next = 6/);
  assert.match(types, /Signed = -1073741824, Unsigned = 2147483648/);
  assert.match(types, /Label = "item:3"/);

  run('enum class { A, B }', 1359);
  run('enum MissingBrace { A = 12', 1005);
  run('enum Invalid { A = "yes", Missing }', 1061);
  run('enum Invalid { B, B = 2 }', 2300);
  run('enum Invalid { 42 = 4 }', 2452);
  run('enum Invalid { "12" = 5 }', 2452);
  run('enum Invalid { Missing = }', 1109);
  run('enum Invalid { #private }', 18024);
  run('enum Invalid { A = A }', 2565);
  run('enum Invalid { A = false }', 18033);
  run('enum Invalid { A = Invalid.B, B = 2 }', 2651);
  run('enum Invalid { A = Invalid.Missing }', 2339);
  run('enum Invalid { A = "yes", B = A * 3 }', 2362);
  run('enum Invalid { A = "yes", B = 3 & A }', 2363);
  run('enum Invalid { A = -2 ** 3 }', 17006);
  run('enum Invalid { A = 2 << 32 }', 6807);
  run('enum Invalid { A = "a" + 2, B }', 1061);
  run('enum Invalid { A = 1 + }', 1109);
  // A local binding can shadow a global name. Leave external constants
  // unsupported until the evaluator has access to their defining scope.
  run('const Infinity = 3; enum External { A = Infinity }', 90001);
  run('enum NotImplemented { Computed = Math.random() }', 90001);
  run('enum Deep { A = ' + '('.repeat(256) + '1' + ')'.repeat(256) + ' }', 90002);
  const copies = Array.from({ length: 24 }, (_, i) => `x${i + 1} = x${i} + x${i}`);
  run('enum Expansion { x0 = "ab", ' + copies.join(', ') + ' }', 90002);
  run('const enum NotImplemented { A, B }', 90001);
  console.log('Enum forward and reverse mappings, constant expressions, declarations and diagnostics passed');
} finally {
  rmSync(cwd, { force: true, recursive: true });
}
