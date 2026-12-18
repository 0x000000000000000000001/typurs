import assert from 'node:assert/strict';
import { spawnSync } from 'node:child_process';
import { mkdtempSync, readFileSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join, resolve } from 'node:path';
import { fileURLToPath } from 'node:url';

const cli = resolve(process.env.TYPURS || fileURLToPath(new URL('../bin/typurs', import.meta.url)));
const reference = process.argv[2] && resolve(process.argv[2]);
const cwd = mkdtempSync(join(tmpdir(), 'typurs-enum-identity-'));
function invoke(bin, options, status) {
  const args = ['--ignoreConfig', '--pretty', 'false', '--strict', '--module', 'esnext',
    '--moduleResolution', 'bundler', '--target', 'esnext', ...options, 'sample.ts'];
  const p = spawnSync(bin, args, { cwd, encoding: 'utf8', timeout: 10000 });
  assert.ifError(p.error);
  const output = p.stdout + p.stderr;
  assert.equal(p.status, status, output);
  return [...output.matchAll(/^.*?\((\d+),(\d+)\): error TS(\d+):/gm)]
    .map(([, line, col, code]) => [Number(line), Number(col), Number(code)]);
}

function check(source, expected) {
  writeFileSync(join(cwd, 'sample.ts'), source);
  const run = bin => invoke(bin, ['--noEmit'], expected.length ? 2 : 0);
  const result = run(cli);
  assert.deepEqual(result.map(([line, , code]) => [line, code]), expected, source);
  if (reference) assert.deepEqual(result, run(reference));
}

try {
  const header = `namespace Device { export enum Mode { Standby = 4, Ready = 8 } }
namespace Peer { export enum Mode { Ready = 8, Standby = 4, Stop = 16 } }
declare namespace Driver { export enum Mode { Standby, Ready } }
declare namespace Pinned { export enum Mode { Standby = 8, Ready = 4 } }
namespace Flags { export const enum Mode { Standby = 4, Ready = 8 } }
namespace Names { export enum Mode { Standby = "4", Ready = "8" } }`;

  // A complete enum can have opaque numeric members. A single opaque
  // member has no known literal value, even if its position is zero.
  check(header + `
function compatible(a: Device.Mode, b: Driver.Mode, c: Peer.Mode) {
  c = a;
  c = b;
  a = b;
  b = a;
  b = 99;
  const known: Peer.Mode.Ready = Device.Mode.Ready;
}`, []);
  check(header + `
function incompatible(a: Device.Mode, b: Driver.Mode, c: Peer.Mode, d: Flags.Mode) {
  a = c;
  a = d;
  d = a;
  a = Pinned.Mode.Standby;
  b = Names.Mode.Ready;
  const unknown: Device.Mode.Standby = Driver.Mode.Standby;
  const numeric: 0 = Driver.Mode.Standby;
  const key: Driver.Mode.Ready = Driver.Mode.Standby;
}`, Array.from({ length: 8 }, (_, i) => [8 + i, 2322]));

  // The inner binding shadows the spelling used by captured variables,
  // function parameters, qualified annotations and nested type aliases.
  for (const published of [false, true]) {
    const code = published ? 2322 : 2719;
    check(`${published ? 'export ' : ''}enum Phase { Cold, Hot }
declare let outer: Phase;
declare const known: Phase.Hot;
type Frozen = { key: Phase, read(): Phase.Hot };
declare const state: Frozen;
function work(input: Phase) {
  enum Phase { Cold = "c", Hot = "h" }
  function update(p: Phase) {
    outer = p;
    p = outer;
    p = known;
    p = state.key;
    p = state.read();
    p = input;
  }
}
function compatible() {
  enum Phase { Cold, Hot }
  function update(p: Phase) {
    outer = p;
    p = outer;
    p = known;
  }
}`, [[9, code], [10, code], [11, 2322], [12, code], [13, 2322], [14, code]]);
  }

  writeFileSync(join(cwd, 'sample.ts'), `export declare enum Key { A, B, C = 8, D }
export declare const enum Bit { Low, High }`);
  function declarations(bin, dir) {
    assert.deepEqual(invoke(bin, ['--declaration', '--emitDeclarationOnly', '--outDir', dir], 0), []);
    return readFileSync(join(cwd, dir, 'sample.d.ts'), 'utf8').replace(/\s+/g, '');
  }
  const output = declarations(cli, 'out');
  assert.match(output, /enumKey\{A,B,C=8,D\}/);
  assert.match(output, /constenumBit\{Low=0,High=1\}/);
  if (reference) assert.equal(output, declarations(reference, 'ref'));
  // Ambient numeric values are supplied at runtime. Never propagate
  // a made-up ordinal to an initializer or a declaration consumer.
  check(`declare enum Actual { A, B = A, C = A + 1, D = 4 }
declare enum Mixed { A = "literal", B }
const n: 0 = Actual.B;`, [[1, 1066], [1, 1066], [3, 2322]]);
  writeFileSync(join(cwd, 'sample.ts'), `declare enum Actual { A, B }
export enum Clone { A = Actual.A, B = A + 3, C = Actual.B << 1 }`);
  for (const [bin, dir] of [[cli, 'out'], [reference, 'ref']]) {
    if (!bin) continue;
    assert.deepEqual(invoke(bin, ['--declaration', '--outDir', dir], 0), []);
    const emitted = readFileSync(join(cwd, dir, 'sample.js'), 'utf8');
    const text = readFileSync(join(cwd, dir, 'sample.d.ts'), 'utf8');
    assert.match(text.replace(/\s+/g, ''), /enumClone\{A,B,C\}/);
    for (const [a, b] of [[7, 11], [-8, 3]]) {
      const fixture = `const Actual = { A: ${a}, B: ${b} };\n${emitted}`;
      const { Clone } = await import('data:text/javascript;base64,' + Buffer.from(fixture).toString('base64'));
      assert.deepEqual([Clone.A, Clone.B, Clone.C, Clone[a + 3]], [a, a + 3, b << 1, 'B']);
    }
  }
  console.log('Enum identity, lexical captures and ambient member values passed');
} finally {
  rmSync(cwd, { force: true, recursive: true });
}
