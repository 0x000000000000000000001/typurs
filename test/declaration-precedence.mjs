import assert from 'node:assert/strict';
import { mkdtempSync, readFileSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join, resolve } from 'node:path';
import { fileURLToPath } from 'node:url';
import { check } from '../tools/reference.mjs';

const cli = resolve(process.env.TYPURS || fileURLToPath(new URL('../bin/typurs', import.meta.url)));
const reference = process.argv[2] && resolve(process.argv[2]);
const cwd = mkdtempSync(join(tmpdir(), 'typurs-declaration-precedence-'));
const args = ['--ignoreConfig', '--pretty', 'false', '--strict', '--module', 'esnext',
  '--moduleDetection', 'force', '--target', 'esnext'];

function emit(path, dir) {
  const flags = [...args, '--skipLibCheck', '--declaration', '--emitDeclarationOnly', '--noEmitOnError', '--outDir', dir];
  const { result } = check({ path, args: flags }, cwd, 'api.ts');
  assert.deepEqual(result, { status: 0, diagnostics: [] });
  return readFileSync(join(cwd, dir, 'api.d.ts'), 'utf8').replace(/\s+/g, ' ').trim();
}

try {
  writeFileSync(join(cwd, 'api.ts'), `
export const id = <T>(a: T) => () => a;
export const pass = <T>(f: (x: T) => T) => f;
export const index = <T, K extends keyof T>(source: T, key: K): T[K] => source[key];
export const keys = <T>(xs: (keyof T)[]) => xs;
export function maybe(f: ((n: number) => string) | undefined) { return f; }
export function call(f: (n: number) => number | string) { return f; }
export function tagged(f: (() => string) & { label: string }) { return f; }
export function either(f: ({x: string} | {y: number}) & {z: boolean}) { return f; }
export function callback(cb: ((n: number) => string)[]) { return cb; }
export function constructors(f: (new (n: number) => Date) | undefined) { return f; }
export function conditional<T>(f: (T extends number ? 0 : 1)[]) { return f; }
export function tuples(f: (readonly [string, number])[]) { return f; }
export function values<T extends Record<string, unknown>>(value: T[keyof T][]) { return value; }
`);
  const actual = emit(cli, 'out');
  assert.ok(actual.includes('const id: <T>(a: T) => () => T;'), actual);
  assert.ok(actual.includes('): ((n: number) => string) | undefined;'), actual);
  assert.ok(actual.includes('): (readonly [string, number])[];'), actual);
  assert.ok(actual.includes('): T[keyof T][];'), actual);
  if (reference) {
    assert.equal(actual, emit(reference, 'expected'));
    // Check both directions against the emitted modules with full library checking.
    writeFileSync(join(cwd, 'use.ts'), `
import * as actual from './out/api.js';
import * as expected from './expected/api.js';
const left: typeof actual = expected;
const right: typeof expected = actual;
`);
    const { result } = check({ path: reference, args: [...args, '--noEmit'] }, cwd, 'use.ts');
    assert.deepEqual(result, { status: 0, diagnostics: [] });
  }

  // Distinguish a named default declaration, an assignment and a symbol
  // with an additional namespace declaration.
  for (const [source, expected] of [
    ['export default function fn(i: number) { return i; }', 'export default function fn(i: number): number;'],
    ['export default interface User { id: string; }', 'export default interface User { id: string; }'],
    ['interface Private { value: number; } export default class Thing { x?: Private; }',
      'interface Private { value: number; } export default class Thing { x?: Private; } export {};'],
    ['class Alias {} export default Alias;', 'declare class Alias { } export default Alias;'],
  ]) {
    writeFileSync(join(cwd, 'api.ts'), source);
    assert.equal(emit(cli, 'out'), expected);
    if (reference) assert.equal(emit(reference, 'expected'), expected);
  }

  writeFileSync(join(cwd, 'api.ts'), 'export default function run() {} run.stop = true;');
  const merged = emit(cli, 'out');
  assert.match(merged, /declare namespace run/);
  assert.doesNotMatch(merged, /export default function/);
  if (reference) {
    emit(reference, 'expected');
    const { result } = check({ path: reference, args: [...args, '--noEmit'] }, cwd, 'use.ts');
    assert.deepEqual(result, { status: 0, diagnostics: [] });
  }
} finally {
  rmSync(cwd, { recursive: true, force: true });
}
