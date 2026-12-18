import assert from 'node:assert/strict';
import { existsSync, mkdtempSync, readFileSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join, resolve } from 'node:path';
import { fileURLToPath } from 'node:url';
import { check } from '../tools/reference.mjs';

const cli = resolve(process.env.TYPURS || fileURLToPath(new URL('../bin/typurs', import.meta.url)));
const reference = process.argv[2] && resolve(process.argv[2]);
const cwd = mkdtempSync(join(tmpdir(), 'typurs-literal-record-'));
const args = ['--ignoreConfig', '--pretty', 'false', '--strict', '--module', 'esnext',
  '--moduleDetection', 'force', '--skipLibCheck', '--target', 'esnext'];
const write = (name, value) => writeFileSync(join(cwd, name), value);
function verify(source, errors, consumer) {
  write('api.ts', source);
  function emit(path, dir) {
    rmSync(join(cwd, dir), { recursive: true, force: true });
    const flags = [...args, '--declaration', '--emitDeclarationOnly', '--noEmitOnError', '--outDir', dir];
    const { result } = check({ path, args: flags }, cwd, 'api.ts');
    assert.equal(existsSync(join(cwd, dir, 'api.d.ts')), !errors, JSON.stringify(result));
    assert.equal(existsSync(join(cwd, dir, 'api.js')), false);
    return result;
  }
  const actual = emit(cli, 'out');
  if (reference) assert.deepEqual(actual, emit(reference, 'expected'), source);
  assert.equal(actual.status, errors ? 1 : 0, JSON.stringify(actual));
  assert.deepEqual(actual.diagnostics.map(d => d.split(' TS')[1]), Array(errors).fill('2322'), source);
  if (!consumer) return;
  const declarations = readFileSync(join(cwd, 'out/api.d.ts'), 'utf8');
  assert.doesNotMatch(declarations, /\bany\b/);
  write('use.ts', 'import * as api from "./out/api.js";\n' + consumer);
  const flags = [...args.filter(a => a !== '--skipLibCheck'), '--noEmit'];
  const { result } = check({ path: reference || cli, args: flags }, cwd, 'use.ts');
  assert.deepEqual(result, { status: 0, diagnostics: [] }, declarations);
}

try {
  // Embed physical CRLF and CR bytes, distinct from the escape sequences
  // used in the literal type annotations and in an escaped template.
  verify('export const pair = `x\r\ny`;\n' +
    'export const single = `x\ry`;\n' +
    'export const escaped = `x\\r\\ny`;\n' +
    'export const continued = `x\\\r\ny`;\n' +
    'export let interpolated: "x\\ny\\nz" = `x\r\n${"y"}\rz`;\n', 0,
    'const a: "x\\ny" = api.pair;\n' +
    'const b: "x\\ny" = api.single;\n' +
    'const c: "x\\r\\ny" = api.escaped;\n' +
    'const d: "xy" = api.continued;\n' +
    'const e: "x\\ny\\nz" = api.interpolated;');
  verify('export let pair: "x\\r\\ny" = `x\r\ny`;', 1);
  verify('export let single: "x\\ry" = `x\ry`;', 1);
  verify('export let escaped: "x\\ny" = `x\\r\\ny`;', 1);

  verify(`export type Keys<K extends string, V> = { [P in K]: V };
export function table<K extends string, L extends K, V>(
  entries: Keys<K, V>, map: Record<K, V>, all: Record<string, V>, part: Record<L, V>
): Record<K, V> {
  const values: { [key: string]: V } = entries;
  map = entries;
  entries = map;
  map = all;
  part = map;
  return map;
}
function finite<K extends 'a' | 'b'>(both: { a: number; b: number }, out: Record<K, number>) {
  out = both;
}`, 0, `const row: api.Keys<"x", number> = {x: 1};
const n: number = api.table<"x", "x", number>(row, row, row, row).x;`);

  verify(`type Fields<K extends string, V> = { [P in K]: V };
function invalid<K extends string, L extends K, A, B>(
  dict: { [key: string]: A }, map: Record<K, A>, other: Record<K, B>,
  fields: Fields<K, A>, part: Record<L, A>, wide: { [P in string]: A }
) {
  map = dict;
  dict = other;
  map = other;
  map = part;
  fields = wide;
}
function finite<K extends "a" | "b">(one: { a: number }, out: Record<K, number>) {
  out = one;
}`, 6);
} finally {
  rmSync(cwd, { force: true, recursive: true });
}
