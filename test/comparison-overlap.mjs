import assert from 'node:assert/strict';
import { mkdtempSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join, resolve } from 'node:path';
import { fileURLToPath } from 'node:url';
import { check } from '../tools/reference.mjs';

const cli = resolve(process.env.TYPURS || fileURLToPath(new URL('../bin/typurs', import.meta.url)));
const reference = process.argv[2] && resolve(process.argv[2]);
const cwd = mkdtempSync(join(tmpdir(), 'typurs-comparisons-'));
const args = ['--ignoreConfig', '--pretty', 'false', '--strict', '--module', 'esnext', '--target', 'esnext',
  '--skipLibCheck', '--moduleDetection', 'force', '--noEmit'];
function verify(text, codes = []) {
  writeFileSync(join(cwd, 'use.ts'), text);
  const run = path => check({ path, args }, cwd, 'use.ts').result;
  const actual = run(cli);
  if (reference) assert.deepEqual(actual, run(reference), text);
  assert.deepEqual(actual.diagnostics.map(d => Number(d.split(' TS')[1])).sort(), codes.toSorted(), JSON.stringify(actual));
  assert.equal(actual.status, codes.length ? 2 : 0);
}
try {
  const values = `
declare const left: { id: 1, title: string }, right: { id: number, title: "x" };
declare const x: { data?: number }, y: { data?: string };
declare const nested: { values: (string | number)[] }, other: { values: (boolean | number)[] };
declare const generic: { run<T>(x: T): T }, concrete: { run(x: string): number };
declare const construct: new <T>(item: T) => T, instantiate: new (x: number) => string;
declare const one: (v?: number) => number, two: (v?: string) => number;
`;
  verify(values + `
left === right;
right <= left;
x != y;
y > x;
switch (nested) { case other: break; }
function related<T, U extends boolean | T>(u: U, t: T) { return u === t; }
concrete === generic;
generic >= concrete;
construct == instantiate;
instantiate <= construct;
one === two;
`);

  // Overlap does not permit assignment in either of these examples.
  verify(values + `
const assign: typeof right = left;
const call: typeof concrete = generic;
`, [2322, 2322]);

  verify(`
function unrelated<T extends string, U extends string>(u: U, t: T) { return u === t; }
declare const fixed: <T>(x: T) => number, disjoint: (x: number) => string;
fixed === disjoint;
fixed < disjoint;
declare const required: { data: number }, wrong: { data: string };
required === wrong;
wrong >= required;
`, [2367, 2367, 2365, 2367, 2365]);

  verify(`
function numeric<T extends string | number>(v: T & number) { v === 1; v === "x"; }
function literal<T extends 1 | 2>(v: T & 1) { v === 2; v === 1; }
function unrestricted<T>(v: T & number) { v === 1; v === "x"; }
function branded<T extends 1 | 2>(v: T & 1 & { tag: true }) { v === 1; v === 2; }
type Empty = {};
function nonNull<T>(v: T & Empty) { v === 2; }
function sized<T>(v: T & { length: number }) { v === "ok"; v === 1; }
function record<T>(v: T & { id: string } & { data: number }) { v === 1; }
`, [2367, 2367, 2367, 2367, 2367, 2367]);

  // Excluding the entire constraint leaves never, which can be
  // compared to any type. A surviving union arm still limits overlap.
  verify(`
function objectBound<T extends object>(v: T & number) { return v === "x"; }
function stringBound<T extends string>(v: T & object) { return v === 1; }
function nullBound<T extends null>(v: T & {}) { return v === true; }
function empty<T extends undefined>(v: {} & T) { return v === 1; }
`);
  verify(`
function mixed<T extends 1 | {}>(v: T & object) { return v === 1; }
function nonNull<T extends 1 | null>(v: T & {}) { v === 1; v === 2; }
`, [2367, 2367]);

  verify(`
declare const sym: symbol, a: string | null, b: unknown;
sym < a;
b <= sym;
sym < (12 + true);
`, [2469, 2469, 2469, 2365]);
  console.log('Checked structural comparisons, generic constraints and operator diagnostics');
} finally {
  rmSync(cwd, { force: true, recursive: true });
}
