import assert from 'node:assert/strict';
import { mkdtempSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join, resolve } from 'node:path';
import { fileURLToPath } from 'node:url';
import { check } from '../tools/reference.mjs';

const cli = resolve(process.env.TYPURS || fileURLToPath(new URL('../bin/typurs', import.meta.url)));
const reference = process.argv[2] && resolve(process.argv[2]);
const cwd = mkdtempSync(join(tmpdir(), 'typurs-field-lookup-'));
const args = ['--ignoreConfig', '--pretty', 'false', '--strict', '--module', 'esnext',
  '--moduleDetection', 'force', '--skipLibCheck', '--target', 'esnext', '--noEmit'];
function verify(source, codes = []) {
  writeFileSync(join(cwd, 'use.ts'), source);
  const run = path => check({ path, args }, cwd, 'use.ts').result;
  const actual = run(cli);
  if (reference) assert.deepEqual(actual, run(reference), source);
  assert.deepEqual(actual.diagnostics.map(d => Number(d.split(' TS')[1])).sort(), codes.toSorted(), JSON.stringify(actual));
  assert.equal(actual.status, codes.length ? 2 : 0);
}

try {
  for (const width of [5, 16, 75]) {
    const keys = Array.from({ length: width }, (_, i) => 'p' + i);
    const fields = keys.map(k => k + ': number').join(', ');
    const values = keys.toReversed().map(k => k + ': 1').join(', ');
    verify(`interface Model { ${fields}, tag?: string, f: (x: number) => number }
const exact: Model = { ${values}, f: n => n + 1 };
const late: Model = { ${values}, f: n => n.missing() };
const wrong: Model = { ${values}, f: n => n, tag: 4 };
const excess: Model = { ${values}, f: n => n, extra: true };`, [2339, 2322, 2353]);
    verify(`declare const key: unique symbol;
interface Dict { ${fields}, [key]: string, [i: number]: number, [s: string]: number | boolean }
const x: Dict = { ${values}, [key]: "abc", 2: 1, plain: false };
const y: Dict = { ${values}, [key]: "abc", 2: false };
const z: Dict = { ${values}, [key]: 1 };`, [2322, 2418]);
    verify(`interface Handler { ${fields}, run(n: number): string, run(s: string): number }
interface Source { run(s: string): number, run(n: number): string, ${fields} }
declare const source: Source;
const valid: Handler = source;
const invalid: Handler = { ${values}, run: (s: string) => 1 };`, [2322]);
    verify(`class Owner { #hidden = 1 }
class Other { #hidden = 2 }
type Model = Owner & { ${fields} };
declare const other: Other & { ${fields} };
const bad: Model = other;
interface Ctor { ${fields}, prototype: Owner }
declare const ctor: typeof Owner & { ${fields} };
const valid: Ctor = ctor;`, [2322]);
  }
  // Rotate heterogeneous keys across the index threshold. Include a
  // deliberate mismatch at each end and in the middle of the literal.
  const cases = [];
  const failures = [];
  for (const width of [8, 14, 15, 16, 17, 18, 41, 97]) {
    const keys = Array.from({ length: width }, (_, i) => i);
    const fields = keys.map(i => (i % 3 === 0 ? 'readonly ' : '') +
      'p' + i + (i % 5 === 3 ? '?' : '') + ': ' + ['string', 'number', 'boolean'][i % 3]);
    cases.push(`interface Shape${width} { ${fields.join('; ')} }`);
    for (const bad of [-1, 0, Math.floor(width / 2), width - 1]) {
      const offset = (bad + 3) % width;
      const order = keys.slice(offset).concat(keys.slice(0, offset));
      const values = order.map((i, j) => 'p' + i + ': ' + ['"x"', '2', 'true'][(i + Number(bad === j)) % 3]);
      cases.push(`const v${cases.length}: Shape${width} = { ${values.join(', ')} };`);
      if (bad >= 0) failures.push(2322);
    }
  }
  verify(cases.join('\n'), failures);
  console.log('Property order, overloads, index signatures and nominal keys passed');
} finally { rmSync(cwd, { recursive: true, force: true }); }
