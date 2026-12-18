import assert from 'node:assert/strict';
import { mkdtempSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join, resolve } from 'node:path';
import { fileURLToPath } from 'node:url';
import { check } from '../tools/reference.mjs';

const cli = resolve(process.env.TYPURS || fileURLToPath(new URL('../bin/typurs', import.meta.url)));
const reference = process.argv[2] && resolve(process.argv[2]);
const cwd = mkdtempSync(join(tmpdir(), 'typurs-type-identity-'));
const args = ['--ignoreConfig', '--pretty', 'false', '--strict', '--skipLibCheck',
  '--module', 'esnext', '--target', 'esnext', '--moduleDetection', 'force', '--noEmit'];

// Both grouped expressions used to print as A & B | C. A choice
// between them must retain the C alternative in either branch order.
function grouped(wrap, copies = 1) {
  const broad = wrap('(A & B) | C');
  const narrow = wrap('A & (B | C)');
  return `type A = { a: 1 };
    type B = { b: 2 };
    type C = { c: 3 };
    declare const condition: boolean;
    declare const x: ${broad};
    declare const y: ${Array(copies).fill(narrow).join(' | ')};
    const first = condition ? y : x;
    const second = condition ? x : y;
    const ok1: ${broad} = first;
    const ok2: ${broad} = second;
    const bad1: ${narrow} = first;
    const bad2: ${narrow} = second;`;
}

const cases = [
  [grouped(t => `[${t}]`), [2322, 2322]],
  [grouped(t => `[value: ${t}]`), [2322, 2322]],
  [grouped(t => `readonly [${t}]`), [2322, 2322]],
  [grouped(t => `(${t})[]`), [2322, 2322]],
  [grouped(t => `readonly (${t})[]`), [2322, 2322]],
  [grouped(t => `Array<${t}>`), [2322, 2322]],
  [grouped(t => `[${t}]`, 19), [2322, 2322]],
  [`declare const a: unique symbol, b: unique symbol;
    declare const c: boolean, x: (typeof a)[], y: (typeof b)[];
    const either = c ? x : y;
    const ok: (typeof a | typeof b)[] = either;
    const first: (typeof a)[] = either;
    const second: (typeof b)[] = either;`, [2322, 2322]],
  [`declare const c: boolean, x: [1 | 2], y: [1 | 2];
    const ok: [1 | 2] | undefined = c ? x : y;`],
  [`declare const c: boolean, x: [1 | 2], y: [1 | 2] | undefined;
    const bad: [1 | 2] = c ? x : y;`, [2322]],
];

try {
  for (const [source, codes = []] of cases) {
    writeFileSync(join(cwd, 'use.ts'), source);
    const run = path => check({ path, args }, cwd, 'use.ts').result;
    const actual = run(cli);
    if (reference) assert.deepEqual(actual, run(reference), source);
    assert.deepEqual(actual.diagnostics.map(d => Number(d.split(' TS')[1])).sort(), codes.toSorted(), source);
    assert.equal(actual.status === 0, codes.length === 0, source);
  }
  console.log(`Checked ${cases.length} type identity cases.`);
} finally {
  rmSync(cwd, { recursive: true, force: true });
}
