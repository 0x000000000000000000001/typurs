// Keep one conversion per line so a diagnostic points to a single ordered pair.
import assert from 'node:assert/strict';
import { mkdtempSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { check, compilers, verifyCheckout } from '../tools/reference.mjs';

const types = [
  'string', 'number', 'boolean', 'bigint', 'symbol', 'null', 'undefined', 'never', 'unknown',
  'void', '{}', 'object', '42', "'s'", "'t'", '1 | null', 'string | number', 'boolean | number',
  'string | boolean', '1 | 2', '2 | 3', '1 | 3 | 4',
  '{a: string}', '{a: string | number}', '{a: boolean | number}', '{a?: boolean}',
  '{b?: string}', '{b: string}', '{a?: number, b?: string}', '{a: string, b?: number}',
  '{a: number, b?: boolean}', '{a: number} & {b: string}', '{a: string} | {b: number}',
  '[1, 2]', '[number, number]', '[boolean, string]', 'readonly [number, 1]',
  'string[]', 'readonly string[]', 'number[]', 'readonly number[]',
  '(string | number)[]', '(boolean | number)[]', '[string, ...number[]]',
  '(x: string) => string', '(x: number) => string', '(x: number) => number',
  '(x: string | number) => string', '(x: boolean | number) => number', 'Date', 'RegExp',
];
assert.equal(new Set(types).size, types.length);
const pairs = types.flatMap(from => types.map(to => ({ from, to })));
const source = pairs.map(({ from, to }) => '(value: ' + from + ') => value as ' + to + ';').join('\n') + '\n';
const name = 'assertions.ts';

function probe(compiler, cwd) {
  const { status, diagnostics } = check(compiler, cwd, name).result;
  assert.equal(status, diagnostics.length ? 2 : 0);
  const rows = pairs.map(() => []);
  for (const diagnostic of diagnostics) {
    const m = /^assertions\.ts\((\d+),(\d+)\) (TS\d+)$/.exec(diagnostic);
    assert.ok(m && rows[m[1] - 1], diagnostic);
    rows[m[1] - 1].push(m[2] + ' ' + m[3]);
  }
  return rows;
}

verifyCheckout();
const { tsc, typurs } = compilers();
const cwd = mkdtempSync(join(tmpdir(), 'typurs-assertions-'));
try {
  writeFileSync(join(cwd, name), source);
  const expected = probe(tsc, cwd);
  const actual = probe(typurs, cwd);

  const rejected = expected.filter(row => row.length).length;
  assert.ok(rejected > 0 && rejected < pairs.length);
  for (const [i, { from, to }] of pairs.entries()) {
    assert.deepEqual(actual[i], expected[i], from + ' as ' + to);
  }
  console.log(`Matched TypeScript on ${pairs.length} assertions (${rejected} rejected)`);
} finally {
  rmSync(cwd, { force: true, recursive: true });
}
