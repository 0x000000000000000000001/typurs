import assert from 'node:assert/strict';
import { mkdtempSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { check, compilers } from '../tools/reference.mjs';

// Adjacent integers above Number.MAX_SAFE_INTEGER must stay distinct.
// Use JS BigInt as an independent source of equivalent spellings.
const values = [0n, 1n, 9999999n, 10000000n, 10n ** 21n, 2n ** 53n, 2n ** 64n - 1n, 2n ** 127n + 11n, 2n ** 257n - 1n];
const lines = [];
for (const value of values) {
  for (const sign of ['', '-']) {
    for (const [prefix, base] of [['0x', 16], ['0O', 8], ['0b', 2]]) {
      const digits = value.toString(base).replace(/(.{4})(?=.)/g, '$1_');
      const literal = sign + prefix + digits + 'n';
      lines.push(`const same${lines.length}: ${sign}${value}n = ${literal};`);
      lines.push(`const next${lines.length}: ${literal} = ${sign}${value + 1n}n;`);
    }
  }
}

const cwd = mkdtempSync(join(tmpdir(), 'typurs-radix-'));
try {
  const name = 'radix.ts';
  writeFileSync(join(cwd, name), lines.join('\n') + '\n');
  const { tsc, typurs } = compilers();
  const expected = check(tsc, cwd, name).result;
  assert.equal(expected.diagnostics.length, lines.length / 2);
  assert.ok(expected.diagnostics.every(d => d.endsWith(' TS2322')));
  assert.deepEqual(check(typurs, cwd, name).result, expected);
  console.log(`Matched TypeScript on ${lines.length} bigint literal assignments`);
} finally {
  rmSync(cwd, { force: true, recursive: true });
}
