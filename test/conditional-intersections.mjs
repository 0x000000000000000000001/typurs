// A distributive conditional drops impossible variants. In particular
// a pair of broad, disjoint types need not make the whole object never.
import assert from 'node:assert/strict';
import { spawnSync } from 'node:child_process';
import { mkdtempSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join, resolve } from 'node:path';
import { fileURLToPath } from 'node:url';

const cli = resolve(process.env.TYPURS || fileURLToPath(new URL('../bin/typurs', import.meta.url)));
const reference = resolve(process.argv[2]);
const fields = [
  '"ready"', '"waiting"', 'string', 'number', '1', '1 | 2', 'never', 'null', 'undefined',
  '"ready" | undefined', '"ready" | null', '"ready" | "waiting"', 'boolean', 'true', 'false',
  'true | false', 'string | number', 'object', '{}', 'unknown', 'any',
];
const lines = ['type Keep<T> = T extends { value: string } ? 1 : 0;'];
for (const left of fields) for (const right of fields) for (const optional of ['', '?']) {
  lines.push(`const v${lines.length}: Keep<{ tag${optional}: ${left}; value: string } & { tag: ${right} }> = 1;`);
}
const cwd = mkdtempSync(join(tmpdir(), 'typurs-intersections-'));

function diagnostics(compiler) {
  const args = ['--strict', '--ignoreConfig', '--pretty', 'false', '--target', 'esnext',
    '--module', 'esnext', '--noEmit', 'variants.ts'];
  const p = spawnSync(compiler, args, { cwd, encoding: 'utf8', timeout: 15000 });
  assert.ifError(p.error);
  const text = p.stdout + p.stderr;
  assert.equal(p.status, 2, text.slice(0, 400));
  return text.trim().split(/\r?\n/).map(line => {
    const m = /variants\.ts\((\d+),(\d+)\): error TS(\d+):/.exec(line);
    assert.ok(m, line);
    return `${lines[Number(m[1]) - 1]} at ${m[2]} TS${m[3]}`;
  }).sort();
}

try {
  writeFileSync(join(cwd, 'variants.ts'), [...lines, 'export {};', ''].join('\n'));
  const expected = diagnostics(reference);
  assert.ok(expected.length && expected.length < lines.length - 1);
  assert.deepEqual(diagnostics(cli), expected);
  console.log(`Matched ${lines.length - 1} combinations of required and optional discriminants against TS7`);
} finally {
  rmSync(cwd, { force: true, recursive: true });
}
