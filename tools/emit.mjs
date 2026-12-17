// Execute only the named, repository-owned fixtures. Never execute upstream
// corpus inputs or arbitrary CLI arguments in this test.
import assert from 'node:assert/strict';
import { copyFileSync, mkdtempSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { pathToFileURL } from 'node:url';
import { compilers, check } from './reference.mjs';

const fixtures = ['visibility', 'exports', 'expressions', 'iteration', 'async', 'object-accessors', 'assertion-groups'];
const pair = compilers();
const scratch = mkdtempSync(join(tmpdir(), 'typurs-emit-'));
try {
  writeFileSync(join(scratch, 'package.json'), '{"type":"module"}');
  for (const name of fixtures) {
    const file = name + '.ts';
    copyFileSync(new URL('../test/differential/emit/' + file, import.meta.url), join(scratch, file));
    const values = {};
    for (const [tool, compiler] of Object.entries(pair)) {
      const args = compiler.args.filter(option => option !== '--noEmit');
      args.push('--noCheck', '--outDir', tool);
      const { result } = check({ ...compiler, args }, scratch, file);
      assert.deepEqual(result, { status: 0, diagnostics: [] }, tool + ' failed to emit ' + file);
      const js = pathToFileURL(join(scratch, tool, name + '.js'));
      values[tool] = { ...await import(js.href) };
    }
    assert.ok(Object.keys(values.tsc).length > 0);
    assert.deepEqual(values.typurs, values.tsc, file);
  }
  console.log(`${fixtures.length} emitted modules match TypeScript 7 at runtime`);
} finally {
  rmSync(scratch, { recursive: true, force: true });
}
