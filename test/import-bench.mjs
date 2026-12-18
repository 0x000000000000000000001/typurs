import assert from 'node:assert/strict';
import { smokeImports, parseImportArgs, exportCases, exportControl, exportSources } from '../bench/imports.mjs';

for (const args of [[], ['--exports'], ['a', 'b'], ['--exports', 'prev', '--exports'], ['--wrong', 'prev']]) {
  assert.throws(() => parseImportArgs(args), /Usage/);
}
assert.deepEqual(parseImportArgs(['prev']), { before: 'prev', exportsMode: false });
assert.deepEqual(parseImportArgs(['prev', '--exports']), parseImportArgs(['--exports', 'prev']));
for (const { width, uses } of exportCases) {
  const files = exportSources(width, uses);
  assert.equal(files['producer.mts'], exportSources(width, 1)['producer.mts']);
  assert.equal(files['producer.mts'].match(/^export const /gm).length, width);
  const imports = [...files['main.mts'].matchAll(/^import \{ item(\d+) as v(\d+) \} from "\.\/producer\.mjs";$/gm)];
  assert.equal(imports.length, uses);
  assert.equal(new Set(imports.map(m => m[1])).size, Math.min(uses, width));
  assert.equal(new Set(imports.map(m => m[2])).size, uses);
  assert.equal(exportControl(uses).diagnostics.length, uses === 1 ? 1 : 3);
}
smokeImports(process.argv.slice(2));
console.log('Import workloads passed correctness checks without a timing series');
