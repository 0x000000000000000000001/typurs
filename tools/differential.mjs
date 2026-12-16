import { readdirSync } from 'node:fs';
import { isDeepStrictEqual } from 'node:util';
import { fileURLToPath } from 'node:url';
import { compilers, check } from './reference.mjs';

const root = fileURLToPath(new URL('../test/differential/', import.meta.url));
const files = readdirSync(root).filter(name => name.endsWith('.ts')).sort();
const { tsc, typurs } = compilers();
let errors = 0;
let negative = 0;
for (const file of files) {
  const oracle = check(tsc, root, file).result;
  if (oracle.diagnostics.length) negative++;
  const actual = check(typurs, root, file).result;
  if (!isDeepStrictEqual(oracle, actual)) {
    console.error(file, { tsc: oracle, typurs: actual });
    errors++;
  }
}
if (!negative || negative === files.length) throw new Error('Need positive and negative fixtures');
console.log(`${files.length - errors}/${files.length} match TypeScript 7 (exit code and diagnostic locations/codes, ${negative} negative cases)`);
if (errors) process.exitCode = 1;
await import('./emit.mjs');
