import assert from 'node:assert/strict';
import { mkdtempSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join, resolve } from 'node:path';
import { fileURLToPath, pathToFileURL } from 'node:url';
import { check } from '../tools/reference.mjs';

const cli = resolve(process.env.TYPURS || fileURLToPath(new URL('../bin/typurs', import.meta.url)));
const reference = process.argv[2] && resolve(process.argv[2]);
const cwd = mkdtempSync(join(tmpdir(), 'typurs-import-order-'));
const put = (name, text) => writeFileSync(join(cwd, name), text);
const flags = ['--ignoreConfig', '--pretty', 'false', '--strict', '--module', 'esnext', '--target', 'esnext'];
function run(path, file, args, expected = []) {
  const { result } = check({ path, args: [...flags, ...args] }, cwd, file);
  assert.deepEqual(result.diagnostics.map(t => Number(t.split(' TS')[1])).sort(), expected.toSorted(), JSON.stringify(result));
  assert.equal(result.status, expected.length ? 2 : 0);
  return result;
}

try {
  // Interleave clauses that contribute no bindings, one value, several
  // aliases or both facets of a class. A re-export uses the same edge list.
  put('side.mts', 'export const seen = 1;');
  put('lib.mts', `export type Tag<N> = { value: N };
export function identity<N>(v: N): N { return v; }
export class Box { constructor(public value: number) {} }
export const enum Kind { Ok = 7 }`);
  for (const width of [0, 1, 2, 79]) {
    const ids = Array.from({ length: width }, (_, i) => i);
    const imports = ids.map(i => [
      'import "./side.mjs";',
      `import type { Tag as T${i} } from "./lib.mjs";`,
      `import { Box as B${i}, identity as f${i}, Kind as K${i} } from "./lib.mjs";`,
      `export { identity as alias${i} } from "./lib.mjs";`,
    ].join('\n'));
    const uses = ids.toReversed().map(i =>
      `const b${i}: B${i} = new B${i}(${i} + K${i}.Ok);\nexport const v${i}: T${i}<number> = { value: f${i}(b${i}.value) };`);
    put('main.mts', [...imports, ...uses, 'export const count = ' + width + ';'].join('\n'));
    const out = 'out' + width;
    run(cli, 'main.mts', ['--declaration', '--noEmitOnError', '--outDir', out]);
    if (reference) run(reference, 'main.mts', ['--noEmit']);
    const api = await import(pathToFileURL(join(cwd, out, 'main.mjs')));
    assert.equal(api.count, width);
    for (const i of ids) assert.equal(api['alias' + i](api['v' + i]).value, i + 7);
    put('consumer.mts', [`import * as p from "./${out}/main.mjs";`,
      ...ids.map(i => `const value${i}: number = p.alias${i}(p.v${i}).value;`)].join('\n'));
    run(reference || cli, 'consumer.mts', ['--noEmit']);
  }
  put('bad.mts', `import { MissingA } from "./lib.mjs";
import { identity as ok } from "./lib.mjs";
import { X } from "./not-there.mjs";
export { MissingB } from "./lib.mjs";
const n: number = ok("text");`);
  const bad = path => run(path, 'bad.mts', ['--noEmit'], [2305, 2307, 2305, 2322]);
  const actual = bad(cli);
  if (reference) assert.deepEqual(actual, bad(reference));
  console.log('Import order, mixed aliases, side effects, re-exports and diagnostics passed');
} finally { rmSync(cwd, { force: true, recursive: true }); }
