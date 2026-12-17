import assert from 'node:assert/strict';
import { spawnSync } from 'node:child_process';
import { mkdtempSync, readFileSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join, resolve } from 'node:path';
import { fileURLToPath, pathToFileURL } from 'node:url';

const cli = resolve(process.env.TYPURS || fileURLToPath(new URL('../bin/typurs', import.meta.url)));
const reference = process.argv[2] && resolve(process.argv[2]);
const cwd = mkdtempSync(join(tmpdir(), 'typurs-elision-'));
const put = (name, source) => writeFileSync(join(cwd, name), source);
const read = name => readFileSync(join(cwd, name), 'utf8');
function run(bin, ...args) {
  const cmd = ['--ignoreConfig', '--pretty', 'false', '--strict', '--module', 'esnext',
    '--target', 'esnext', '--moduleDetection', 'legacy', '--rootDir', '.', ...args];
  const p = spawnSync(bin, cmd, { cwd, encoding: 'utf8', timeout: 15000 });
  assert.ifError(p.error);
  assert.equal(p.status, 0, p.stdout + p.stderr);
}
try {
  put('schema.mts', `interface Note { tag: string }
export type { Note };
export type Shade = string;
export const width = 9;`);
  put('merged.mts', `import { Note as Row, Shade, width as amount } from "./schema.mjs";
const Row = 3;
function Shade() { return 4; }
export { Row, Shade, amount };`);
  // The opposite merge must keep the imported value alive.
  put('live.mts', `import { width as Count } from "./schema.mjs";
type Count = number;
export { Count };`);
  put('default.mts', `import { Shade } from "./schema.mjs";
export default Shade;`);
  put('consumer.mts', `import { Row, Shade, amount } from "./merged.mjs";
import { Count } from "./live.mjs";
export const total = Row + Shade() + amount + Count;`);
  for (const bin of [cli, reference].filter(Boolean)) {
    const dir = bin === cli ? 'out' : 'ref';
    run(bin, '--declaration', '--noEmitOnError', '--outDir', dir, 'consumer.mts', 'default.mts');
    const load = name => import(pathToFileURL(join(cwd, dir, name)));
    assert.equal((await load('consumer.mjs')).total, 25);
    assert.doesNotMatch(read(dir + '/default.mjs'), /\b(import|Shade)\b/);
    assert.match(read(dir + '/merged.d.mts'), /Note as Row/);
    put('use.mts', `import { Row } from "./${dir}/merged.mjs";
const note: Row = { tag: "ok" };
const index: number = Row;`);
    run(bin, '--noEmit', 'use.mts');
  }
  console.log('Type imports erased while merged value exports and declarations survive.');
} finally {
  rmSync(cwd, { recursive: true, force: true });
}
