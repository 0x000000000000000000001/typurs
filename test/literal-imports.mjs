import assert from 'node:assert/strict';
import { mkdtempSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join, resolve } from 'node:path';
import { fileURLToPath } from 'node:url';
import { check } from '../tools/reference.mjs';

const cli = resolve(process.env.TYPURS || fileURLToPath(new URL('../bin/typurs', import.meta.url)));
const compilers = process.argv[2] ? [cli, resolve(process.argv[2])] : [cli];
const args = ['--ignoreConfig', '--strict', '--module', 'esnext', '--moduleDetection', 'force',
  '--target', 'esnext', '--pretty', 'false', '--skipLibCheck'];
const root = mkdtempSync(join(tmpdir(), 'typurs-literal-imports-'));

function consume(dir) {
  writeFileSync(join(dir, 'read.ts'), `import main, { renamed as a, fixed, exact, limit, alias, forwarded } from "./index.js";
import * as ns from "./api.js";
let x = main; x = 2;
let y = a; y = 2;
let z = fixed; z = 2;
let n = exact; n = 2;
let p = limit; p = 42n;
let q = alias; q = 2;
let r = forwarded; r = 2;
let s = ns.fresh; s = 2;
let t = ns.fixed; t = 2;`);
  for (const path of compilers) {
    const { result } = check({ path, args: [...args, '--noEmit'] }, dir, 'read.ts');
    assert.deepEqual(result, { status: 2, diagnostics: [
      'read.ts(11,19) TS2322', 'read.ts(5,16) TS2322', 'read.ts(6,16) TS2322'
    ] }, path + ' reading ' + dir);
  }
}

try {
  writeFileSync(join(root, 'api.ts'), `export default 1;
export const fresh = 1, fixed = 1 as const, exact: 1 = 1;
export const limit = 3n satisfies bigint;`);
  writeFileSync(join(root, 'index.ts'), `export * from "./api.js";
export { default, fresh as renamed } from "./api.js";
import { fresh as local } from "./api.js";
export { local as alias };
export const forwarded = local;`);
  consume(root);
  writeFileSync(join(root, 'wrong.ts'), `export declare const fresh = 1, bad = 1 + 1;
export declare let a: number, b = 1;
export declare const c = 1, d: 1 = 1;
export declare var x: string, y = "bad";`);
  for (const path of compilers) {
    const { result } = check({ path, args: [...args, '--noEmit'] }, root, 'wrong.ts');
    assert.deepEqual(result, { status: 2, diagnostics: [
      'wrong.ts(1,39) TS1254', 'wrong.ts(2,35) TS1039',
      'wrong.ts(3,36) TS1039', 'wrong.ts(4,35) TS1039',
    ] });
  }
  for (const [i, path] of compilers.entries()) {
    const dir = join(root, String(i));
    const emit = [...args, '--declaration', '--emitDeclarationOnly', '--noEmitOnError', '--outDir', dir];
    assert.deepEqual(check({ path, args: emit }, root, 'index.ts').result, { status: 0, diagnostics: [] });
    consume(dir);
  }
  console.log('Literal widening preserved through imports, re-exports and declarations');
} finally {
  rmSync(root, { force: true, recursive: true });
}
