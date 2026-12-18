import assert from 'node:assert/strict';
import { mkdtempSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join, resolve } from 'node:path';
import { fileURLToPath } from 'node:url';
import { check } from '../tools/reference.mjs';

const cli = resolve(process.env.TYPURS || fileURLToPath(new URL('../bin/typurs', import.meta.url)));
const compilers = [cli];
if (process.argv[2]) compilers.push(resolve(process.argv[2]));
const cwd = mkdtempSync(join(tmpdir(), 'typurs-declaration-readers-'));
const args = ['--ignoreConfig', '--pretty', 'false', '--strict', '--module', 'esnext',
  '--moduleDetection', 'force', '--skipLibCheck', '--target', 'esnext'];
const run = (path, file, options = ['--noEmit']) => check({ path, args: [...args, ...options] }, cwd, file).result;

// Each client sees only a declaration file. A reference to this inherited
// across a module boundary must supply the actual subtype. An extracted
// method retains the result of its declaring class.
try {
  writeFileSync(join(cwd, 'api.ts'), `export const label = Reflect.get({ name: "ok", count: 1 }, "name");
export const raw = Reflect.ownKeys({a:5});
export function open(file:File) {return file.stream().getReader().read();}
export function bytes(file:Blob) {return file.bytes();}
export class Container {
  size = 1;
  identity():this {return this;}
  clone() {return this;}
}
export class Child extends Container { caption = "ok"; }
export const negative = -0xFF;
export const unicode = 'é"🙂' as const;
`);
  for (const [i, compiler] of compilers.entries()) {
    const dir = 'built-' + i;
    const output = run(compiler, 'api.ts', ['--declaration', '--emitDeclarationOnly', '--noEmitOnError', '--outDir', dir]);
    assert.deepEqual(output, { status: 0, diagnostics: [] });
    writeFileSync(join(cwd, dir, 'valid.ts'), `import { label,raw,open,bytes,Child,negative,unicode } from "./api.js";
const a:string=label;
const b:(string|symbol)[]=raw;
const c:Promise<ReadableStreamReadResult<Uint8Array<ArrayBuffer>>> = open(new File([], 'name'));
const d:Promise<Uint8Array<ArrayBuffer>>=bytes(new Blob());
const e:string=new Child().identity().caption;
const f:string=new Child().clone().caption;
const g:-255 = negative;
const h:'é"🙂'=unicode;
class Detailed extends Child { active = true; }
const subclass: boolean = new Detailed().clone().active;
const alias: Detailed = new Detailed().identity();
declare const narrow: Pick<Child, "identity">;
const original: number = narrow.identity().size;
declare const projected: ReturnType<Child["identity"]>;
const caption: string = projected.caption;
`);
    writeFileSync(join(cwd, dir, 'wrong.ts'), `import { label,raw,open,bytes,Child,negative,unicode } from "./api.js";
const a:number=label;
const b:string[]=raw;
const c:Promise<string> = open(new File([], 'name'));
const d:Promise<string>=bytes(new Blob());
const e:number=new Child().identity().caption;
const f:number=new Child().clone().caption;
const g:0 = negative;
const h:'é'=unicode;
declare const narrow: Pick<Child, "identity">;
const bad: number = narrow.identity().caption;
declare const projected: ReturnType<Child["identity"]>;
const badCaption: boolean = projected.caption;
`);
    let expected;
    for (const reader of compilers) {
      assert.deepEqual(run(reader, dir + '/valid.ts'), { status: 0, diagnostics: [] });
      const errors = run(reader, dir + '/wrong.ts');
      assert.equal(errors.status, 2);
      assert.deepEqual(errors.diagnostics.map(v => Number(v.split(' TS')[1])).sort(), Array(10).fill(2322));
      if (expected) assert.deepEqual(errors, expected);
      expected = errors;
    }
  }
  console.log('Declaration clients matched across imports, inherited receivers and Web types.');
} finally {
  rmSync(cwd, { force: true, recursive: true });
}
