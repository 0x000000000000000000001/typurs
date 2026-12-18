import assert from 'node:assert/strict';
import { mkdtempSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join, resolve } from 'node:path';
import { fileURLToPath } from 'node:url';
import { check } from '../tools/reference.mjs';

const cli = resolve(process.env.TYPURS || fileURLToPath(new URL('../bin/typurs', import.meta.url)));
const reference = resolve(process.argv[2] || fileURLToPath(new URL('../tools/.cache/tsc', import.meta.url)));
const cwd = mkdtempSync(join(tmpdir(), 'typurs-parser-recovery-'));
const args = ['--ignoreConfig', '--pretty', 'false', '--strict', '--skipLibCheck',
  '--module', 'esnext', '--target', 'esnext', '--moduleDetection', 'force', '--noEmit'];
const cases = [
  'if(true) case ;',
  'if(true) default ;',
  'f(,); g(,,i); h(,,',
  'function f(){ g(; }',
  'a++ ++; b++--; let x = ;',
  'async function f() { ++await 0; --await 2; }',
  'let a = 1, b = 2; let c = a\n++\n++\nb;',
  'switch (x) { case 1: a+ case 2: b+ default: }',
  'let a = +; let b = x-; let c = delete ;',
  'tag`value ${ }${ ',
  'tag`${',
  'const a = `${ }${ }`;',
  'const c = { a: 2\nreturn;',
  'const c = { a: return;',
  'const c = { class, default, return };',
  'const c = { class: 1, default: 2, return() { return 0; } };',
  'function f() {catch(e){} finally {} try {}; finally {} catch (){} }',
  'class A extends void {}; class B extends delete {}',
  'class C { public #a = 1; protected get #b() { return 1; } async set #c(v: number) {} }',
  'class C { declare #foo(x); declare bar(); declare get #a(); declare set #a(n: number); }',
  'abstract class A { abstract #p = 1; declare #foo: string; }',
  'one: var a = 1; two: let b = 2; three: enum E {} four: namespace N {}',
  'one: function f() {} two: async function h() {} three: type T = number;',
  'outer: for (;;) { inner: { break inner; } break outer; }',
  'let x: number? = null; let y: !number = 1; type Maybe = ?string;',
  'function guard(x: string): x is ?string { return true; }',
  'function f(): string! {} function g(): !string {}',
  'type T = [number?, string?]; type U<X> = X extends number ? X : never;',
  'const b = true; const choice = b as boolean ? 1 : 2;',
];

try {
  for (const source of cases) {
    writeFileSync(join(cwd, 'use.ts'), source);
    const run = path => check({ path, args }, cwd, 'use.ts').result;
    assert.deepEqual(run(cli), run(reference), source);
  }
  console.log(`Matched TypeScript on ${cases.length} parser recovery cases.`);
} finally {
  rmSync(cwd, { recursive: true, force: true });
}
