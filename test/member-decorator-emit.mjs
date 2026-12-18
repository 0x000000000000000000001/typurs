import assert from 'node:assert/strict';
import { mkdtempSync, readFileSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join, resolve } from 'node:path';
import { fileURLToPath } from 'node:url';
import { check } from '../tools/reference.mjs';

const cli = resolve(process.env.TYPURS || fileURLToPath(new URL('../bin/typurs', import.meta.url)));
const reference = process.argv[2] && resolve(process.argv[2]);
const cwd = mkdtempSync(join(tmpdir(), 'typurs-member-decorator-emit-'));
const args = ['--ignoreConfig', '--pretty', 'false', '--strict', '--module', 'esnext', '--target', 'esnext'];
const read = file => readFileSync(join(cwd, file), 'utf8');
const put = (file, text) => writeFileSync(join(cwd, file), text);
function run(path, file, flags) {
  const { result } = check({ path, args: [...args, ...flags] }, cwd, file);
  assert.deepEqual(result, { status: 0, diagnostics: [] }, file);
}

try {
  put('lib.ts', `export const dec: any = () => {};
export function direct<T>(value: any): void {}
export function factory<T>(key: T): any { return dec; }
export const obj = { dec };`);
  put('members.ts', `import { dec, factory, obj } from "./lib.js";
export class Example {
  @dec
  @factory<number>(4)
  public static readonly code: number = 1;
  @dec static #data: string = "s";
  @dec #method(n: number) { return n; }
  @obj.dec field?: string;
  @dec accessor count: number = 0;
  @dec static accessor total: number = 0;
  @((value, context) => { const name: string | symbol = context.name; })
  method<T>(value: T): T { return value; }
  @dec get prop(): number { return this.count; }
  @dec set prop(value: number) { this.count = value; }
  @dec async run(x: number): Promise<number> { return x; }
  @dec ["key"](): boolean { return true; }
}`);
  put('generic.ts', `import { direct, factory } from "./lib.js";
const a = 1, b = 2;
@direct<boolean>
export class Generic {
  @direct<string>
  run() {}
  @direct<number>
  ["key"]() {}
  @direct<string> *items() {}
  @direct<Array<number>> *each<K>(value: K) { yield value; }
  @direct<number>*[Symbol.iterator]() { yield 1; }
  @direct<number> *#hidden() {}
  @direct<number>
  async *read(n: number) { yield n; }
  @factory<boolean>
  (a < b)
  called() {}
  @(a < b ? direct : direct)
  compared() {}
}
export class Names {
  "constructor"(n: number) {}
  @direct<number> *"constructor"() { yield 1; }
  @direct<string>
  static *["constructor"]() { yield 2; }
}
export class Escaped {
  "c\\u006fnstructor"(s: string) {}
  @direct<string> *"c\\u006fnstructor"() { yield 3; }
}`);
  put('private.ts', `import { dec as use } from "./lib.js";
const k = Symbol();
export class C {
  @use [k](v: number) { return v; }
  @use static get x(): number { return 7; }
  @use static set x(v: number) {}
  @use #value = 1;
  @use get #prop() { return this.#value; }
  @use set #prop(v: number) { this.#value = v; }
  @use accessor #item = 2;
  @use static accessor #other = 3;
  @use static #method(v: number) { return v; }
  @use static #hidden = 5;
}
const Klass = class { @use name: string = ""; };`);
  // The generated namespace parameter must not capture the local N.
  put('space.ts', `export namespace N {
  export const label: any = () => {};
  export class C {
    @label key = 1;
    @((v, ctx) => { const N = 1; label; }) prop = 1;
  }
}`);
  const files = ['members', 'private', 'space', 'generic'];
  for (const [path, dir] of [[cli, 'out'], [reference, 'ref']]) {
    if (!path) continue;
    run(path, 'members.ts', ['--outDir', dir, '--declaration', '--noEmitOnError', 'private.ts', 'space.ts', 'generic.ts']);
    for (const name of files) {
      const file = name + '.js';
      assert.doesNotMatch(read(dir + '/' + name + '.d.ts'), /@|from ".\/lib.js"/);
      // TS7 reprints both JavaScript outputs without executing decorators.
      if (reference) run(reference, dir + '/' + file, ['--allowJs', '--noCheck', '--outDir', 'print-' + dir]);
    }
  }
  const members = read('out/members.js');
  assert.match(members, /import \{ dec, factory, obj \}/);
  assert.match(members, /@dec\s+@factory\(4\)\s+static\s+code/);
  assert.doesNotMatch(members, /<number>|: number|public|readonly|: string/);
  const generic = read('out/generic.js');
  assert.match(generic, /@direct\s+run\(/);
  assert.match(generic, /@direct\s+\*items\(/);
  const declarations = read('out/generic.d.ts');
  assert.match(declarations, /each<K>\(value: K\): Generator<K, void, unknown>/);
  assert.match(declarations, /constructor\(n: number\);\s+"constructor"\(\): Generator<number/);
  assert.match(declarations, /static \["constructor"\]\(\): Generator<number/);
  assert.match(generic, /@factory\s*\(a < b\)/);
  assert.match(generic, /@\(a < b \? direct : direct\)/);
  assert.doesNotMatch(generic, /<boolean>|<number>|<string>/);
  assert.match(read('out/private.js'), /@use static accessor #other/);
  assert.match(read('out/private.d.ts'), /#private;/);
  assert.match(read('out/space.js'), /@N_1\.label/);
  if (reference) {
    for (const name of files) {
      assert.equal(read('print-out/' + name + '.js'), read('print-ref/' + name + '.js'));
    }
    for (const name of ['members', 'private', 'generic']) {
      assert.equal(read('out/' + name + '.d.ts').trim(), read('ref/' + name + '.d.ts').trim());
    }
  }
  console.log('Member decorators survived ESNext emit and were removed from declarations.');
} finally {
  rmSync(cwd, { recursive: true, force: true });
}
