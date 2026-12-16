import assert from 'node:assert/strict';
import { spawnSync } from 'node:child_process';
import { mkdtempSync, readFileSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join, resolve } from 'node:path';
import { fileURLToPath, pathToFileURL } from 'node:url';

const cli = resolve(process.env.TYPURS || fileURLToPath(new URL('../bin/typurs', import.meta.url)));
const reference = process.argv[2] && resolve(process.argv[2]);
const cwd = mkdtempSync(join(tmpdir(), 'typurs-abstract-'));
const put = (name, source) => writeFileSync(join(cwd, name), source);

function run(bin, args, expected = 0) {
  const options = ['--strict', '--ignoreConfig', '--target', 'es2022', '--module', 'esnext', '--pretty', 'false'];
  const proc = spawnSync(bin, [...options, ...args], { cwd, encoding: 'utf8', timeout: 10000 });
  assert.ifError(proc.error);
  const text = proc.stdout + proc.stderr;
  assert.equal(proc.status, expected, text);
  return [...text.matchAll(/\((\d+),(\d+)\): error TS(\d+):/g)].map(m => m.slice(1).map(Number));
}

function check(source, codes) {
  put('case.mts', source);
  const args = ['--noEmit', 'case.mts'];
  const actual = run(cli, args, 2);
  assert.deepEqual(actual.map(d => d[2]), codes, source);
  if (reference) assert.deepEqual(actual, run(reference, args, 2), source);
}

async function execute(bin, dir) {
  run(bin, ['--declaration', '--outDir', dir, 'child.mts']);
  const declaration = readFileSync(join(cwd, dir, 'good.d.mts'), 'utf8');
  assert.match(declaration, /declare abstract class Base<T>/);
  assert.match(declaration, /abstract readonly name: string/);
  assert.match(declaration, /protected abstract count\(x: T\): number/);
  assert.match(declaration, /\[key: string\]: number/);
  const ns = await import(pathToFileURL(join(cwd, dir, 'good.mjs')));
  const child = await import(pathToFileURL(join(cwd, dir, 'child.mjs')));
  assert.equal(Object.hasOwn(ns.Base.prototype, 'run'), false);
  assert.equal(Object.hasOwn(new ns.Worker(), 'run'), false);
  assert.equal(ns.run(new ns.Worker()), 4);
  assert.equal(child.item.plain(), 'CHILD');
  assert.equal(child.item.run('abc'), 3);
  assert.equal(new ns.Dict().count, 2);
}

try {
  put('good.mts', `
    export abstract class Base<T> {
      abstract readonly name: string;
      abstract run(input: T): number;
      protected abstract count(x: T): number;
      abstract get label(): string;
      plain() { return this.name.toUpperCase(); }
    }
    export abstract class More<T> extends Base<T> {
      protected count(input: T) { return 1; }
      get label() { return this.name; }
    }
    export class Worker extends More<string> {
      readonly name = "worker";
      override run(input: string) { return input.length + this.count(input); }
    }
    export declare abstract class External { abstract run(v: string): number; }
    export class Dict {
      [key: string]: number;
      count = 2;
    }
    export function run(x: Base<string>) { return x.run("abc") }
  `);
  put('child.mts', `
    import * as C from "./good.mjs";
    export class Concrete extends C.Base<string> {
      readonly name = "child";
      count(input: string): number { return input.length }
      run(input: string) { return this.count(input); }
      get label() { return this.name; }
    }
    export const item = new Concrete();
  `);
  await execute(cli, 'out');
  if (reference) await execute(reference, 'ts');
  check(`
    import * as C from "./out/good.mjs";
    const bad = new C.Base<string>();
    class Invalid extends C.Base<string> {}
    const other = new C.External();
    const worker = new C.Worker();
    const x: string = worker.run("ok");
    const dictionary = new C.Dict();
    const wrong: string = dictionary["x"];
  `, [2511, 2654, 2511, 2322, 2322]);
  check(`
    class Base<T> { value!: T; }
    const group = { nested: { Base } };
    class Child extends group.nested.Base<string> {}
    const n: number = new Child().value;
    class Missing extends group.bad {}
  `, [2322, 2339]);
  check(`
    abstract class Base {
      abstract start(n: number): string;
      abstract name: string;
    }
    const a = new Base();
    const Alias = Base;
    const b = new Alias();
    class Empty extends Base {}
    class Partial extends Base { name = ""; }
    class Impl extends Base { start(n: number) { return ""; } name = ""; }
    class Wrong extends Base { start(n: string) { return ""; } name = ""; }
    abstract class Derived extends Base { name = ""; }
    class Leaf extends Derived {}
    class Broken { abstract n: number; abstract run(): number; }
    abstract class Mod {
      private abstract nope(): void;
      static abstract no(): void;
      abstract ready = false;
      abstract stop(): void {}
      abstract constructor();
    }
    abstract class Plain { abstract m(): number; }
    class BadSuper extends Plain { m(): number { return super.m(); } }
    class BadOverride extends Plain { override k(): number { return 1; } }
    class Dangling { override foo(): void {} }
    abstract class AbstractProp { abstract x?: string; }
    class ConcreteProp extends AbstractProp {}
    declare abstract class Declared { abstract foo(): string }
    declare class DeclaredChild extends Declared {}
  `, [
    2511, 2511, 2654, 2515, 2416, 2515, 1253, 1244, 1243, 1243,
    1267, 1245, 1242, 2513, 2515, 4113, 4112, 2515, 2515,
  ]);
  check(`
    abstract class Foo {
      abstract run();
      abstract no;
      abstract get x(): string;
      abstract set x(v: string);
      abstract p?: boolean;
      abstract private _a: string;
      abstract static st: string;
      readonly abstract x2: string;
      abstract async runAsync(): Promise<string>;
    }
    abstract class Base { protected constructor() {} abstract m(): void }
    new Base()
    abstract class More extends Base {}
    class Final extends More { m() {} }
    new Final();
    abstract class Bad { abstract x(): number; abstract y(): number; abstract z(): number; abstract a(): number; abstract b(): number; abstract c(): number; }
    class Sad extends Bad {}
    class Plain { [n: string]: number; }
    class Duplicate { [p: number]: string; [q: number]: string; }
    class BadDict { [key: string]: number; label = "no"; }
  `, [7010, 7008, 1243, 1243, 1243, 2674, 2674, 2655, 2374, 2374, 2411]);
  console.log('Abstract classes passed inheritance, declaration consumers, runtime checks and diagnostic locations');
} finally {
  rmSync(cwd, { recursive: true, force: true });
}
