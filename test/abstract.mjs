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

  run(bin, ['--declaration', '--noUncheckedIndexedAccess', '--outDir', dir, 'iterable.mts']);
  const shape = readFileSync(join(cwd, dir, 'iterable.d.mts'), 'utf8');
  assert.match(shape, /declare const hidden: unique symbol/);
  assert.match(shape, /\[id\]\(n: number\): number/);
  assert.match(shape, /\[Symbol.iterator\]\(\): Iterator<number>/);
  assert.match(shape, /get \[Symbol.toStringTag\]\(\): string/);
  const items = await import(pathToFileURL(join(cwd, dir, 'iterable.mjs')));
  const keys = await import(pathToFileURL(join(cwd, dir, 'keys.mjs')));
  const it = new items.Items();
  assert.equal(it[keys.id](2), 3);
  assert.equal(it[Symbol.toStringTag], 'Items');
  assert.deepEqual(items.collect(it), [1, 2, 1, 2]);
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
    export const instance: Base<string> = new Worker();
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
  put('keys.mts', 'export const id = Symbol("id");');
  put('iterable.mts', `
    import { id } from "./keys.mjs";
    const hidden = Symbol("hidden");
    export class Items implements Iterable<number> {
      [hidden] = "ok";
      [id](n: number) { return n + 1; }
      [Symbol.iterator](): Iterator<number> { return [1, 2][Symbol.iterator](); }
      get [Symbol.toStringTag]() { return "Items"; }
      ["str"]() { return this[hidden]; }
      [-1] = 3;
    }
    export function collect(i: Items) {
      const count: number[] = [...i];
      for (const n of i) { count.push(n); }
      return count;
    }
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
  check(`
    import { Items } from "./out/iterable.mjs";
    import { id } from "./out/keys.mjs";
    const items = new Items();
    const s: string = items.str();
    const index: number = items[-1];
    const value: number = items[id](1);
    const wrong: string = items[id](2);
    items[id]("oops");
    const bad: string[] = [...items];
    items[Symbol.toStringTag] = "oops";
  `, [2322, 2345, 2322, 2540]);
  check(`
    class Broken implements Iterable<string> {
      [Symbol.iterator](): Iterator<number> { return [1][Symbol.iterator](); }
    }
    class Missing implements Iterable<string> {}
    class Numbers { [Symbol.iterator]() { return [1, 2][Symbol.iterator](); } }
    const items = new Numbers();
    const bad: string[] = [...items];
    const wrong: string = items[Symbol.iterator]().next().value;
    const other: Iterable<string> = items;
    class MissingName { [unknownKey](): void {} }
    class Invalid { [Symbol.iterator]() { return 12; } }
    const error = [...new Invalid()];
  `, [2416, 2420, 2322, 2322, 2322, 2304, 2488]);
  check(`
    interface Labels { [-1]: string; [-2]: number; }
    class Codes implements Labels {
      [-1] = "one";
      [-2] = 2;
      [-3](x: string) { return x.length; }
    }
    const values = new Codes();
    const x: number = values[-1];
    const y: string = values[-2];
    const z: boolean = values[-3]("abc");
    const seq: Iterable<number> = [2, 3];
    const result: ArrayIterator<number> = [1, 2].values();
    const wrong: string[] = [...result];
    const incorrect: Iterable<string> = [1, 2];
  `, [2322, 2322, 2322, 2322, 2322]);
  check(`
    const iterator = [1,2][Symbol.iterator]();
    const step = iterator.next();
    if (!step.done) {
      const expected: number = step.value;
      const wrong: string = step.value;
    } else {
      const expected: undefined = step.value;
      const wrong: number = step.value;
    }
    type State = { ok: true, data: string } | { ok?: false, data: number };
    function inspect(s: State) {
      if (s.ok) {
        const valid: string = s.data;
        const flag: true = s.ok;
        const wrong: number = s.data;
      } else {
        const valid: number = s.data;
        const flag: false | undefined = s.ok;
        const wrong: string = s.data;
      }
    }
    function tags(s: { kind: "ok", data: number } | { kind: "", data: string }) {
      if (s.kind) { const ok: number = s.data; }
      else { const empty: string = s.data; }
    }
    function broad(s: { kind: string, data: number } | { kind?: undefined, data: string }) {
      if (s.kind) { const ok: number = s.data; }
      else { const invalid: string = s.data; }
    }
  `, [2322, 2322, 2322, 2322, 2322]);
  check(`
    class Base {
      protected constructor() {}
      build() { new Branch(); new Sealed(); }
    }
    class Mid<T = number> extends Base {}
    class Branch extends Mid {
      static make() { new Base(); new Branch(); new Mid<string>(); new Sibling(); new Sealed(); }
    }
    class Sibling extends Base {}
    class Open extends Base { constructor() { super(); } }
    class Deep extends Open { make() { new Base(); new Branch(); } }
    class Sealed extends Base { protected constructor() { super(); } }
    class Child extends Sealed { make() { new Sealed(); new Child(); new Base(); new Branch(); } }
    class Unrelated { make() { new Branch(); new Base(); new Sealed(); } }
    class Hidden { private constructor() {} static create() { return new Hidden(); } }
    new Branch();
    new Child();
    new Open();
    new Hidden();
  `, [2674, 2674, 2674, 2674, 2674, 2674, 2674, 2673]);
  put('protected-base.mts', `
    export class Origin { protected constructor() {} }
    export class Parent<T = number> extends Origin {}
    export class Reopened extends Parent<string> { constructor() { super(); } }
    export abstract class Abstract { protected constructor() {} }
  `);
  check(`
    import { Origin, Parent, Reopened, Abstract } from './protected-base.mjs';
    class Local extends Parent {
      static make() { new Origin(); new Local(); new Parent<string>(); }
    }
    class Second extends Reopened { make() { new Origin(); new Parent<number>(); new Local(); } }
    class Actual extends Abstract { make() { new Actual(); new Abstract(); } }
    new Actual();
    new Local();
    new Reopened();
    new Parent();
  `, [2511, 2674, 2674, 2674]);
  console.log('Abstract and computed class members passed inheritance, declaration consumers, runtime checks and diagnostic locations');
} finally {
  rmSync(cwd, { recursive: true, force: true });
}
