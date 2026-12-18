import assert from 'node:assert/strict';
import { mkdtempSync, readFileSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join, resolve } from 'node:path';
import { fileURLToPath } from 'node:url';
import { check } from '../tools/reference.mjs';

const cli = resolve(process.env.TYPURS || fileURLToPath(new URL('../bin/typurs', import.meta.url)));
const reference = process.argv[2] && resolve(process.argv[2]);
const cwd = mkdtempSync(join(tmpdir(), 'typurs-auto-accessors-'));
const flags = ['--ignoreConfig', '--pretty', 'false', '--strict', '--module', 'esnext', '--target', 'esnext'];
const run = (path, file, args = ['--noEmit']) => check({ path, args: [...flags, ...args] }, cwd, file).result;
const read = file => readFileSync(join(cwd, file), 'utf8');
const put = (file, text) => writeFileSync(join(cwd, file), text);
function verify(source, codes = []) {
  put('use.ts', source);
  const actual = run(cli, 'use.ts');
  if (reference) assert.deepEqual(actual, run(reference, 'use.ts'), source);
  assert.deepEqual(actual.diagnostics.map(d => Number(d.split(' TS')[1])).sort(), codes.toSorted(), source);
  assert.equal(actual.status, codes.length ? 2 : 0);
}

try {
  put('card.ts', `export class Card {
  accessor value = 2;
  static accessor title = 'hi';
  accessor #n: number = 1;
  accessor raw: number;
  constructor() { this.raw = 3; }
  add() { return ++this.#n + this.value; }
  accessor() { return this.value; }
}
export abstract class Model {
  abstract accessor x: string;
  accessor y!: string;
}`);
  const emit = dir => ['--outDir', dir, '--declaration', '--noEmitOnError'];
  assert.equal(run(cli, 'card.ts', emit('out')).status, 0);
  const js = read('out/card.js');
  const declarations = read('out/card.d.ts');
  assert.match(js, /accessor\s+#n\s*=\s*1/);
  assert.match(js, /accessor y;/);
  assert.doesNotMatch(js, /accessor x|abstract|: number/);
  assert.match(declarations, /abstract accessor x: string;/);
  assert.match(declarations, /static accessor title: string;/);
  if (reference) {
    assert.equal(run(reference, 'card.ts', emit('ref')).status, 0);
    assert.equal(declarations.trim(), read('ref/card.d.ts').trim());
    // Node may lack auto-accessors. Reprint both ESNext outputs with TS7.
    for (const dir of ['ref', 'out']) {
      assert.equal(run(reference, dir + '/card.js',
        ['--allowJs', '--noCheck', '--outDir', 'printed-' + dir]).status, 0);
    }
    assert.equal(read('printed-ref/card.js'), read('printed-out/card.js'));
  }
  verify(`import { Card } from './out/card.js';
const c = new Card();
const n: number = c.add();
Card.title = 'updated';
c.raw = c.accessor();
c.value = 'wrong';
Card.title = 1;`, [2322, 2322]);

  verify(`class Parent { accessor callback = (n: number) => n; }
class Child extends Parent {
  override accessor callback = (n: number) => n + 1;
  read() { return super.callback(1); }
}
class Names { accessor get = 1; accessor set = 2; accessor accessor = 3; }
class Plain { accessor = 2; }
class Method { accessor() { return 1; } }`);
  verify(`class Base { accessor x = 1; y = 2; }
class Sub extends Base { x = 3; accessor y = 4; }`, [2610, 2611]);
  verify(`class Errors {
  accessor optional?: string;
  readonly accessor value = 1;
  accessor foo(): string { return ''; }
  accessor get bar() { return 0; }
  declare accessor count: number;
  accessor unassigned: number;
  accessor wrong: number = false;
  accessor accessor z = 0;
}`, [2564, 1276, 1243, 1275, 1275, 1243, 2564, 2322, 1030]);
  verify(`class A {
  "quoted": number;
  constructor() { console.log(this.quoted); }
}
class B extends A {
  "quoted": number;
  constructor() { super(); this.quoted = 1; }
}`, [2565, 2612]);
  verify(`class Keys {
  "quoted": number;
  3: string;
  accessor "title": string;
  ["computed"]: number;
  plain: string;
  #privateField: boolean;
}`, [2564, 2564, 2564]);
  verify(`const flag = Symbol();
const key = 'speed';
interface Client {
  get [flag](): number;
  set [flag](v: number | string);
  set [key](value: string);
  get [key](): string;
  get ["info"](): boolean;
}
declare const client: Client;
let read: number = client[flag];
client[flag] = "ok";
client.speed = client[key];
const maybe: boolean = client.info;
client[flag] = false;
client.speed = 2;
client.info = false;`, [2322, 2322, 2540]);
  console.log('Auto-accessors and computed read/write types passed');
} finally {
  rmSync(cwd, { recursive: true, force: true });
}
