import assert from 'node:assert/strict';
import { mkdtempSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join, resolve } from 'node:path';
import { fileURLToPath } from 'node:url';
import { check } from '../tools/reference.mjs';

const cli = resolve(process.env.TYPURS || fileURLToPath(new URL('../bin/typurs', import.meta.url)));
const reference = process.argv[2] && resolve(process.argv[2]);
const cwd = mkdtempSync(join(tmpdir(), 'typurs-implicit-members-'));
const put = (name, text) => writeFileSync(join(cwd, name), text);
function run(path, file, args) {
  const options = ['--ignoreConfig', '--pretty', 'false', '--strict',
    '--module', 'esnext', '--target', 'esnext', ...args];
  return check({ path, args: options }, cwd, file).result;
}
function verify(text, codes = [], options = []) {
  put('case.ts', text);
  const evaluate = path => run(path, 'case.ts', ['--noEmit', ...options]);
  const actual = evaluate(cli);
  if (reference) assert.deepEqual(actual, evaluate(reference), text);
  assert.deepEqual(actual.diagnostics.map(d => Number(d.split(' TS')[1])).sort(), codes.toSorted(), JSON.stringify(actual));
  assert.equal(actual.status, codes.length ? 2 : 0);
}

try {
  // Redeclarations can refer to the same generic function at distinct
  // positions. Keep structural comparisons for aliases and mismatches.
  verify(`declare function build<T>(x: T): T;
declare function other<T>(x: T): T[];
type Wrapped<T> = { value: T }
interface Build<T extends typeof build<Wrapped<T>>> { a: T }
interface Build<T extends typeof build<Wrapped<T>>> { b: T }
interface Store { load: typeof build<Wrapped<string>> }
interface Store { load: typeof build<Wrapped<string>> }
interface Broken { load: typeof build<Wrapped<string>> }
interface Broken { load: typeof build<Wrapped<number>> }
interface Change { load: typeof build<string> }
interface Change { load: typeof other<string> }
type Alias<T> = Wrapped<T>;
interface Store { load: typeof build<Alias<string>> }
interface Reversed { a: typeof build<Wrapped<string>> }
interface Reversed { a: typeof build<Wrapped<boolean>> }`, [2717, 2717, 2717]);

  // Only the first property declaration can introduce an implicit any.
  // An inherited member, overload or unrelated lexical scope is distinct.
  verify(`interface Entry { id: string; ["title"]: string; extra: any }
interface Entry { id; "title"; extra; created; }
interface Entry { created; newField }
interface Another { id; }
interface Base { value: string }
interface Inherit extends Base { value }
interface Inherit extends Base { value }`, [2717, 2717, 7008, 7008, 7008, 7008]);
  verify(`declare const key: unique symbol;
interface Symbolic { [key]: string; }
interface Symbolic { [key]; key; }
interface Func { run(): void }
interface Func { run; }`, [2717, 7008, 2300, 2300, 7008]);
  verify(`interface Entry { id: string }
namespace Isolated { export interface Entry { id; } }
interface Local { fn(): void; fn; }
interface Indexed { [id: string]: any; id; }`, [7008, 2300, 2300, 7008, 7008]);
  verify(`class Pair { name; name; x: string; x; }
class Reverse { a; a: string; }
class Split { static x: string; static x; z; static z; }
class Any { x: any; x; }`,
    [...Array(10).fill(2300), 2564, 2564, 2717, 2717, 2717, 7008, 7008, 7008, 7008]);

  verify(`export interface Packet {
  name; 123; "nick"?; readonly flag; readonly; get; set;
  extra
  ["key"];
}
type State = { name, uid?, stale, valid: boolean };
const invalid: number = "after";`, [...Array(12).fill(7008), 2322]);
  verify(`interface Ops {
  action?<T>(item: T, extras?);
  [Symbol.iterator]();
  (id);
  new (...args);
}
type Route = { action({key}, [id]): void; hook: (value) => number };
type Factory = new (id, name) => object;
type Wrapped = (() => string) | ((x: number) => string);`,
    [7010, 7006, 7010, 7020, 7006, 7013, 7019, 7031, 7031, 7006, 7006, 7006]);
  verify(`class Local { private secret; static tag; }
declare class Remote { private secret; private method(arg); protected tag; }
abstract class Abstract { abstract field; declare value; }`, Array(5).fill(7008));
  verify(`declare class Base { private token: string }
declare class Peer { private token: string }
declare class Child extends Base {}
declare class Abstracted { protected token: string }
declare class Other { protected token: string }
var value: Base; var value: Peer;
var nested: Base; var nested: Child;
var spare: Abstracted; var spare: Other;
var read: { readonly name: string }; var read: { name: string };
var left: { id: string }; var left: { id: string };`, [2403, 2403, 2403]);
  verify(`interface Broken {
  get first();
  set second(v);
  set pair(v); get pair();
}
declare class Service {
  get pair(); set pair(v);
  get missing();
  set write(value);
}`, [7033, 7032, 7006, 7032, 7032, 7033, 7032, 7006]);

  verify(`class Frames {
  item; static item; empty; absent; missing;
  constructor() {
    this.item = 1; this.empty = []; this.absent = null; this.missing = undefined;
  }
}`, Array(4).fill(7008));
  verify(`class Circular {
  left; right;
  constructor() { this.left = this.right; this.right = this.left; }
}
class Forward {
  first; next;
  constructor() { this.first = this.next; this.next = 2; }
}
class Replaced { value; constructor() { this.value = 0; this.value = "ok"; } }`, [7022, 7022, 2565, 2322]);
  put('external.d.ts', 'export interface Data { unknownValue; present: string }');
  verify(`import { Data } from "./external";
declare const item: Data;
const a: boolean = item.unknownValue;
const b: number = item.present;`, [2322], ['--skipLibCheck']);
  put('exports.ts', `export class Service {
  id; body; value; counts; nested; mapped; history; static code;
  constructor(id: number, labels: string[], ready: boolean) {
    this.id = id;
    this['body'] = labels[0];
    const count = labels.length;
    this.nested = { count, labels };
    this.mapped = labels.map(s => s.length);
    this.history = [];
    this.history.push(id);
    this.history[0] = labels[0];
    if (ready) this.value = id; else this.value = labels;
    if (!ready) return;
    this.counts = count;
  }
  static { this.code = 123; }
}
export interface Book {
  get key(); set key(value: string);
  set size(value); get size(): number;
}
export declare class Stats {
  set key(value: string); get key();
  get size(): number; set size(value);
}`);
  const emit = dir => ['--declaration', '--emitDeclarationOnly', '--rootDir', '.', '--outDir', dir];
  const ok = { status: 0, diagnostics: [] };
  assert.deepEqual(run(cli, 'exports.ts', emit('out')), ok);
  if (reference) {
    assert.deepEqual(run(reference, 'exports.ts', emit('ref')), ok);
    put('use.ts', `import { Book, Stats } from "./out/exports";
import { Service } from "./out/exports";
const service = new Service(5, ["hello"], true);
const count: number = service.nested.count;
const item: string = service.body;
const ids: number[] = service.mapped;
const code: number = Service.code;
const event: string | number = service.history[0];
// @ts-expect-error Array writes contribute their individual element types.
service.history.push(true);
// @ts-expect-error Both branches of the assignment reach the constructor exit.
const invalid: number = service.value;
// @ts-expect-error An early return can leave the field undefined.
const required: number = service.counts;
// @ts-expect-error A mapped result contains numbers.
service.mapped.push("bad");
declare const book: Book;
declare const stats: Stats;
const key: string = stats.key;
const n: number = book.size;
stats.size = n;
book.key = key;
// @ts-expect-error The setter supplies the type of the getter.
const wrong: boolean = stats.key;
// @ts-expect-error The getter supplies the type of the setter.
book.size = key;
declare const actual: typeof import("./out/exports");
declare const expected: typeof import("./ref/exports");
const forwards: typeof actual = expected;
const backwards: typeof expected = actual;`);
    assert.deepEqual(run(reference, 'use.ts', ['--noEmit']), ok);
  }
  console.log('Implicit members, signatures, accessor pairs and non-public field identity passed');
} finally {
  rmSync(cwd, { force: true, recursive: true });
}
