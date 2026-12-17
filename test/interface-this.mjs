import assert from 'node:assert/strict';
import { mkdtempSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join, resolve } from 'node:path';
import { fileURLToPath } from 'node:url';
import { check } from '../tools/reference.mjs';

const cli = resolve(process.env.TYPURS || fileURLToPath(new URL('../bin/typurs', import.meta.url)));
const reference = process.argv[2] && resolve(process.argv[2]);
const cwd = mkdtempSync(join(tmpdir(), 'typurs-polymorphic-'));
const put = (name, text) => writeFileSync(join(cwd, name), text);
function verify(text, codes = []) {
  put('use.ts', text);
  const args = ['--ignoreConfig', '--pretty', 'false', '--strict', '--module', 'esnext', '--target', 'esnext',
    '--skipLibCheck', '--moduleDetection', 'legacy', '--noEmit'];
  const run = path => check({ path, args }, cwd, 'use.ts').result;
  const actual = run(cli);
  if (reference) assert.deepEqual(actual, run(reference));
  assert.deepEqual(actual.diagnostics.map(d => Number(d.split(' TS')[1])).sort(), codes.toSorted(), JSON.stringify(actual));
  assert.equal(actual.status, codes.length ? 2 : 0);
}
try {
  const shape = `interface Chain {
  label: string;
  clone(): this;
  again(this: this, count: number): this;
  select(other: this): this;
  key: this["label"];
  next: this;
  pair: [this, this];
  make: new (other: this) => this;
}
interface Entry extends Chain { rank: number }
declare const entry: Entry;
declare const original: Chain;
`;
  verify(shape + `
const rank: number = entry.clone().next.pair[0].rank;
const key: string = entry["next"].key;
const chain: Entry = entry.again(1).again(2);
const constructed: Entry = new entry.make(entry);
function clone<T extends Chain>(value: T): T { return value.clone(); }
declare const opt: Entry | undefined;
const optional: Entry | undefined = opt?.again(1);
type Extended = Chain & { count: number };
declare const added: Extended;
const count: number = added.clone().count;
type Narrow = (Chain & { label: number })["key"];
declare const none: Narrow;
const neverValue: never = none;`);

  verify(shape + `
entry.select(original);
const bad: string = entry.clone();
const wrong: { clone(): string } = original;
const detached = entry.again;
detached(2);
interface Alternate extends Chain { other: number }
declare const either: Entry | Alternate;
either.again(1);`, [2741, 2322, 2322, 2684, 2684]);

  verify(`interface Callable {
  (item: this): this;
  new (other: this): this;
  label: string;
}
interface Derived extends Callable { rank: number }
declare const factory: Derived;
const copy: Derived = factory(factory);
const built: Derived = new factory(factory);
const wrong: string = factory(factory);
const bad: string = new factory(factory);`, [2322, 2322]);

  verify(`type Left = { a: number };
type Right = { b: boolean };
type Both = ((this: Left) => void) | ((this: Right) => void);
type NoReceiver = void;
interface Callable { (this: Left): void }
interface Hooks {
  run: Both;
  onClick: Callable;
  fire(this: NoReceiver): void;
  other: ((this: void) => number) | ((this: NoReceiver) => string);
  send<T>(this: this, item: T): T;
}
declare const both: Hooks & Left & Right;
declare const left: Hooks & Left;
declare const indexed: Hooks["run"];
both.run();
both.fire();
both.other();
both.onClick();
both.send("ok");
left.run();
indexed();
const callback = both.onClick;
callback();
const detached = both.send;
detached(12);`, [2684, 2684, 2684, 2684]);

  // Revisiting the same receiver on a recursive path must still check
  // the other members of the intersection, including a sibling field.
  verify(`interface Fluent {
  go(this: this, count: number): this;
  again<T>(this: this, item: T): T;
}
interface Item { label: string }
type Both = Fluent & Item;
type Other = Fluent & { label: number };
declare const first: Both;
declare const bad: Other;
const ok: Both = first.go(1);
const typed: number = first.again(5);
const no: Both = bad;
const wrong: (this: Both, count: number) => Both = bad.go;
const wrong2: (this: Both, item: number) => number = bad.again;
const f: (this: Both, item: number) => number = first.again;`, [2322, 2322, 2322]);

  verify(`declare function echo<T>(this: T, input: T): T;
echo(2);
echo(undefined);
echo<number>(2);
echo<void>(2);
declare const store: { read<T>(this: T, key: T): T };
store.read({ extra: true });
store.read(store);
store.read<string>("wrong");
declare const none: { read<T>(this: T): T };
const detached = none.read;
const empty: void = detached();`, [2345, 2684, 2345, 2353, 2684]);

  verify(`interface Entry {
  key: number;
  clone<T>(this: T, other: T): T;
  combine<T>(this: T, a: T, b: T): T;
  visit<T, R>(this: T, fn: (s: T) => R): R;
  select<T>(this: T, key: keyof T): void;
}
declare const chosen: Entry;
declare const maybe: Entry | undefined;
declare const plain: {key: number};
const common: {key: number} = chosen.clone(plain);
const nullable: Entry | null = chosen.clone(null);
const pair: Entry | null | undefined = chosen.combine(undefined, null);
const left: {key: number} | null = chosen.combine(null, plain);
const right: {key: number} | null = chosen.combine(plain, null);
const value: number = chosen.visit(s => s.key);
const wrong: string = chosen.visit(s => s.key);
chosen.clone({ key: 1 });
maybe?.select("key");
maybe?.select("missing");`, [2322, 2739, 2345]);

  verify(`interface Reader {
  value: number;
  compare<T>(this: {value:T}, other:T): T;
}
declare const item: Reader;
const good: number = item.compare(10);
item.compare("bad");
declare function guarded<T extends {key: number}>(this:T, input:T):T;
guarded({key:1});`, [2345, 2684]);

  verify(`interface Invalid {
  nested: { self: this };
  make: { new(): this };
  unknown: this["missing"];
}
type Outside = this;`, [2526, 2526, 2536, 2526]);

  verify(`interface Parent { copy(): this }
interface Child extends Parent { value: string }
declare const parentValue: Parent;
const wrong = { value: "x", copy() { return parentValue } };
const assigned: Child = wrong;
interface Invalid extends Parent { copy(): Parent }`, [2322, 2430]);

  verify(`interface Tree<T> { value: T; nested: Cell<this> }
interface Cell<T extends Tree<any>> extends Tree<T["value"]> { item: T }
interface Leaf extends Tree<string> { text: string }
declare const leaf: Leaf;
const base: Tree<string> = leaf;
const first: Leaf = leaf.nested.item;
interface Listener<T extends Tree<any>> { notify: (v: T["value"]) => void }
declare const listener: Listener<Leaf>;
const tooGeneral: Listener<Tree<string>> = listener;`, [2322]);

  verify(`interface Store<T> {
  select<K extends keyof this>(key: K): this[K]
  next(): this & { id: T }
  isCounted(): this is this & { count: number }
}
interface Special extends Store<string> { text: string }
declare const one: Special;
const chosen: string = one.next().select("id");
const wrong: number = one.select("text");
const absent = one.select("missing");
if (one.isCounted()) { const value: number = one.count }`, [2322, 2345]);

  verify(`interface Async { fetch(): Promise<this> }
interface Ready extends Async { data: string }
interface Failed extends Async { reason: number }
declare const source: Ready | Failed;
source.fetch().then((item: Ready | Failed) => {});
source.fetch().then((item: Ready) => {});`, [2345]);

  put('source.ts', shape + `
export const copy = entry.clone();
export const pair = entry.pair;
export const create = entry.make;
export const chain = entry${'.again(1)'.repeat(26)};`);
  const args = ['--ignoreConfig', '--pretty', 'false', '--strict', '--module', 'esnext', '--target', 'esnext',
    '--moduleDetection', 'legacy', '--declaration', '--emitDeclarationOnly', '--rootDir', '.', '--outDir', 'out'];
  assert.deepEqual(check({ path: cli, args }, cwd, 'source.ts').result, { status: 0, diagnostics: [] });
  if (reference) {
    put('consume.ts', `import { copy, pair, chain, create } from "./out/source";
const rank: number = copy.rank;
const again: number = pair[1].clone().rank;
const built: number = new create(chain).rank;
// @ts-expect-error a chained call preserves the concrete instance
const bad: string = chain;`);
    const args = ['--ignoreConfig', '--pretty', 'false', '--strict', '--module', 'esnext', '--target', 'esnext', '--noEmit'];
    assert.deepEqual(check({ path: reference, args }, cwd, 'consume.ts').result, { status: 0, diagnostics: [] });
  }
  console.log('Interface receivers retain inherited, projected and recursive types.');
} finally {
  rmSync(cwd, { force: true, recursive: true });
}
