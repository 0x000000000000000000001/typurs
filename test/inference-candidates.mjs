import assert from 'node:assert/strict';
import { spawnSync } from 'node:child_process';
import { mkdtempSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join, resolve } from 'node:path';
import { fileURLToPath } from 'node:url';

const cli = resolve(process.env.TYPURS || fileURLToPath(new URL('../bin/typurs', import.meta.url)));
const reference = process.argv[2] && resolve(process.argv[2]);
const cwd = mkdtempSync(join(tmpdir(), 'typurs-inference-candidates-'));
const put = (name, source) => writeFileSync(join(cwd, name), source);

function run(bin, args, expected = 0) {
  const options = ['--strict', '--ignoreConfig', '--target', 'esnext', '--module', 'esnext', '--pretty', 'false'];
  const proc = spawnSync(bin, [...options, ...args], { cwd, encoding: 'utf8', timeout: 10000 });
  assert.ifError(proc.error);
  const text = proc.stdout + proc.stderr;
  assert.equal(proc.status, expected, text);
  return [...text.matchAll(/\((\d+),(\d+)\): error TS(\d+):/g)].map(m => m.slice(1).map(Number));
}

function check(source, codes) {
  put('case.mts', source);
  const args = ['--noEmit', 'case.mts'];
  const actual = run(cli, args, codes.length ? 2 : 0);
  assert.deepEqual(actual.map(d => d[2]), codes, source);
  if (reference) assert.deepEqual(actual, run(reference, args, codes.length ? 2 : 0), source);
}

try {
  check(`interface Packet<T> { value: T }
declare function packet<T>(arg: Packet<T> | T): Packet<T>;
function read<U>(arg: U | Packet<U>): U {
  return packet(arg).value;
}
declare const stored: Packet<"stable">, record: { value: "field" };
const stable: "stable" = packet(stored).value;
const field: "field" = packet(record).value;
declare function one<T>(arg: T | readonly T[]): Packet<T>;
declare const source: "a" | readonly ["b"];
const result: "a" | "b" = one(source).value;
const frozen = ["abc"] as const;
const value: "abc" = one(frozen).value;
declare function mutable<T>(arg: T | T[]): Packet<T>;
const item: "abc" = mutable(["abc"] as const).value;
const all: readonly ["abc"] = mutable(frozen).value;
declare function fields<K extends string>(input: { fields: K | K[] }): Record<K, number>;
const options: { host: number, port: number } = fields({ fields: ["host", "port"] });
const singleton: { name: number } = fields({ fields: "name" });
declare function filter<T>(arg: T | string): Packet<T>;
declare const mixed: "text" | 1;
const exact: 1 = filter(mixed).value;
`, []);

  check(`interface Packet<T> { value: T }
declare function packet<T>(arg: Packet<T> | T): Packet<T>;
declare const mismatch: string | Packet<number>;
packet(mismatch);
const fresh: "plain" = packet({ value: "plain" }).value;
declare function one<T>(arg: T | readonly T[]): Packet<T>;
declare const invalid: string | readonly number[];
one(invalid);
declare const source: "a" | readonly ["b"];
const single: "b" = one(source).value;
const frozen = ["abc"] as const;
const invalidItem: "def" = one(frozen).value;
declare function read<T>(arg: readonly T[]): Packet<T>;
declare const arrays: string[] | number[];
read(arrays);
declare function fields<K extends string>(input: { fields: K | K[] }): Record<K, number>;
fields({ fields: ["host", "port"] }).missing;
`, [2345, 2322, 2345, 2322, 2322, 2345, 2339]);

  check(`type Base = { name: string };
type Detailed = { name: string, units: number };
declare const base: Base, maybe: Detailed | undefined;
declare function choose<T>(a: T, b: T): { item: T };
declare const impossible: never, exact: "known";
const fixed: "known" = choose(impossible, exact).item;
const widened: "known" = choose(impossible, "known").item;
const left: Base | undefined = choose(maybe, base).item;
const right: Base | undefined = choose(base, maybe).item;
const unsafe: Base = choose(maybe, base).item;
const tooSpecific: Detailed | undefined = choose(base, maybe).item;
declare const soft: "soft" | undefined, hard: "hard" | null;
const mode: "soft" | "hard" | undefined | null = choose(hard, soft).item;
const missing: "hard" | "soft" | null = choose(soft, hard).item;
declare function many<T>(...values: T[]): { item: T };
const statuses: "ok" | "error" | undefined = many("ok" as const, undefined, "error" as const).item;
const wrong: "ok" | undefined = many("ok" as const, "error" as const, undefined).item;
choose(1, "wrong");
`, [2322, 2322, 2322, 2322, 2322, 2345]);

  check(`interface Entry { key: string }
interface Book extends Entry { isbn: number }
interface Note extends Entry { body: string }
declare function isBook(x: Entry): x is Book;
declare function isNote(x: Entry): x is Note;
declare function cast<T, U extends T>(x: T, test: (x: T) => x is U): U;
declare function consume<T, U extends T>(t: T, u: U, f: (x: T) => void): { input: T, output: U };
declare function accept(x: Entry): void;
declare function check<T, U extends T>(xs: readonly T[], f: (x: T) => x is U): xs is readonly U[];
declare const item: Book, other: Note, either: readonly Book[] | readonly Note[];
const note: Note = cast(item, isNote);
const book: Book = cast(other, isBook);
const left: Entry = consume(item, other, accept).input;
const right: Note = consume(item, other, accept).output;
const same: Book = consume(item, item, accept).input;
check(either, isBook);
check(either, isNote);
declare function only(x: Book): void;
consume(item, other, only);
const wrong: Book = cast(item, isNote);
const wrong2: Book = consume(item, other, accept).input;
`, [2741, 2741, 2741]);

  // Client checks distinguish the inferred types even if declaration
  // printers order a union differently or emit different private names.
  put('api.mts', `interface Entry { key: string }
interface Book extends Entry { isbn: number }
interface Note extends Entry { body: string }
declare function isNote(x: Entry): x is Note;
declare function cast<T, U extends T>(x: T, test: (x: T) => x is U): U;
declare const item: Book;
export const result = cast(item, isNote);
declare function one<T>(arg: T | readonly T[]): { value: T };
declare const source: "a" | readonly ["b"];
export const mode = one(source).value;
declare function choose<T>(a: T, b: T): { value: T };
declare const possible: Book | undefined, note: Entry;
export const maybe = choose(possible, note).value;`);
  const compilers = [cli, reference].filter(Boolean);
  for (const [i, writer] of compilers.entries()) {
    const dir = 'out' + i;
    assert.deepEqual(run(writer, ['--declaration', '--emitDeclarationOnly', '--outDir', dir, 'api.mts']), []);
    put('use.mts', `import { result, mode, maybe } from "./${dir}/api.mjs";
const body: string = result.body;
const status: "a" | "b" = mode;
const key: string | undefined = maybe?.key;
const book: { isbn: number } = result;
const first: "a" = mode;
const certain: { key: string } = maybe;`);
    for (const reader of compilers) {
      assert.deepEqual(run(reader, ['--noEmit', 'use.mts'], 2), [[5, 7, 2741], [6, 7, 2322], [7, 7, 2322]]);
    }
  }

  console.log('Generic inference from unions, containers and repeated arguments passed');
} finally {
  rmSync(cwd, { recursive: true, force: true });
}
