import assert from 'node:assert/strict';
import { mkdtempSync, readFileSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join, resolve } from 'node:path';
import { fileURLToPath } from 'node:url';
import { check } from '../tools/reference.mjs';
import { withDiagnostics } from './check-diagnostics.mjs';

withDiagnostics('variadic-tuples', verify => {
  // A spread can contribute both known positions and an open region.
  verify(`declare const all: readonly [id: number, tag: string, ...flags: boolean[]];
declare const wrong: [number, number, ...boolean[]];
declare const invalid: [number, string, ...number[]];
declare const before: [string, ...boolean[]];
declare const after: [number, ...boolean[], string];
declare function report(id: number, tag: string, ...flags: boolean[]): void;
declare function fixed(id: number, tag: string): void;
report(...all);
report(3,...before);
report(...[...all]);
report(...[3, ...before]);
report(...wrong);
report(...invalid);
report(...after);
report(...[3, ...before, ...before]);
fixed(...all);
fixed(...after);`, [2345, 2345, 2556, 2345, 2556, 2556]);

  // A spread of unknown length cannot guarantee a required position.
  verify(`declare const numbers: number[], names: string[], either: (number|string)[];
declare function optional(a?: number, b?: number): void;
declare function prefix(s: string, a?: number, b?: number): void;
declare function empty(): void;
optional(...numbers);
optional(1, ...numbers);
optional(...numbers, ...numbers);
optional(...numbers, "bad");
optional(...either);
optional(1,2,...numbers);
prefix("first", ...numbers);
prefix("first", ...names);
prefix(...names);
empty(...numbers);`, [2345, 2345, 2556, 2345, 2556, 2556]);

  // Named tuples also give callbacks in literals a context from the right.
  verify(`type Run = (n: number) => void;
type Finish = (name: string) => void;
type Tasks = [...Run[], Finish];
type Schedule = [Finish, ...Run[], Finish];
declare function report(s: string): void;
declare function count(n: number): void;
declare function exec(...tasks: Tasks): void;
const only: Tasks = [name => report(name)];
const both: Tasks = [x => count(x), name => report(name)];
const many: Tasks = [x => count(x), y => count(y), name => report(name)];
const job: Schedule = [a => report(a), b => count(b), c => report(c)];
const bad: Tasks = [n => report(n), name => count(name)];
const cast = [x => count(x), y => report(y)] as Tasks;
const invalid = [x => report(x), y => count(y)] as Tasks;
const expected = [n => count(n), name => report(name)] satisfies Tasks;
const missing: Tasks = [];
exec(n => count(n), name => report(name));
exec(n => report(n), name => count(name));
exec();`, [2345, 2345, 2345, 2345, 2322, 2345, 2345, 2345]);

  // The suffix is counted from the right, including after an open spread.
  verify(`declare const list: number[], xs: [number, ...boolean[], string];
declare function split<T extends unknown[]>(...args: [number, ...T, string]): T;
declare function box(...args: [number, ...boolean[], string]): void;
declare function tail<T extends number[]>(...xs: [...T,string]): T;
const a: [number, boolean] = split(1, 2, true, "last");
const b: boolean[] = split(...xs);
const c: [] = split(1, "x");
const d: number[] = split(1, ...list, "last");
split();
split(1);
split("x","y");
split(1,2);
split<["x", "y"]>(1,"z","y","e");
split<number[]>(1,2,true,"e");
split<[]>(1,"e");
box(1,"y");
box(1,true,"y");
box(1,1,"y");
box(...xs);
box(1);
tail(1,2,false);
tail(1,false,"last");`, [2555, ...Array(9).fill(2345)]);
});

const cli = resolve(process.env.TYPURS || fileURLToPath(new URL('../bin/typurs', import.meta.url)));
const oracle = process.argv[2] && resolve(process.argv[2]);
const cwd = mkdtempSync(join(tmpdir(), 'typurs-variadic-tuples-'));
const args = ['--ignoreConfig', '--strict', '--pretty', 'false', '--module', 'esnext',
  '--moduleDetection', 'force', '--target', 'esnext'];
try {
  writeFileSync(join(cwd, 'api.ts'), `declare function tuple<T extends unknown[]>(...args: T): T;
declare function keep<const T extends readonly unknown[]>(...args: T): T;
declare function inner<const T extends readonly unknown[]>(...args: [string, ...T, number]): T;
type Frame<T extends unknown[], End> = [number, ...T, End];
declare function tagged<T extends any[], E>(...xs: Frame<T, E>): [T, E];
declare const entries: readonly [name: "yes", ...ids: number[]];
declare const flags: boolean[], list: readonly number[];
export const labels = tuple(1, ...entries);
export const suffix = tuple(...entries, false);
export const copied = keep(...list);
export const pinned = keep(1, ...flags, 2);
export const captured = inner("id", 1, true, 3);
export const nested = tagged(1, 2, "tag", true);
export const empty = tagged(1, "last");`);
  writeFileSync(join(cwd, 'use.ts'), `import { labels, suffix, copied, pinned, captured, nested, empty } from "./out/api.js";
const a: [number, "yes", ...number[]] = labels;
const b: ["yes", ...number[], boolean] = suffix;
const c: number[] = copied;
const d: readonly [1, ...boolean[], 2] = pinned;
const e: [1, true] = captured;
const f: [[number, string], boolean] = nested;
const g: [[], string] = empty;
const wrong: string = nested[1];
const other: [1,false] = captured;`);
  const run = (path, file, ...flags) => check({ path, args: [...args, ...flags] }, cwd, file).result;
  for (const writer of [cli, oracle].filter(Boolean)) {
    rmSync(join(cwd, 'out'), { recursive: true, force: true });
    const output = run(writer, 'api.ts', '--declaration', '--emitDeclarationOnly', '--noEmitOnError', '--outDir', 'out');
    assert.deepEqual(output, { status: 0, diagnostics: [] });
    const text = readFileSync(join(cwd, 'out/api.d.ts'), 'utf8');
    assert.match(text, /name: "yes", \.\.\.ids: number\[\]/);
    const result = run(cli, 'use.ts', '--noEmit');
    assert.equal(result.status, 2, text);
    assert.deepEqual(result.diagnostics.map(d => d.split(' TS')[1]), ['2322','2322'], text);
    if (oracle) assert.deepEqual(result, run(oracle, 'use.ts', '--noEmit'), text);
  }
} finally {
  rmSync(cwd, { recursive: true, force: true });
}
