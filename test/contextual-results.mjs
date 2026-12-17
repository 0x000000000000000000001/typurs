import assert from 'node:assert/strict';
import { mkdtempSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join, resolve } from 'node:path';
import { fileURLToPath } from 'node:url';
import { check } from '../tools/reference.mjs';

const cli = resolve(process.env.TYPURS || fileURLToPath(new URL('../bin/typurs', import.meta.url)));
const reference = process.argv[2] && resolve(process.argv[2]);
const cwd = mkdtempSync(join(tmpdir(), 'typurs-contextual-results-'));

function verify(source, codes = []) {
  writeFileSync(join(cwd, 'case.ts'), source);
  const args = ['--ignoreConfig', '--noEmit', '--strict', '--module', 'esnext', '--target', 'esnext'];
  const run = path => check({path, args}, cwd, 'case.ts').result;
  const actual = run(cli);
  if (reference) assert.deepEqual(actual, run(reference), source);
  assert.equal(actual.status, codes.length ? 2 : 0, JSON.stringify(actual));
  assert.deepEqual(actual.diagnostics.map(d => Number(d.split(' TS')[1])).sort(), codes.toSorted(), source);
}

try {
  // Nested aliases may repeat the same intersection behind a union.
  // Expanding each occurrence independently doubles the work per level.
  const nested = ['type Layer0 = { key: 1 };'];
  for (let i = 1; i <= 16; i++) nested.push(`type Layer${i} = Layer${i-1} & Layer${i-1};`);
  verify(`${nested.join('\n')}
type Input = ({ alternate: 1 } | Layer16) & { required: 1 };
const direct: Input = { alternate: 1, required: 1 };
const repeated: Input = { key: 1, required: 1 };
const missing: Input = { key: 1 };`, [2322]);
  // Large products fall back to checking the original intersection.
  const fields = Array.from({ length: 65 }, (_, i) => `{ p${i}: number }`).join(' & ');
  verify(`type Wide = (${fields} | { mark: string }) & { required: number };
declare const wide: ${fields};
declare const full: (${fields}) & { required: number };
const valid: Wide = full;
const invalid: Wide = wide;`, [2322]);
  verify(`export function empty<T>(): [T, T] | [undefined, undefined] {
  return [undefined, undefined];
}
type Result = ["ok", number] | ["err", string];
const success: Result = ["ok", 1];
const nested: [[string], 0] | [[number], 1] = [[2], 1];
const optional: [number] | [string, string] | null = ["a", "b"];
const readonlyPair: readonly [number, number] | readonly [null, string] = [null, ""];
const callbacks: [(n: number) => number, 0] | [(n: number) => string, 1] = [n => n + 1, 0];`);
  verify(`type Pair = [number, number] | [undefined, undefined];
const crossed: Pair = [0, undefined];
const badSlot: Pair = ["no", 42];
type Result = ["ok", number] | ["err", string];
const badTag: Result = ["other", 3];
const badPayload: Result = ["ok", "text"];
const tooLong: Result = ["ok", 3, 5];`, [2322, 2322, 2322, 2322, 2322]);
  verify(`const pairs: [string, number][] = [["first", 1]];
const more = pairs.concat([["second", 2], ["third", 3]]);
interface Indexed { [n: number]: unknown; count: number }
declare function accept(input: ["start"] | Indexed): void;
accept(["start"]);
accept(["stop"]);`, [2345]);
  verify(`type Reply = ["ok", number] | ["err", string];
declare let tag: ["ok"];
declare let good: [number];
declare let bad: [string];
const prefix: Reply = [...tag, 42];
const suffix: Reply = ["ok", ...good];
const illegalSuffix: Reply = ["ok", ...bad];
const illegalPrefix: Reply = [...tag, "bad"];
type Tail = [1, ...number[], 0] | [2, ...number[], "end"];
const right: Tail = [2, 5, "end"];
const wrong: Tail = [1, 5, "end"];`, [2322, 2322, 2322]);
  verify(`export const action: () => number = function () { throw 1; };
const service: { id(): string } = { id() { throw 1; } };
const stop = () => { throw 2; };
const impossible: never = stop();
function fail() { throw 3; }
const result: void = fail();`);
  verify(`function abort() { throw 1; }
class Base { load() { throw 1; } }
const a: never = abort();
const b: never = new Base().load();`, [2322, 2322]);

  const callbacks = `type Read = (input: string) => number;
declare function use(task: (ready: boolean) => PromiseLike<Read> | Read): void;
declare function load(task: (ready: boolean) => [0] | PromiseLike<[0]>): void;
`;
  verify(callbacks + `use(async ready => ready ? s => s.length : Promise.reject());
use(async ready => { return s => s.length; });
load(ready => ready ? [0] : Promise.reject());
load(async ready => ready ? [0] : Promise.reject());`);
  verify(callbacks + `use(async ready => s => s.toUpperCase());
use(async ready => { return false; });
load(async ready => { return [1]; });`, [2322, 2345, 2345]);

  const destructure = `declare function read(f: (xs: string[]) => void): void;
declare function named(f: (x: {id: string}) => void): void;
`;
  verify(destructure + `read(([s = undefined]) => { const val: string | undefined = s; });
named(({id = 0}) => { const val: string | number = id; });`);
  verify(destructure + `read(([s = undefined]) => { const val: string = s; });
named(({id = 0}) => { const val: string = id; });
read(([s = false]: string[]) => {});`, [2322, 2322, 2322]);

  verify(destructure + `named(({missing = 0}) => {});
declare function pair(f: (xs: [string, number]) => void): void;
pair(([s, n, missing]) => {});`, [2339, 2493]);

  const options = `type Link = { url: string; render: (label: string) => string }
          | { url?: never; render: (index: number) => string };
declare const host: string;
type Mode = ({ active: true } | { active?: false })
  & ({ text: true; send: (s: string) => string } | { text: false; send: (n: number) => string });
`;
  verify(options + `const target: Link = {url: \`https://\${host}\`, render: x => x.toUpperCase()};
const other: Link = {url: undefined, render: n => n.toFixed()};
const item: Mode = {text: false, send: n => n.toFixed()};`);
  verify(options + `const target: Link = {url: host, render: x => x.wrongMember()};
const item: Mode = {text: true, send: s => s.wrongMember()};`, [2339, 2339]);
  verify(options + `declare const maybe: string | undefined;
const item: Link = {url: maybe, render: x => x};`, [7006]);
  verify(`type Choice = {kind: "first"; payload: {index: number}} | {kind: "other"; payload: null} | {kind: "last"; count: number};
const wrong: Choice = {kind: "first", payload: null};`, [2322]);
  verify(`type Panel = ({a?: number} | {b?: string}) & {c?: number};
const unrelated = {extra: "no key in common"};
const item: Panel = unrelated;`, [2322]);
  // Declaration emit must preserve the difference between inferred
  // never on expressions and the void convention on declarations.
  writeFileSync(join(cwd, 'api.mts'), `export const stop = () => { throw new Error("stop"); };
export const reject = async () => { throw new Error("fail"); };
export function fail() { throw new Error("fail"); }
export async function abort() { throw new Error("abort"); }
export const parse = function () { throw new Error("error"); };
export const service = { read() { throw new Error("missing"); } };`);
  const flags = ['--ignoreConfig', '--strict', '--module', 'esnext', '--target', 'esnext'];
  const tools = reference ? [cli, reference] : [cli];
  for (const [index, path] of tools.entries()) {
    const dir = 'emit' + index;
    const args = [...flags, '--declaration', '--emitDeclarationOnly', '--outDir', dir];
    assert.deepEqual(check({ path, args }, cwd, 'api.mts').result, { status: 0, diagnostics: [] });
    writeFileSync(join(cwd, 'use.mts'), `import {stop, reject, fail, abort, parse, service} from "./${dir}/api.mjs";
const a: () => never = stop;
const b: () => Promise<never> = reject;
const c: () => void = fail;
const d: () => Promise<void> = abort;
const e: () => never = parse;
const f: () => never = service.read;
const bad: () => never = fail;
const bad2: () => Promise<never> = abort;`);
    for (const reader of tools) {
      assert.deepEqual(check({ path: reader, args: [...flags, '--noEmit'] }, cwd, 'use.mts').result, {
        status: 2, diagnostics: ['use.mts(8,7) TS2322', 'use.mts(9,7) TS2322'],
      });
    }
  }
  console.log('Contextual callback results, destructured defaults and discriminants verified');
} finally {
  rmSync(cwd, {recursive: true, force: true});
}
