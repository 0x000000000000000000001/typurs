import assert from 'node:assert/strict';
import { mkdtempSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join, resolve } from 'node:path';
import { fileURLToPath } from 'node:url';
import { check } from '../tools/reference.mjs';

const cli = resolve(process.env.TYPURS || fileURLToPath(new URL('../bin/typurs', import.meta.url)));
const reference = process.argv[2] && resolve(process.argv[2]);
const cwd = mkdtempSync(join(tmpdir(), 'typurs-assertions-'));
const args = ['--ignoreConfig', '--pretty', 'false', '--strict', '--module', 'esnext', '--target', 'esnext',
  '--skipLibCheck', '--moduleDetection', 'force', '--noEmit'];
function verify(text, codes = []) {
  writeFileSync(join(cwd, 'use.ts'), text);
  const run = path => check({ path, args }, cwd, 'use.ts').result;
  const actual = run(cli);
  if (reference) assert.deepEqual(actual, run(reference), text);
  assert.deepEqual(actual.diagnostics.map(d => Number(d.split(' TS')[1])).sort(), codes.toSorted(), JSON.stringify(actual));
  assert.equal(actual.status, codes.length ? 2 : 0);
}
try {
  const values = `
declare const mixed: (number | string)[];
declare const data: [number, string] | [number, string, string];
declare const union: number | boolean;
declare const record: { value: string | number; meta: true };
`;
  verify(values + `
data.slice(1) as readonly string[];
mixed as readonly (string | boolean)[];
union as boolean | string;
record as { value: boolean | number };
`);
  verify(values + `
mixed as readonly boolean[];
union as string | null;
record as { value: boolean };
record as { value: number; other: string };
const arrayAssignment: readonly string[] = mixed;
const propertyAssignment: { value: number } = record;
`, [2352, 2352, 2352, 2352, 2322, 2322]);

  verify(`
type Origin = "east" | "west";
type Destination = "north" | "south";
declare const origin: Origin;
declare const route: { direction: Origin };
origin as Destination;
route as { direction: Destination };
`, [2352]);
  const weak = `
declare const text: string;
declare const values: number[];
declare const format: (value: string) => string;
declare const flag: boolean;
declare const info: { enabled?: boolean };
declare const other: { enabled: number; count: number };
`;
  verify(weak + `
text as { enabled?: boolean };
text as { length?: number };
values as { label?: string };
format as { label?: string };
format as { length?: number };
info as string;
info as number;
info as readonly string[];
info as (x: string) => string;
`);
  verify(weak + `
text as { length?: string; enabled?: boolean };
values as { length?: boolean };
format as { name?: number };
other as { enabled?: boolean };
flag as { label?: string };
info as "fixed";
info as 1;
const invalid: { enabled?: boolean } = text;
const list: { enabled?: boolean } = values;
const wrong: { enabled?: boolean } = format;
`, [2352, 2352, 2352, 2352, 2352, 2352, 2352, 2559, 2559, 2559]);
  const options = `
enum Mode { Day = "day", Night = "night" }
interface Options { entries: number[]; settings: { mode: Mode } }
`;
  verify(options + `
({ entries: [], settings: { mode: "night" } }) as Options;
({ entries: [], settings: { mode: "day" as const } }) as Options;
`);
  verify(options + `
({ entries: [], settings: { mode: true } }) as Options;
({ entries: [], settings: { mode: "other" } }) as Options;
`, [2352, 2352]);

  verify(`
function project<T, U extends T, V extends T | number>(key: string, index: number, tag: symbol, value: T, subtype: U) {
  key as keyof T;
  index as keyof T;
  tag as keyof T;
  value as U;
  value as V;
  subtype as T;
  value as { id: string };
  return {} as T;
}
`);
  verify(`
function reject<T, U, V extends string, N extends null | undefined>(value: T, bounded: V, n: N) {
  value as U;
  bounded as T;
  bounded as number;
  n as {};
  true as keyof T;
  1 as keyof { label: string };
}
`, [2352, 2352, 2352, 2352, 2352, 2352]);

  verify(`
[undefined, ""] as [void, string];
[[]] as [void[]];
[[], [42]] as readonly [string[], number[]];
[[true, 1]] as [[boolean, number]];
[1] as [1] | [2];
`);
  verify(`
[1, "x"] as [string, number];
[1, "x"] as [number];
[] as [number];
[1] as [2] | [3];
[[1, 2]] as [[number, string]];
`, [2352, 2352, 2352, 2352, 2352]);
  verify(`
declare const frozen: readonly [number, string];
frozen as [number, string];
frozen as number[];
([1] as const) as number[];
([1] as const) as string[];
`, [4104, 2352]);
  verify(`
const increment = (value => value + 1) as (n: number) => number;
const wrong = (value => value) as (n: number) => string;
const nested = { map: v => v } as { map: (n: number) => string };
const invalid = (value => value.missing) as (n: number) => string;
`, [2352, 2352, 2339]);
  verify(`
type Overwrite<T, V> = { [K in keyof T]: K extends keyof V ? V[K] : T[K] };
interface Config { name: string; schema: string; }
type MakeConfig<T extends { name: string }, N extends string> = { name: T['name']; tableName: N } & {};
function sameParam<T extends { name: string }, N extends string>(x: Overwrite<Config, { name: N }>) {
  return x as Overwrite<Config, { name: MakeConfig<T, N>['tableName'] }>;
}
function otherParam<T extends { name: string }, N extends string, N2 extends string>(x: Overwrite<Config, { name: N }>) {
  return x as Overwrite<Config, { name: MakeConfig<T, N2>['tableName'] }>;
}
`, [2352]);
  console.log('Type assertions preserve structural overlap, tuple positions and generic constraints.');
} finally {
  rmSync(cwd, { force: true, recursive: true });
}
