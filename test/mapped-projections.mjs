import assert from 'node:assert/strict';
import { spawnSync } from 'node:child_process';
import { mkdtempSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join, resolve } from 'node:path';
import { fileURLToPath } from 'node:url';

const cli = resolve(process.env.TYPURS || fileURLToPath(new URL('../bin/typurs', import.meta.url)));
const reference = process.argv[2] && resolve(process.argv[2]);
const cwd = mkdtempSync(join(tmpdir(), 'typurs-mapped-'));
const args = ['--noEmit', '--ignoreConfig', '--strict', '--module', 'esnext', '--target', 'esnext',
  '--moduleDetection', 'force', '--pretty', 'false', '--skipLibCheck', 'input.ts'];

function check(bin, missing = false) {
  const proc = spawnSync(bin, args, {cwd, encoding: 'utf8', timeout: 15000});
  assert.ifError(proc.error);
  const output = proc.stdout + proc.stderr;
  assert.equal(proc.status, 2, output);
  const errors = [...output.matchAll(/input.ts\((\d+),(\d+)\): error TS(\d+)/g)];
  assert.equal(errors.length, (output.match(/error TS/g) || []).length, output);
  if (missing) {
    assert.deepEqual(errors.map(m => Number(m[3])), [2739, 2740, 2741], output);
    assert.match(output, /from type 'Target': other, final/);
    assert.match(output, /from type 'Wide': z, y, n, a, and 3 more/);
    assert.match(output, /Property 'only' is missing/);
  } else {
    assert.deepEqual(errors.map(m => Number(m[3])), [2322, 2322, 2322, 2540], output);
  }
  return errors.map(m => m.slice(1).map(Number));
}

try {
  // Reads of the same key can select different members of the payload
  // depending on the second type argument of the enclosing mapped type.
  writeFileSync(join(cwd, 'input.ts'), `
interface Model { tag: string; props: { data: unknown; info: unknown } }
type Table<T extends Model[], K extends keyof Model["props"]> = {
  readonly [I in T[number] as I["tag"]]?: I["props"][K]
};
type A = { tag: "id"; props: { data: number; info: string } };
type B = { tag: "active"; props: { data: boolean; info: string } };
type Cases = [A, B];
declare const values: Table<Cases, "data">;
declare const labels: Table<Cases, "info">;
const id: number | undefined = values.id;
const title: string | undefined = labels.id;
const state: boolean | undefined = values.active;
const wrong1: string | undefined = values.id;
const wrong2: boolean | undefined = labels.active;
const wrong3: string | undefined = values.active;
values.active = true;
`);
  const projections = check(cli);
  if (reference) assert.deepEqual(projections, check(reference), 'remapped keys and indexed payloads');

  for (const n of [3, 16, 17, 257, 1000]) {
    const fields = Array.from({length: n}, (_, i) =>
      `${i % 3 === 0 ? 'readonly ' : ''}p${i}${i % 9 === 0 ? '?' : ''}: ${['string', 'number', 'boolean'][i % 3]};`);
    // Reverse the input on alternate widths. Preserve the first property
    // encountered on collisions while collecting the full union of values.
    if (n % 2 === 0) fields.reverse();
    writeFileSync(join(cwd, 'input.ts'), `
type Data = { ${fields.join('\n')} };
type Copy<T> = { [K in keyof T]: T[K] };
type WithKey<T> = { [K in keyof T]: { key: K, value: T[K] } };
type Mutable<T> = { -readonly [K in keyof T]-?: T[K] };
type Groups<T> = { [K in keyof T as "all" | K]: T[K] };
declare const original: Copy<Copy<Data>>;
declare const keyed: WithKey<Data>;
declare const mutable: Mutable<Copy<Data>>;
declare const grouped: Groups<Data>;
const first: string | undefined = original.p0;
const second: number = original.p1;
const pair: { key: "p2", value: boolean } = keyed.p2;
mutable.p0 = "text";
const present: string = mutable.p0;
const combined: boolean | number | string | undefined = grouped.all;
const single: boolean = grouped.p2;
const wrongValue: number = original.p2;
const wrongKey: "p0" = keyed.p2.key;
const partial: boolean = grouped.all;
original.p0 = "text";
`);
    const actual = check(cli);
    if (reference) assert.deepEqual(actual, check(reference), `shape with ${n} fields`);
  }
  // A remapping may select keys from the member type itself. Exercise
  // literal and aliased inputs, repeated projections, and a readonly base.
  for (const n of [4, 33, 256]) {
    const fields = Array.from({length: n}, (_, i) =>
      `key${i}: { keep: ${i % 2 === 1}; nested: { value: ${i} } };`);
    const shape = `{ ${fields.join('\n')} }`;
    const last = n % 2 ? n - 2 : n - 1;
    writeFileSync(join(cwd, 'input.ts'), `
type Shape = { [name: string]: { keep: boolean; nested: { value: number } } };
type ExtractValues<T extends Shape> = {
  [K in keyof T as T[K] extends { keep: true } ? K : never]: T[K]["nested"]["value"]
};
type Data = ${shape};
declare const plain: ExtractValues<Data>;
declare const inline: ExtractValues<${shape}>;
declare const frozen: ExtractValues<Readonly<${shape}>>;
const valid: ${last} = inline.key${last};
const invalid1: string = inline.key${last};
const invalid2: boolean = plain.key1;
const invalid3: 0 = frozen.key1;
frozen.key1 = 1;
`);
    const actual = check(cli);
    if (reference) assert.deepEqual(actual, check(reference), `conditional mapping with ${n} fields`);
  }
  // Check diagnostic ordering on either side of the name index threshold.
  for (const n of [30, 64, 1000]) {
    const properties = Array.from({length: n}, (_, i) => `p${i}: number;`);
    const common = properties.join(' ');
    writeFileSync(join(cwd, 'input.ts'), `
type Source = { ${common} };
declare const source: Source;
interface Target { ${properties.toReversed().join(' ')} optional?: boolean; other: number; final: string }
interface Wide { ${common} z: string; y: string; n: number; a: number; b: number; c: number; aa: string }
interface Single { ${common} only: number; optional?: string }
const miss: Target = source;
const group: Wide = source;
const single: Single = source;
`);
    const actual = check(cli, true);
    if (reference) assert.deepEqual(actual, check(reference, true));
  }
  console.log('Mapped projections, collisions, modifiers and missing-property diagnostics passed');
} finally {
  rmSync(cwd, {force:true, recursive:true});
}
