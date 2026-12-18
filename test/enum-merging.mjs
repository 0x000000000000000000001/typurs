import assert from 'node:assert/strict';
import { spawnSync } from 'node:child_process';
import { existsSync, mkdtempSync, readFileSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join, resolve } from 'node:path';
import { fileURLToPath, pathToFileURL } from 'node:url';
import { check } from '../tools/reference.mjs';

const cli = resolve(process.env.TYPURS || fileURLToPath(new URL('../bin/typurs', import.meta.url)));
const reference = process.argv[2] && resolve(process.argv[2]);
const cwd = mkdtempSync(join(tmpdir(), 'typurs-enum-merging-'));
const put = (file, text) => writeFileSync(join(cwd, file), text);
const options = ['--ignoreConfig', '--strict', '--module', 'esnext', '--target', 'esnext', '--pretty', 'false'];
function verify(text, codes = []) {
  put('case.ts', text);
  const evaluate = path => check({ path, args: [...options, '--noEmit'] }, cwd, 'case.ts').result;
  const actual = evaluate(cli);
  if (reference) assert.deepEqual(actual, evaluate(reference), text);
  assert.deepEqual(actual.diagnostics.map(d => Number(d.split(' TS')[1])).sort(), codes.toSorted(), text);
  assert.equal(actual.status, codes.length ? 2 : 0);
}

function compile(path, ...args) {
  const built = spawnSync(path, [...options, ...args], { cwd, encoding: 'utf8' });
  assert.ifError(built.error);
  assert.equal(built.status, 0, built.stdout + built.stderr);
}

try {
  verify(`declare function read(): number;
enum State { Text = "ok", Count = 2, Sample = read() }
enum State { Offset = 10, Next }
declare const n: number;
declare const s: string;
n > State.Count;
n > State.Sample;
s > State.Text;
const next: 11 = State.Next;`);
  verify(`namespace Outer { export enum Size { A = "cat".length } }
namespace Outer { export enum Size { B, C } }
namespace Outer { export enum Size { D = Math.floor(Math.random() * 5), E = 8, F } }
const value: 9 = Outer.Size.F;`);
  verify(`namespace Outer { export enum Size { A } }
namespace Outer { export enum Size { B = "cat".length } }
namespace Outer { export enum Size { C } }`, [2432]);
  verify(`declare function read(): number;
enum Id { A = read(), B, C = 10, D }
const d: 11 = Id.D;`, [1061]);
  verify(`declare function text(): string;
declare function size(n: number): number;
enum Invalid { A = text(), B = size("no"), C = absent() }`, [18033, 2345, 2304]);
  verify(`declare function lengthOf(value: string): number;
const enum Fixed { A = Math.random(), B = lengthOf(1) }
declare enum Decl { A = "cat".length, B = lengthOf("ok") }`, [2474, 2474, 2345, 1066, 1066]);
  verify(`enum Broken { A; B: 2, C: 3; }
enum Next { X Y, Z }`, [1357, 1357, 1357, 1357, 1357]);

  verify(`function flag(bit: number) { enum Local { A = bit, B } }
function other(bit: string) { enum Local { X = bit } }
function kind(bit: boolean) { enum Local { X = bit } }
function fixed(bit: number) { const enum Local { X = bit } }
let n = 7;
enum A { X = n, Next, Last = X + 1 }`, [1061, 18033, 18033, 2474, 1061]);
  verify(`const broad: number = 4;
const label: string = "text";
enum Values { X = broad, Next, Text = label }`, [1061, 18033]);
  verify(`function shadow(bit: number) { enum Local { X = bit, bit = 4 } }`, [2651]);
  // TS2474 prevents a parameter from being a const enum value. With
  // --noCheck, TS7 still erases the declaration and leaves a dangling
  // read. Compare emission only. Calling broken() would throw.
  const broken = 'export function broken(bit: number) { const enum Local { A = bit } return Local.A; }';
  verify(broken, [2474]);
  put('broken.mts', broken);
  for (const [compiler, dir] of [[cli, 'local'], [reference, 'expected']]) {
    if (!compiler) continue;
    compile(compiler, '--noCheck', '--outDir', dir, 'broken.mts');
    const js = readFileSync(join(cwd, dir, 'broken.mjs'), 'utf8').trim().replace(/\s+/g, ' ');
    assert.equal(js, 'export function broken(bit) { return Local.A; }');
  }

  // The later binding shadows the file constant throughout the block.
  // Never emit the outer value on a diagnostic-only recovery path.
  put('blocked.mts', `const bit = 7;
function test() { enum Local { A = bit } const bit = 2; }`);
  const blocked = spawnSync(cli, [...options, '--noCheck', 'blocked.mts'], { cwd, encoding: 'utf8' });
  assert.equal(blocked.status, 2, blocked.stdout + blocked.stderr);
  assert.match(blocked.stdout + blocked.stderr, /TS90001:/);
  assert.ok(!existsSync(join(cwd, 'blocked.mjs')));

  put('names.mts', `const bit = 7;
const label = "row";
let n = 5;
export enum Values { First = bit, Next, Dynamic = n, Runtime = n + 4, Text = label + "!" }
export function flag(bit: number): number {
  enum Local { A = bit, B = A + 3 }
  return Local.B;
}
export const arrow = (bit: number): number => { enum Local { A = bit } return Local.A; };
export class Bits {
  read(bit: number): number { enum Local { A = bit } return Local.A; }
}`);
  for (const [compiler, dir] of [[cli, 'local'], [reference, 'expected']]) {
    if (!compiler) continue;
    for (const unchecked of [false, true]) {
      const out = unchecked ? dir + '-unchecked' : dir;
      compile(compiler, '--outDir', out, unchecked ? '--noCheck' : '--declaration', 'names.mts');
      const ns = await import(pathToFileURL(join(cwd, out, 'names.mjs')));
      assert.equal(ns.flag(1), 4);
      assert.equal(ns.flag(9), 12);
      assert.equal(ns.arrow(3), 3);
      assert.equal(new ns.Bits().read(12), 12);
      assert.deepEqual(ns.Values, { First: 7, Next: 8, Dynamic: 5, Runtime: 9, Text: 'row!',
        7: 'First', 8: 'Next', 5: 'Dynamic', 9: 'Runtime' });
      if (!unchecked) {
        const types = readFileSync(join(cwd, out, 'names.d.mts'), 'utf8').replace(/\s+/g, ' ');
        assert.match(types, /enum Values \{ First = 7, Next = 8, Dynamic, Runtime, Text = "row!" \}/);
      }
    }
  }

  // A single enum mixes imported constants, live calls, aliases and
  // unqualified member reads. A second declaration reuses the same object.
  put('package.json', '{"type":"module"}');
  put('tools.ts', `export enum Level { Low = 6, High = Low << 2, Label = "T" }
export enum Level { Size = "test".length }
export const seen: number[] = [];
export function record(n: number) { seen.push(n); return n; }`);
  put('values.ts', `import { Level as Grade, record as read } from "./tools.js";
function apply(callback: (n: number) => number) { return callback(4); }
function unpack(item: { Next: number | string }) { return Number(item.Next); }
const Next = "outside";
export enum Result {
  Label = Grade.Label + "A", First = Grade.Low, Next,
  FromCall = read(Grade.High), More = read(Next) + read(FromCall)
}
export enum Result { Tag = "abc".length, Last = read(More as number), Reset = 9, End }
export enum Result { Begin = 11, Shadow = apply(Next => Next * 3), Copy = unpack({ Next }) }
export const outer = Next;
export namespace Group {
  export let scale = 5;
  export enum Step { Start = read(scale), Next = read(Start) }
}
export namespace Group {
  export enum Step { Reset = 9, Done = read(Step.Next), Last = read(Start) }
}`);

  // Computed reads keep this import alive after the other members fold.
  put('copy.ts', `import { Level as Original } from "./tools.js";
export enum Copy { Text = Original.Label, Low = Original.Low, Next, Size = Original.Size, Plus = Original.Size + 1 }`);

  for (const [compiler, dir] of [[cli, 'out'], [reference, 'ref']]) {
    if (!compiler) continue;
    compile(compiler, '--rootDir', '.', '--declaration', '--outDir', dir, 'values.ts', 'copy.ts');
    const load = name => import(pathToFileURL(join(cwd, dir, name + '.js')));
    const { Copy } = await load('copy');
    assert.deepEqual(Copy, { Text: 'T', Low: 6, Next: 7, Size: 4, Plus: 5, 4: 'Size', 5: 'Plus', 6: 'Low', 7: 'Next' });
    const copied = readFileSync(join(cwd, dir, 'copy.d.ts'), 'utf8').replace(/\s+/g, ' ');
    assert.match(copied, /enum Copy \{ Text = "T", Low = 6, Next = 7, Size, Plus \}/);
    const { Result, Group, outer } = await load('values');
    assert.equal(outer, 'outside');
    const { seen } = await load('tools');
    assert.deepEqual(seen, [24, 7, 24, 31, 5, 5, 5, 5]);
    assert.deepEqual(Result, {
      Label: 'TA', First: 6, Next: 7, FromCall: 24, More: 31, Tag: 3, Last: 31, Reset: 9, End: 10,
      Begin: 11, Shadow: 12, Copy: 7,
      3: 'Tag', 6: 'First', 7: 'Copy', 9: 'Reset', 10: 'End', 11: 'Begin', 12: 'Shadow', 24: 'FromCall', 31: 'Last',
    });
    assert.deepEqual(Group.Step, { Start: 5, Next: 5, Done: 5, Last: 5, 5: 'Last', Reset: 9, 9: 'Reset' });

    const types = readFileSync(join(cwd, dir, 'values.d.ts'), 'utf8').replace(/\s+/g, ' ');
    assert.match(types, /enum Result \{ Label = "TA", First = 6, Next = 7, FromCall, More \}/);
    assert.match(types, /enum Result \{ Tag, Last, Reset = 9, End = 10 \}/);
    assert.doesNotMatch(types, /\bread\(|\bGrade\./);
    put('consumer.ts', `import { Result, Group } from "./${dir}/values.js";
const end: 10 = Result.End;
const label: "TA" = Result.Label;
const amount: number = Result.FromCall;
const joined: Group.Step = Group.Step.Last;`);
    compile(reference || cli, '--noEmit', 'consumer.ts');
  }
  console.log('Computed and merged enum checks passed');
} finally {
  rmSync(cwd, { recursive: true, force: true });
}
