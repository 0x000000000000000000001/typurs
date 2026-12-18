import assert from 'node:assert/strict';
import { spawnSync } from 'node:child_process';
import { mkdtempSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join, resolve } from 'node:path';
import { fileURLToPath } from 'node:url';
import { check } from '../tools/reference.mjs';

const cli = resolve(process.env.TYPURS || fileURLToPath(new URL('../bin/typurs', import.meta.url)));
const reference = process.argv[2] && resolve(process.argv[2]);
const cwd = mkdtempSync(join(tmpdir(), 'typurs-recursive-generics-'));
const args = ['--ignoreConfig', '--pretty', 'false', '--strict', '--module', 'esnext',
  '--moduleDetection', 'force', '--skipLibCheck', '--target', 'esnext'];
function verify(text, codes = []) {
  writeFileSync(join(cwd, 'use.ts'), text);
  const modes = codes.length ? [['--noEmit']] :
    [['--noEmit'], ['--declaration', '--emitDeclarationOnly', '--noEmitOnError']];
  for (const flags of modes) {
    const run = path => check({ path, args: [...args, ...flags], timeout: 10000 }, cwd, 'use.ts').result;
    const actual = run(cli);
    if (reference) assert.deepEqual(actual, run(reference), text);
    assert.deepEqual(actual.diagnostics.map(v => Number(v.split(' TS')[1])).sort(), codes.toSorted(), JSON.stringify(actual));
    assert.equal(actual.status, codes.length ? 2 : 0);
  }
}
try {
  // Comparing inherited links creates successively larger intersections.
  // The generic base makes the object type symbolic even inside a conditional.
  for (const top of ['any', 'unknown']) {
    verify(`export interface NodeBase<T> { child: Branch<NodeBase<T>> }
export interface Branch<T> extends NodeBase<T> {
  child: Branch<Branch<T>>;
  alive: T extends ${top} ? true : false;
}
type Confirm<T> = T extends ${top} ? 1 : 2;
function read<T>(x: Confirm<Branch<T>>): 1 { return x; }`);
  }
  for (const wrap of ['Tree<T>', 'T[]', '[T, T]']) {
    const declarations = `interface Tree<T> { item: T }
interface Left<T> { next: Left<${wrap}>; label: string }
interface Right<T> { next: Right<${wrap}>; label: string }
declare let a: Left<number>, b: Right<number>;
a = b; b = a;`;
    verify(declarations);
    // Reaching the recursive edge cannot prove a different field fits.
    verify(declarations.replace('label: string', 'label: number'), [2322, 2322]);
  }
  // Descending through an explicit nest is finite. A mismatch at the
  // innermost leaf must be reported regardless of the shared prefix.
  const nest = leaf => 'Layer<'.repeat(9) + leaf + '>'.repeat(9);
  verify(`interface Layer<T> { down: T }
declare let words: ${nest('string')}, numbers: ${nest('number')};
words = numbers; numbers = words;`, [2322, 2322]);
  verify(`interface Layer<T> { next: Layer<T[]>; value: T }
declare let x: Layer<number>, y: Layer<string>;
x = y; y = x;`, [2322, 2322]);
  // A mismatch in the first tuple slot should stop descent through
  // both branches. Checking all siblings eagerly doubles work per level.
  const packets = ['interface Leaf<T> { value: T }'];
  let child = 'Leaf';
  for (let i = 0; i < 16; ++i) {
    packets.push(`interface Packet${i}<T> { split(): [T, ${child}<T>, ${child}<T>] }`);
    child = 'Packet' + i;
  }
  verify(packets.join('\n') + `
declare let left: ${child}<string>, right: ${child}<number>;
left = right; right = left;`, [2322, 2322]);

  // The text between the quoted type arguments can itself be part
  // of a literal. Compare both positions, including in recursive uses.
  verify(`interface Pair<A, B> { a: A; b: B; next?: Pair<A, B> }
interface Box<T> { value: T }
declare const pair: Pair<'a", "b', 'c'>;
const good: Pair<'a", "b', "c"> = pair;
const wrong: Pair<'a', 'b", "c'> = pair;
declare const box: Box<Pair<'a", "b', 'c'>>;
const nested: Box<Pair<'a', 'b", "c'>> = box;`, [2322, 2322]);
  verify(`declare const first: unique symbol;
declare const second: unique symbol;
interface Both<X,Y> { first: X; second: Y }
declare const value: Both<typeof first, typeof second>;
const swapped: Both<typeof second, typeof first> = value;`, [2322]);

  // An escaped quote must remain distinguishable from the end of the
  // literal in the diagnostic as well as during type checking.
  verify(String.raw`const word: "é" = 'a", "b';
const emoji: "🦊" = 'a\n"b\u0001\\';`, [2322, 2322]);
  for (const compiler of [cli, reference].filter(Boolean)) {
    const run = spawnSync(compiler, [...args, '--noEmit', 'use.ts'], { cwd, encoding: 'utf8' });
    assert.equal(run.status, 2);
    const messages = (run.stdout + run.stderr).split(/\r?\n/)
      .filter(line => line.includes(' TS2322: ')).map(line => line.split(' TS2322: ')[1]);
    assert.deepEqual(messages, [
      String.raw`Type '"a\", \"b"' is not assignable to type '"é"'.`,
      String.raw`Type '"a\n\"b\u0001\\"' is not assignable to type '"🦊"'.`,
    ]);
  }

  for (const [digits, n] of [['0xF_F', 255], ['0b101', 5], ['0o17', 15]]) {
    verify(`type Box<T> = { value: T };
declare let box: Box<-${digits}>;
const zero: Box<0> = box;
const negative: Box<-${n}> = box;
const positive: Box<${n}> = box;
const literal: -${n} = -${digits};`, [2322, 2322]);
  }

  // A matching prefix must still visit the rest and the fixed suffix.
  verify(`declare let args: [number, ...string[], boolean];
declare let good: [number, string, string, boolean];
declare let suffix: [number, string, string, number];
declare let rest: [number, number, string, boolean];
args = good;
args = suffix;
args = rest;`, [2322, 2322]);
  console.log('Expanding generic relations, inherited links, sibling properties and finite nesting passed');
} finally { rmSync(cwd, { recursive: true, force: true }); }
