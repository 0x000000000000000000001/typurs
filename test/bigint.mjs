import assert from 'node:assert/strict';
import { spawnSync } from 'node:child_process';
import { mkdtempSync, readFileSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join, resolve } from 'node:path';
import { fileURLToPath, pathToFileURL } from 'node:url';
import { check } from '../tools/reference.mjs';

const cli = resolve(process.env.TYPURS || fileURLToPath(new URL('../bin/typurs', import.meta.url)));
const reference = process.argv[2] && resolve(process.argv[2]);
const cwd = mkdtempSync(join(tmpdir(), 'typurs-bigint-'));
const put = (file, text) => writeFileSync(join(cwd, file), text);
const options = ['--ignoreConfig', '--strict', '--module', 'esnext', '--target', 'esnext', '--pretty', 'false'];
function verify(text, codes = []) {
  put('case.ts', text);
  const evaluate = path => check({ path, args: [...options, '--noEmit'] }, cwd, 'case.ts').result;
  const actual = evaluate(cli);
  if (reference) assert.deepEqual(actual, evaluate(reference), text);
  assert.deepEqual(actual.diagnostics.map(d => Number(d.split(' TS')[1])).sort(), codes.toSorted(), JSON.stringify(actual));
  assert.equal(actual.status, codes.length ? 2 : 0);
}
function compile(path, ...args) {
  const built = spawnSync(path, [...options, ...args], { cwd, encoding: 'utf8' });
  assert.ifError(built.error);
  assert.equal(built.status, 0, built.stdout + built.stderr);
}

try {
  verify(`const x: 255n = 0xffn;
const y: -255n = -0b1111_1111n;
const z: 0n = -0o0n;
const a: 18446744073709551615n = 0xffff_ffff_ffff_ffffn;
const b: 18446744073709551616n = a;
const c: 18446744073709551616n = 18446744073709551617n;`, [2322, 2322]);
  verify(`declare const ambient: bigint;
declare const constant = 789n;
const boxed: BigInt = ambient;
const unboxed: bigint = boxed.valueOf();
const bad: bigint = boxed;
const cast = ambient as number;
const other: 42n = 42n as const;`, [2322, 2352]);

  // Comparisons allow both numeric domains, arithmetic requires one.
  const operations = ['+', '-', '*', '/', '%', '**', '&', '|', '^', '<<', '>>'];
  verify(['let x = 1n, y = 2;',
    ...operations.flatMap(op => [
      `x = x ${op} 2n; x ${op}= y; y ${op}= x;`,
      `y = y ${op} 3; y ${op} x; x ${op} y;`,
    ])].join('\n'), Array(operations.length * 4).fill(2365));
  verify(`let n = 42n;
const x: bigint = -n;
const y: bigint = ~n;
n++; --n; n *= 2n;
n >>>= 1n;
const a = n >>> 3n;
const b = +n;
const both = n >= 1 && n < 100;
const same = n === 1;
const text: string = "answer " + n;`, [2365, 2365, 2736, 2367]);
  verify(`function choose(value: number | bigint) {
  if (typeof value === "bigint") return value << 1n;
  return value << 1;
}
function generic<T extends bigint | number>(v: T) { +v; 0 + v; }
declare const flag: 0n | 1;
if (flag) { const num: 1 = flag; } else { const zero: 0n = flag; }`, [2736, 2365]);
  verify(`const a = BigInt("42");
const b = BigInt.asIntN(8, 255n);
const c = new BigInt(123);
BigInt();
BigInt(Symbol());
BigInt.asUintN(8, 1);
a.toFixed(2);
const readable: string = a.toString(16);
const numeric: number = Number(a);`, [7009, 2554, 2345, 2345, 2339]);
  verify('const tag: "id:255" = `id:${0xffn}`;\n' +
    'const ids: `${bigint}`[] = ["3", "-0", "0x1f", "0o17", "0b1", "3.1", "2n", "01", "1e9"];',
    [2322, 2322, 2322, 2322]);
  verify(`const a = { 1n: true };
const b = { [2n]: true };
const value = [1,2][0n];
enum Invalid { X = 1n }`, [1539, 2464, 2538, 18033]);
  verify(`const arr = new BigUint64Array([1n, 2n]);
const x: bigint = arr[0];
arr[1] = 4;
arr.length = 3;
const view = new DataView(new ArrayBuffer(16));
view.setBigInt64(0, -1n);
const next: bigint = view.getBigUint64(0, true);
view.setBigUint64(0, 3);`, [2322, 2540, 2345]);

  verify(`const view = new BigInt64Array([1, 2n, 3]);
const invalid = BigUint64Array.of(1, 2);
const mapped = BigUint64Array.from([1, 2], x => BigInt(x));
const total: bigint = mapped.reduce((sum, item) => sum + item, 0n);
const part = mapped.subarray(1);
const typed: bigint = part[0];`, [2769, 2769, 2345]);
  verify(`function advance(x: 0n, y: 1n | 2n, unreachable: never) {
  x += 1n;
  y *= 2n;
  y += unreachable;
  x = 1n;
}`, [2322]);
  verify(`const binary = 0bn;
const octal = 0on;
const hex = 0xn;
const fractional = 1.5n;
const exponent = 1e4n;`, [1177, 1178, 1125, 1353, 1352]);
  verify(`class X { [1n] = true; }
interface Dict { 2n: string }
const { 1n: first } = [1, 2];`, [1166, 2464, 1539, 2538]);
  put('package.json', '{"type":"module"}');
  put('values.ts', `export const wide = 0x1234_5678_90ab_cdef_ffffn;
export const negative = -0o777n;
export const fixed: 42n = 0b101010n;
export let mutable = 123n;
export function shift(value: bigint) { return (value << 4n) | 3n; }
export const low = BigInt.asUintN(8, -1n);
export const signed = BigInt.asIntN(8, low);
const data = new DataView(new ArrayBuffer(8));
data.setBigInt64(0, negative, true);
export const read = data.getBigInt64(0, true);
const xs = new BigInt64Array([1n, 2n, 3n]);
export const last = xs.subarray(1)[1];
export const formatted = wide.toString(16);`);
  for (const [compiler, dir] of [[cli, 'out'], [reference, 'ref']]) {
    if (!compiler) continue;
    compile(compiler, '--rootDir', '.', '--declaration', '--outDir', dir, 'values.ts');
    const ns = await import(pathToFileURL(join(cwd, dir, 'values.js')));
    assert.equal(ns.wide, 0x1234567890abcdefffffn);
    assert.equal(ns.shift(ns.wide), ns.wide * 16n + 3n);
    assert.deepEqual([ns.negative, ns.fixed, ns.mutable, ns.low, ns.signed, ns.read, ns.last],
      [-511n, 42n, 123n, 255n, -1n, -511n, 3n]);
    assert.equal(ns.formatted, '1234567890abcdefffff');
    const types = readFileSync(join(cwd, dir, 'values.d.ts'), 'utf8');
    assert.ok(types.includes('const wide = ' + ns.wide + 'n;'), types);
    assert.match(types, /const negative = -511n;/);
    assert.match(types, /const fixed: 42n;/);
    assert.match(types, /let mutable: bigint;/);
    assert.doesNotMatch(types, /\bany\b/);
    put('consumer.ts', `import { wide, negative, fixed, mutable, shift, read, last } from "./${dir}/values.js";
const a: 0x1234567890abcdefffffn = wide;
const b: -511n = negative;
const c: 42n = fixed;
const d: bigint = shift(mutable) + read + last;`);
    compile(reference || cli, '--noEmit', 'consumer.ts');
  }
  console.log('Bigint arithmetic, narrowing, conversions, views and declarations passed');
} finally {
  rmSync(cwd, { recursive: true, force: true });
}
