import assert from 'node:assert/strict';
import { spawnSync } from 'node:child_process';
import { mkdtempSync, readFileSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join, resolve } from 'node:path';
import { fileURLToPath, pathToFileURL } from 'node:url';
import { check } from '../tools/reference.mjs';

const cli = resolve(process.env.TYPURS || fileURLToPath(new URL('../bin/typurs', import.meta.url)));
const reference = process.argv[2] && resolve(process.argv[2]);
const cwd = mkdtempSync(join(tmpdir(), 'typurs-generic-closers-'));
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
  verify(`type Box<T>={ value: T };
type Unbox<T extends Box<number>>=T["value"];
const single: Box<number>={ value: 1 };
const double: Box<Box<number>>={ value: single };
const triple: Box<Box<Box<number>>>={ value: double };
const fourth: Box<Box<Box<Box<number>>>>={ value: triple };
const wrapped: Box<Box<number>/* gap */>={ value: single };
const spaced: Box<Box<number> > = double;
const invalid: Box<number>={ value: "no" };
const wrong: Box<Box<number>>={ value: { value: "bad" } };`, [2322, 2322]);

  // The token after a generic return can also be the arrow itself.
  verify(`type Box<T>={ value: T };
type Mapper<T>=(n: T) => Box<T>;
const create: Mapper<number> = (a): Box<number>=>({ value: a });
const generic = <T>(a: T): Box<T>=>({ value: a });
const good: Box<number>=generic(2);
const wrong: Box<string>=generic(2);
const identity = <T>(x: T) => x;
const nested = identity<<T>(a: T) => T>(identity);
type Wrapped = Box<<T>(a: T) => T>;
const fn: Wrapped={ value: identity };`, [2322]);

  verify(`let n = 64;
let k = 3;
k>>=n>>>=1;
k<<=n<<1;
const wrongShift: string = n>>>1;
const wrongComparison: number = n>=1;
n>>="a";
n>>>="a";
n<<="a";
const invalid = "text">=12;
enum Masks { A=8>>2, B=16>>>1, C=2<<2 }
const literal: 8 = Masks.C;`, [2322, 2322, 2363, 2363, 2363, 2365]);

  // Trivia separates operators, even though it can separate type closers.
  for (const op of ['> =', '>/**/>', '>> =', '> >']) {
    verify(`let n = 1; n${op}1;`, [1109]);
  }

  verify('let n = 1; n< <1;', [1005]);

  // Expression rescanning consumes just the first equals of a compound token.
  for (const op of ['>=>', '>==', '>===', '>>=>', '>>==', '> ==']) {
    verify(`let n = 1; n${op}1;`, [1109]);
  }

  put('runtime.mts', `export type Box<T>={ value: T };
export const wrap = <T,>(value: T): Box<T>=>({ value });
export const boxed: Box<Box<Box<number>>>=wrap(wrap(wrap(64)));
let n = boxed.value.value.value;
n>>=2;
if (n>=16) n>>>=1;
if (n>0) n<<=1;
export const result = [n, n>>1, n>>>2, n<<1, n<=16];`);

  async function emit(path, dir) {
    compile(path, '--declaration', '--outDir', dir, 'runtime.mts');
    const api = readFileSync(join(cwd, dir, 'runtime.d.mts'), 'utf8');
    assert.match(api, /boxed:\s*Box<Box<Box<number>>>/);
    const mod = await import(pathToFileURL(join(cwd, dir, 'runtime.mjs')));
    assert.deepEqual(mod.result, [16, 8, 4, 32, true]);
    put('client.mts', `import { boxed, wrap, type Box } from "./${dir}/runtime.mjs";
const value: number = boxed.value.value.value;
const single: Box<number>=wrap(value);`);
    compile(cli, '--noEmit', 'client.mts');
    if (reference) compile(reference, '--noEmit', 'client.mts');
  }
  await emit(cli, 'actual');
  if (reference) await emit(reference, 'expected');
  console.log('Generic closers, assignments, shifts and declaration consumers passed');
} finally {
  rmSync(cwd, { recursive: true, force: true });
}
