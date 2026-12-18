import assert from 'node:assert/strict';
import { execFileSync } from 'node:child_process';
import { mkdtempSync, readFileSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join, resolve } from 'node:path';
import { fileURLToPath } from 'node:url';
import { check } from '../tools/reference.mjs';

const cli = resolve(process.env.TYPURS || fileURLToPath(new URL('../bin/typurs', import.meta.url)));
const reference = process.argv[2] && resolve(process.argv[2]);
const cwd = mkdtempSync(join(tmpdir(), 'typurs-computed-key-expressions-'));
const args = ['--ignoreConfig', '--pretty', 'false', '--strict',
  '--module', 'esnext', '--target', 'esnext', '--moduleDetection', 'force'];

function verify(source, codes = []) {
  writeFileSync(join(cwd, 'case.ts'), source);
  const run = path => check({ path, args: [...args, '--noEmit'] }, cwd, 'case.ts').result;
  const result = run(cli);
  if (reference) assert.deepEqual(result, run(reference), source);
  assert.deepEqual(result.diagnostics.map(d => Number(d.split(' TS')[1])).sort(), codes.toSorted(), source);
  assert.equal(result.status, codes.length ? 2 : 0);
}

try {
  // Field initializers and computed keys have their own flow container.
  // The ordinary read below the class is checked in the enclosing scope.
  for (const storage of ['let', 'var']) {
    verify(`${storage} value: number;
class Holder {
    [value + 1]() {}
    static shared = value;
    own = value;
}
const outside = value;`, storage === 'let' ? [2454, 2454, 2454, 2454] : [2454]);
  }
  verify(`declare const key: string;
class Mixed { [key + 's']() {} static [+key]() {} [key + 1]() {} }`);
  verify(`class Base { getKey() { return 'm'; } }
class Child extends Base { build() { return class { [super.getKey()]() {} }; } }`);
  verify(`class Base { key() { return 'm'; } }
class Child extends Base { [this.key()]() {} [super.key()]() {} }`, [2465, 2466]);
  verify(`declare function key<U>(): string;
class Generic<T> { [key<T>()]() {} }`, [2467]);
  verify(`declare function key(): boolean;
class Bad { [key()]() {} [missing + 1]() {} }`, [2464, 2304]);
  verify(`declare const name: string;
class Fields { [name + 'x'] = 1; }`, [1166]);
  verify(`declare const key: string;
declare const source: { n: number };
const { [key]: value } = source;
const { [true]: invalid } = source;`, [2537, 2464, 2538]);
  verify(`const name = 'x';
declare const data: { dict: { [key: string]: number } };
const { dict: { [name]: x } = {} } = data;
const invalid: string = x;`, [2322]);
  verify(`class Box { private hidden = 1; }
const name = 'hidden';
const { [name]: value } = new Box();`, [2341]);
  verify(`function get<T, K extends keyof T>(source: T, key: K) {
  const { [key]: value, ...rest } = source;
  const result: T[K] = value;
  return result;
}`);

  verify(`interface Dict<T> { [s: string]: T }
declare function infer<T>(o: Dict<T>): T;
const a = infer({ label: '', ['a' + 'b']: true, [0 + 1]: 0 });
const b = infer({ ['a' + 'b']: '', ['x' + 'y']: 0 });
const invalid: number = b;`, [2322]);

  verify(`declare function infer<T>(values: { [n: number]: T }): T;
infer({ 0: 1, ["x" + "y"]: true });
infer({ 0: 1, ["xy"]: true });
infer({ 0: 1, unrelated: true });`, [2353, 2353]);

  // A string index covers numeric property names. A dedicated numeric
  // index takes precedence, both in assignment and generic inference.
  verify(`declare const key: string, n: number;
type Numbers = { [i: number]: number };
const valid: Numbers = { [key]: 1 };
const invalid: Numbers = { [key]: "bad" };
const saved = { [key]: "bad" };
const indirect: Numbers = saved;
const both: Numbers = { [key]: "text", [n]: 1 };
declare function infer<T>(values: { [i: number]: T }): T;
const inferred = infer(saved);
const str: string = inferred;
const num: number = inferred;
const mixed = infer({ 0: 1, [key]: true });
const narrow: number = mixed;
const specific = infer({ [key]: "text", [n]: 1 });
const chosen: number = specific;
const wrong: string = specific;`, [2322, 2322, 2322, 2322, 2322]);

  verify(`declare const keys: { [k: string | symbol]: string };
const nums: { [n: number]: number } = keys;
const symbols: { [n: symbol]: number } = keys;
const strings: { [n: string]: number } = keys;
declare function infer<T>(values: { [i: number]: T }): T;
const value = infer(keys);
const str: string = value;
const num: number = value;`, [2322, 2322, 2322, 2322]);

  // A method with a runtime-only name has no public declaration.
  writeFileSync(join(cwd, 'case.ts'), `declare function key(): string;
export class Demo { [key()](): number { return 7; } ['fixed']() {} }`);
  for (const path of [cli, reference].filter(Boolean)) {
    rmSync(join(cwd, 'case.d.ts'), { force: true });
    const flags = [...args, '--declaration', '--emitDeclarationOnly'];
    assert.deepEqual(check({ path, args: flags }, cwd, 'case.ts').result, { status: 0, diagnostics: [] });
    const text = readFileSync(join(cwd, 'case.d.ts'), 'utf8');
    assert.match(text, /\['fixed'\]\(\): void;/);
    assert.doesNotMatch(text, /key|number/);
  }

  // Both key expressions run exactly once and keep their order after erasure.
  writeFileSync(join(cwd, 'case.ts'), `function key(n: number) { console.log(n); return 'x' + n; }
class Demo { [key(1 as number)]() {} }
const values: { [k: string]: number } = { x2: 5 };
const { [key(2 as number)]: x } = values;
console.log(x);`);
  for (const path of [cli, reference].filter(Boolean)) {
    rmSync(join(cwd, 'case.js'), { force: true });
    assert.deepEqual(check({ path, args }, cwd, 'case.ts').result, { status: 0, diagnostics: [] });
    assert.equal(execFileSync(process.execPath, ['case.js'], { cwd, encoding: 'utf8' }), '1\n2\n5\n');
  }
} finally {
  rmSync(cwd, { force: true, recursive: true });
}
