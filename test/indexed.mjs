import assert from 'node:assert/strict';
import { spawnSync } from 'node:child_process';
import { copyFileSync, mkdtempSync, rmSync, writeFileSync } from 'node:fs';
import { join, resolve } from 'node:path';
import { tmpdir } from 'node:os';
import { fileURLToPath } from 'node:url';

const cli = resolve(process.env.TYPURS || fileURLToPath(new URL('../bin/typurs', import.meta.url)));
const reference = process.argv[2] && resolve(process.argv[2]);
const cwd = mkdtempSync(join(tmpdir(), 'typurs-indexed-'));
function run(bin, args) {
  const cmd = spawnSync(bin, ['--noEmit', '--pretty', 'false', ...args], { cwd, encoding: 'utf8', timeout: 10000 });
  assert.ifError(cmd.error);
  const text = cmd.stdout + cmd.stderr;
  assert.equal(cmd.status, 2, text);
  return [...text.matchAll(/\((\d+),(\d+)\): error TS(\d+):/g)].map(m => m.slice(1).map(Number));
}
try {
  copyFileSync(new URL('./generics/indexed.mts', import.meta.url), join(cwd, 'indexed.mts'));
  const strict = [6, 7, 10, 11, 13, 14, 15, 16, 17];
  const ordinary = [15, 16, 17];
  const check = (args, lines) => {
    const actual = run(cli, args);
    assert.deepEqual(actual.map(d => d[0]), lines);
    assert.ok(actual.every(d => d[2] === 2322));
    if (reference) assert.deepEqual(actual, run(reference, args));
  };
  const flags = ['--strict', '--ignoreConfig', '--target', 'esnext', '--module', 'esnext', 'indexed.mts'];
  check(flags, ordinary);
  check([...flags, '--noUncheckedIndexedAccess'], strict);
  writeFileSync(join(cwd, 'base.json'), JSON.stringify({compilerOptions: {
    noUncheckedIndexedAccess: true, module: 'esnext', target: 'esnext', strict: true
  }}));
  writeFileSync(join(cwd, 'tsconfig.json'), JSON.stringify({extends: './base.json', files: ['indexed.mts']}));
  check(['-p', '.'], strict);
  check(['-p', '.', '--noUncheckedIndexedAccess', 'false'], ordinary);
  writeFileSync(join(cwd, 'tsconfig.json'), JSON.stringify({extends: './base.json', files: ['indexed.mts'],
    compilerOptions: { noUncheckedIndexedAccess: false }}));
  check(['-p', '.'], ordinary);
  check(['-p', '.', '--noUncheckedIndexedAccess', 'true'], strict);
  // A named property can shadow a readonly index. Numeric indices take
  // precedence over string signatures, including canonical numeric names.
  writeFileSync(join(cwd, 'writes.mts'), `
    class Dict {
      readonly [key: string]: number;
      allowed = 1;
    }
    const dict = new Dict();
    dict.key = 3;
    dict["value"] = 4;
    dict.allowed = 2;
    dict["allowed"] = 2;
    const copy = { ...dict };
    copy.key = 3;
    interface V { readonly [n: number]: string; [s: string]: string; }
    declare let x: V;
    x[0] = "ok";
    x["other"] = "";
    x["0"] = "";
    type Const = Readonly<Record<string, number>>;
    declare let k: Const;
    k["name"] = 3;
    k.total = 1;
    type Mutable<T> = { -readonly [P in keyof T]: T[P] };
    declare const m: Mutable<Const>;
    m.test = 1;
    type Copy<T> = { [P in keyof T]: T[P] };
    declare const c: Copy<Const>;
    c.test = 1;
    type RO<T> = { readonly [P in keyof T]: T[P] };
    declare const rs: RO<Record<string,string>>;
    rs.foo = "hello";
    declare const key: string;
    dict[key] = 4;
  `);
  for (const extra of [[], ['--noUncheckedIndexedAccess']]) {
    const args = [...flags.slice(0, -1), 'writes.mts', ...extra];
    const actual = run(cli, args);
    assert.deepEqual(actual.map(d => d[0]), [7, 8, 15, 17, 20, 21, 27, 30, 32]);
    assert.ok(actual.every(d => d[2] === 2542));
    if (reference) assert.deepEqual(actual, run(reference, args));
  }
  // The explicitly declared symbol wins regardless of declaration order.
  writeFileSync(join(cwd, 'symbols.mts'), `
    declare const id: unique symbol;
    declare const id2: unique symbol;
    interface SymbolDict {
     readonly [s: symbol]: number;
     [id]: number;
    }
    declare const a: SymbolDict;
    a[id] = 1;
    a[id2] = 2;
    interface Other {
     [s: symbol]: number;
     readonly [id]: number;
    }
    declare const b: Other;
    b[id] = 3;
    b[id2] = 4;
  `);
  const symbols = [...flags.slice(0, -1), 'symbols.mts'];
  const issues = run(cli, symbols);
  assert.deepEqual(issues.map(d => d[2]), [2542, 2540]);
  if (reference) assert.deepEqual(issues, run(reference, symbols));
  // Static belongs to classes only. Invalid modifiers still leave an
  // index signature for ordinary indexed access and readonly checking.
  writeFileSync(join(cwd, 'modifiers.mts'), `
    class Valid<T> { readonly [name: string]: T; }
    class Registry { static readonly [name: string]: number; }
    class Static { static [name: number]: string; }
    interface Legal { readonly [id: number]: string; }
    type Shape = { readonly [s: symbol]: number };
    interface Names { private: string; static: number; readonly(): boolean; }
    class Private<T> { private [name: string]: T; }
    class Public { public [i: number]: string; }
    class Protected { protected readonly [id: number]: number; }
    abstract class Abstract { abstract [id: number]: string; }
    class Order { readonly static [id: string]: number; }
    class Export { export [id: string]: number; }
    class Override { override [name: string]: number; }
    class Child extends Valid<number> { override [name: string]: number; }
    interface Bad { static readonly [id: string]: number; }
    type BadType = { public [id: number]: string };
    type Duplicate = { readonly readonly [id: number]: string };
    interface Incomplete { [n: number]; }
    declare let bad: Bad;
    bad["x"] = 1;
    const value: number = Registry["x"];
    Static[0] = "allowed";
  `);
  const modifiers = [...flags.slice(0, -1), 'modifiers.mts'];
  const grammar = run(cli, modifiers);
  assert.deepEqual(grammar.map(d => d[2]),
    [1071, 1071, 1071, 1071, 1029, 1071, 1071, 4112, 1071, 1071, 1071, 1030, 1021, 2542]);
  if (reference) assert.deepEqual(grammar, run(reference, modifiers));
  console.log('Checked indexed reads, writes, type queries and project option precedence');
} finally {
  rmSync(cwd, { force: true, recursive: true });
}
