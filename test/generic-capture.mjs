import assert from 'node:assert/strict';
import { mkdtempSync, readFileSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join, resolve } from 'node:path';
import { fileURLToPath } from 'node:url';
import { check } from '../tools/reference.mjs';
import { withDiagnostics } from './check-diagnostics.mjs';

const lift = 'declare function lift<P extends any[], R>(fn: (...xs: P) => R): (...xs: P) => R;';
withDiagnostics('generic-capture', verify => {
  // A closure refers to the same declaration on either side of the callback.
  for (const before of [true, false]) {
    const binding = 'const saved: T = outer;';
    verify(`${lift}
function delayed<T>(outer: T) {
  ${before ? binding : ''}
  const callback = <T>(x: T) => ({ saved, x });
  ${before ? '' : binding}
  const both = lift(callback);
  const a: T = both(1).saved;
  const b: number = both(1).saved;
  const c: T = both(1).x;
  return both;
}
const item = delayed("hello")(1);
const msg: string = item.saved;
const bad: number = item.saved;
const x: number = item.x;
const no: string = item.x;`, [2322, 2322, 2322, 2322]);

    // Renaming a generic alias must also preserve the arguments it was applied to.
    const prior = 'const saved: T<string> = { value: "hi" };';
    verify(`${lift}
type T<U> = { value: U };
type T1 = boolean;
${before ? prior : ''}
const local = <T extends number>(n: T) => ({ saved, n });
${before ? '' : prior}
const read = lift(local);
const value: string = read(1).saved.value;
const wrong: number = read(1).saved.value;
const number: number = read(1).n;
const bad: string = read(1).n;
read(false);`, [2322, 2322, 2345]);
  }

  // Type declarations are visible throughout their lexical block.
  verify(`${lift}
const callback = <T>(x: T) => ({ x, outside });
type T = string;
declare const outside: T;
const both = lift(callback);
const a: number = both(1).x;
const b: number = both(1).outside;
const c: string = both(1).outside;`, [2322]);

  // An inner parameter can also have the same spelling as a fresh name.
  for (const inner of ['T', 'T1', 'T_1', 'U']) {
    verify(`${lift}
function wrap<T>(outer: T) {
  function nested<T>(middle: T) {
    return <${inner}>(value: ${inner}) => ({ outer, middle, value });
  }
  return lift(nested);
}
const item = wrap(1)("a")(true);
const a: number = item.outer;
const b: string = item.middle;
const c: boolean = item.value;
const wrongOuter: string = item.outer;
const wrongMiddle: number = item.middle;
const wrongValue: number = item.value;`, [2322, 2322, 2322]);

    // The innermost signature can refer to the middle binding even
    // when it does not mention the outer binding itself.
    verify(`function holder<T>(outer: T) {
  function middle<T>(value: T) {
    return { outer, read: <${inner}>(inside: ${inner}) => value };
  }
  return middle;
}
const item = holder("string")(1);
const result: number = item.read(true);
const wrong: boolean = item.read(false);`, [2322]);
  }

  // The inaccessible binding has its original spelling in source diagnostics.
  verify(`${lift}
function captured<T>(outer: T) {
  const local = <T>(inner: T) => {
    const bad: T = outer;
    const ok: T = inner;
    return { outer, inner };
  };
  return lift(local);
}
const item = captured(1)("ok");
const n: number = item.outer;
const bad: string = item.outer;
const bad2: number = item.inner;`, [2719, 2322, 2322]);
});

const cli = resolve(process.env.TYPURS || fileURLToPath(new URL('../bin/typurs', import.meta.url)));
const oracle = process.argv[2] && resolve(process.argv[2]);
const cwd = mkdtempSync(join(tmpdir(), 'typurs-generic-capture-'));
const flags = ['--ignoreConfig', '--pretty', 'false', '--strict', '--module', 'esnext',
  '--moduleDetection', 'force', '--target', 'esnext'];
try {
  // A method can shadow its class's type parameter without capturing it.
  writeFileSync(join(cwd, 'simple.ts'), `interface Key { name: string; }
export class Container<K extends Key> {
  empty<K extends Key>() {}
  id<K>(key: K): K { return key; }
  list<K>(key: K) { return [key]; }
}`);
  for (const path of [cli, oracle].filter(Boolean)) {
    const args = [...flags, '--declaration', '--emitDeclarationOnly', '--noEmitOnError', '--outDir', 'out'];
    rmSync(join(cwd, 'out'), { recursive: true, force: true });
    assert.deepEqual(check({ path, args }, cwd, 'simple.ts').result, { status: 0, diagnostics: [] });
    const text = readFileSync(join(cwd, 'out/simple.d.ts'), 'utf8');
    assert.match(text, /empty<K extends Key>\(\): void;/);
    assert.match(text, /id<K>\(key: K\): K;/);
    assert.match(text, /list<K>\(key: K\): K\[\];/);
  }

  function verify(source, use) {
    writeFileSync(join(cwd, 'lib.ts'), source);
    writeFileSync(join(cwd, 'use.ts'), use);
    const checkUse = path => check({ path, args: [...flags, '--noEmit'] }, cwd, 'use.ts').result;
    const actual = checkUse(cli);
    if (oracle) assert.deepEqual(actual, checkUse(oracle), source);
    assert.deepEqual(actual, { status: 2, diagnostics: ['use.ts(5,7) TS2322', 'use.ts(7,7) TS2322'] });
    const args = [...flags, '--declaration', '--emitDeclarationOnly', '--noEmitOnError', '--outDir', 'out'];
    assert.deepEqual(check({ path: cli, args }, cwd, 'lib.ts').result, { status: 0, diagnostics: [] });
    const printed = readFileSync(join(cwd, 'out/lib.d.ts'), 'utf8');
    assert.doesNotMatch(printed, /#captured#|\bany\b/);
    writeFileSync(join(cwd, 'use.ts'), use.replace('./lib.js', './out/lib.js'));
    assert.deepEqual(checkUse(oracle || cli), actual, printed);
  }

  // Vary the declaration order in a different file from the factory call.
  for (const first of [true, false]) {
    const value = 'export const saved: T<string> = { value: "text" };';
    verify(`export type T<U> = { value: U };
${first ? value : ''}
export const callback = <T>(arg: T) => ({ saved, arg });
${first ? '' : value}`, `import { callback, type T } from "./lib.js";
${lift}
const both = lift(callback);
const a: T<string> = both(1).saved;
const b: number = both(1).saved.value;
const c: number = both(1).arg;
const d: string = both(1).arg;`);
  }

  verify(`export function factory<T>(outer: T) {
  function inner<T>(value: T) { return { outer, value }; }
  return inner;
}`, `import { factory } from "./lib.js";
${lift}
const both = lift(factory("ok"));
const ok: string = both(1).outer;
const bad: number = both(1).outer;
const x: number = both(1).value;
const bad2: string = both(1).value;`);
} finally {
  rmSync(cwd, { recursive: true, force: true });
}
