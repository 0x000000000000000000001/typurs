import assert from 'node:assert/strict';
import { mkdtempSync, readFileSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join, resolve } from 'node:path';
import { fileURLToPath } from 'node:url';
import { check } from '../tools/reference.mjs';

const cli = resolve(process.env.TYPURS || fileURLToPath(new URL('../bin/typurs', import.meta.url)));
const reference = process.argv[2] && resolve(process.argv[2]);
const cwd = mkdtempSync(join(tmpdir(), 'typurs-return-'));
const put = (name, value) => writeFileSync(join(cwd, name), value);
const options = ['--ignoreConfig', '--strict', '--pretty', 'false', '--target', 'esnext', '--module', 'esnext'];
const run = (path, file, ...args) => check({ path, args: [...options, ...args] }, cwd, file).result;
const emit = (path, out) => {
  const built = run(path, 'api.ts', '--declaration', '--emitDeclarationOnly', '--noEmitOnError', '--outDir', out);
  assert.deepEqual(built, { status: 0, diagnostics: [] });
  return readFileSync(join(cwd, out, 'api.d.ts'), 'utf8');
};

try {
  put('api.ts', `export function bare() { return; }
export function value() { return undefined; }
export function explicit(): undefined { return; }
export function update<T, K extends keyof T>(data: T, key: K) {
  const item = data[key];
  if (item === undefined) return;
  if (item === null) return;
}
export function both(flag: boolean) { if (flag) return; return 123; }
export const arrow = () => { return; };
export const contextual: () => undefined = () => { return; };
export class Worker { stop() { return; } }
export async function skip() { return; }
export async function maybe(flag: boolean) { if (flag) return; return 2; }
export function* iterate(flag: boolean) { yield 0; if (flag) return; return 3; }
export function* finish() { yield 0; return; }`);
  const declarations = emit(cli, 'out');
  assert.match(declarations, /function bare\(\): void;/);
  assert.match(declarations, /function value\(\): undefined;/);
  assert.match(declarations, /function explicit\(\): undefined;/);
  assert.match(declarations, /function update.*\): void;/);
  assert.match(declarations, /stop\(\): void;/);
  assert.match(declarations, /function skip\(\): Promise<void>;/);
  assert.match(declarations, /function finish\(\): Generator<number, void, unknown>;/);

  put('consumer.ts', `import * as actual from "./out/api";
const done: void = actual.update({id: 1}, "id");
const exact: undefined = actual.value();
const explicit: undefined = actual.explicit();
const mixed: 123 | undefined = actual.both(true);
const asyncMixed: Promise<2 | undefined> = actual.maybe(false);
const result: Generator<number, 3 | undefined, unknown> = actual.iterate(true);
const contextual: undefined = actual.contextual();`);
  assert.deepEqual(run(cli, 'consumer.ts', '--noEmit'), { status: 0, diagnostics: [] });
  put('wrong.ts', `import * as actual from "./out/api";
const invalid: undefined = actual.bare();
const precise: undefined = actual.value();
const absent: 123 = actual.both(false);
const noValue: () => undefined = () => {};
const optional: () => number | undefined = () => { return; };
const required: () => string = () => { return; };`);
  const errors = run(cli, 'wrong.ts', '--noEmit');
  assert.deepEqual(errors, { status: 2, diagnostics: [
    'wrong.ts(2,7) TS2322', 'wrong.ts(4,7) TS2322', 'wrong.ts(7,7) TS2322'
  ] });
  if (reference) {
    assert.deepEqual(run(reference, 'wrong.ts', '--noEmit'), errors);
    emit(reference, 'reference');
    put('compare.ts', `import * as actual from "./out/api";
import * as expected from "./reference/api";
const left: typeof actual = expected;
const right: typeof expected = actual;
// @ts-expect-error a bare return is void
const invalid: undefined = actual.bare();
// @ts-expect-error a bare return in an arrow has the same behavior
const wrong: () => undefined = actual.arrow;`);
    assert.deepEqual(run(reference, 'compare.ts', 'consumer.ts', '--noEmit'), { status: 0, diagnostics: [] });
  }
  console.log('Bare returns, explicit undefined and mixed return declarations passed');
} finally {
  rmSync(cwd, { force: true, recursive: true });
}
