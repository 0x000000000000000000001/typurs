import assert from 'node:assert/strict';
import { mkdtempSync, readFileSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join, resolve } from 'node:path';
import { fileURLToPath } from 'node:url';
import { check } from '../tools/reference.mjs';

const cli = resolve(process.env.TYPURS || fileURLToPath(new URL('../bin/typurs', import.meta.url)));
const reference = process.argv[2] && resolve(process.argv[2]);
const cwd = mkdtempSync(join(tmpdir(), 'typurs-private-mapped-'));
const put = (name, text) => writeFileSync(join(cwd, name), text);
function run(path, args, file) {
  const options = ['--ignoreConfig', '--pretty', 'false', '--strict',
    '--module', 'esnext', '--target', 'esnext', '--moduleDetection', 'legacy', ...args];
  const { result } = check({ path, args: options }, cwd, file);
  assert.deepEqual(result, { status: 0, diagnostics: [] });
}
try {
  put('impl.ts', `type Snapshot<T> = { [K in keyof T]: T[K] };
type Public<K> = K extends "secret" ? never : K;
export declare function clone<T extends unknown[]>(...args: T): Snapshot<T[number]>;
export declare function direct<T>(value: T): Public<T>;
export declare function clean<T>(obj: T): { [P in Public<keyof T>]: T[P] };`);
  put('api.ts', `import { clone, clean, direct } from "./impl";
export const copy = <T extends unknown[]>(...args: T) => clone(...args);
export const visible = <T>(value: T) => direct(value);
export const redact = <T>(obj: T) => clean(obj);`);
  put('unrelated.ts', 'export interface Other { item: string }');
  const emit = dir => ['--declaration', '--emitDeclarationOnly', '--rootDir', '.', '--outDir', dir];
  run(cli, emit('out'), 'api.ts');
  run(cli, [...emit('ordered'), 'unrelated.ts'], 'api.ts');
  const api = dir => readFileSync(join(cwd, dir, 'api.d.ts'), 'utf8');
  assert.equal(api('out'), api('ordered'));
  assert.doesNotMatch(api('out'), /#|\bany\b/);
  const helper = api('out').match(/^type (\w+)</m)?.[1];
  assert.ok(helper);
  // Both mapped aliases depend on the same private constraint. The
  // emitter must visit each distinct name, including later references.
  put('rules.ts', `type Dict = Record<string, unknown>;
type Visible<T extends Dict> = { [K in keyof T]: T[K] };
type Tagged<T extends Dict> = { [K in keyof T]: { item: T[K] } };
function pair<T extends Dict>(data: T, previous: Visible<T>): Tagged<T> { return null!; }
export default { pair };`);
  put('wrapper.ts', 'import service from "./rules"; export default { service };');
  run(cli, emit('out'), 'wrapper.ts');
  const wrapper = readFileSync(join(cwd, 'out/wrapper.d.ts'), 'utf8');
  assert.doesNotMatch(wrapper, /#|\bany\b/);
  assert.equal((wrapper.match(/^type /gm) ?? []).length, 3);
  put('read.ts', `import { redact } from "./out/api";
const cleaned = redact({ secret: 5, label: "ok" });
const label: string = cleaned.label;`);
  run(cli, ['--noEmit'], 'read.ts');
  if (reference) {
    run(reference, emit('ref'), 'api.ts');
    // Equal results for concrete inputs do not guarantee assignability
    // of the generic values. Check both directions on the signatures.
    put('compat.ts', `import * as actual from "./out/api";
import * as expected from "./ref/api";
const a: typeof expected.redact = actual.redact;
const b: typeof actual.redact = expected.redact;
// Even two copies of TS7's generic visible declaration fail assignment
// with TS2719. Compare the inferred result for the same union instead.
declare const values: "public" | "secret";
const kept: "public" = actual.visible(values);
const fromTS: "public" = expected.visible(values);
// @ts-expect-error the removed option cannot survive distribution
const removed: "secret" = actual.visible(values);`);
    run(reference, ['--noEmit'], 'compat.ts');
    put('use.ts', `import { copy, redact } from "./out/api";
import wrapper from "./out/wrapper";
const tags = wrapper.service.pair({ n: 1 }, { n: 2 });
const first: number = tags.n.item;
// @ts-expect-error a mapped field retains its original type
const wrong: string = tags.n.item;
const union = copy({ left: 1 }, { right: "x" });
const preserved: {left: number} | {right: string} = union;
const cleaned = redact({ secret: 5, label: "ok" });
const label: string = cleaned.label;
// @ts-expect-error no single arm is guaranteed
union.left;
// @ts-expect-error private keys are removed
cleaned.secret;
// @ts-expect-error helper declarations remain private
type Leak = import("./out/api").${helper}<{}>;`);
    run(reference, ['--noEmit'], 'use.ts');
  }
  console.log('Private mapped and distributive aliases preserve consumer types.');
} finally {
  rmSync(cwd, { force: true, recursive: true });
}
