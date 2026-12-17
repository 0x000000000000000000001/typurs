import assert from 'node:assert/strict';
import { spawnSync } from 'node:child_process';
import { copyFileSync, mkdtempSync, readFileSync, rmSync, writeFileSync } from 'node:fs';
import { join, resolve } from 'node:path';
import { tmpdir } from 'node:os';
import { fileURLToPath, pathToFileURL } from 'node:url';

const cli = resolve(process.env.TYPURS || fileURLToPath(new URL('../bin/typurs', import.meta.url)));
const reference = process.argv[2] && resolve(process.argv[2]);
const cwd = mkdtempSync(join(tmpdir(), 'typurs-generics-'));
function run(bin, args, expected = 0) {
  const cmd = spawnSync(bin, args, { cwd, encoding: 'utf8', timeout: 10000 });
  assert.ifError(cmd.error);
  const text = cmd.stdout + cmd.stderr;
  assert.equal(cmd.status, expected, text);
  return [...text.matchAll(/\((\d+),(\d+)\): error TS(\d+):/g)].map(m => m.slice(1).map(Number));
}
try {
  for (const file of ['core.mts','consumer.mts']) {
    copyFileSync(new URL('./generics/' + file, import.meta.url), join(cwd, file));
  }
  run(cli, ['-d', '--outDir', 'lib', 'core.mts']);
  const decl = readFileSync(join(cwd, 'lib/core.d.mts'), 'utf8');
  assert.match(decl, /^interface Entity /);
  assert.match(decl, /class Holder<T extends Entity = Entity>/);
  assert.match(decl, /get<U extends T = T>\(other: U\): U/);
  const js = readFileSync(join(cwd, 'lib/core.mjs'), 'utf8');
  assert.doesNotMatch(js, /interface|extends|: T|<T|<U/);
  // Only the declaration with the right stem is visible when loading ./lib/core.mjs.
  const ref = ['--noEmit','--ignoreConfig','--strict','--target','esnext','--module','esnext','--pretty','false'];
  // Binding declarations may skip unrelated imports, but the linker still
  // needs them to qualify signatures, type queries and the inherited base.
  writeFileSync(join(cwd, 'base.d.mts'), [
    'export interface Model { label: string }',
    'export declare const sample: Model;',
    'export declare class Base { id: number }',
  ].join('\n'));
  writeFileSync(join(cwd, 'surface.d.mts'), [
    'import type { Model as Row } from "./base.mjs";',
    'import { sample } from "./base.mjs";',
    'import type * as Schema from "./base.mjs";',
    'export type Item = Schema.Model;',
    'export declare const item: typeof sample;',
    'export declare class Store<T extends Row> { get(): T }',
    'export declare function lookup(id: string): Row;',
    'export declare function lookup(id: number): number;',
  ].join('\n'));
  writeFileSync(join(cwd, 'child.d.mts'), [
    'import { Base } from "./base.mjs";',
    'export declare class Child extends Base {}',
  ].join('\n'));
  writeFileSync(join(cwd, 'usage.mts'), [
    'import { type Item, item, Store, lookup } from "./surface.mjs";',
    'import { Child } from "./child.mjs";',
    'type Row = { label: boolean };',
    'const key: Item = item;',
    'const ok: string = new Store<Item>().get().label;',
    'const name: string = lookup("id").label;',
    'const n: number = lookup(1);',
    'const id: number = new Child().id;',
    'const a: boolean = item.label;',
    'const b: number = new Store<Item>().get().label;',
    'const c: boolean = lookup("id").label;',
    'const d: string = lookup(1);',
    'const e: string = new Child().id;',
  ].join('\n'));
  for (const bin of [cli, reference].filter(Boolean)) {
    for (const flags of [[], ['--skipLibCheck']]) {
      const expected = [9, 10, 11, 12, 13].map(line => [line, 7, 2322]);
      assert.deepEqual(run(bin, [...ref, ...flags, 'usage.mts'], 2), expected);
    }
  }
  // The originating module determines whether NoInfer is intrinsic.
  // Local aliases must not capture types crossing a module boundary.
  writeFileSync(join(cwd, 'selection.mts'), [
    'export declare function pick<T extends string>(name: T, fallback: NoInfer<T>): T;',
    'export declare function read<T>(input: NoInfer<T>): T;',
  ].join('\n'));
  writeFileSync(join(cwd, 'lookup.mts'), [
    'import { pick, read } from "./selection.mjs";',
    'type NoInfer<T> = T[];',
    'pick("a", "a");',
    'pick("a", "b");',
    'const input = read(1);',
    'const result: number = input;',
    'const local: NoInfer<number> = [1];',
  ].join('\n'));
  for (const bin of [cli, reference].filter(Boolean)) {
    assert.deepEqual(run(bin, [...ref, 'lookup.mts'], 2), [[4, 11, 2345], [6, 7, 2322]]);
  }
  // The signature mentions a built-in that is shadowed at the re-export.
  writeFileSync(join(cwd, 'forward.mts'), [
    'import { pick } from "./selection.mjs";',
    'type NoInfer<T> = T[];',
    'export const alias = pick;',
  ].join('\n'));
  run(cli, ['-d', '--outDir', 'published', 'forward.mts']);
  assert.match(readFileSync(join(cwd, 'published/selection.d.mts'), 'utf8'), /NoInfer<T>/);
  writeFileSync(join(cwd, 'recheck.mts'), [
    'import { alias } from "./published/forward.mjs";',
    'alias("a", "a");',
    'alias("a", "b");',
  ].join('\n'));
  for (const bin of [cli, reference].filter(Boolean)) {
    assert.deepEqual(run(bin, [...ref, 'recheck.mts'], 2), [[3, 12, 2345]]);
  }
  // The same tokens are legal in .ts and reserved in .mts and .cts.
  const angles = [
    'const a = <string>"hello";',
    'const f = <T>(x: T) => x;',
    'const g = <T extends number>(x: T) => x;',
    'const h = <T=number>(x: T) => x;',
    'const i = <T,>(x: T) => x;',
    'const j = <const T>(x: T) => x;',
    'const b = <string><any>3;',
    'const k = async <A>(x: A) => x;',
  ].join('\n');
  for (const ext of ['ts', 'mts', 'cts']) {
    const file = 'angles.' + ext;
    writeFileSync(join(cwd, file), angles);
    const expected = ext === 'ts' ? [] : [
      [1,11,7059], [2,12,7060], [4,12,7060], [6,12,7060], [7,11,7059], [7,19,7059], [8,18,7060],
    ];
    for (const bin of [cli, reference].filter(Boolean)) {
      assert.deepEqual(run(bin, [...ref, file], expected.length ? 2 : 0), expected);
      run(bin, [...ref, '--noCheck', file]);
    }
  }
  run(cli, ['--noEmit', 'consumer.mts']);
  if (reference) run(reference, [...ref, 'consumer.mts']);
  for (const file of ['core', 'lib/core']) {
    const source = [
      `import { type Container, Holder, identify, type List, type Builder, type Transform, type Cache, read } from "./${file}.mjs";`,
      'interface Entity { label: number }',
      'const wrong: Container<number> = {value: 1};',
      'const badList: List<boolean> = [];',
      'const badCall = identify(123);',
      'const badClass = new Holder({ label: 1 });',
      'declare const build: Builder;',
      'declare const transform: Transform;',
      'const things: Cache<string> = { package: 2 };',
      'const item = new build(3);',
      'const noKey = read(item, "missing");',
      'const wrongType: number = transform(read(item, "label"));',
    ].join('\n');
    writeFileSync(join(cwd, 'invalid.mts'), source);
    const issues = run(cli, ['--noEmit', 'invalid.mts'], 2);
    assert.deepEqual(issues.map(x => x[2]), [2344,2344,2345,2322,2322,2345,2345,2322]);
    if (reference) assert.deepEqual(issues, run(reference, [...ref, 'invalid.mts'], 2));
  }
  // Renaming both the import and export must preserve the defining module.
  // Only an identity substitution may forward all parameters unchanged.
  writeFileSync(join(cwd, 'definitions.mts'), [
    'export interface Node<T, R = T> { payload: T; response: R }',
    'export type Group<Key extends string, Item = Key> = { [K in Key]: Item };',
    'export type Swap<T, U> = Node<U, T>;',
  ].join('\n'));
  writeFileSync(join(cwd, 'barrel.mts'), [
    'import type {Node as Link, Group, Swap} from "./definitions.mjs";',
    'export {Link as Alias, Group as Fields, Swap};',
    'export type Used = Link<string>;',
  ].join('\n'));
  run(cli, ['-d', '--outDir', 'lib', 'barrel.mts']);
  for (const file of ['barrel', 'lib/barrel']) {
    writeFileSync(join(cwd, 'use.mts'), [
      `import type {Alias, Used, Fields, Swap} from "./${file}.mjs";`,
      "const x: Alias<number> = { payload: 0, response: 'bad' };",
      "const y: Used = {payload: 123, response: 'ok'};",
      'const z: Fields<"p" | "q"> = {p:"p",q:"r"};',
      'const w: Swap<number,string> = {payload:1, response:2};',
      'const ok: Swap<number,string> = {payload:"n", response:2};',
      'const fields: Fields<"key", number> = { key: 1 };',
    ].join('\n'));
    const issues = run(cli, [...ref, 'use.mts'], 2);
    assert.deepEqual(issues, [[2,40,2322],[3,18,2322],[4,37,2322],[5,33,2322]]);
    if (reference) assert.deepEqual(issues, run(reference, [...ref, 'use.mts'], 2));
  }
  // The positions of callback arguments still determine inference after
  // importing a signature, including a union with undefined.
  writeFileSync(join(cwd, 'sinks.mts'), [
    'export type Sink<T> = (value: T) => void;',
    'export type OptionalSink<T> = Sink<T> | undefined;',
  ].join('\n'));
  run(cli, ['-d', '--outDir', 'lib', 'sinks.mts']);
  for (const file of ['sinks', 'lib/sinks']) {
    writeFileSync(join(cwd, 'callbacks.mts'), [
      `import type {Sink,OptionalSink} from "./${file}.mjs";`,
      'declare const broad: Sink<string>, start: Sink<"start">, stop: Sink<"stop">;',
      'declare const maybeBroad: OptionalSink<string>, maybeStop: OptionalSink<"stop">;',
      '',
      'declare function both<T>(a: Sink<T>, b: Sink<T>): T;',
      'declare function optional<T>(a: OptionalSink<T>, b: OptionalSink<T>): T;',
      'const a: "start" = both(broad, start);',
      'const b: "start" = both(start, broad);',
      'const c: "stop" = optional(maybeBroad, maybeStop);',
      'const d: "stop" = optional(stop, broad);',
      'const wrong: "stop" = both(broad, start);',
      'both(start, stop);',
    ].join('\n'));
    const issues = run(cli, [...ref, 'callbacks.mts'], 2);
    assert.deepEqual(issues, [[11,7,2322],[12,13,2345]]);
    if (reference) assert.deepEqual(issues, run(reference, [...ref, 'callbacks.mts'], 2));
  }
  // Declaration fragments share bounds, while syntax and diagnostics
  // belong to the fragment that introduced each parameter or default.
  writeFileSync(join(cwd, 'bounds.mts'), [
    'export interface Task<F> { result: ReturnType<F> }',
    'export interface Task<F extends () => number> { run: F }',
    'export namespace Controls {',
    '  export interface Hook<T extends () => string> { run: T }',
    '  export interface Hook<T> { value: ReturnType<T> }',
    '}',
    'export class Box<T> { value!: ReturnType<T> }',
    'export interface Box<T extends () => string> {}',
    'export interface Chain<T extends { next: T } = Link> {}',
    'export interface Link { next: Link }',
  ].join('\n'));
  run(cli, ['-d', '--emitDeclarationOnly', '--rootDir', '.', '--outDir', 'lib', 'bounds.mts']);
  const bounds = readFileSync(join(cwd, 'lib/bounds.d.mts'), 'utf8');
  assert.match(bounds, /interface Task<F>/);
  assert.match(bounds, /interface Task<F extends/);
  if (reference) run(reference, [...ref, 'lib/bounds.d.mts']);
  for (const file of ['bounds', 'lib/bounds']) {
    writeFileSync(join(cwd, 'tasks.mts'), [
      `import type { Task } from "./${file}.mjs";`,
      'declare const task: Task<() => 3>;',
      'const correct: number = task.result;',
      'const wrong: string = task.result;',
      'type Invalid = Task<() => string>;',
    ].join('\n'));
    const issues = run(cli, [...ref, 'tasks.mts'], 2);
    assert.deepEqual(issues.map(x => x[2]), [2322, 2344]);
    if (reference) assert.deepEqual(issues, run(reference, [...ref, 'tasks.mts'], 2));
  }
  // An inferred projection of a private interface should emit its resolved public type.
  writeFileSync(join(cwd, 'api.mts'), [
    'import { type Builder, type Transform, read } from "./lib/core.mjs";',
    'declare const build: Builder;',
    'declare const transform: Transform;',
    'const item = new build("ts");',
    'export const label = transform(read(item, "label"));',
    'export const direct = read({a: true, b: "foo"}, "a");',
  ].join('\n'));
  run(cli, ['-d', '--outDir', 'api', 'api.mts']);
  const emitted = readFileSync(join(cwd, 'api/api.d.mts'), 'utf8');
  assert.match(emitted, /const label: string;/);
  assert.match(emitted, /const direct: boolean;/);
  if (reference) run(reference, [...ref, 'api/api.d.mts']);
  // Keep the receiver of map distinct from the widened array used by
  // filter. A declaration consumer checks both element and array types.
  writeFileSync(join(cwd, 'arrays.mts'), [
    // The local alias must not capture the callback's type parameter.
    'type T = boolean;',
    'function identity<T>(value: T): T { return value; }',
    'function box<T>(value: T): { item: T } { return { item: value }; }',
    'export function regular(items: string[]) { return items.map(identity); }',
    'export function projected(items: readonly string[] | number[]) { return items.map(identity); }',
    'export function wrapped(items: string[] | readonly number[]) { return items.map(box); }',
    'export function lengths(items: readonly string[] | number[][]) { return items.map(x => x.length); }',
    'export function words(items: string[] | number[]) { return items.filter(x => typeof x === "string"); }',
    'export function owners(items: readonly number[] | string[]) { return items.map((x, i, a) => a); }',
    'export function copy<U>(items: U[] | number[]) { return items.map(x => x); }',
    'export function observe() { return new ResizeObserver(([entry]) => { console.log(entry.contentRect.width); }); }',
  ].join('\n'));
  run(cli, ['-d', '--outDir', 'lib', 'arrays.mts']);
  const arrays = await import(pathToFileURL(join(cwd, 'lib/arrays.mjs')));
  assert.deepEqual(arrays.projected([1, 2]), [1, 2]);
  assert.deepEqual(arrays.wrapped(['abc']), [{item: 'abc'}]);
  assert.deepEqual(arrays.lengths(['one', 'four']), [3, 4]);
  assert.deepEqual(arrays.lengths([[1, 2]]), [2]);
  assert.deepEqual(arrays.words([1, 2]), []);
  assert.deepEqual(arrays.copy(['entry']), ['entry']);
  for (const file of ['arrays', 'lib/arrays']) {
    writeFileSync(join(cwd, 'check-arrays.mts'), [
      `import { lengths, words, owners, copy, observe, regular, projected, wrapped } from "./${file}.mjs";`,
      'const ns: number[] = lengths(["abc"]);',
      'const ss: string[] = words([1]);',
      'const values: (readonly number[] | string[])[] = owners(["a"]);',
      'const generic: (number | boolean)[] = copy([true]);',
      'const watcher: ResizeObserver = observe();',
      'const wrong: string[] = lengths(["a"]);',
      'const numbers: number[] = words([1]);',
      'const mutable: (number[] | string[])[] = owners(["a"]);',
      'const narrowed: number[] = copy([true]);',
      'const single: string[] = regular(["abc"]);',
      'const boxes: { item: unknown }[] = wrapped([1]);',
      'const captured: boolean[] = projected(["abc"]);',
      'const unsound: number = boxes[0].item;',
      'const unsoundBox: string = wrapped(["abc"])[0].item;',
    ].join('\n'));
    const issues = run(cli, [...ref, 'check-arrays.mts'], 2);
    assert.deepEqual(issues.map(([row]) => row), [7, 8, 9, 10, 13, 14, 15]);
    if (reference) assert.deepEqual(issues, run(reference, [...ref, 'check-arrays.mts'], 2));
  }
  // Compare fresh and fixed evidence under the same type parameters.
  // Read and write the result so widening and over-narrowing both fail.
  const matrix = [
    'declare function id<T>(v: T): T;',
    'declare function box<T>(v: T): { value: T };',
    'declare function overload<T>(v: T, n: number): { value: T };',
    'declare function overload<T>(v: T, s: string): { value: T };',
    'declare function pair<T>(x: T, y: T): { value: T };',
    'declare function rest<T>(...xs: T[]): { value: T };',
    'declare function tuple<T extends unknown[]>(...args: T): T;',
    'declare const condition: boolean;',
  ];
  const expected = [];
  for (const [literal, other, primitive] of [['"x"', '"y"', 'string'], ['1', '2', 'number'], ['true', 'false', 'boolean']]) {
    const fixed = [literal + ' as const', literal + ' as ' + literal];
    const ordinary = [literal, 'id(' + literal + ')', 'condition ? ' + literal + ' : ' + literal, literal + ' satisfies ' + primitive];
    for (const expr of [...fixed, ...ordinary]) {
      for (const call of ['box(v).value', 'overload(v, 1).value', 'pair(v, v).value', 'rest(v, v).value', 'tuple(v)[0]']) {
        matrix.push('function check' + matrix.length + '() {', '  const v = ' + expr + ';',
          '  const result = ' + call + ';', '  const exact: ' + literal + ' = result;',
          '  ' + call + ' = ' + other + ';', '}');
        expected.push(matrix.length - (fixed.includes(expr) ? 1 : 2));
      }
    }
  }
  writeFileSync(join(cwd, 'evidence.mts'), matrix.join('\n'));
  const diagnostics = run(cli, [...ref, 'evidence.mts'], 2);
  assert.deepEqual(diagnostics.map(([row, , code]) => [row, code]), expected.map(row => [row, 2322]));
  if (reference) assert.deepEqual(diagnostics, run(reference, [...ref, 'evidence.mts'], 2));
  // Preserve asserted literals through re-exported values and tuple slots.
  // An ordinary identity call can still contribute a widening literal.
  writeFileSync(join(cwd, 'literals.mts'), [
    'declare function wrap<T>(item: T): { value: T };',
    'declare function set<T>(...items: T[]): { value: T };',
    'declare function tuple<T extends unknown[]>(...args: T): T;',
    'declare function id<T>(value: T): T;',
    'const fixed = 1 as const;',
    'const ordinary = id(1);',
    'export const item = wrap(fixed);',
    'export const keys = set("id" as const, "name" as const);',
    'export const slots = tuple(fixed, 2, true as true);',
    'export const plain = wrap(ordinary);',
  ].join('\n'));
  run(cli, ['-d', '--emitDeclarationOnly', '--outDir', 'lib', 'literals.mts']);
  for (const file of ['literals', 'lib/literals']) {
    writeFileSync(join(cwd, 'literal-user.mts'), [
      `import { item, keys, slots, plain } from "./${file}.mjs";`,
      'const ok: 1 = item.value;',
      'const fields: "id" | "name" = keys.value;',
      'const exact: [1, number, true] = slots;',
      'plain.value = 2;',
      'item.value = 2;',
      'const bad: "id" = keys.value;',
      'const widened: 2 = slots[1];',
      'const other: 1 = plain.value;',
    ].join('\n'));
    const issues = run(cli, [...ref, 'literal-user.mts'], 2);
    assert.deepEqual(issues.map(([row]) => row), [6, 7, 8, 9]);
    if (reference) assert.deepEqual(issues, run(reference, [...ref, 'literal-user.mts'], 2));
  }
  // A union of guards can narrow a forwarded argument only when both
  // signatures test the same position. Parameter names may differ.
  writeFileSync(join(cwd, 'guards.mts'), [
    'interface A { test(x: unknown, y: unknown): x is number; }',
    'interface B { test(a: unknown, b: unknown): a is string; }',
    'interface C { test(a: unknown, b: unknown): b is string; }',
    'export function guard(o: A | B, value: unknown, other: unknown) { return o.test(value, other); }',
    'export function mixed(o: A | C, value: unknown, other: unknown) { return o.test(value, other); }',
    'export function flag(o: A | B, value: unknown, other: unknown): boolean { return o.test(value, other); }',
    'export function stored(o: A | B) { const result = o.test(1, 2); return result; }',
  ].join('\n'));
  run(cli, ['-d', '--outDir', 'lib', 'guards.mts']);
  for (const file of ['guards', 'lib/guards']) {
    writeFileSync(join(cwd, 'guard-user.mts'), [
      `import { guard, mixed, stored, flag } from "./${file}.mjs";`,
      'declare const source: { test(a: unknown, b: unknown): a is number };',
      'declare const value: unknown;',
      'if (guard(source, value, null)) {',
      '    const ok: string | number = value;',
      '    const bad: number = value;',
      '}',
      'if (mixed(source, value, null)) { const wrong: string | number = value; }',
      'if (flag(source, value, null)) { const wrong: string | number = value; }',
      'const incorrect: number = stored(source);',
    ].join('\n'));
    const issues = run(cli, [...ref, 'guard-user.mts'], 2);
    assert.deepEqual(issues.map(([row]) => row), [6, 8, 9, 10]);
    if (reference) assert.deepEqual(issues, run(reference, [...ref, 'guard-user.mts'], 2));
  }
  console.log('Generic constraints and dependent defaults survive module and declaration boundaries');
} finally {
  rmSync(cwd, { force: true, recursive: true });
}
