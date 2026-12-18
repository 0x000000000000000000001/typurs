import assert from 'node:assert/strict';
import { mkdtempSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join, resolve } from 'node:path';
import { fileURLToPath } from 'node:url';
import { check } from '../tools/reference.mjs';

const cli = resolve(process.env.TYPURS || fileURLToPath(new URL('../bin/typurs', import.meta.url)));
const reference = process.argv[2] && resolve(process.argv[2]);
const cwd = mkdtempSync(join(tmpdir(), 'typurs-mapped-constraints-'));
const put = (name, text) => writeFileSync(join(cwd, name), text);
function verify(text, codes = []) {
  put('use.ts', text);
  const args = ['--ignoreConfig', '--pretty', 'false', '--strict', '--module', 'esnext', '--target', 'esnext',
    '--skipLibCheck', '--moduleDetection', 'legacy', '--noEmit'];
  const run = path => check({ path, args }, cwd, 'use.ts').result;
  const actual = run(cli);
  if (reference) assert.deepEqual(actual, run(reference));
  assert.deepEqual(actual.diagnostics.map(d => Number(d.split(' TS')[1])).sort(), codes.toSorted(), JSON.stringify(actual));
  assert.equal(actual.status, codes.length ? 2 : 0);
}
try {
  verify(`type Public<K> = K extends "secret" ? never : K;
type Choice<T> = { [K in Public<keyof T>]: T[K] };
type Without<T, X> = { [K in Exclude<keyof T, X>]: T[K] };
type Unsafe<K> = K extends "secret" ? "absent" : K;
type Bad<T> = { [K in Unsafe<keyof T>]: T[K] };
type Copy<T> = { [K in keyof T]: T[K] };
type Item = Copy<{ x: number } | { y: string }>;
const yes: Item = { y: "ok" };
const no: Item = { y: 1 };`, [2536, 2322]);

  // Alias parameters may share a name with an unrelated outer parameter.
  verify(`type Keep<X extends PropertyKey> = {} extends Record<X, unknown> ? never : X;
type Filter<X extends PropertyKey> = X extends unknown ? Keep<X> : never;
type Reverse<X> = X extends string ? never : X;
type Shadow<X> = X extends infer X extends number ? X : "other";
type WithFallback<X, Y> = X extends string ? X : Y;
type Invalid<X> = X extends symbol ? X : object;
type InvalidTrue<X> = X extends string ? { bad: X } : never;
type NeedsText<P extends string> = P;
type TooBroad<X extends PropertyKey> = X extends unknown ? NeedsText<X> : never;
function check<X extends boolean, O>() {
  type Named = { [K in keyof O as Filter<K>]: O[K] };
  type NonText = { [K in keyof O as Reverse<K>]: O[K] };
  type Numbers = { [K in keyof O as Shadow<K>]: O[K] };
  type Valid = { [K in keyof O as WithFallback<K, number>]: O[K] };
  type Outer = { [K in keyof O as WithFallback<K, X>]: O[K] };
  type Bad = { [K in keyof O as Invalid<K>]: O[K] };
  type BadTrue = { [K in keyof O as InvalidTrue<K>]: O[K] };
}`, [2344, 2322, 2322, 2322]);

  put('contracts.ts', `type Handlers = Record<string, (...values: unknown[]) => unknown>;
export type Registry<T extends Handlers> = { [P in keyof T]: T[P] };`);
  verify(`import { Registry } from "./contracts";
type Router<U extends Registry<U>> = { [P in keyof U]: Parameters<U[P]> };
type Nested<T extends { inner: Registry<T["inner"]> }> = Registry<T["inner"]>;
type Wrong<T extends { inner: string }> = Registry<T["inner"]>;`, [2344]);

  verify(`type Args = Parameters<(this: Date, id: number, tag?: string) => boolean>;
const good: Args = [3];
const bad: Args = ["x"];
type Invalid = Parameters<{ id: number }>;
declare function invoke<F extends (...args: any[]) => any>(fn: F, ...args: Parameters<F>): void;
invoke((key: string) => key);
invoke((key: string) => key, "ok");`, [2322, 2344, 2554]);

  verify(`declare function collect<V extends unknown[]>(...args: V): V;
function forward<U extends unknown[]>(...values: U) { return collect(...values); }
const pair: [string, number] = forward("key", 2);
const wrong: [number, number] = forward("key", 2);
type Inputs = ConstructorParameters<new (port: number) => object>;
const valid: Inputs = [80];
const invalid: Inputs = ["80"];`, [2322, 2322]);

  verify(`declare function infer<T>(make: () => T): string;
const loop = infer(() => loop);
const typed: string = infer(() => typed);
declare function regular(make: () => string): string;
const stable = regular(() => stable);`, [7022, 7024]);

  put('events.d.ts', `export = events;
declare const events: events.Signals;
declare namespace events { type Signals = { [K in "open" | "close"]: number } }`);
  verify(`import { close as shutdown } from "./events";
const count: number = shutdown;
const wrong: string = shutdown;`, [2322]);
  verify('import { missing } from "./events";', [2305]);

  // Private mappings projected through a second module need their
  // constraints both in the parameter bound and in the result.
  put('commands.ts', `type Commands = Record<string, (...items: never[]) => unknown>;
type Check<T extends Commands> = { [K in keyof T]: T[K] };
type Args<V extends Commands> = { readonly [P in keyof V]: Parameters<V[P]> };
function params<Registry extends { actions: Check<Registry["actions"]> }>(registry: Registry): Args<Registry["actions"]> { return null!; }
type Numeric<V extends Record<keyof V, number>> = { [K in keyof V]: V[K] };
function totals<V extends { counts: Record<string, number> }>(store: V): Numeric<V["counts"]> { return null!; }
export default { params, totals };`);
  put('api.ts', 'import commands from "./commands"; export default { commands };');
  function compile(path, options, file) {
    const args = ['--ignoreConfig', '--pretty', 'false', '--strict',
      '--module', 'esnext', '--target', 'esnext', ...options];
    assert.deepEqual(check({ path, args }, cwd, file).result, { status: 0, diagnostics: [] });
  }
  const emit = dir => ['--declaration', '--emitDeclarationOnly', '--rootDir', '.', '--outDir', dir];
  compile(cli, emit('out'), 'api.ts');
  if (reference) {
    compile(reference, emit('ref'), 'api.ts');
    put('consumer.ts', `import api from "./out/api";
import expected from "./ref/api";
const forwards: typeof api = expected;
const backwards: typeof expected = api;
const result = api.commands.params({ actions: { repeat: (label: string, count: number) => label.repeat(count) } });
const args: [string, number] = result.repeat;
// @ts-expect-error Arguments retain their order.
const swapped: [number, string] = result.repeat;
// @ts-expect-error Projected fields are readonly.
result.repeat = args;
// @ts-expect-error Commands must be functions.
api.commands.params({ actions: { name: "test" } });
const counts = api.commands.totals({ counts: { start: 5 } });
const start: number = counts.start;
// @ts-expect-error The numeric constraint does not add other keys.
counts.stop;`);
    compile(reference, ['--noEmit'], 'consumer.ts');
  }
  console.log('Filtered keys, recursive constraints, parameter tuples and mapped exports passed');
} finally {
  rmSync(cwd, { force: true, recursive: true });
}
