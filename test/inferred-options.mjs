import assert from 'node:assert/strict';
import { mkdtempSync, readFileSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join, resolve } from 'node:path';
import { fileURLToPath } from 'node:url';
import { check } from '../tools/reference.mjs';

const cli = resolve(process.env.TYPURS || fileURLToPath(new URL('../bin/typurs', import.meta.url)));
const reference = process.argv[2] && resolve(process.argv[2]);
const cwd = mkdtempSync(join(tmpdir(), 'typurs-inferred-options-'));
const flags = ['--ignoreConfig', '--pretty', 'false', '--strict',
  '--module', 'esnext', '--moduleDetection', 'force', '--target', 'esnext'];
const run = (path, file, args = ['--noEmit']) => check({ path, args: [...flags, ...args] }, cwd, file).result;
const ok = { status: 0, diagnostics: [] };
const put = (file, source) => writeFileSync(join(cwd, file), source);
const emit = (path, dir) => assert.deepEqual(run(path, 'options.ts',
  ['--declaration', '--emitDeclarationOnly', '--noEmitOnError', '--outDir', dir]), ok);

try {
  put('options.ts', `type Options = { mode?: 'file' | 'pipe'; limit?: 1 | 2; memo?: boolean };
type Echo<P, R extends Partial<P>> = R;
type Pass<A> = A;
type First<L,R> = L;
export type Capture<T> = { value: T, key: keyof T };
declare function simple<R extends Partial<Options>>(arg: Echo<Options,R>): Capture<R>;
declare function direct<R extends Partial<Options>>(arg: R): Capture<R>;
declare function complex<U, R extends Partial<Options & U> & {[other:string]:any}={}>(arg: Echo<Options & U,R>): Capture<R>;
declare function nested<R extends Partial<Options>>(arg: Pass<Echo<Options,R>>): Capture<R>;
declare function first<R extends Partial<Options>>(arg: First<R,unknown>): Capture<R>;
export const single = simple({ mode: "file" });
export const plain = direct({ mode: 'pipe' });
export const extended = complex({ mode: "file", extra: 2 });
export const nestedOptions = nested({ mode: 'pipe', limit: 1 });
export const firstOption = first({ limit: 2 });
type Job<T> = (props: T) => void;
type Input<C> = C extends Job<infer P> ? P : never;
export interface Builder<C extends Job<any>, O extends object = {}, Keys extends keyof any = never> {
  with<U, R extends Partial<Input<C> & U> & {[name: string]: any} = {}>(
    data: Echo<Input<C> & U, R>
  ): Builder<C, O & R, Keys | keyof R>;
}
declare function configure<C extends Job<any>>(work: C): Builder<C>;
declare const run: (opts: Options) => void;
export const result = configure(run).with({ mode: 'file', limit: 1 });
type Alias<R extends Partial<Options>> = Echo<Options,R>
declare function forward<R extends Partial<Options>>(arg: Alias<R>): Capture<R>;
export const forwarded = forward({mode: 'file'});
type Holder<R> = { child: R };
declare function box<R extends Partial<Options>>(arg: Holder<Echo<Options, R>>): Capture<R>;
export const wrapped = box({child:{mode: 'file'}});
type Mode = "file" | "pipe";
declare function undetermined<R extends {m:Mode}>(arg: Pass<R>):Capture<R>;
export const narrowed = undetermined({m:'file'});
declare function discard<R extends {m:Mode}>(arg: Pass<NoInfer<R>>):Capture<R>;
export const blocked = discard({m:'file'});`);
  emit(cli, 'out');
  const declarations = readFileSync(join(cwd, 'out/options.d.ts'), 'utf8');
  assert.match(declarations, /single: Capture<\{ mode: ["']file["'];/);
  assert.match(declarations, /forwarded: Capture<\{ mode: ["']file["'];/);
  assert.match(declarations, /extended: Capture<\{ mode: ["']file["']; extra: number;/);

  put('invalid.ts', `type Options = { mode?: 'file' | 'pipe'; limit?: 1 | 2 };
type Echo<P, R extends Partial<P>> = R;
type Pass<A> = A;
type First<L,R> = L;
type Alias<R extends Partial<Options>> = Echo<Options,R>;
declare function choose<R extends Partial<Options>>(arg: Pass<Alias<R>>): R;
declare function keep<R extends Partial<Options>>(arg: First<R, unknown>): R;
choose({mode:'network'});
keep({mode:'pipe',limit:3});
declare const dynamic: {mode:string};
choose(dynamic);`);
  const invalid = run(cli, 'invalid.ts');
  assert.equal(invalid.status, 2);
  assert.deepEqual(invalid.diagnostics.map(d => d.split(' TS')[1]).sort(), ['2322', '2322', '2345']);

  if (reference) {
    assert.deepEqual(invalid, run(reference, 'invalid.ts'));
    emit(reference, 'ref');
    // Structural assignments can hide widened type arguments, especially
    // behind a generic method. Infer the slots in a separate TS consumer.
    for (const dir of ['ref', 'out']) {
      put('consumer.ts', `import * as actual from './${dir}/options.js';
import * as expected from './ref/options.js';
const to: typeof actual = expected;
const from: typeof expected = actual;
type Slots<F> = F extends actual.Builder<infer C, infer O, infer K> ? [O, K] : never;
type Result = Slots<typeof actual.result>;
declare const options: Result[0], attr: Result[1];
const value: "file" = options.mode;
const limit: 1 = options.limit;
const key: "mode" | "limit" = attr;
const mode: Result[1] = 'mode';
const count: Result[1] = 'limit';
const forwarded: "file" = actual.forwarded.value.mode;
const wrapped: "file" = actual.wrapped.value.mode;
const nested: "pipe" = actual.nestedOptions.value.mode;
const direct: 2 = actual.firstOption.value.limit;
// @ts-expect-error a key not present in the input must remain absent
const extra: Result[1] = 'memo';
// @ts-expect-error extra fields without a contextual literal type still widen
const exact: 2 = actual.extended.value.extra;
// @ts-expect-error omitted from the argument
const missing = actual.single.value.limit;
// @ts-expect-error NoInfer prevents the call from capturing this literal
const blocked: 'file' = actual.blocked.value.m;`);
      assert.deepEqual(run(reference, 'consumer.ts'), ok, dir);
    }
  }
  console.log('Context through generic aliases retains literal values and inferred keys.');
} finally {
  rmSync(cwd, { force: true, recursive: true });
}
