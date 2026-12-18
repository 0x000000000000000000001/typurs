import assert from 'node:assert/strict';
import { mkdtempSync, readFileSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join, resolve } from 'node:path';
import { fileURLToPath, pathToFileURL } from 'node:url';
import { check } from '../tools/reference.mjs';

const cli = resolve(process.env.TYPURS || fileURLToPath(new URL('../bin/typurs', import.meta.url)));
const reference = process.argv[2] && resolve(process.argv[2]);
const cwd = mkdtempSync(join(tmpdir(), 'typurs-this-type-'));
const flags = ['--ignoreConfig', '--pretty', 'false', '--strict', '--module', 'esnext',
  '--moduleDetection', 'force', '--target', 'esnext', '--skipLibCheck'];
const run = (path, file, args = ['--noEmit']) => check({ path, args: [...flags, ...args] }, cwd, file).result;
const put = (file, source) => writeFileSync(join(cwd, file), source);
function verify(source, codes = []) {
  put('case.ts', source);
  const actual = run(cli, 'case.ts');
  if (reference) assert.deepEqual(actual, run(reference, 'case.ts'), source);
  assert.deepEqual(actual.diagnostics.map(d => Number(d.split(' TS')[1])).sort(), codes.toSorted(), source);
  assert.equal(actual.status, codes.length ? 2 : 0);
}

try {
  verify('type Bad = ThisType; type Extra = ThisType<number, string>;', [2314, 2314]);
  verify('const ok: ThisType<number> = 42; const bad: ThisType<string> = null;', [2322]);
  verify('type ThisType<T> = { value: T }; const local: ThisType<number> = {value: 1};');
  verify('type ThisType<T> = { value: T }; const local: ThisType<number> = {value: "wrong"};', [2322]);
  verify('const obj: ThisType<{name: string}> = { get size(){ return this.name.length; } };');

  const nested = `
type Parent = { alpha: string };
type Child = { code: number };
type Options<T = Parent> = { child?: { run(): void } } & ThisType<T>;
`;
  verify(nested + 'const x: Options = {child: {run(){ this.alpha; this.code; }}};', [2339]);
  verify(nested + 'const x: ThisType<Parent> & { child: ThisType<Child> } = {child:{run(){this.code; this.alpha;}}};', [2339]);
  verify(nested + 'const x: ThisType<Parent> = {child:{run(){this.alpha;}}};', [2339]);
  verify(nested + 'const x: ThisType<Parent> | ThisType<Child> = {run(){ this.alpha; this.code; }};', [2339, 2339]);
  verify(nested + 'const x: ThisType<Parent> & { f(this: Child): void } = { f(){this.code; this.alpha;} };', [2339]);
  verify(nested + 'const x: ThisType<Parent> = { f(this: Child){this.code; this.alpha;} };', [2339]);
  verify(nested + 'const x = { child: {run(){ this.alpha; this.code; }} } as Options;', [2339]);
  verify(nested + 'function build(this: Parent){ const x: ThisType<Child> = { read: () => this.alpha }; }');

  // Recover the same nested data type in either order of the intersection.
  for (const shape of ['Fields<D> & Marker<D>', 'Marker<D> & Fields<D>', 'object & Fields<D> & Marker<D>']) {
    const header = `
type Marker<T> = ThisType<T>;
interface Fields<Data> { data: Data; events?: { change(): void } }
type Options<D> = ${shape};
declare function define<T>(options: Options<T>): T;
`;
    verify(header + `
const x = define({ data: { count: 1 }, events: { change(){ this.count++; } } });
const n: number = x.count;`);
    verify(header + `
const x = define({ data: { count: 1 }, events: { change(){ this.absent; } } });
const bad: string = x.count;`, [2339, 2322]);
  }
  verify(`
type Pair<T> = { value: T } & { active: boolean };
declare function unwrap<T>(pair: Pair<T>): T;
const ok: string = unwrap({ value: "hi", active: true });
const wrong: number = unwrap({ value: "hi", active: false });`, [2322]);

  put('counter.mts', `
type Counter = { count: number };
type Commands = Counter & { bump(): number; get(): number };
export const counter = {
  count: 10,
  bump() { return ++this.count; },
  get() { const read = () => this.count; return read(); }
} satisfies Commands & ThisType<Counter>;
export const value = counter.bump();`);
  for (const [compiler, dir] of [[cli, 'typurs'], [reference, 'reference']]) {
    if (!compiler) continue;
    assert.deepEqual(run(compiler, 'counter.mts', ['--declaration', '--noEmitOnError', '--outDir', dir]),
      { status: 0, diagnostics: [] });
    assert.match(readFileSync(join(cwd, dir, 'counter.d.mts'), 'utf8'), /value: number;/);
    const { counter, value } = await import(pathToFileURL(join(cwd, dir, 'counter.mjs')));
    assert.equal(value, 11);
    assert.equal(counter.bump(), 12);
    assert.equal(counter.get(), 12);
  }
  console.log('Contextual receivers, nested methods, alias inference, declarations and runtime passed');
} finally {
  rmSync(cwd, { force: true, recursive: true });
}
