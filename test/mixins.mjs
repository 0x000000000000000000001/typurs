import assert from 'node:assert/strict';
import { spawnSync } from 'node:child_process';
import { mkdtempSync, readFileSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join, resolve } from 'node:path';
import { fileURLToPath, pathToFileURL } from 'node:url';

const cli = resolve(process.env.TYPURS || fileURLToPath(new URL('../bin/typurs', import.meta.url)));
const compilers = [cli];
if (process.argv[2]) compilers.push(resolve(process.argv[2]));
const cwd = mkdtempSync(join(tmpdir(), 'typurs-mixins-'));
const put = (path, text) => writeFileSync(join(cwd, path), text);
function run(bin, args, expected = []) {
  const options = ['--strict', '--ignoreConfig', '--target', 'esnext', '--module', 'esnext'];
  const proc = spawnSync(bin, [...options, ...args], { cwd, encoding: 'utf8', timeout: 10000 });
  assert.ifError(proc.error);
  const output = proc.stdout + proc.stderr;
  assert.equal(proc.status === 0, expected.length === 0, output);
  const diagnostics = [...output.matchAll(/\((\d+),(\d+)\): error TS(\d+):/g)].map(m => m.slice(1).map(Number));
  assert.deepEqual(diagnostics.map(d => d[2]), expected, output);
  return diagnostics;
}

try {
  put('heritage.mts', [
    'class Base { value = 7; }',
    'class First extends(Base as unknown as typeof Base)implements Base {}',
    'class Second extends (First satisfies typeof First) {}',
    'class Last extends (Second) {}',
    'export const value = new Last().value;',
  ].join('\n'));
  for (const [i, bin] of compilers.entries()) {
    const dir = 'heritage-' + i;
    run(bin, ['--outDir', dir, 'heritage.mts']);
    const file = join(cwd, dir, 'heritage.mjs');
    const js = readFileSync(file, 'utf8');
    assert.match(js, /First extends\s+Base\s*\{/);
    assert.match(js, /Second extends\s+First\s*\{/);
    assert.match(js, /Last extends\s*\(Second\)/);
    assert.equal((await import(pathToFileURL(file))).value, 7);
  }
  put('augment.mts', `type Ctor<T = object> = new (...args: any[]) => T;
export function track<T extends Ctor<{ id: number }>>(Base: T) {
  return class extends Base {
    static via = 'tracking';
    name = 'tag';
    getId() { return this.id; }
  };
}
export function activate<T extends Ctor>(Base: T) {
  class Added extends Base { active = true; }
  return Added;
}
export function wrap(value: number) {
  return class Local { read() { return value; } };
}
`);
  put('api.mts', `import { track, activate, wrap } from './augment.mjs';
export default wrap(7);
export class Source { static concrete = true; constructor(public id: number) {} }
export const Enhanced = activate(track(Source));
export const Combined_base = 1;
export class Combined extends activate(track(Source)) {}
`);
  const consumer = `import Wrapped, { Enhanced, Combined, Source } from './api.mjs';
const a = new Enhanced(4);
const copy: number = a.getId();
const label: string = a.name;
const b = new Combined(4);
const active: boolean = b.active;
const origin: boolean = Combined.concrete;
const channel: string = Combined.via;
const base: Source = b;
const value: number = new Wrapped().read();
`;
  const errors = `const wrong: string = b.id;
const alsoWrong: number = b.active;
new Enhanced("bad");
new Combined();
a.missing();
`;
  for (const [index, compiler] of compilers.entries()) {
    const dir = 'out' + index;
    run(compiler, ['--declaration', '--outDir', dir, 'api.mts']);
    const declarations = readFileSync(join(cwd, dir, 'api.d.mts'), 'utf8');
    assert.match(declarations, /typeof Source/);
    assert.doesNotMatch(declarations, /#base|#class/);
    const api = await import(pathToFileURL(join(cwd, dir, 'api.mjs')));
    const item = new api.Combined(4);
    assert.deepEqual([item.getId(), item.name, item.active, api.Combined.via, api.Combined_base], [4, 'tag', true, 'tracking', 1]);
    assert.equal(new api.default().read(), 7);

    // Every compiler consumes the declarations of both implementations.
    const input = join(dir, 'consumer.mts');
    put(input, consumer);
    for (const bin of compilers) run(bin, ['--noEmit', input]);
    put(input, consumer + errors);
    const reports = compilers.map(bin => run(bin, ['--noEmit', input], [2322, 2322, 2345, 2554, 2339]));
    for (const diagnostics of reports) assert.deepEqual(diagnostics, reports[0]);
  }
} finally {
  rmSync(cwd, { force: true, recursive: true });
}
