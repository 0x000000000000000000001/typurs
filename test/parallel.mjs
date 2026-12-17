import assert from 'node:assert/strict';
import { spawnSync } from 'node:child_process';
import { existsSync, mkdirSync, mkdtempSync, readFileSync, readdirSync, rmSync, symlinkSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { dirname, join, relative, resolve } from 'node:path';
import { fileURLToPath } from 'node:url';

const cli = resolve(process.env.TYPURS || fileURLToPath(new URL('../bin/typurs', import.meta.url)));
const cwd = mkdtempSync(join(tmpdir(), 'typurs-workers-'));
function write(file, source) {
  mkdirSync(dirname(join(cwd, file)), { recursive: true });
  writeFileSync(join(cwd, file), source);
}

function compare(label, roots, expected, { retry = false, flags = [] } = {}) {
  const results = [1, 4, 8].map(jobs => {
    const dir = join(cwd, label + jobs);
    const child = spawnSync(cli, ['--outDir', dir, '--noEmitOnError', ...flags, ...roots], {
      cwd, env: { ...process.env, TYPURS_JOBS: String(jobs), TYPURS_TRACE_JOBS: '1' }, encoding: 'utf8', timeout: 10000,
    });
    assert.ifError(child.error);
    assert.equal(child.signal, null);
    // A silent fallback to serial would also produce identical bytes.
    const count = Math.ceil(roots.length / Math.ceil(roots.length / jobs));
    const trace = jobs === 1 || roots.length < 4 ? ''
      : retry === 'optional' ? child.stderr.match(/^typurs: (?:retrying serially|merged [2-8] workers)\n/)?.[0]
      : retry ? 'typurs: retrying serially\n' : `typurs: merged ${count} workers\n`;
    assert.ok(trace !== undefined && child.stderr.startsWith(trace), label + ': ' + child.stderr);
    if (!trace) assert.doesNotMatch(child.stderr, /^typurs: /m);
    const text = child.stdout + child.stderr.slice(trace.length);
    const files = existsSync(dir) ? readdirSync(dir, { recursive: true, withFileTypes: true })
      .filter(f => f.isFile()).map(f => relative(dir, join(f.parentPath, f.name))).sort()
      .map(f => [f, readFileSync(join(dir, f), 'utf8')]) : [];
    if (typeof expected === 'number') {
      assert.equal(child.status, 0, text);
      assert.equal(files.length, expected, label);
    } else {
      assert.equal(child.status, flags.includes('--noEmit') ? 2 : 1, text);
      assert.match(text, expected);
      assert.equal(files.length, 0, label);
    }
    return { text, files };
  });
  for (const result of results.slice(1)) assert.deepEqual(result, results[0], label);
}

try {
  write('model.ts', 'export function scale(v: number): number { return v * 3; }');
  const roots = Array.from({ length: 16 }, (_, i) => {
    const name = 'src/r' + i + '.ts';
    write(name, `import { scale } from "../model.js"; export const n = scale(${i});`);
    return name;
  });
  compare('small', roots.slice(0, 3), 4);
  // One imported dependency per root exactly fills each of four caches.
  compare('boundary', roots.slice(0, 4), 5);
  compare('check', roots, 0, { flags: ['--noEmit'] });
  compare('shared', [...roots, 'model.ts', './model.ts'], 17);
  write('src/étrange🚀.ts', 'export const label = "𝄞";');
  const more = [...roots, 'src/étrange🚀.ts'];
  compare('declarations', more, 36, { flags: ['--declaration'] });
  compare('maps', more, 54, { flags: ['--declaration', '--sourceMap'] });
  compare('typesOnly', more, 18, { flags: ['--declaration', '--emitDeclarationOnly'] });
  write('src/r1.ts', 'import { scale } from "../model.js"; export const n = scale("bad");');
  write('src/r15.ts', 'const q: number = false;');
  compare('errors', roots, /TS2345/, { retry: true });
  compare('transpile', roots, 17, { flags: ['--noCheck'] });
  write('src/r1.ts', 'import "./r15.js";');
  write('src/r15.ts', 'import "./r1.js";');
  compare('bare-cycle', roots, 17);
  write('src/r1.ts', 'import {g} from "./r15.js"; export function f(x: number): number { return g(x); }');
  write('src/r15.ts', 'import {f} from "./r1.js"; export function g(x: number): number { return x ? f(x-1) : 0; }');
  compare('value-cycle', roots, 34, { flags: ['--declaration'], retry: true });
  write('src/r1.ts', 'import {g} from "./r15.js"; export function f(x: number): number { return g("bad"); }');
  compare('cycle-errors', roots, /TS2345/, { retry: true });

  // The first root depends on mutually recursive declarations. A later
  // root can demand its provisional exports before discovery has finished.
  write('left.d.ts', 'import type { Right } from "./right.js"; export interface Left { next: Right; id: number }');
  write('right.d.ts', 'import type { Left } from "./left.js"; export interface Right { prev: Left; id: string }');
  write('api.ts', 'import type { Left } from "./left.js"; export function read(x: Left) { return x.next.prev.id; }');
  write('view.ts', 'import { read } from "./api.js"; export const alias = read;');
  write('leaf.ts', 'import type { Left } from "./left.js"; export function next(x: Left): string { return x.next.id; }');
  write('use.ts', 'import { alias } from "./view.js"; export const copy = alias;');
  const delayed = ['api.ts', 'view.ts', 'leaf.ts', 'use.ts'];
  compare('delayed', delayed, 12, { flags: ['--declaration', '--sourceMap'], retry: true });
  compare('delayed-reversed', delayed.toReversed(), 8, { flags: ['--declaration'], retry: true });
  write('use.ts', 'import { alias } from "./view.js"; declare const data: import("./left.js").Left; const incorrect: string = alias(data);');
  compare('consumer-error', delayed, /TS2322/, { retry: true });
  write('leaf.ts', 'import type { Left } from "./left.js"; declare const x: Left; const incorrect: boolean = x.next.id;');
  compare('leaf-error', delayed.slice(0, 3), /leaf.ts.*TS2322/, { flags: ['--noEmit'] });

  // An import of a delayed root can itself wait. Subsequent edges must
  // still discover their files, and a back-edge needs a complete surface.
  write('after.ts', 'export const limit: number = 1;');
  write('bridge.ts', 'import {alias} from "./view.js"; import {limit} from "./after.js"; import {back} from "./mirror.js"; export const copy=alias; export function run(n:number):number{return n>limit?back(n-1):n;}');
  write('mirror.ts', 'import {run} from "./bridge.js"; export function back(n:number):number{return run(n);}');
  const cycle = ['api.ts', 'view.ts', 'bridge.ts', 'mirror.ts'];
  compare('delayed-cycle', cycle, 10, { flags: ['--declaration'], retry: true });
  compare('delayed-cycle-reversed', cycle.toReversed(), 10, { flags: ['--declaration'], retry: true });
  write('late.d.ts', 'interface LateInput { id: number }');
  write('use.ts', 'import {alias} from "./view.js"; import {limit} from "./after.js"; const item:LateInput = {id:limit}; export const copy=alias;');
  const late = ['api.ts', 'view.ts', 'use.ts', 'late.d.ts'];
  compare('delayed-ambient', late, 8, { flags: ['--declaration'], retry: true });
  write('late.d.ts', 'interface LateInput { id: string }');
  compare('delayed-ambient-error', late, /use.ts.*TS2322/, { flags: ['--noEmit'], retry: true });

  // Multiple passes propagate an inferred value through a cycle to
  // non-cyclic roots. Reusing the syntax must not freeze their bindings.
  write('start.ts', 'import {mid} from "./mid.js"; export const seed=1; export const result=mid;');
  write('mid.ts', 'import {end} from "./end.js"; export const mid=end;');
  write('end.ts', 'import {seed} from "./start.js"; export const end=seed;');
  const readers = ['first.ts', 'second.ts', 'third.ts'];
  for (const name of readers) write(name, 'import {result} from "./start.js"; const val:number=result;');
  compare('inference-retry', ['start.ts', ...readers], 6, { retry: true });
  write('third.ts', 'import {result} from "./start.js"; const val:string=result;');
  compare('inference-retry-error', ['start.ts', ...readers], /third.ts.*TS2322/, { flags: ['--noEmit'], retry: true });

  // The graph exceeds the speculative batch limit even with four jobs.
  for (let i = 0; i < 16; i++) {
    write(roots[i], i === 15 ? 'export const end = 15;' : `import "./r${i + 1}.js";`);
  }
  compare('chain', roots, 16, { retry: true });

  // The same canonical file reached through another directory would find
  // a different neighbor. Preserve the first root's traversal.
  write('a/module.ts', 'import "./neighbor.js";');
  write('a/neighbor.ts', 'export const n = 1;');
  write('b/neighbor.ts', 'export const n = 2;');
  symlinkSync('../a/module.ts', join(cwd, 'b/module.ts'));
  const aliases = Array.from({ length: 16 }, (_, i) => i < 8 ? 'a/module.ts' : 'b/module.ts');
  compare('aliases', aliases, 2, { retry: true });

  // Shuffle file names so the root order differs from lexical order.
  // Every consumer uses the global interface, alias, constant and function.
  const globals = [
    'interface Parcel { id: number }',
    'type ParcelKey = string | number;',
    'const parcelStart: number = 1;\nfunction nextParcel(id: number): number { return id + 1; }',
  ];
  const consumers = [14, 2, 9, 6, 12, 4, 8, 1, 10, 5, 11, 0, 7, 13, 3].map(id => {
    const file = 'client/k' + id + '.ts';
    write(file, `export const packet: Parcel = { id: nextParcel(parcelStart + ${id}) };
export const key: ParcelKey = packet.id;
export const next = nextParcel(packet.id);`);
    return file;
  });
  const provider = 'shared.ts';
  write(provider, globals.join('\n'));
  const flags = ['--moduleDetection', 'legacy', '--declaration'];
  const first = [provider, ...consumers];
  compare('script-first', first, first.length * 2, { flags });
  compare('script-last', first.toReversed(), first.length * 2, { flags });
  compare('script-check', first.toReversed(), 0, { flags: ['--moduleDetection', 'legacy', '--noEmit'] });

  // Independent scripts may run serially if the preload budget is exceeded.
  const parts = ['z-shape.ts', 'a-key.ts', 'm-next.ts'];
  parts.forEach((name, i) => write(name, globals[i]));
  const spread = [parts[2], ...consumers.slice(0, 7), parts[0], ...consumers.slice(7), parts[1]];
  compare('scripts-spread', spread, spread.length * 2, { flags, retry: 'optional' });
  compare('scripts-reversed', spread.toReversed(), spread.length * 2, { flags, retry: 'optional' });

  // A dynamic import looks like a module header but does not put the
  // following declarations in module scope. Missing the script during
  // discovery must invalidate *all* provisional results.
  write('async.ts', 'import("./model.js");\n' + globals.join('\n'));
  compare('dynamic-script', ['async.ts', ...consumers, 'model.ts'], 0,
    { flags: ['--moduleDetection', 'legacy', '--noEmit'], retry: true });
  const unrelated = consumers.map((_, i) => {
    const file = 'client/free' + i + '.ts';
    write(file, 'export const count = 1;');
    return file;
  });
  compare('dynamic-independent', [...unrelated, 'async.ts', 'model.ts'], 0,
    { flags: ['--moduleDetection', 'legacy', '--noEmit'], retry: true });

  // Preloading the alias must not reverse the declaration merge on retry.
  // TypeScript chooses the diagnostic according to the first declaration.
  write('symbol.ts', 'interface Entry {} namespace Entry {}');
  write('alias.ts', 'type Entry = number;');
  const merge = ['symbol.ts', ...unrelated, 'alias.ts'];
  const checkMerge = { flags: ['--moduleDetection', 'legacy', '--noEmit'], retry: true };
  compare('type-last', merge, /alias\.ts\(1,6\): error TS2649:/, checkMerge);
  compare('type-first', merge.toReversed(), /symbol\.ts\(1,11\): error TS2300:/, checkMerge);

  // Only the final batch is invalid. No earlier batch may publish output.
  write(consumers.at(-1), 'export const invalid = nextParcel("bad");');
  compare('script-call-error', first, /k3\.ts\(1,35\): error TS2345:/, { flags, retry: true });

  console.log('Worker merges and serial retries preserve diagnostics, JavaScript, maps and declarations');
} finally {
  rmSync(cwd, { recursive: true, force: true });
}
