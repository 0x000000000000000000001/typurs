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
    const trace = jobs === 1 || roots.length < 4 ? '' : retry ? 'typurs: retrying serially\n' : `typurs: merged ${count} workers\n`;
    assert.ok(child.stderr.startsWith(trace), label + ': ' + child.stderr);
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
  console.log('Worker merges and serial retries preserve diagnostics, JavaScript, maps and declarations');
} finally {
  rmSync(cwd, { recursive: true, force: true });
}
