// Alternate consecutive releases on exactly the same project and host.
// Allocator reporting affects wall time, so keep these samples separate.
import assert from 'node:assert/strict';
import { spawnSync } from 'node:child_process';
import { availableParallelism, cpus, release } from 'node:os';
import { resolve } from 'node:path';
import { args, cwd, fingerprints, projectManifest, sha } from './credo-inputs.mjs';
import { compilers, revision } from './reference.mjs';

assert.ok(process.argv.length === 3 && !process.argv[2].startsWith('-'),
  'Pass the earlier binary to node tools/credo-pair.mjs');
const tools = { ...compilers({ project: true }), before: { path: resolve(process.argv[2]) } };
const manifest = projectManifest();
assert.ok(manifest.clean, 'Benchmark needs a clean Credo checkout');
const initial = fingerprints(tools, manifest.inputs);
assert.ok(initial.dependencyFiles > 0, 'Install the Credo dependencies first');
assert.equal(new Set(Object.values(initial.binaries)).size, 3, 'Expected two distinct typurs builds and tsc');
const rounds = 5;
const env = { ...process.env, MIMALLOC_SHOW_STATS: '1' };

function run(name) {
  const path = tools[name].path;
  const start = process.hrtime.bigint();
  const child = spawnSync(path, args, { cwd, env, encoding: 'utf8', timeout: 120000, killSignal: 'SIGKILL' });
  const ms = Number(process.hrtime.bigint() - start) / 1e6;
  assert.ifError(child.error);
  assert.equal(child.signal, null);
  assert.equal(child.status, 0, name + ' failed\n' + child.stdout + child.stderr);
  assert.equal(child.stdout, '');
  assert.equal(sha(path), initial.binaries[name], name + ' changed');
  if (name === 'tsc') return assert.equal(child.stderr, '');
  assert.ok(child.stderr.trimStart().startsWith('subproc 0') && !/error TS\d+/.test(child.stderr), child.stderr);
  const hits = [...child.stderr.matchAll(/peak rss: ([\d.]+) (KiB|MiB|GiB)\b/g)];
  assert.equal(hits.length, 1, 'Expected one mimalloc RSS reading\n' + child.stderr);
  const peakMiB = Number(hits[0][1]) * { KiB: 1 / 1024, MiB: 1, GiB: 1024 }[hits[0][2]];
  assert.ok(Number.isFinite(peakMiB) && peakMiB > 0);
  return { ms, peakMiB };
}

run('tsc');
const series = ['before', 'typurs'].map(first => {
  const samples = { before: [], typurs: [] };
  const roles = [first, first === 'before' ? 'typurs' : 'before'];
  const order = Array.from({ length: rounds }, (_, i) => i % 2 ? roles.toReversed() : roles);
  for (const name of roles.toReversed()) run(name);
  for (const row of order) {
    for (const name of row) samples[name].push(run(name));
  }
  return { order, samples };
});
assert.deepEqual(projectManifest(), manifest);
assert.deepEqual(fingerprints(tools, manifest.inputs), initial);
console.log(JSON.stringify({
  revision, ...initial, command: args.join(' '), rounds, warmupRounds: 1, series,
  node: process.version, host: [process.platform, release(), process.arch, cpus()[0]?.model],
  parallelism: { available: availableParallelism(), TYPURS_JOBS: process.env.TYPURS_JOBS ?? null,
    GOMAXPROCS: process.env.GOMAXPROCS ?? null },
  resolutionCache: process.env.TYPURS_RESOLUTION_CACHE !== '0', MIMALLOC_SHOW_STATS: env.MIMALLOC_SHOW_STATS,
}, null, 2));
