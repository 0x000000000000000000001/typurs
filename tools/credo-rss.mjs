// Measure peak RSS independently of the full-project wall-clock series.
import assert from 'node:assert/strict';
import { spawnSync } from 'node:child_process';
import { mkdtempSync, readFileSync, rmSync } from 'node:fs';
import { availableParallelism, cpus, release, tmpdir } from 'node:os';
import { join, resolve } from 'node:path';
import { args, cwd, fingerprints, projectManifest, sha } from './credo-inputs.mjs';
import { compilers, revision } from './reference.mjs';

assert.equal(process.platform, 'darwin', 'This probe uses macOS /usr/bin/time -l');
const options = process.argv.slice(process.argv[2] === '--memory' ? 3 : 2);
assert.ok(options.length <= 1 && !options[0]?.startsWith('-'),
  'Usage: node tools/credo-rss.mjs [previous-binary]');
const pair = compilers({ project: true });
const tools = { typurs: pair.typurs, tsc: pair.tsc };
if (options.length) tools.previous = { path: resolve(options[0]) };
const manifest = projectManifest();
assert.ok(manifest.clean, 'Benchmark needs a clean Credo checkout');
const initial = fingerprints(pair, manifest.inputs);
assert.ok(initial.dependencyFiles > 0, 'Install the Credo dependencies first');
const previous = tools.previous && sha(tools.previous.path);
const names = Object.keys(tools);
const peakResidentBytes = Object.fromEntries(names.map(name => [name, []]));
// Reverse each pair of rounds. Rotate each new pair to cover all six
// permutations with three compilers, or alternate equally with two.
const order = Array.from({ length: 6 }, (_, i) => {
  const offset = names.length === 3 ? Math.floor(i / 2) : 0;
  const row = names.slice(offset).concat(names.slice(0, offset));
  return i % 2 ? row.reverse() : row;
});

const scratch = mkdtempSync(join(tmpdir(), 'typurs-credo-rss-'));
try {
  function run(name, round) {
    // Keep time's metadata separate so any compiler output fails the run.
    const path = tools[name].path;
    const log = join(scratch, name + '-' + round);
    const child = spawnSync('/usr/bin/time', ['-l', '-o', log, path, ...args],
      { cwd, encoding: 'utf8', timeout: 120000, killSignal: 'SIGKILL' });
    assert.ifError(child.error);
    assert.equal(child.signal, null);
    assert.equal(child.status, 0, name + ' failed\n' + child.stdout + child.stderr);
    assert.equal(child.stdout, '');
    assert.equal(child.stderr, '');
    assert.equal(sha(path), name === 'previous' ? previous : initial.binaries[name], name + ' changed');
    const report = readFileSync(log, 'utf8');
    const matches = [...report.matchAll(/^\s*(\d+)\s+maximum resident set size$/gm)];
    assert.equal(matches.length, 1, report);
    const bytes = Number(matches[0][1]);
    assert.ok(Number.isSafeInteger(bytes) && bytes > 0, report);
    return bytes;
  }

  for (const name of names) run(name, 'warmup');
  for (const [round, row] of order.entries()) {
    for (const name of row) peakResidentBytes[name].push(run(name, round));
  }
  assert.deepEqual(projectManifest(), manifest);
  assert.deepEqual(fingerprints(pair, manifest.inputs), initial);
  if (tools.previous) assert.equal(sha(tools.previous.path), previous);
  const { binaries, dependencyFiles, dependencySha256 } = initial;
  console.log(JSON.stringify({
    revision, binaries, previous, manifest, dependencyFiles, dependencySha256,
    command: args.join(' '), rounds: order.length, warmupRounds: 1, order,
    node: process.version, host: [process.platform, release(), process.arch, cpus()[0]?.model],
    parallelism: { available: availableParallelism(), TYPURS_JOBS: process.env.TYPURS_JOBS ?? null,
      GOMAXPROCS: process.env.GOMAXPROCS ?? null },
    tool: '/usr/bin/time -l', peakResidentBytes,
  }, null, 2));
} finally {
  rmSync(scratch, { recursive: true, force: true });
}
