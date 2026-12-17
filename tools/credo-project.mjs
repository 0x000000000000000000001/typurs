// Optional full-project probe. Report compiler errors separately from
// process failures and preserve the original project configuration.
import assert from 'node:assert/strict';
import { availableParallelism, cpus, release } from 'node:os';
import { isDeepStrictEqual } from 'node:util';
import { summary } from '../bench/stats.mjs';
import { args, cwd, fingerprints, projectManifest, sha } from './credo-inputs.mjs';
import { check, compilers, revision } from './reference.mjs';

const rounds = process.argv[2] === '--bench' ? Number(process.argv[3] ?? 10) : 0;
if (process.argv.length > 2) {
  assert.ok(Number.isSafeInteger(rounds) && rounds >= 3 && process.argv.length <= 4,
    'Usage: node tools/credo-project.mjs [--bench rounds] with at least three rounds');
}
const manifest = projectManifest();
const pair = compilers({project: true});
const command = args.join(' ');
const compile = compiler => check({ path: compiler.path, args: args.slice(0, -1), timeout: 120000 }, cwd, args.at(-1));
const initial = rounds ? fingerprints(pair, manifest.inputs) : null;
const sources = {};
function summarize(result) {
  const codes = {};
  let dependencies = 0;
  for (const diagnostic of result.diagnostics) {
    const code = diagnostic.split(' ').at(-1);
    codes[code] = (codes[code] ?? 0) + 1;
    if (diagnostic.startsWith('node_modules/')) ++dependencies;
  }
  return { status: result.status, total: result.diagnostics.length, dependencies,
    project: result.diagnostics.length - dependencies, codes };
}
const results = {};
for (const [name, compiler] of Object.entries(pair)) {
  const hash = sha(compiler.path);
  const { result } = compile(compiler);
  if (hash !== sha(compiler.path)) throw new Error(name + ' changed during verification');
  sources[name] = hash;
  results[name] = result;
}
const matches = isDeepStrictEqual(results.typurs, results.tsc);
if (rounds) {
  assert.ok(manifest.clean, 'Benchmark needs a clean Credo checkout');
  assert.ok(matches, 'The compilers disagree on this project');
  assert.deepEqual(results.tsc, { status: 0, diagnostics: [] });
  assert.deepEqual(initial.binaries, sources);
  const samples = { typurs: [], tsc: [] };
  for (let round = 0; round < rounds; ++round) {
    for (const name of round % 2 ? ['tsc', 'typurs'] : ['typurs', 'tsc']) {
      const { result, ms } = compile(pair[name]);
      assert.deepEqual(result, results[name]);
      samples[name].push(ms);
    }
  }
  assert.deepEqual(projectManifest(), manifest);
  assert.deepEqual(fingerprints(pair, manifest.inputs), initial);
  console.log(JSON.stringify({
    scope: 'Credo project. Strict NodeNext check with installed packages and default libraries.',
    revision, ...initial, command, rounds, warmupRounds: 1,
    resolutionCache: process.env.TYPURS_RESOLUTION_CACHE !== '0',
    node: process.version, host: [process.platform, release(), process.arch, cpus()[0]?.model],
    parallelism: { available: availableParallelism(), TYPURS_JOBS: process.env.TYPURS_JOBS ?? null,
      GOMAXPROCS: process.env.GOMAXPROCS ?? null },
    tsc: summary(samples.tsc), typurs: summary(samples.typurs),
  }, null, 2));
} else {
  console.log(JSON.stringify({ revision, binaries: sources, manifest,
    command, matches, diagnostics: { tsc: results.tsc.diagnostics, typurs: results.typurs.diagnostics },
    tsc: summarize(results.tsc), typurs: summarize(results.typurs) }, null, 2));
  if (!matches) process.exitCode = 1;
}
