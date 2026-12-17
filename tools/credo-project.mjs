// Optional full-project probe. Report compiler errors separately from
// process failures and preserve the original project configuration.
import { execFileSync } from 'node:child_process';
import assert from 'node:assert/strict';
import { availableParallelism, cpus, release } from 'node:os';
import { hashFiles, sha256 } from '../bench/hash.mjs';
import { summary } from '../bench/stats.mjs';
import { readFileSync, readdirSync } from 'node:fs';
import { join, relative } from 'node:path';
import { fileURLToPath } from 'node:url';
import { isDeepStrictEqual } from 'node:util';
import { check, compilers, revision } from './reference.mjs';

const cwd = fileURLToPath(new URL('../../purescript-credo/', import.meta.url));
const sha = path => sha256(readFileSync(path));
const rounds = process.argv[2] === '--bench' ? Number(process.argv[3] ?? 10) : 0;
if (process.argv.length > 2) {
  assert.ok(Number.isSafeInteger(rounds) && rounds >= 3 && process.argv.length <= 4,
    'Usage: node tools/credo-project.mjs [--bench rounds] with at least three rounds');
}
const git = (...args) => execFileSync('git', args, {cwd, encoding: 'utf8'}).trim();
const tracked = git('ls-files', '--', '*.ts').split('\n').filter(Boolean);
const manifest = {
  head: git('rev-parse', 'HEAD'),
  clean: git('status', '--porcelain') === '',
  inputs: Object.fromEntries([...tracked, 'tsconfig.json', 'package.json', 'package-lock.json']
    .map(file => [file, sha(join(cwd, file))])),
};
const pair = compilers({project: true});
const command = '--noEmit --project tsconfig.json';
const compile = compiler => check({ path: compiler.path, args: ['--noEmit', '--project'], timeout: 120000 }, cwd, 'tsconfig.json');

function fingerprints() {
  const sources = [...tracked, 'tsconfig.json', 'package.json', 'package-lock.json'];
  const deps = readdirSync(join(cwd, 'node_modules'), { recursive: true, withFileTypes: true })
    .filter(f => f.isFile() && (f.name === 'package.json' || /\.[mc]?ts$/.test(f.name)))
    .map(f => relative(cwd, join(f.parentPath, f.name))).sort();
  return {
    binaries: Object.fromEntries(Object.entries(pair).map(([name, compiler]) => [name, sha(compiler.path)])),
    sources: Object.fromEntries(sources.map(file => [file, sha(join(cwd, file))])),
    dependencyFiles: deps.length, dependencySha256: hashFiles(cwd, deps),
  };
}
const initial = rounds ? fingerprints() : null;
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
  assert.deepEqual(initial.sources, manifest.inputs);
  const samples = { typurs: [], tsc: [] };
  for (let round = 0; round < rounds; ++round) {
    for (const name of round % 2 ? ['tsc', 'typurs'] : ['typurs', 'tsc']) {
      const { result, ms } = compile(pair[name]);
      assert.deepEqual(result, results[name]);
      samples[name].push(ms);
    }
  }
  assert.deepEqual(fingerprints(), initial);
  console.log(JSON.stringify({
    scope: 'Credo project. Strict NodeNext check with installed packages and default libraries.',
    revision, ...initial, command, rounds, warmupRounds: 1,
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
