// Check unmodified npm sources without loading their code or running package
// scripts. TYPURS_NPM_SOURCE may name another copy of the node_modules tree.
import assert from 'node:assert/strict';
import { execFileSync } from 'node:child_process';
import {
  copyFileSync, mkdirSync, mkdtempSync, readFileSync, readdirSync, rmSync, writeFileSync,
} from 'node:fs';
import { availableParallelism, cpus, release, tmpdir } from 'node:os';
import { basename, dirname, join } from 'node:path';
import { hashFiles, sha256 } from '../bench/hash.mjs';
import { summary } from '../bench/stats.mjs';
import { check, compilers, revision, verifyCheckout } from './reference.mjs';

import { flags, options, packages, root, runtime } from '../bench/npm-workloads.mjs';

const clean = { status: 0, diagnostics: [] };
const tools = ['tsc', 'typurs'];

function copyPinned(dir, { name, files, hash }) {
  for (const file of files) {
    mkdirSync(dirname(join(dir, file)), { recursive: true });
    copyFileSync(join(root, name, file), join(dir, file));
  }
  assert.equal(hashFiles(dir, files), hash, name + ' input hash');
}

function run(tool, cwd, args) {
  return check({ path: pair[tool].path, args: args.slice(0, -1) }, cwd, args.at(-1));
}

// Parse, never evaluate. Reprint only JS with the same TypeScript compiler
// to ignore trivia. The declarations go to a separate consumer directory.
function validate(pkg, out, js, label) {
  const sources = join(out, 'js');
  const api = join(out, 'api');
  mkdirSync(sources);
  mkdirSync(api);
  for (const file of js) {
    execFileSync(process.execPath, ['--input-type=module', '--check'], { input: readFileSync(join(out, file)) });
    copyFileSync(join(out, file), join(sources, file));
    const decl = basename(file, '.js') + '.d.ts';
    copyFileSync(join(out, decl), join(api, decl));
  }
  const normalized = join(sources, 'normalized');
  const args = [...flags, '--allowJs', '--removeComments', '--outDir', 'normalized', ...js];
  assert.deepEqual(run('tsc', sources, args).result, clean, label + ' reprint');
  assert.deepEqual(readdirSync(normalized).sort(), js, label + ' normalized outputs');
  writeFileSync(join(api, 'valid.ts'), pkg.valid);
  writeFileSync(join(api, 'invalid.ts'), pkg.invalid);
  for (const tool of tools) {
    const consumer = file => run(tool, api, [...flags, '--noEmit', file]).result;
    const context = label + ' declarations consumed by ' + tool;
    assert.deepEqual(consumer('valid.ts'), clean, context + ' valid');
    assert.deepEqual(consumer('invalid.ts'), { status: 2, diagnostics: pkg.diagnostics }, context + ' invalid');
  }
  return hashFiles(normalized, js);
}

function exercise(pkg, dir, rounds) {
  copyPinned(dir, pkg);
  const files = [...pkg.files, 'runtime.d.ts'];
  if (pkg.dependency) {
    const target = join('node_modules', pkg.dependency.name);
    copyPinned(join(dir, target), pkg.dependency);
    files.push(...pkg.dependency.files.map(file => join(target, file)));
  }
  copyFileSync(runtime, join(dir, 'runtime.d.ts'));
  const inputSha256 = hashFiles(dir, files);
  const js = pkg.files.map(file => basename(file, '.ts') + '.js').sort();
  const outputs = js.flatMap(file => [file, basename(file, '.js') + '.d.ts']).sort();
  const compile = (tool, minimal) => {
    const out = join(dir, tool);
    rmSync(out, { recursive: true, force: true });
    const { ms, result } = run(tool, dir, options(pkg, tool, minimal));
    assert.deepEqual(result, clean, pkg.name + ' ' + tool + ' compile');
    assert.deepEqual(readdirSync(out).sort(), outputs, pkg.name + ' ' + tool + ' outputs');
    return { ms, hash: hashFiles(out, outputs) };
  };

  let normalizedJsSha256;
  const validatePair = mode => {
    for (const tool of tools) {
      const label = [pkg.name, mode, tool].join(' ');
      const hash = validate(pkg, join(dir, tool), js, label);
      normalizedJsSha256 ??= hash;
      assert.equal(hash, normalizedJsSha256, label + ' normalized JS');
    }
  };
  // Full library validation is independent of the minimal timed environment.
  for (const tool of tools) compile(tool, false);
  validatePair('default');

  const outputHashes = {};
  const samples = { typurs: [], tsc: [] };
  for (let round = 0; round <= rounds; round++) {
    for (const tool of round % 2 ? ['typurs', 'tsc'] : tools) {
      const { ms, hash } = compile(tool, true);
      if (round === 0) outputHashes[tool] = hash;
      else {
        assert.equal(hash, outputHashes[tool], pkg.name + ' ' + tool + ' output changed across rounds');
        samples[tool].push(ms);
      }
    }
  }
  validatePair('minimal');
  assert.equal(hashFiles(dir, files), inputSha256, pkg.name + ' inputs changed');
  if (rounds) return {
    name: pkg.name, version: pkg.version, files, inputSha256, sourceSha256: pkg.hash,
    outputs, outputHashes, normalizedJsSha256, controls: pkg.diagnostics,
    globalsSha256: sha256(readFileSync(runtime)), consumerSha256: sha256(JSON.stringify([pkg.valid, pkg.invalid])),
    tsc: { args: options(pkg, 'tsc', true), ...summary(samples.tsc) },
    typurs: { args: options(pkg, 'typurs', true), ...summary(samples.typurs) },
  };
}

const [, , mode, count = '10'] = process.argv;
const rounds = mode === undefined ? 0 : Number(count);
if (mode !== undefined && (mode !== '--bench' || process.argv.length > 4 || !Number.isSafeInteger(rounds) || rounds < 1)) {
  throw new Error('Usage: node tools/npm-sources.mjs [--bench [rounds]]');
}
verifyCheckout();
const pair = compilers();
assert.match(execFileSync(pair.typurs.path, ['--version'], { encoding: 'utf8' }), /^typurs /);
const binaries = () => Object.fromEntries(tools.map(name => [name, sha256(readFileSync(pair[name].path))]));
const initial = binaries();
const scratch = mkdtempSync(join(tmpdir(), 'typurs-npm-sources-'));
try {
  const results = packages.map(pkg => exercise(pkg, join(scratch, pkg.name), rounds));
  assert.deepEqual(binaries(), initial, 'Compiler changed during verification');
  if (rounds) console.log(JSON.stringify({
    scope: 'Strict check and JS plus declaration emit per npm package. Fresh processes, minimal libraries.',
    revision, binaries: initial, rounds, warmupRounds: 1, node: process.version,
    host: [process.platform, release(), process.arch, cpus()[0]?.model],
    parallelism: { available: availableParallelism(), TYPURS_JOBS: process.env.TYPURS_JOBS ?? null,
      GOMAXPROCS: process.env.GOMAXPROCS ?? null },
    packages: results,
  }, null, 2));
  else console.log('Three npm packages passed syntax, normalized JS and declaration checks with default and minimal libraries');
} finally {
  rmSync(scratch, { recursive: true, force: true });
}
