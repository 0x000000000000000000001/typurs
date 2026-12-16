// The integration test supplies pinned source blobs and validates the final
// warm-cache outputs, including cross-compilation of declaration consumers.
import assert from 'node:assert/strict';
import { createHash } from 'node:crypto';
import { readFileSync, readdirSync, rmSync, writeFileSync } from 'node:fs';
import { availableParallelism, cpus, release } from 'node:os';
import { join } from 'node:path';
import { check, revision } from '../tools/reference.mjs';
import { globals } from './workload.mjs';
import { summary } from './stats.mjs';

const sha256 = content => createHash('sha256').update(content).digest('hex');
function hashFiles(dir, files) {
  const hash = createHash('sha256');
  for (const file of files) {
    hash.update(JSON.stringify([file, sha256(readFileSync(join(dir, file)))]));
  }
  return hash.digest('hex');
}

export function measureEnums({pair, dir, sources, outputs, flags, rounds}) {
  assert.ok(Number.isSafeInteger(rounds) && rounds >= 3, 'At least three rounds required');
  writeFileSync(join(dir, 'src/globals.d.ts'), globals);
  const files = ['globals.d.ts', ...sources].map(name => join('src', name));
  const options = (tool, out) => [
    ...flags, ...(tool === 'tsc' ? ['--noLib', '--moduleDetection', 'legacy'] : []),
    '--declaration', '--noEmitOnError', '--outDir', out, '--rootDir', 'src',
  ];
  const binaries = () => Object.fromEntries(Object.entries(pair).map(([name, tool]) =>
    [name, sha256(readFileSync(tool.path))]));
  const initial = binaries();
  const outputHashes = {};
  const samples = { typurs: [], tsc: [] };
  for (let round = 0; round <= rounds; round++) {
    for (const name of round % 2 ? ['typurs', 'tsc'] : ['tsc', 'typurs']) {
      const out = join(dir, name);
      rmSync(out, { recursive: true, force: true });
      const args = [...options(name, name), ...files];
      const last = args.pop();
      const { result, ms } = check({ path: pair[name].path, args }, dir, last);
      assert.deepEqual(result, { status: 0, diagnostics: [] });
      assert.deepEqual(readdirSync(out).sort(), outputs);
      const hash = hashFiles(out, outputs);
      if (round === 0) outputHashes[name] = hash;
      else {
        assert.equal(hash, outputHashes[name], name + ' output changed across rounds');
        samples[name].push(ms);
      }
    }
  }
  assert.deepEqual(binaries(), initial);
  return {
    scope: 'Check, emit JS and declarations for generated TypeScript API enums. Fresh processes, minimal libraries.',
    revision, sourceTree: 'packages/typescript/src/enums', files,
    inputSha256: hashFiles(dir, files), outputs: outputs.length, outputHashes, binaries: initial,
    rounds, warmupRounds: 1, node: process.version,
    host: [process.platform, release(), process.arch, cpus()[0]?.model],
    parallelism: { available: availableParallelism(), TYPURS_JOBS: process.env.TYPURS_JOBS ?? null,
      GOMAXPROCS: process.env.GOMAXPROCS ?? null },
    tsc: { args: options('tsc', 'tsc'), ...summary(samples.tsc) },
    typurs: { args: options('typurs', 'typurs'), ...summary(samples.typurs) },
  };
}
