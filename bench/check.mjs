import { summary } from './stats.mjs';
import assert from 'node:assert/strict';
import { hashFiles, sha256 } from './hash.mjs';
import { mkdtempSync, readFileSync, readdirSync, rmSync } from 'node:fs';
import { availableParallelism, cpus, release, tmpdir } from 'node:os';
import { join } from 'node:path';
import { pathToFileURL } from 'node:url';
import { compilers, check, revision } from '../tools/reference.mjs';
import { projectFiles, writeInputs } from '../tools/project.mjs';
import { chainFiles, filteredFile, indexedFile, mappedFile, workload } from './workload.mjs';

const size = Number(process.argv[2] ?? 1000);
const rounds = Number(process.argv[3] ?? 10);
const modules = Number(process.argv[4] ?? 0);
const emit = process.argv[5] === '--emit';
const chain = process.argv[5] === '--chain';
const filtered = process.argv[5] === '--filtered';
const indexed = process.argv[5] === '--indexed';
const mapped = indexed || filtered || process.argv[5] === '--mapped';
if (process.argv.length > 5 && (process.argv.length > 6 || (mapped ? modules !== 0 : (!emit && !chain) || !modules))) {
  throw new Error('Use --emit or --chain for projects, or --mapped, --filtered or --indexed after a zero module count');
}
if (!Number.isSafeInteger(rounds) || rounds < 3) throw new Error('At least 3 rounds required');
if (!Number.isSafeInteger(modules) || modules < 0 || modules === 1) {
  throw new Error('Use 0 for a single file or at least 2 report modules');
}
const scratch = mkdtempSync(join(tmpdir(), 'typurs-bench-'));
const file = modules ? 'tsconfig.json' : mapped ? 'fields.ts' : 'points.ts';
function expectedFiles(minimal) {
  const files = ['main.js', 'model.js'];
  if (minimal) files.push('globals.js');
  for (let i = 0; i < modules; i++) files.push(`reports/part${i}.js`);
  return files.sort();
}

function checkOutput(dir, files) {
  const tree = readdirSync(dir, { recursive: true, withFileTypes: true })
    .filter(f => f.isFile()).map(f => join(f.parentPath, f.name).slice(dir.length + 1)).sort();
  assert.deepEqual(tree, files);
  return hashFiles(dir, files);
}

// Load only the generated, repository-owned modules, outside timed rounds.
// Read every exported status so a missing module or dropped result fails.
async function validateOutputs(dir, files, outputHashes) {
  const values = {};
  for (const name of ['tsc', 'typurs']) {
    const out = join(dir, name);
    const results = [];
    for (let i = 0; i < modules; i++) {
      const row = await import(pathToFileURL(join(out, `reports/part${i}.js`)));
      assert.equal(Object.keys(row).length, size);
      for (let n = 0; n < size; n++) {
        const value = row['status' + n];
        assert.equal(value, (i + n) % 17 > 3 ? 'high' : 'low');
        results.push(value);
      }
    }
    const { report } = await import(pathToFileURL(join(out, 'main.js')));
    assert.equal(report, results[0] + '/' + results.at(-1));
    values[name] = sha256(JSON.stringify(results));
  }
  assert.equal(values.tsc, values.typurs);
  return { files: files.length, outputHashes, verifiedExports: size * modules, valuesSha256: values.tsc };
}

async function measure(minimal) {
  const dir = join(scratch, minimal ? 'minimal' : 'default');
  const pair = compilers({ script: minimal, noLib: minimal, project: Boolean(modules) });
  const source = indexed ? indexedFile : filtered ? filteredFile : mapped ? mappedFile : workload;
  const inputs = bad => chain ? chainFiles(modules, size, minimal, bad)
    : modules ? projectFiles(modules, size, minimal, bad)
    : { [file]: source(size, minimal, bad) };

  // Refuse to report timings unless both compilers agree on the deliberate
  // error in the last argument or the last property of the target.
  const inputsForRun = bad => {
    const files = inputs(bad);
    if (emit) files['package.json'] = '{"type":"module"}';
    return files;
  };
  writeInputs(dir, inputsForRun(true));
  const expected = check(pair.tsc, dir, file).result;
  assert.equal(expected.status, 2);
  assert.equal(expected.diagnostics.length, 1);
  assert.match(expected.diagnostics[0], mapped ? / TS2322$/ : / TS2345$/);
  assert.deepEqual(check(pair.typurs, dir, file).result, expected);

  const clean = inputsForRun(false);
  writeInputs(dir, clean);
  if (emit) {
    for (const [name, executable] of Object.entries(pair)) {
      executable.args = ['--outDir', name, ...executable.args.filter(arg => arg !== '--noEmit')];
    }
  }
  const files = emit ? expectedFiles(minimal) : [];
  const outputHashes = {};
  const samples = { typurs: [], tsc: [] };
  for (let round = 0; round <= rounds; round++) {
    const order = round % 2 ? ['typurs', 'tsc'] : ['tsc', 'typurs'];
    for (const name of order) {
      if (emit) rmSync(join(dir, name), { recursive: true, force: true });
      const { result, ms } = check(pair[name], dir, file);
      assert.deepEqual(result, { status: 0, diagnostics: [] });
      if (emit) {
        const hash = checkOutput(join(dir, name), files);
        if (round === 0) outputHashes[name] = hash;
        else assert.equal(hash, outputHashes[name], name + ' output changed across rounds');
      }
      if (round > 0) samples[name].push(ms);
    }
  }
  return {
    outputs: emit ? await validateOutputs(dir, files, outputHashes) : undefined,
    description: minimal
      ? indexed ? 'Ten global interfaces including the numeric Array index. TypeScript uses --noLib.'
        : 'Ten empty global interfaces. TypeScript uses --noLib.'
      : 'Default TypeScript libs and --skipLibCheck. Typurs does not load those libs.',
    bytes: Object.values(clean).reduce((n, text) => n + Buffer.byteLength(text), 0),
    sha256: sha256(modules ? JSON.stringify(clean) : clean[file]), negativeDiagnostic: expected.diagnostics[0],
    tsc: { args: pair.tsc.args, ...summary(samples.tsc) },
    typurs: { args: pair.typurs.args, ...summary(samples.typurs) },
  };
}

try {
  const { tsc, typurs } = compilers();
  const binaries = () => ({ tsc: sha256(readFileSync(tsc.path)), typurs: sha256(readFileSync(typurs.path)) });
  const report = {
    scope: `Synthetic ${emit ? 'check and emit' : '--noEmit'} subset, fresh processes, warm file cache. No compiler-wide speed claim.`,
    shape: indexed ? 'indexed payloads' : filtered ? 'filtered properties' : mapped ? 'mapped properties' : chain ? 'dependency chain' : modules ? 'independent reports' : 'single file',
    size, modules, file, rounds, warmupRounds: 1, revision, node: process.version,
    resolutionCache: process.env.TYPURS_RESOLUTION_CACHE !== '0',
    host: [process.platform, release(), process.arch, cpus()[0]?.model],
    parallelism: { available: availableParallelism(), TYPURS_JOBS: process.env.TYPURS_JOBS ?? null,
      GOMAXPROCS: process.env.GOMAXPROCS ?? null },
    binaries: binaries(),
    minimal: await measure(true), defaultLib: await measure(false),
  };
  assert.deepEqual(binaries(), report.binaries, 'A compiler changed during measurement');
  console.log(JSON.stringify(report, null, 2));
} finally {
  rmSync(scratch, { recursive: true, force: true });
}
