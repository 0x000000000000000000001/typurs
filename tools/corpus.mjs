// Recheck single files or virtual projects using a fixed checking mode.
// The upstream test runner's different flag combinations are out of scope.
import vm from 'node:vm';
import { compareEmit, outcomes } from './corpus-emit.mjs';
import { compareProjectEmit, projectOutcomes } from './corpus-project-emit.mjs';
import { Worker, isMainThread, parentPort, workerData } from 'node:worker_threads';
import { createHash } from 'node:crypto';
import { accessSync, constants, copyFileSync, mkdirSync, writeFileSync, mkdtempSync, readFileSync, rmSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { dirname, join } from 'node:path';
import { isDeepStrictEqual } from 'node:util';
import { check, compilers, revision, verifyCheckout } from './reference.mjs';
import { cases, standaloneFiles } from './corpus-inputs.mjs';
import { projectCases } from './corpus-projects.mjs';

function writeProject(scratch, project) {
  const cwd = mkdtempSync(join(scratch, 'project-'));
  for (const { name, text } of project.units) {
    const file = join(cwd, name);
    mkdirSync(dirname(file), { recursive: true });
    writeFileSync(file, text, { flag: 'wx' });
  }
  writeFileSync(join(cwd, 'tsconfig.json'), project.config, { flag: 'wx' });
  return cwd;
}

function probe({ sample, tsc, typurs, emit, projects }) {
  const emission = { counts: projects ? projectOutcomes() : outcomes(), issues: [] };
  const stats = {
    validMatch: 0, errorMatch: 0, falseAccept: 0, falseReject: 0,
    differentDiagnostics: 0, failedRun: 0, failedReference: 0,
  };
  const mismatches = [];
  const scratch = mkdtempSync(join(tmpdir(), 'typurs-corpus-'));
  try {
    for (const { name, project } of sample) {
      // Even a dependency absent from "files" can affect an import. Never
      // let the preceding project's files change this project's resolution.
      const cwd = project ? writeProject(scratch, project) : scratch;
      const file = project ? 'tsconfig.json' : 'case.ts';
      if (!project) copyFileSync(join(cases, name), join(cwd, file));
      let expected;
      try {
        expected = check(tsc, cwd, file).result;
      } catch (error) {
        stats.failedReference++;
        mismatches.push({ name, category: 'failedReference', reason: error.message });
        continue;
      }
      let actual;
      let category;
      try {
        actual = check(typurs, cwd, file).result;
        if (isDeepStrictEqual(actual, expected)) {
          stats[expected.status ? 'errorMatch' : 'validMatch']++;
          if (emit && !expected.status) {
            const compare = project ? compareProjectEmit : compareEmit;
            const result = compare(tsc, typurs, cwd, file);
            emission.counts[result.category]++;
            if (!['identical', 'normalized'].includes(result.category)) emission.issues.push({ name, ...result });
          }
          continue;
        }
        if (!actual.status && expected.status) category = 'falseAccept';
        else if (actual.status && !expected.status) category = 'falseReject';
        else category = 'differentDiagnostics';
      } catch (error) {
        category = 'failedRun';
        actual = error.message;
      }
      stats[category]++;
      mismatches.push({ name, category, expected, actual });
    }
  } finally {
    rmSync(scratch, { recursive: true, force: true });
  }
  return { stats, mismatches, emission };
}

function batch(data) {
  return new Promise((resolve, reject) => {
    const worker = new Worker(new URL(import.meta.url), { workerData: data });
    worker.once('message', resolve);
    worker.once('error', reject);
    worker.once('exit', code => {
      if (code !== 0) reject(new Error(`Corpus worker exited with status ${code}`));
    });
  });
}

async function main() {
  const limit = Number(process.argv[2] ?? 100);
  const jobs = Number(process.argv[3] ?? 1);
  if (!Number.isSafeInteger(limit) || limit < 1) throw new Error('Expected a positive sample size');
  if (!Number.isSafeInteger(jobs) || jobs < 1 || jobs > 16) throw new Error('Expected 1–16 workers');
  const flags = process.argv.slice(4);
  const emit = flags.includes('--emit');
  const projects = flags.includes('--projects');
  if (flags.length !== Number(emit) + Number(projects))
    throw new Error('Usage: corpus.mjs [limit] [workers] [--projects] [--emit]');
  if (emit && !vm.SourceTextModule) throw new Error('Use node --experimental-vm-modules for --emit');
  verifyCheckout();
  const { tsc, typurs } = compilers({ project: projects, script: projects });
  accessSync(typurs.path, constants.X_OK);
  const hash = data => createHash('sha256').update(data).digest('hex');
  const binaries = () => ({ tsc: hash(readFileSync(tsc.path)), typurs: hash(readFileSync(typurs.path)) });
  const start = binaries();
  const files = projects ? Array.from(projectCases(), ([name, project]) => ({ name, project }))
    : standaloneFiles().map(name => ({ name }));
  if (!files.length) throw new Error('No eligible sources');
  const sample = files.slice(0, limit);
  const width = Math.ceil(sample.length / jobs);
  const slices = [];
  for (let i = 0; i < sample.length; i += width) {
    const data = { sample: sample.slice(i, i + width), tsc, typurs, emit, projects };
    slices.push(jobs === 1 ? probe(data) : batch(data));
  }
  const reports = await Promise.all(slices);
  if (!isDeepStrictEqual(start, binaries())) throw new Error('Compiler changed during the comparison');
  const stats = {};
  for (const { stats: counts } of reports) {
    for (const [k,v] of Object.entries(counts)) stats[k] = (stats[k] || 0) + v;
  }
  const emission = emit ? {
    node: process.version, counts: projects ? projectOutcomes() : outcomes(),
    issues: reports.flatMap(r => r.emission.issues),
  } : undefined;
  if (emit) {
    for (const key of Object.keys(emission.counts)) {
      emission.counts[key] = reports.reduce((n, r) => n + r.emission.counts[key], 0);
    }
    if (Object.values(emission.counts).reduce((a, b) => a + b, 0) !== stats.validMatch) {
      throw new Error('Missing emission results');
    }
  }
  const mismatches = reports.flatMap(r => r.mismatches);
  console.log(JSON.stringify({
    revision, mode: projects ? 'Strict ESNext, bundler, legacy detection, normalized multi-file projects'
      : 'Strict ESNext module, normalized target, single-file sources',
    ...(projects ? { inputs: hash(JSON.stringify(sample)),
      units: sample.reduce((n, item) => n + item.project.units.length, 0) } : {}),
    eligible: files.length, tested: sample.length, jobs, binaries: start, stats, mismatches, emission,
  }, null, 2));
  if (mismatches.length || emission?.issues.length) process.exitCode = 1;
}

if (isMainThread) await main();
else parentPort.postMessage(probe(workerData));
