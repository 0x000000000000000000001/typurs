// Recheck a deterministic sample of single-file sources in one fixed mode.
// The upstream test runner's different flag combinations are out of scope.
import { Worker, isMainThread, parentPort, workerData } from 'node:worker_threads';
import { createHash } from 'node:crypto';
import { accessSync, constants, copyFileSync, mkdtempSync, readdirSync, readFileSync, rmSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { isDeepStrictEqual } from 'node:util';
import { check, checkout, compilers, revision, verifyCheckout } from './reference.mjs';

const cases = join(checkout, 'tsc/testdata/tests/cases');

function standalone(name) {
  if (!/^(compiler|conformance)\/.+\.ts$/.test(name) || name.endsWith('.d.ts')) return false;
  const source = readFileSync(join(cases, name), 'utf8');
  if (/\/\/\/\s*<|\b(?:import|require)\b|\bfrom\s+["']|\u0000|\uFFFD/.test(source)) return false;
  for (const [, flag] of source.matchAll(/\/\/\s*@([^\r\n]*)/g)) {
    if (!/^(target:\s*(es6|es2015|esnext)|(strict|noEmit):\s*true)$/i.test(flag.trim())) return false;
  }
  return true;
}

function probe({ sample, tsc, typurs }) {
  const stats = {
    validMatch: 0, errorMatch: 0, falseAccept: 0, falseReject: 0,
    differentDiagnostics: 0, failedRun: 0, failedReference: 0,
  };
  const mismatches = [];
  const scratch = mkdtempSync(join(tmpdir(), 'typurs-corpus-'));
  try {
    for (const name of sample) {
      // Isolate upstream files from neighboring declarations and compiler writes.
      const file = 'case.ts';
      copyFileSync(join(cases, name), join(scratch, file));
      let expected;
      try {
        expected = check(tsc, scratch, file).result;
      } catch (error) {
        stats.failedReference++;
        mismatches.push({ name, category: 'failedReference', reason: error.message });
        continue;
      }
      let actual;
      let category;
      try {
        actual = check(typurs, scratch, file).result;
        if (isDeepStrictEqual(actual, expected)) {
          stats[expected.status ? 'errorMatch' : 'validMatch']++;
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
  return { stats, mismatches };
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
  verifyCheckout();
  const { tsc, typurs } = compilers();
  accessSync(typurs.path, constants.X_OK);
  const hash = data => createHash('sha256').update(data).digest('hex');
  const binaries = () => ({ tsc: hash(readFileSync(tsc.path)), typurs: hash(readFileSync(typurs.path)) });
  const start = binaries();
  const files = readdirSync(cases, { recursive: true }).filter(standalone)
    .map(name => [hash(name), name]).sort().map(([, name]) => name);
  if (!files.length) throw new Error('No eligible sources');
  const sample = files.slice(0, limit);
  const width = Math.ceil(sample.length / jobs);
  const slices = [];
  for (let i = 0; i < sample.length; i += width) {
    const data = { sample: sample.slice(i, i + width), tsc, typurs };
    slices.push(jobs === 1 ? probe(data) : batch(data));
  }
  const reports = await Promise.all(slices);
  if (!isDeepStrictEqual(start, binaries())) throw new Error('Compiler changed during the comparison');
  const stats = {};
  for (const { stats: counts } of reports) {
    for (const [k,v] of Object.entries(counts)) stats[k] = (stats[k] || 0) + v;
  }
  const mismatches = reports.flatMap(r => r.mismatches);
  console.log(JSON.stringify({
    revision, mode: 'Strict ESNext module, normalized target, single-file sources',
    eligible: files.length, tested: sample.length, jobs, binaries: start, stats, mismatches,
  }, null, 2));
  if (mismatches.length) process.exitCode = 1;
}

if (isMainThread) await main();
else parentPort.postMessage(probe(workerData));
