// Audit a published run without requiring either compiler. --local also
// verifies that the local executables are the ones used for the reports.
import assert from 'node:assert/strict';
import { readFileSync, readdirSync } from 'node:fs';
import { sha256 } from './hash.mjs';
import { summary } from './stats.mjs';
import { workload, chainFiles } from './workload.mjs';
import { projectFiles } from '../tools/project.mjs';
import { revision } from '../tools/reference.mjs';

const read = file => readFileSync(new URL(file, import.meta.url));
const json = file => JSON.parse(read('./results/' + file + '.json'));
const corpus = json('current/corpus');
const previous = json('structural/corpus');
const progress = json('progress');
const credo = json('credo');
const agreements = r => r.stats.validMatch + r.stats.errorMatch;
for (const report of [corpus, previous]) {
  assert.equal(report.revision, revision);
  assert.equal(Object.values(report.stats).reduce((a,b) => a + b), report.tested);
  assert.equal(report.stats.failedRun + report.stats.failedReference, 0);
}
assert.equal(previous.tested, corpus.tested);
assert.deepEqual(progress.previous, previous.binaries);
assert.deepEqual(progress.current, corpus.binaries);
assert.deepEqual(credo.binaries, corpus.binaries);
assert.equal(progress.gained - progress.lost, agreements(corpus) - agreements(previous));
assert.equal(progress.lost, progress.regressions.length);
assert.equal(credo.typurs.dependencies + credo.typurs.project, credo.typurs.total);
if (process.argv.includes('--local')) {
  assert.equal(sha256(read('../bin/typurs')), corpus.binaries.typurs);
  assert.equal(sha256(read('../tools/.cache/tsc')), corpus.binaries.tsc);
}

function checkInputs(s, report, minimal) {
  const { size, modules, shape } = report;
  let input;
  if (modules) {
    const make = shape === 'dependency chain' ? chainFiles : projectFiles;
    const project = make(modules, size, minimal, false);
    if (s.outputs) project['package.json'] = '{"type":"module"}';
    input = JSON.stringify(project);
  } else input = workload(size, minimal, false);
  assert.equal(sha256(input), s.sha256);
  assert.match(s.negativeDiagnostic, / TS2345$/);
  if (s.outputs) {
    assert.equal(s.outputs.verifiedExports, size * modules);
    assert.equal(s.outputs.files, modules + (minimal ? 3 : 2));
    for (const key of ['typurs', 'tsc']) assert.match(s.outputs.outputHashes[key], /^[0-9a-f]{64}$/);
  }
}

const files = readdirSync(new URL('./results/current/', import.meta.url))
  .filter(name => name.endsWith('.json') && name !== 'corpus.json');
const results = read('./RESULTS.md').toString();
assert.ok(files.length > 0);
for (const file of files) {
  const name = file.slice(0, -5);
  const r = json('current/' + name);
  assert.equal(r.revision, revision);
  assert.deepEqual(r.binaries, corpus.binaries);
  assert.equal(r.rounds, 10);
  assert.equal(r.warmupRounds, 1);
  if (r.minimal) {
    checkInputs(r.minimal, r, true);
    checkInputs(r.defaultLib, r, false);
  } else {
    assert.equal(r.checkedInvalidAssignments * 2, r.outputs);
    assert.ok(r.verifiedMembers > 0);
  }
  for (const series of r.minimal ? [r.minimal, r.defaultLib] : [r]) {
    for (const tool of ['typurs','tsc']) {
      const { samplesMs, medianMs, minMs, maxMs } = series[tool];
      assert.equal(samplesMs.length, r.rounds);
      assert.ok(samplesMs.every(ms => Number.isFinite(ms) && ms > 0));
      assert.deepEqual(summary(samplesMs), { samplesMs, medianMs, minMs, maxMs });
    }
  }
  if (name.endsWith('-repeat')) {
    const first = json('current/' + name.slice(0, -7));
    assert.deepEqual(r.outputHashes, first.outputHashes);
    assert.equal(r.inputSha256, first.inputSha256);
    for (const mode of ['minimal', 'defaultLib']) {
      assert.deepEqual(r[mode]?.outputs, first[mode]?.outputs);
      assert.equal(r[mode]?.sha256, first[mode]?.sha256);
    }
  }
  const { typurs, tsc } = r.minimal ?? r;
  const row = results.split('\n').find(line => line.includes('](results/current/' + file + ')'));
  assert.ok(row, 'Missing results row for ' + file);
  const [, , left, right, delta] = row.split('|').map(cell => cell.trim());
  assert.equal(left, typurs.medianMs.toFixed(2));
  assert.equal(right, tsc.medianMs.toFixed(2));
  const change = 100 * (typurs.medianMs / tsc.medianMs - 1);
  assert.equal(delta, (change >= 0 ? '+' : '−') + Math.abs(change).toFixed(1) + '%');
}
console.log('Verified corpus counts, input hashes, repeat consistency and ' + files.length + ' timing reports.');
