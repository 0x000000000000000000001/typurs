// Audit a published run without requiring either compiler. --local also
// verifies that the local executables are the ones used for the reports.
import assert from 'node:assert/strict';
import { readFileSync, readdirSync } from 'node:fs';
import { hashInputs, sha256 } from './hash.mjs';
import { summary } from './stats.mjs';
import { globals, workload, chainFiles } from './workload.mjs';
import { projectFiles } from '../tools/project.mjs';
import { enumSources, enumTree } from '../tools/enum-sources.mjs';
import { revision } from '../tools/reference.mjs';

const read = file => readFileSync(new URL(file, import.meta.url));
const json = file => JSON.parse(read('./results/' + file + '.json'));
const corpus = json('current/corpus');
const earlier = 'nodenext';
const previous = json(earlier + '/corpus');
const progress = json('progress');
const credo = json('credo');
const agreements = r => r.stats.validMatch + r.stats.errorMatch;
for (const report of [corpus, previous]) {
  assert.equal(report.revision, revision);
  assert.equal(Object.values(report.stats).reduce((a,b) => a + b), report.tested);
  assert.equal(report.stats.failedRun + report.stats.failedReference, 0);
}
assert.equal(previous.mode, corpus.mode);
assert.equal(previous.eligible, corpus.eligible);
assert.equal(previous.binaries.tsc, corpus.binaries.tsc);
assert.equal(previous.tested, corpus.tested);
assert.equal(progress.tested, corpus.tested);
assert.equal(progress.revision, revision);
assert.deepEqual(progress.previous, previous.binaries);
assert.deepEqual(progress.current, corpus.binaries);
assert.deepEqual(credo.binaries, corpus.binaries);
assert.equal(progress.gained - progress.lost, agreements(corpus) - agreements(previous));
assert.equal(progress.lost, progress.regressions.length);

// Reconcile each category separately. A net improvement can conceal
// previously rejected invalid programs that now compile without errors.
function counts(report) {
  const { falseAccept, falseReject, differentDiagnostics } = report.stats;
  return { agreement: agreements(report), falseAccept, falseReject, differentDiagnostics };
}
const before = counts(previous);
const after = counts(corpus);
const incoming = {};
const outgoing = {};
for (const [transition, count] of Object.entries(progress.transitions)) {
  const [from, to, extra] = transition.split(' -> ');
  assert.ok(Object.hasOwn(before, from) && Object.hasOwn(after, to) && from !== to && extra === undefined);
  assert.ok(Number.isSafeInteger(count) && count > 0);
  incoming[to] = (incoming[to] ?? 0) + count;
  outgoing[from] = (outgoing[from] ?? 0) + count;
}
for (const [category, total] of Object.entries(before)) {
  const leaving = outgoing[category] ?? 0;
  assert.ok(leaving <= total);
  assert.equal(total - leaving + (incoming[category] ?? 0), after[category], category);
}
assert.equal(incoming.agreement ?? 0, progress.gained);
assert.equal(outgoing.agreement ?? 0, progress.lost);
assert.equal(incoming.falseAccept ?? 0, progress.newFalseAccepts.length);
for (const files of [progress.regressions, progress.newFalseAccepts]) {
  assert.equal(new Set(files).size, files.length);
}

const priorProject = json(earlier + '/credo');
assert.equal(credo.revision, revision);
assert.deepEqual(credo.manifest, priorProject.manifest);
assert.equal(credo.command, priorProject.command);
assert.deepEqual(credo.tsc, priorProject.tsc);
for (const result of [credo.typurs, credo.tsc]) {
  assert.equal(result.dependencies + result.project, result.total);
  assert.equal(Object.values(result.codes).reduce((a,b) => a + b, 0), result.total);
}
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
const rows = results.split('\n').filter(line => line.startsWith('| [') && line.includes('](results/current/'));
const linked = rows.map(row => row.match(/\]\(results\/current\/([^)]*\.json)\)/)[1]);
assert.ok(files.length > 0);
assert.deepEqual(linked.toSorted(), files.toSorted(), 'Timing reports must have exactly one table row each');

const enums = process.argv.includes('--upstream') ? enumSources() : null;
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
    assert.equal(r.sourceTree, enumTree);
    assert.equal(r.files[0], 'src/globals.d.ts');
    assert.equal(r.files.length, 36);
    assert.equal(new Set(r.files).size, r.files.length);
    assert.equal(r.checkedInvalidAssignments, 35);
    assert.equal(r.checkedInvalidAssignments * 2, r.outputs);
    assert.equal(r.verifiedMembers, 1090);
    for (const key of ['typurs', 'tsc']) assert.match(r.outputHashes[key], /^[0-9a-f]{64}$/);
    if (enums) {
      const fixture = new Map([['src/globals.d.ts', globals]]);
      for (const [source, bytes] of enums) fixture.set('src/' + source, bytes);
      assert.deepEqual(r.files, [...fixture.keys()]);
      assert.equal(r.inputSha256, hashInputs(r.files, file => fixture.get(file)));
    }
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
  const row = rows[linked.indexOf(file)];
  const [, , left, right, delta] = row.split('|').map(cell => cell.trim());
  assert.equal(left, typurs.medianMs.toFixed(2));
  assert.equal(right, tsc.medianMs.toFixed(2));
  const change = 100 * (typurs.medianMs / tsc.medianMs - 1);
  assert.equal(delta, (change >= 0 ? '+' : '−') + Math.abs(change).toFixed(1) + '%');
}
console.log('Verified corpus counts, input hashes, repeat consistency and ' + files.length + ' timing reports.');
