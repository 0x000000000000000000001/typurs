// Use two full reports from tools/corpus.mjs. Matching totals alone can
// conceal a new false acceptance or the loss of a previously correct error.
import assert from 'node:assert/strict';
import { readFileSync } from 'node:fs';

function load(path) {
  const report = JSON.parse(readFileSync(path, 'utf8'));
  const { stats, tested, mismatches } = report;
  assert.ok(Array.isArray(mismatches), 'Expected the full corpus report with per-file mismatches');
  assert.equal(stats.failedRun + stats.failedReference, 0, 'Resolve process failures before comparing');
  const files = new Map(mismatches.map(issue => [issue.name, issue]));
  assert.equal(files.size, mismatches.length, 'Duplicate file in report');
  assert.equal(files.size + stats.errorMatch + stats.validMatch, tested);
  for (const key of ['falseAccept', 'falseReject', 'differentDiagnostics']) {
    assert.equal(mismatches.filter(issue => issue.category === key).length, stats[key]);
  }
  return { ...report, files };
}

if (process.argv.length !== 4) throw new Error('Provide previous.json and current.json');
const [previous, current] = process.argv.slice(2).map(load);
for (const key of ['revision', 'mode', 'eligible', 'tested']) assert.equal(previous[key], current[key], key);
assert.equal(previous.binaries.tsc, current.binaries.tsc, 'TypeScript reference changed');
const transitions = {};
const regressions = [];
const newFalseAccepts = [];
for (const name of new Set([...previous.files.keys(), ...current.files.keys()])) {
  const a = previous.files.get(name);
  const b = current.files.get(name);
  if (a && b) assert.deepEqual(a.expected, b.expected, name);
  const before = a?.category ?? 'agreement';
  const after = b?.category ?? 'agreement';
  if (before === after) continue;
  const key = before + ' -> ' + after;
  transitions[key] = (transitions[key] ?? 0) + 1;
  if (!a) regressions.push(name);
  if (after === 'falseAccept') newFalseAccepts.push(name);
}
const gained = previous.files.size - current.files.size + regressions.length;
// Distinguish fixing a rejection from silently accepting invalid input.
// Keep the reference codes and positions for every remaining false accept.
const missedErrors = {};
for (const name of [...current.files.keys()].sort()) {
  const { category, expected, actual } = current.files.get(name);
  if (category !== 'falseAccept') continue;
  assert.deepEqual(actual, { status: 0, diagnostics: [] }, name);
  assert.ok(expected.status !== 0 && expected.diagnostics.length, name);
  missedErrors[name] = expected.diagnostics;
}
console.log(JSON.stringify({
  revision: current.revision, tested: current.tested, previous: previous.binaries,
  current: current.binaries, gained, lost: regressions.length, transitions,
  regressions: regressions.sort(), newFalseAccepts: newFalseAccepts.sort(), missedErrors,
}, null, 2));
