// Use two full reports from tools/corpus.mjs. Matching totals alone can
// conceal a new false acceptance or the loss of a previously correct error.
import assert from 'node:assert/strict';
import { readFileSync } from 'node:fs';
import { isDeepStrictEqual } from 'node:util';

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
for (const key of ['revision', 'mode', 'eligible', 'tested', 'inputs', 'units']) assert.equal(previous[key], current[key], key);
assert.equal(previous.binaries.tsc, current.binaries.tsc, 'TypeScript reference changed');
// Count occurrences within each input. A diagnostic can disappear even
// when both versions still reject a file with different diagnostics.
function frequencies(messages) {
  const counts = new Map();
  for (const message of messages) counts.set(message, (counts.get(message) ?? 0) + 1);
  return counts;
}
function totals() {
  return { previous: 0, current: 0, added: 0, removed: 0 };
}
function record(counts, before, after) {
  counts.previous += before;
  counts.current += after;
  counts.added += Math.max(0, after - before);
  counts.removed += Math.max(0, before - after);
}
// Classify files only when both compilers reject the input. Matching
// code counts with different sites is distinct from a missing error.
function codes(messages) {
  return messages.map(message => message.slice(message.lastIndexOf(' ') + 1)).sort();
}
const rejectedDifferences = { missingOnly: 0, extraOnly: 0, locationsOnly: 0, mixed: 0 };
const diagnostics = { missing: totals(), extra: totals(), newlyMissing: [] };
const transitions = {};
const improvements = [];
const regressions = [];
const newFalseAccepts = [];
for (const name of new Set([...previous.files.keys(), ...current.files.keys()])) {
  const a = previous.files.get(name);
  const b = current.files.get(name);
  if (a && b) assert.deepEqual(a.expected, b.expected, name);
  // Exact matches have no row in the report. An absent row therefore
  // has precisely the diagnostics expected from the other report.
  const expected = frequencies((a ?? b).expected.diagnostics);
  const old = a ? frequencies(a.actual.diagnostics) : expected;
  const next = b ? frequencies(b.actual.diagnostics) : expected;
  let missing = false, extra = false;
  for (const message of new Set([...old.keys(), ...next.keys(), ...expected.keys()])) {
    const wanted = expected.get(message) ?? 0;
    const left = (old.get(message) ?? 0) - wanted;
    const right = (next.get(message) ?? 0) - wanted;
    const missingBefore = Math.max(0, -left), missingNow = Math.max(0, -right);
    missing ||= right < 0;
    extra ||= right > 0;
    record(diagnostics.extra, Math.max(0, left), Math.max(0, right));
    record(diagnostics.missing, missingBefore, missingNow);
    if (missingNow > missingBefore) {
      diagnostics.newlyMissing.push({ name, message, count: missingNow - missingBefore });
    }
  }
  if (b?.category === 'differentDiagnostics') {
    const { expected, actual } = b;
    if (expected.status !== actual.status) rejectedDifferences.mixed++;
    else if (missing && !extra) rejectedDifferences.missingOnly++;
    else if (extra && !missing) rejectedDifferences.extraOnly++;
    else if (missing && isDeepStrictEqual(codes(expected.diagnostics), codes(actual.diagnostics))) {
      rejectedDifferences.locationsOnly++;
    } else rejectedDifferences.mixed++;
  }
  const before = a?.category ?? 'agreement';
  const after = b?.category ?? 'agreement';
  if (before === after) continue;
  const key = before + ' -> ' + after;
  transitions[key] = (transitions[key] ?? 0) + 1;
  if (!b) improvements.push(name);
  if (!a) regressions.push(name);
  if (after === 'falseAccept') newFalseAccepts.push(name);
}
const gained = improvements.length;
assert.equal(gained - regressions.length, previous.files.size - current.files.size);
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
// A file that no longer reaches emission is not an output fix. Keep new
// and lost coverage separate from changes on the shared positive inputs.
function emitIssues(report) {
  const { counts, issues } = report.emission;
  const index = new Map(issues.map(issue => [issue.name, issue.category]));
  assert.equal(issues.length, index.size);
  assert.equal(index.size + counts.identical + counts.normalized, report.stats.validMatch);
  for (const name of index.keys()) assert.ok(!report.files.has(name), name);
  return index;
}
let emission;
if (previous.emission && current.emission) {
  assert.equal(previous.emission.node, current.emission.node, 'JavaScript parser changed');
  const before = emitIssues(previous);
  const after = emitIssues(current);
  const fixed = [], regressions = [], newDifferences = [], noLongerEmitted = [], changed = [];
  for (const name of [...new Set([...before.keys(), ...after.keys()])].sort()) {
    if (previous.files.has(name)) newDifferences.push(name);
    else if (current.files.has(name)) noLongerEmitted.push(name);
    else if (!before.has(name)) regressions.push(name);
    else if (!after.has(name)) fixed.push(name);
    else if (before.get(name) !== after.get(name)) changed.push(name);
  }
  emission = { fixed, regressions, newDifferences, noLongerEmitted, changed };
}
console.log(JSON.stringify({
  revision: current.revision, tested: current.tested, previous: previous.binaries,
  current: current.binaries, gained, lost: regressions.length, transitions,
  improvements: improvements.sort(), regressions: regressions.sort(), newFalseAccepts: newFalseAccepts.sort(),
  missedErrors, diagnostics, rejectedDifferences, emission,
}, null, 2));
