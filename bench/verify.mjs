// Audit a published run without requiring either compiler. --local also
// verifies that the local executables are the ones used for the reports.
import assert from 'node:assert/strict';
import { isDeepStrictEqual } from 'node:util';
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
const earlier = 'ambient';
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

assert.equal(Object.keys(progress.missedErrors).length, after.falseAccept);
for (const name of progress.newFalseAccepts) assert.ok(Object.hasOwn(progress.missedErrors, name));
for (const messages of Object.values(progress.missedErrors)) {
  assert.ok(messages.length > 0);
  for (const message of messages) assert.match(message, /^case[.]ts\(\d+,\d+\) TS\d+$/);
}

const priorProject = json(earlier + '/credo');
assert.equal(credo.revision, revision);
assert.deepEqual(credo.manifest, priorProject.manifest);
assert.equal(credo.command, priorProject.command);
assert.deepEqual(credo.tsc, priorProject.tsc);
for (const report of [priorProject, credo]) {
  const { diagnostics } = report;
  for (const name of ['tsc', 'typurs']) {
    const result = report[name];
    const messages = diagnostics[name];
    const codes = {};
    let dependencies = 0;
    for (const message of messages) {
      const match = /^(.+)\(([1-9]\d*),([1-9]\d*)\) (TS\d+)$/.exec(message);
      assert.ok(match, message);
      assert.ok(!match[1].startsWith('/'), message);
      if (match[1].startsWith('node_modules/')) ++dependencies;
      codes[match[4]] = (codes[match[4]] ?? 0) + 1;
    }
    assert.deepEqual(codes, result.codes);
    assert.equal(result.dependencies, dependencies);
    assert.equal(result.project, messages.length - dependencies);
    assert.equal(result.total, messages.length);
    assert.deepEqual(messages, messages.toSorted());
  }
  assert.equal(report.matches, report.typurs.status === report.tsc.status &&
    isDeepStrictEqual(diagnostics.typurs, diagnostics.tsc));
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

const emitted = json('credo-emit');
assert.equal(emitted.revision, revision);
assert.deepEqual(emitted.binaries, corpus.binaries);
assert.deepEqual(emitted.sources, credo.manifest.inputs);
assert.deepEqual(Object.keys(emitted.files).sort(),
  Object.keys(emitted.sources).filter(f => f.endsWith('.ts')).map(f => f.replace(/\.ts$/, '.js')).sort());
assert.equal(emitted.exports, Object.values(emitted.files).reduce((n, file) => {
  assert.ok(Array.isArray(file.imports));
  assert.equal(new Set(file.exports).size, file.exports.length);
  return n + file.exports.length;
}, 0));
assert.equal(emitted.exports, 41);
for (const key of ['typurs', 'tsc']) assert.match(emitted.outputHashes[key], /^[0-9a-f]{64}$/);

const typeProbe = json('credo-types');
assert.equal(typeProbe.revision, revision);
assert.deepEqual(typeProbe.binaries, corpus.binaries);
assert.equal(typeProbe.lock, credo.manifest.inputs['package-lock.json']);
const fixture = read('../test/integration/credo.mts');
assert.equal(typeProbe.source, sha256(fixture));
assert.deepEqual(typeProbe.diagnostics.typurs, typeProbe.diagnostics.tsc);
const controls = fixture.toString().split('\n').flatMap((line, i) => {
  const match = /\/\/ (TS\d+)$/.exec(line);
  return match ? [`credo.mts(${i + 1}) ${match[1]}`] : [];
}).sort();
assert.equal(controls.length, 6);
assert.deepEqual(typeProbe.diagnostics.tsc.map(d => d.replace(/,\d+\)/, ')')).sort(), controls);
const projectReports = ['credo-check', 'credo-check-repeat'];
const webReports = ['credo-web', 'credo-web-repeat'];
const names = readdirSync(new URL('./results/current/', import.meta.url))
  .filter(f => f.endsWith('.json') && f !== 'corpus.json')
  .map(f => 'current/' + f.slice(0, -5)).concat(webReports, projectReports);
const results = read('./RESULTS.md').toString();
assert.ok(results.includes('Build `' + corpus.binaries.typurs.slice(0, 8) + '`'));
const countsInTable = results.split('\n').filter(line => /^\| (Both |Typurs accepted |Typurs rejected |Failed runs )/.test(line));
const initial = json('corpus');
for (const [column, report] of [initial, previous, corpus].entries()) {
  const { validMatch, errorMatch, falseAccept, falseReject, differentDiagnostics, failedRun, failedReference } = report.stats;
  assert.deepEqual(countsInTable.map(row => row.split('|')[column + 2].trim()),
    [validMatch, errorMatch, falseAccept, falseReject, differentDiagnostics, failedRun + failedReference]
      .map(count => count.toLocaleString('en-US')), 'Compatibility table disagrees with the corpus reports');
}
const rows = results.split('\n').filter(line => /^\| \[.*?\]\(results\/(?:current\/|credo-web|credo-check)/.test(line));
const memory = json('credo-memory');
const web = json('credo-web');
const oldWeb = json(earlier + '/credo-web');
assert.equal(memory.previous, previous.binaries.typurs);
assert.deepEqual(oldWeb.binaries, previous.binaries);
for (const key of ['files','flags','outputs','sources','dependencyFiles','dependencySha256','outputHashes']) {
  assert.deepEqual(memory[key], web[key]);
  assert.deepEqual(oldWeb[key], web[key]);
}
assert.deepEqual(memory.binaries, corpus.binaries);
assert.deepEqual(memory.host, web.host);
assert.equal(memory.revision, revision);
assert.equal(memory.tool, '/usr/bin/time -l');
for (const [key,label] of [['previous','Previous typurs'],['typurs','Current typurs'],['tsc','TypeScript 7']]) {
  const values = memory.peakResidentBytes[key];
  assert.equal(values.length, 6);
  assert.ok(values.every(x => Number.isSafeInteger(x) && x > 0));
  const ordered = values.toSorted((a, b) => a - b);
  const mib = ((ordered[2] + ordered[3]) / (2 * 1048576)).toFixed(1);
  assert.ok(results.includes(`| ${label} | ${mib} |`));
}

const linked = rows.map(row => row.match(/\]\(results\/([^)]*)\.json\)/)[1]);
assert.deepEqual(linked.toSorted(), names.toSorted(), 'Timing reports must have exactly one table row each');

const enums = process.argv.includes('--upstream') ? enumSources() : null;
for (const name of names) {
  const r = json(name);
  assert.equal(r.revision, revision);
  assert.deepEqual(r.binaries, corpus.binaries);
  assert.equal(r.rounds, projectReports.includes(name) ? 5 : 10);
  assert.equal(r.warmupRounds, 1);
  if (projectReports.includes(name)) {
    assert.ok(credo.matches && credo.typurs.status === 0 && credo.manifest.clean);
    assert.deepEqual(r.sources, credo.manifest.inputs);
    assert.equal(r.command, credo.command);
    assert.ok(r.dependencyFiles > 0);
    assert.match(r.dependencySha256, /^[0-9a-f]{64}$/);
  } else if (webReports.includes(name)) {
    assert.deepEqual(r.files, ['examples/web/src/Web/Qr.ts', 'examples/web/src/Web/Http.ts']);
    assert.deepEqual(r.outputs, ['Http.d.ts', 'Http.js', 'Qr.d.ts', 'Qr.js']);
    for (const file of [...r.files, 'package.json', 'package-lock.json']) {
      assert.equal(r.sources[file], credo.manifest.inputs[file]);
      assert.match(r.sources[file], /^[0-9a-f]{64}$/);
    }
    assert.ok(r.dependencyFiles > 0);
    assert.match(r.dependencySha256, /^[0-9a-f]{64}$/);
    assert.ok(r.flags.includes('--declaration') && !r.flags.includes('--noLib'));
    for (const key of ['typurs', 'tsc']) assert.match(r.outputHashes[key], /^[0-9a-f]{64}$/);
  } else if (r.minimal) {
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
    const first = json(name.slice(0, -7));
    if (webReports.includes(name) || projectReports.includes(name)) {
      for (const key of ['sources', 'dependencyFiles', 'dependencySha256', 'flags', 'host', 'parallelism']) {
        assert.deepEqual(r[key], first[key]);
      }
    }
    assert.deepEqual(r.outputHashes, first.outputHashes);
    assert.equal(r.inputSha256, first.inputSha256);
    for (const mode of ['minimal', 'defaultLib']) {
      assert.deepEqual(r[mode]?.outputs, first[mode]?.outputs);
      assert.equal(r[mode]?.sha256, first[mode]?.sha256);
    }
  }
  const { typurs, tsc } = r.minimal ?? r;
  const row = rows[linked.indexOf(name)];
  const [, , left, right, delta] = row.split('|').map(cell => cell.trim());
  assert.equal(left, typurs.medianMs.toFixed(2));
  assert.equal(right, tsc.medianMs.toFixed(2));
  const change = 100 * (typurs.medianMs / tsc.medianMs - 1);
  assert.equal(delta, (change >= 0 ? '+' : '−') + Math.abs(change).toFixed(1) + '%');
}
console.log('Verified corpus counts, input hashes, repeat consistency and ' + names.length + ' timing reports.');
