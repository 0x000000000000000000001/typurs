// Audit a published run without requiring either compiler. --local also
// verifies that the local executables are the ones used for the reports.
import assert from 'node:assert/strict';
import { isDeepStrictEqual } from 'node:util';
import { readFileSync, readdirSync } from 'node:fs';
import { basename, join } from 'node:path';
import { options, packages, root, runtime } from './npm-workloads.mjs';
import { hashFiles, hashInputs, sha256 } from './hash.mjs';
import {
  inheritanceArgs, inheritanceCases, inheritanceControl, inheritanceSources,
  objectCases, objectControl, objectSources,
} from './inheritance.mjs';
import { intersectionCases, intersectionControl, intersectionSources } from './intersections.mjs';
import { importArgs, importCases, importSources, importControl, exportCases, exportControl, exportSources } from './imports.mjs';
import { namespaceArgs, namespaceCases, namespaceSources, namespaceControl } from './namespaces.mjs';
import { applyChanges } from './declaration-changes.mjs';
import { followUps, repeat } from './follow-ups.mjs';
import { summary } from './stats.mjs';
import { recursiveSource, recursiveArgs, recursiveCases, recursiveFile } from './recursive.mjs';
import { globals, workload, chainFiles, filteredFile, indexedFile, mappedFile } from './workload.mjs';
import { projectOutcomes } from '../tools/corpus-project-emit.mjs';
import { outcomes } from '../tools/corpus-emit.mjs';
import { projectFiles } from '../tools/project.mjs';
import { enumSources, enumTree } from '../tools/enum-sources.mjs';
import { revision, verifyCheckout } from '../tools/reference.mjs';
import { projectCases } from '../tools/corpus-projects.mjs';
import { cases, standaloneFiles } from '../tools/corpus-inputs.mjs';

const read = file => readFileSync(new URL(file, import.meta.url));
const json = file => JSON.parse(read('./results/' + file + '.json'));
const corpus = json('current/corpus');
const update = json('variadics/corpus');
const updateText = read('./PROGRESS.md').toString();
const earlier = 'generics';
const previous = json(earlier + '/corpus');
const progress = json('progress');
const credo = json('credo');
const agreements = r => r.stats.validMatch + r.stats.errorMatch;
const projects = json('projects-current');
const priorProjects = json('projects-initial');
const projectProgress = json('project-progress');
assert.deepEqual(credo.binaries, corpus.binaries);
assert.deepEqual(projects.binaries, corpus.binaries);
assert.equal(projects.tested, projects.eligible);
assert.equal(projects.units, priorProjects.units);
assert.ok(projects.units >= projects.tested * 2);
assert.match(projects.inputs, /^[a-f0-9]{64}$/);
assert.equal(projects.inputs, priorProjects.inputs);
verifyChanges(previous, corpus, progress, /^case[.]ts\(\d+,\d+\) TS\d+$/);
const priorCorpus = json('prior-corpus');
const recent = json('recent-progress');
verifyChanges(priorCorpus, corpus, recent, /^case[.]ts\(\d+,\d+\) TS\d+$/);
for (const kind of ['missing', 'extra']) {
  assert.equal(recent.diagnostics[kind].current, progress.diagnostics[kind].current);
}
verifyChanges(priorProjects, projects, projectProgress, /^[\w@./-]+[.]ts\(\d+,\d+\) (?:message )?TS\d+$/);

function verifyChanges(previous, corpus, progress, diagnostic) {
  for (const report of [corpus, previous]) {
    assert.equal(report.revision, revision);
    assert.ok(Object.values(report.stats).every(n => Number.isSafeInteger(n) && n >= 0));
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

  const gaps = progress.rejectedDifferences;
  assert.deepEqual(Object.keys(gaps).sort(), ['extraOnly', 'locationsOnly', 'missingOnly', 'mixed']);
  assert.ok(Object.values(gaps).every(n => Number.isSafeInteger(n) && n >= 0));
  assert.equal(Object.values(gaps).reduce((a, b) => a + b), after.differentDiagnostics);
  const { missing, extra, newlyMissing } = progress.diagnostics;
  assert.ok(missing.current >= gaps.missingOnly + gaps.locationsOnly);
  assert.ok(extra.current >= gaps.extraOnly + gaps.locationsOnly);
  for (const counts of [missing, extra]) {
    const { previous, current, added, removed } = counts;
    assert.ok([previous, current, added, removed].every(n => Number.isSafeInteger(n) && n >= 0));
    assert.equal(previous + added - removed, current);
    assert.ok(removed <= previous && added <= current);
  }
  assert.ok(missing.previous >= before.falseAccept && missing.current >= after.falseAccept);
  assert.ok(extra.previous >= before.falseReject && extra.current >= after.falseReject);
  const keys = new Set();
  let total = 0;
  for (const { name, message, count } of newlyMissing) {
    assert.ok(typeof name === 'string' && name.length > 0);
    assert.match(message, diagnostic);
    assert.ok(Number.isSafeInteger(count) && count > 0);
    keys.add(JSON.stringify([name, message]));
    total += count;
  }
  assert.equal(keys.size, newlyMissing.length);
  assert.equal(total, missing.added);

  assert.equal(Object.keys(progress.missedErrors).length, after.falseAccept);
  for (const name of progress.newFalseAccepts) assert.ok(Object.hasOwn(progress.missedErrors, name));
  for (const messages of Object.values(progress.missedErrors)) {
    assert.ok(messages.length > 0);
    for (const message of messages) assert.match(message, diagnostic);
  }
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
  assert.equal(sha256(read('../bin/typurs-' + corpus.binaries.typurs.slice(0, 8))), corpus.binaries.typurs);
  assert.equal(sha256(read('../bin/typurs')), update.binaries.typurs);
  assert.equal(sha256(read('../tools/.cache/tsc')), corpus.binaries.tsc);
}

function checkInputs(s, report, minimal) {
  const { size, modules, shape } = report;
  const projection = {
    'mapped properties': mappedFile,
    'filtered properties': filteredFile,
    'indexed payloads': indexedFile,
  }[shape];
  let input;
  if (modules) {
    const make = shape === 'dependency chain' ? chainFiles : projectFiles;
    const project = make(modules, size, minimal, false);
    if (s.outputs) project['package.json'] = '{"type":"module"}';
    input = JSON.stringify(project);
  } else if (projection) {
    input = projection(size, minimal);
    assert.equal(s.negativeDiagnostic, `fields.ts(${input.trimEnd().split('\n').length},7) TS2322`);
  } else input = workload(size, minimal, false);
  assert.equal(sha256(input), s.sha256);
  if (!projection) assert.match(s.negativeDiagnostic, / TS2345$/);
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
function tableRows(prefix, document = results) {
  const tables = document.split('\n\n').filter(t => t.startsWith(prefix));
  assert.equal(tables.length, 1, 'Expected one results table starting with ' + prefix);
  return tables[0].trim().split('\n').slice(2);
}
assert.deepEqual(progress.rejectedDifferences, recent.rejectedDifferences);
const gaps = progress.rejectedDifferences;
assert.deepEqual(tableRows('| Difference on rejected inputs |'), [
  `| Only missing diagnostics | ${gaps.missingOnly} |`,
  `| Only extra diagnostics | ${gaps.extraOnly} |`,
  `| Same codes at different locations | ${gaps.locationsOnly} |`,
  `| Other differences | ${gaps.mixed} |`,
]);
assert.equal(recent.lost, 0);
assert.equal(recent.diagnostics.missing.added, 0);
assert.equal(recent.diagnostics.extra.added, 0);
const accepted = recent.transitions['falseReject -> agreement'] ?? 0;
const corrected = recent.transitions['differentDiagnostics -> agreement'] ?? 0;
assert.equal(accepted + corrected, recent.gained);
assert.deepEqual(tableRows('| Changes since the preceding build |'), [
  `| Valid programs now accepted | ${accepted} |`,
  `| Invalid programs with newly matching diagnostics | ${corrected} |`,
  `| Total new matches | ${recent.gained} |`,
  `| Matches lost | ${recent.lost} |`,
]);
assert.ok(results.includes('](results/prior-corpus.json) `' + priorCorpus.binaries.typurs.slice(0, 8) + '`'));
assert.ok(results.includes('](results/recent-progress.json)'));
const widths = json('imports');
assert.equal(widths.revision, revision);
assert.deepEqual(widths.binaries, { ...corpus.binaries, before: priorCorpus.binaries.typurs });
assert.deepEqual(widths.args, importArgs);
assert.equal(widths.rounds, 6);
assert.equal(widths.warmupRounds, 1);
assert.deepEqual(widths.runs.map(({ width, modules }) => ({ width, modules })), importCases);
function importTimingRow(cells, series) {
  assert.equal(series.length, 2);
  for (const tool of ['before', 'typurs', 'tsc']) {
    for (const sample of series) {
      const row = sample[tool];
      assert.equal(row.samplesMs.length, widths.rounds);
      assert.ok(row.samplesMs.every(n => Number.isFinite(n) && n > 0));
      assert.deepEqual(row, summary(row.samplesMs));
      cells.push(row.medianMs.toFixed(2));
    }
  }
  return '| ' + cells.join(' | ') + ' |';
}
const widthRows = widths.runs.map(({ width, modules, input, diagnostics, series }) => {
  const sources = importSources(width, modules);
  assert.equal(Object.keys(sources).length, modules + 2);
  assert.equal(input, hashInputs(Object.keys(sources), name => sources[name]));
  assert.deepEqual(diagnostics, importControl(width).diagnostics);
  return importTimingRow([width, modules], series);
});
assert.deepEqual(tableRows('| Imports | Dependencies |'), widthRows);
assert.ok(results.includes('](results/imports.json)'));

function checkFields(report, binaries, mode = 'inheritance') {
  const objects = mode === 'object';
  const intersections = mode === 'intersections';
  for (const key of ['revision', 'cpu', 'rounds', 'warmupRounds']) {
    assert.deepEqual(report[key], widths[key]);
  }
  assert.deepEqual(report.binaries, binaries);
  assert.deepEqual(report.args, inheritanceArgs);
  assert.equal(report.mode ?? 'inheritance', mode);
  if (objects) assert.deepEqual(report.runs.map(({ width, order }) => ({ width, order })), objectCases);
  else if (intersections) assert.deepEqual(report.runs.map(({ width, keys }) => ({ width, keys })), intersectionCases);
  else assert.deepEqual(report.runs.map(run => run.width), inheritanceCases);

  const [generate, negative] = intersections ? [intersectionSources, intersectionControl]
    : objects ? [objectSources, objectControl] : [inheritanceSources, inheritanceControl];
  return report.runs.map(({ width, order, keys, input, controlInput, diagnostics, series }) => {
    const dimension = intersections ? keys : order;
    const sources = generate(width, dimension);
    const control = negative(width, dimension);
    const fingerprint = () => hashInputs(Object.keys(sources), name => sources[name]);
    assert.equal(input, fingerprint());
    sources['read.ts'] = objects ? control.text : sources['read.ts'] + control.text;
    assert.equal(controlInput, fingerprint());
    assert.deepEqual(diagnostics, control.diagnostics);
    for (const [i, trial] of series.entries()) {
      const tools = i === 0 ? ['tsc', 'typurs', 'before'] : ['before', 'typurs', 'tsc'];
      const expected = Array.from({ length: report.rounds }, (_, n) =>
        tools.slice(n % 3).concat(tools.slice(0, n % 3)));
      assert.deepEqual(trial.order, expected);
    }
    return importTimingRow(dimension ? [width, dimension] : [width], series);
  });
}
checkFields(json('object-index'), json('credo-440571e9-993db9e2').binaries, 'object');
const intersectionRows = checkFields(json('intersections'), widths.binaries, 'intersections');
assert.deepEqual(tableRows('| Extra fields | Names | Prior A | Prior B | typurs A | typurs B | TS7 A | TS7 B |'), intersectionRows);
assert.ok(results.includes('](results/intersections.json)'));
const indexedBuild = json('credo-intersections').binaries;
assert.notEqual(indexedBuild.typurs, widths.binaries.typurs);
const indexedRows = checkFields(json('intersections-index'), indexedBuild, 'intersections');
assert.deepEqual(tableRows('| Extra fields | Names | Baseline A | Baseline B | Indexed A | Indexed B | TS7 A | TS7 B |'), indexedRows);
assert.ok(results.includes('](results/intersections-index.json)'));

const objectRows = checkFields(json('object'), widths.binaries, 'object');
assert.deepEqual(tableRows('| Properties | Order | Prior A | Prior B | typurs A | typurs B | TS7 A | TS7 B |'), objectRows);
assert.ok(results.includes('](results/object.json)'));

const inheritanceRows = checkFields(json('inheritance'), widths.binaries);
const predicate = json('inheritance-predicate');
assert.match(predicate.binaries.typurs, /^[a-f0-9]{64}$/);
assert.notEqual(predicate.binaries.typurs, widths.binaries.typurs);
assert.notEqual(predicate.binaries.typurs, widths.binaries.before);
const firstSet = json('credo-8600750e-3f9be236').binaries;
checkFields(json('inheritance-set'), firstSet);
assert.ok(results.includes('](results/inheritance-set.json)'));
checkFields(predicate, { ...firstSet, typurs: predicate.binaries.typurs });
assert.ok(results.includes('](results/inheritance-predicate.json) `' + predicate.binaries.typurs.slice(0, 8) + '`'));
assert.deepEqual(tableRows('| Fields per declaration | Prior A | Prior B | typurs A | typurs B | TS7 A | TS7 B |'), inheritanceRows);
assert.ok(results.includes('](results/inheritance.json)'));

const lookupReport = json('exports');
assert.equal(lookupReport.mode, 'exports');
for (const key of ['revision', 'binaries', 'args', 'cpu', 'rounds', 'warmupRounds']) {
  assert.deepEqual(lookupReport[key], widths[key]);
}
assert.deepEqual(lookupReport.runs.map(({ width, uses }) => ({ width, uses })), exportCases);
const lookupRows = lookupReport.runs.map(({ width, uses, input, controlInput, diagnostics, series }) => {
  const sources = exportSources(width, uses);
  const control = exportControl(uses);
  const files = ['globals.ts', 'producer.mts', 'main.mts'];
  assert.deepEqual(Object.keys(sources), files);
  assert.equal(input, hashInputs(files, name => sources[name]));
  assert.equal(controlInput, hashInputs(files,
    name => sources[name] + (name === 'main.mts' ? control.text : '')));
  assert.deepEqual(diagnostics, control.diagnostics);
  return importTimingRow([width, uses], series);
});
assert.deepEqual(tableRows('| Exports | Imports |'), lookupRows);
assert.ok(results.includes('](results/exports.json)'));

function namespaceRows(file, binaries) {
  const report = json(file);
  assert.equal(report.mode, 'namespaces');
  for (const key of ['revision', 'cpu', 'rounds', 'warmupRounds']) {
    assert.deepEqual(report[key], widths[key]);
  }
  assert.deepEqual(report.binaries, binaries);
  assert.deepEqual(report.args, namespaceArgs);
  assert.ok(results.includes('](results/' + file + '.json)'));
  assert.deepEqual(report.runs.map(({ width, users, uses }) => ({ width, users, uses })), namespaceCases);
  return report.runs.map(({ width, users, uses, input, controlInput, diagnostics, series }) => {
    const sources = namespaceSources(width, users, uses);
    const control = namespaceControl(users, uses);
    const files = Object.keys(sources);
    assert.equal(files.length, users + 3);
    assert.equal(input, hashInputs(files, name => sources[name]));
    assert.equal(controlInput, hashInputs(files,
      name => sources[name] + (name === 'main.mts' ? control.text : '')));
    assert.deepEqual(diagnostics, control.diagnostics);
    return importTimingRow([width, users, uses], series);
  });
}
assert.deepEqual(tableRows('| Members | Clients | Uses per client |'), namespaceRows('namespaces', widths.binaries));
assert.deepEqual(tableRows('| Deferred lookup | Clients | Uses per client |'),
  namespaceRows('namespaces-deferred', json('credo-deferred').binaries));
assert.deepEqual(tableRows('| Original lookup | Clients | Uses per client |'),
  namespaceRows('namespaces-a6e9c408', json('credo-3fe4139a-a6e9c408').binaries));

const countsInTable = tableRows('| Outcome |');
function verifyEmission(report, categories, heading) {
  const { counts, issues, node } = report.emission;
  assert.match(node, /^v[0-9]+\./);
  assert.deepEqual(Object.keys(counts).sort(), Object.keys(categories).sort());
  assert.equal(Object.values(counts).reduce((a, b) => a + b, 0), report.stats.validMatch);
  assert.equal(new Set(issues.map(issue => issue.name)).size, issues.length);
  assert.equal(issues.length + counts.identical + counts.normalized, report.stats.validMatch);
  for (const issue of issues) assert.match(issue.name, /^(compiler|conformance)\/.+\.ts$/);
  for (const [category, count] of Object.entries(counts)) {
    assert.ok(Number.isSafeInteger(count) && count >= 0);
    if (!['identical', 'normalized'].includes(category)) {
      assert.equal(issues.filter(issue => issue.category === category).length, count);
    }
  }
  assert.deepEqual(tableRows(heading).map(row => row.split('|').slice(1, 3).map(v => v.trim())),
    Object.keys(categories).map(key => ['`' + key + '`', counts[key].toLocaleString('en-US')]));
}
verifyEmission(corpus, outcomes(), '| Result | Files |');
verifyEmission(projects, projectOutcomes(), '| Result | Projects |');
for (const issue of corpus.emission.issues) {
  if (issue.category === 'unparsedReference') {
    assert.ok(['normalized', 'identical'].includes(issue.textComparison), issue.name);
    assert.ok(issue.reason);
  }
}
for (const issue of projects.emission.issues) {
  if (issue.category === 'unparsedReference') {
    assert.equal(issue.textComparison, 'normalized', issue.name);
    assert.ok(issue.file && issue.reason);
  }
}
const { issues, node } = corpus.emission;
assert.equal(projects.emission.node, node);
// Keep the emission comparison independent of changes in coverage.
assert.equal(previous.emission.node, node);
const oldIssues = new Map(previous.emission.issues.map(i => [i.name, i.category]));
const newIssues = new Map(issues.map(i => [i.name, i.category]));
const delta = progress.emission;
const addedIssues = [...delta.regressions, ...delta.newDifferences];
const removedIssues = [...delta.fixed, ...delta.noLongerEmitted];
assert.deepEqual(addedIssues.sort(), [...newIssues.keys()].filter(k => !oldIssues.has(k)).sort());
assert.deepEqual(removedIssues.sort(), [...oldIssues.keys()].filter(k => !newIssues.has(k)).sort());
assert.deepEqual(delta.changed, [...oldIssues.keys()].filter(k => newIssues.has(k) &&
  oldIssues.get(k) !== newIssues.get(k)).sort());
assert.ok(delta.noLongerEmitted.every(k => progress.regressions.includes(k)));
assert.ok(delta.newDifferences.length <= (progress.transitions['falseReject -> agreement'] ?? 0));

const initial = json('corpus');
for (const [column, report] of [initial, previous, corpus].entries()) {
  const { validMatch, errorMatch, falseAccept, falseReject, differentDiagnostics, failedRun, failedReference } = report.stats;
  assert.deepEqual(countsInTable.map(row => row.split('|')[column + 2].trim()),
    [validMatch, errorMatch, falseAccept, falseReject, differentDiagnostics, failedRun + failedReference]
      .map(count => count.toLocaleString('en-US')), 'Compatibility table disagrees with the corpus reports');
}
const projectRows = tableRows('| Multi-file outcome | Before | Current |');
for (const [i, report] of [priorProjects, projects].entries()) {
  const { validMatch, errorMatch, falseAccept, falseReject, differentDiagnostics } = report.stats;
  assert.deepEqual(projectRows.map(row => Number(row.split('|')[i + 2])),
    [validMatch, errorMatch, falseAccept, falseReject, differentDiagnostics]);
}
const declarations = json('declarations');
const explicit = json('explicit-declarations');
assert.equal(declarations.explicitDeclaration, undefined);
assert.equal(explicit.explicitDeclaration, true);
function checkStandalone(report, outcomeHeader, valueHeader) {
  assert.deepEqual(report.binaries, corpus.binaries);
  assert.equal(report.revision, revision);
  assert.equal(report.eligible, report.tested);
  assert.ok(report.tested > 0 && report.tested <= corpus.tested);
  const declarationKeys = ['bothRejected', 'referenceRejected', 'typursRejected', 'invalidReference',
    'invalidDeclaration', 'markerOnly', 'identical', 'normalized', 'emptyExport', 'different', 'failedRun'];
  const dc = report.counts;
  assert.deepEqual(Object.keys(dc).sort(), declarationKeys.toSorted());
  assert.ok(Object.values(dc).every(n => Number.isSafeInteger(n) && n >= 0));
  assert.equal(Object.values(dc).reduce((a,b) => a + b, 0), report.tested);
  assert.equal(dc.failedRun, 0);
  const declNames = new Set(report.issues.map(i => i.name));
  assert.equal(declNames.size, report.issues.length);
  assert.equal(declNames.size, report.tested - dc.bothRejected - dc.markerOnly - dc.identical - dc.normalized);
  const declRows = tableRows(outcomeHeader).map(row => Number(row.split('|')[2]));
  assert.deepEqual(declRows, declarationKeys.map(key => dc[key]));
  for (const key of declarationKeys.filter(k => !['bothRejected', 'markerOnly', 'identical', 'normalized'].includes(k))) {
    assert.equal(report.issues.filter(i => i.category === key).length, dc[key]);
  }
  const passing = dc.markerOnly + dc.identical + dc.normalized + dc.emptyExport + dc.different;
  if (report === declarations) assert.ok(results.includes('**' + passing + ' of ' +
    (passing + dc.invalidReference + dc.invalidDeclaration) + ' files**'));
  checkValues(report, passing - dc.markerOnly);
  // Reconstruct the exact input set from the declaration outcomes.
  const groups = report.grouped;
  assert.deepEqual(Object.keys(groups).sort(), ['bothRejected', 'identical', 'markerOnly', 'normalized']);
  for (const [key, files] of Object.entries(groups)) {
    assert.ok(Array.isArray(files));
    assert.equal(files.length, dc[key]);
  }
  const inputs = new Set([...declNames, ...Object.values(groups).flat()]);
  assert.equal(inputs.size, report.tested);
  const comparable = [...groups.identical, ...groups.normalized,
    ...report.issues.filter(i => ['emptyExport', 'different'].includes(i.category)).map(i => i.name)];
  assert.deepEqual(report.values.map(v => v.name).sort(), comparable.sort());
  const standaloneValueRows = tableRows(valueHeader);
  const standaloneValueLabels = [
    ['compatible', 'Assignable in both directions'],
    ['different', 'Incompatible exported values'],
    ['inconclusive', 'Inconclusive control'],
    ['noValues', 'No value exports to compare'],
  ];
  assert.deepEqual(standaloneValueRows, standaloneValueLabels.map(([outcome, label]) => {
    const count = report.values.filter(v => v.outcome === outcome).length;
    return `| ${label} | ${count} |`;
  }));
  return inputs;
}
// The upstream stress case is still a diagnostic mismatch. Cross-check
// the exact diagnostics from each compiler with the declaration probe.
const stress = json('recursive');
for (const key of ['revision', 'binaries', 'cpu', 'rounds', 'warmupRounds']) {
  assert.deepEqual(stress[key], widths[key]);
}
assert.deepEqual(stress.args, recursiveArgs);
assert.deepEqual(stress.runs.map(r => r.name), recursiveCases);
const stressRows = stress.runs.map(({ name, input, expected, actual, order, before, typurs }) => {
  assert.match(input, /^[0-9a-f]{64}$/);
  if (name !== recursiveFile) assert.equal(input, sha256(recursiveSource(name)));
  const upstream = name === recursiveFile;
  const labels = { branching: 'Branching tuple', suffix: 'Rest and suffix' };
  const label = upstream ? 'conditionalTypes2.ts' : labels[name];
  assert.equal(actual.status, 2);
  assert.equal(expected.status, 2);
  if (upstream) {
    const entry = explicit.rejections.find(r => r.name === name);
    assert.deepEqual(expected.diagnostics, entry.expected.diagnostics);
    assert.deepEqual(actual.diagnostics, entry.actual.diagnostics);
  } else {
    assert.deepEqual(expected, actual);
    assert.equal(actual.diagnostics.length, 2);
    for (const diagnostic of actual.diagnostics) assert.match(diagnostic, / TS2322$/);
  }
  assert.deepEqual(order, Array.from({ length: stress.rounds }, (_, i) =>
    i % 2 ? ['typurs', 'before'] : ['before', 'typurs']));
  for (const row of [before, typurs]) {
    assert.equal(row.samplesMs.length, stress.rounds);
    assert.ok(row.samplesMs.every(n => Number.isFinite(n) && n > 0));
    assert.deepEqual(row, summary(row.samplesMs));
  }
  const matches = isDeepStrictEqual(expected, actual) ? 'Yes' : 'No';
  return `| ${label} | ${before.medianMs.toFixed(2)} | ${typurs.medianMs.toFixed(2)} | ${matches} |`;
});
assert.deepEqual(tableRows('| Recursive check | Prior typurs (ms) |'), stressRows);
assert.ok(results.includes('](results/recursive.json)'));

const declarationInputs = checkStandalone(declarations, '| Declaration outcome | Files |', '| Standalone value check | Files |');
const explicitInputs = checkStandalone(explicit, '| Explicit declaration outcome | Files |', '| Explicit value check | Files |');
for (const name of explicitInputs) assert.ok(!declarationInputs.has(name), name);

function rejectionRow(report, label) {
  const { rejections, grouped } = report;
  assert.deepEqual(rejections.map(r => r.name), grouped.bothRejected);
  let matched = 0;
  for (const { expected, actual } of rejections) {
    for (const { status, diagnostics } of [expected, actual]) {
      assert.ok(Number.isInteger(status) && status > 0);
      assert.ok(diagnostics.length > 0);
      assert.deepEqual(diagnostics, diagnostics.toSorted());
      for (const item of diagnostics) {
        assert.match(item, /^(case\.ts\(\d+,\d+\)|<global>) (?:[a-z]+ )?TS\d+$/);
      }
    }
    if (isDeepStrictEqual(expected, actual)) matched++;
  }
  return `| ${label} | ${matched} | ${rejections.length - matched} |`;
}
assert.deepEqual(tableRows('| Rejected by both | Same diagnostics and status | Different |'), [
  rejectionRow(declarations, 'Standalone'), rejectionRow(explicit, 'Explicit request'),
]);

// A project can pass checking but fail while generating declarations or
// consuming the published API. Cross-check all three stages separately.
const projectDts = json('project-declarations');
for (const key of ['revision', 'binaries', 'tested', 'eligible', 'units', 'inputs', 'mode']) {
  assert.deepEqual(projectDts[key], projects[key], key);
}
const pc = projectDts.counts;
const sourceCounts = { sourceErrors: 'errorMatch', differentSourceDiagnostics: 'differentDiagnostics',
  referenceSourceErrors: 'falseAccept', typursSourceErrors: 'falseReject' };
for (const [outcome, key] of Object.entries(sourceCounts)) assert.equal(pc[outcome], projects.stats[key]);
assert.equal(pc.failedReference, 0);
assert.equal(pc.failedRun, 0);
const dtsOutcomes = ['bothRejected', 'referenceRejected', 'typursRejected', 'noOutput', 'differentPaths',
  'invalidReference', 'invalidDeclaration', 'markerOnly', 'identical', 'normalized', 'emptyExport', 'different'];
assert.deepEqual(Object.keys(pc).sort(), [...Object.keys(sourceCounts), ...dtsOutcomes, 'failedReference', 'failedRun'].sort());
assert.ok(Object.values(pc).every(n => Number.isSafeInteger(n) && n >= 0));
assert.equal(dtsOutcomes.reduce((n, key) => n + pc[key], 0), projects.stats.validMatch);
const projectDtsNames = new Set(projectDts.issues.map(i => i.name));
const unlisted = ['sourceErrors', 'markerOnly', 'identical', 'normalized'];
assert.equal(projectDtsNames.size, projectDts.issues.length);
assert.equal(projectDtsNames.size, projects.tested - unlisted.reduce((n, key) => n + pc[key], 0));
for (const key of Object.keys(pc)) {
  const count = projectDts.issues.filter(issue => issue.category === key).length;
  assert.equal(count, unlisted.includes(key) ? 0 : pc[key], key);
}
for (const issue of projectDts.issues) {
  assert.match(issue.name, /^(compiler|conformance)\/.+\.ts$/);
  const c = issue.category;
  if (c in sourceCounts || c.endsWith('Rejected') || c.startsWith('invalid')) {
    const pair = c in sourceCounts ? issue.source : c.endsWith('Rejected') ? issue.emit : issue.consume;
    assert.ok(Array.isArray(pair.reference) && Array.isArray(pair.actual));
    const ref = pair.reference.length > 0;
    const actual = pair.actual.length > 0;
    if (c === 'invalidReference') {
      assert.ok(ref);
      // A reference failure can occur in the compiler's own output
      // or in the supplied declaration files. Check each outcome.
      if (actual) assert.deepEqual(pair.reference, pair.actual, issue.name);
      else assert.ok(results.includes('`' + issue.name + '`'), issue.name);
    } else if (c === 'differentSourceDiagnostics') assert.ok(ref && actual);
    else if (c === 'bothRejected') assert.ok(ref && actual);
    else if (c.startsWith('reference')) assert.ok(ref && !actual);
    else assert.ok(!ref && actual);
  } else if (c === 'different' || c === 'emptyExport') {
    assert.ok(issue.files.length && issue.files.every(name => name.endsWith('.d.ts')));
  } else if (c === 'differentPaths') assert.ok(issue.missing.length || issue.extra.length);
  else if (c === 'noOutput') assert.ok(issue.output.reference === 0 || issue.output.actual === 0);
}
function checkValues(report, expected, standalone = report === declarations || report === explicit) {
  const values = report.values;
  assert.equal(values.length, expected);
  const valueNames = new Set(values.map(v => v.name));
  assert.equal(valueNames.size, values.length);
  for (const { name, category } of report.issues) {
    if (category === 'different' || category === 'emptyExport') assert.ok(valueNames.has(name), name);
  }
  for (const { name, outcome, files, diagnostics, stage } of values) {
    const category = report.issues.find(i => i.name === name)?.category;
    assert.ok(!category || category === 'emptyExport' || category === 'different');
    assert.ok(['compatible', 'different', 'inconclusive', 'noValues'].includes(outcome));
    assert.ok(Array.isArray(diagnostics));
    for (const message of diagnostics) assert.match(message, / TS\d+$/);
    assert.equal(!!diagnostics.length, outcome === 'different' || outcome === 'inconclusive');
    if (outcome === 'inconclusive') assert.ok(['reference', 'typurs'].includes(stage));
    else assert.equal(stage, undefined);
    assert.equal(new Set(files).size, files.length);
    assert.ok(files.every(file => file.endsWith('.d.ts')));
    if (standalone) {
      assert.match(name, /^(compiler|conformance)\/.+\.ts$/);
      if (files.length) assert.deepEqual(files, ['case.d.ts']);
      if (outcome === 'different') {
        assert.ok(files.length);
        for (const message of diagnostics) {
          assert.match(message, /^case\.d\.ts (left-to-right|right-to-left) TS\d+$/);
        }
      }
    }
    if (outcome === 'compatible') assert.ok(files.length);
    if (outcome === 'noValues') assert.equal(files.length, 0);
  }
}
// Compare the same set of rechecked declaration trees across builds.
const priorDts = json('prior-project-declarations');
assert.deepEqual(priorDts.binaries, priorCorpus.binaries);
for (const key of ['revision', 'tested', 'eligible', 'units', 'inputs', 'mode']) {
  assert.deepEqual(priorDts[key], projectDts[key], key);
}
const comparedTrees = report => report.values.map(v => v.name).toSorted();
assert.deepEqual(comparedTrees(priorDts), comparedTrees(projectDts));
assert.ok(results.includes('](results/prior-project-declarations.json)'));
assert.deepEqual(tableRows('| Build | Empty modules | Same after reprinting | Extra empty export | Other differences |'),
  [priorDts, projectDts].map(report => {
    const { identical, normalized, emptyExport, different, markerOnly } = report.counts;
    checkValues(report, identical + normalized + emptyExport + different + markerOnly);
    for (const key of ['emptyExport', 'different']) {
      assert.equal(report.issues.filter(i => i.category === key).length, report.counts[key]);
    }
    return '| `' + report.binaries.typurs.slice(0, 8) + '` | ' +
      [markerOnly, identical + normalized, emptyExport, different].join(' | ') + ' |';
  }));

// Net counts can hide a regression on one project behind a fix on another.
// Include an extra empty export as a difference, just as the probe does.
function differingTrees(report) {
  const names = new Set(report.issues
    .filter(i => i.category === 'emptyExport' || i.category === 'different')
    .map(i => i.name));
  assert.equal(names.size, report.counts.emptyExport + report.counts.different);
  return names;
}
const oldDifferences = differingTrees(priorDts);
const newDifferences = differingTrees(projectDts);
const gainedTrees = oldDifferences.difference(newDifferences).size;
const lostTrees = newDifferences.difference(oldDifferences).size;
const remainingTrees = oldDifferences.intersection(newDifferences).size;
assert.deepEqual(tableRows('| Newly matching | No longer matching | Different in both builds |'),
  [`| ${gainedTrees} | ${lostTrees} | ${remainingTrees} |`]);

const values = projectDts.values;
for (const [outcome, label] of [
  ['compatible', 'Assignable in both directions'], ['different', 'Differences between trees'],
  ['inconclusive', 'Inconclusive control'], ['noValues', 'No value exports to compare'],
]) {
  const count = values.filter(v => v.outcome === outcome).length;
  assert.ok(results.includes(`| ${label} | ${count} |`), label);
}
const coverage = projectDts.consumers;
assert.ok(Number.isSafeInteger(coverage.projects) && coverage.projects > 0);
assert.ok(Number.isSafeInteger(coverage.files) && coverage.files >= coverage.projects && coverage.files <= projects.units);
assert.ok(coverage.projects <= pc.identical + pc.normalized + pc.different + pc.emptyExport + pc.markerOnly);
assert.equal(coverage.files, coverage.passed + coverage.referenceRejected + coverage.typursRejected);
assert.equal(coverage.sources.length, coverage.projects);
assert.equal(new Set(coverage.sources.map(p => p.name)).size, coverage.projects);
assert.equal(coverage.sources.reduce((n, p) => n + p.files.length, 0), coverage.files);
for (const { name, files } of coverage.sources) {
  assert.match(name, /^(compiler|conformance)\/.+\.ts$/);
  assert.ok(files.length && new Set(files).size === files.length);
  for (const file of files) assert.ok(file.endsWith('.ts') && !file.endsWith('.d.ts'));
  const entry = projectDts.issues.find(p => p.name === name);
  if (entry) assert.ok(['emptyExport', 'different'].includes(entry.category));
}
assert.equal(coverage.typursRejected, 0);
assert.equal(coverage.referenceRejected, coverage.issues.length);
assert.equal(new Set(coverage.issues.map(i => JSON.stringify([i.name, i.file]))).size, coverage.issues.length);
for (const issue of coverage.issues) {
  assert.equal(issue.category, 'referenceRejected');
  assert.ok(coverage.sources.some(p => p.name === issue.name && p.files.includes(issue.file)));
  assert.deepEqual(issue.actual, []);
  assert.ok(issue.reference.length);
  assert.ok(results.includes('`' + issue.name + '`'));
  for (const diagnostic of issue.reference) {
    assert.ok(diagnostic.startsWith('emitted/' + issue.file + '('));
    assert.ok(results.includes(diagnostic.split(' ').at(-1)));
  }
}
assert.ok(results.includes(`Both trees passed ${coverage.passed} of these checks.`));
assert.ok(results.includes(`**${coverage.files} dependent files from ${coverage.projects} projects**`));
const referenceOnly = projectDts.issues.filter(issue =>
  issue.category === 'invalidReference' && !issue.consume.actual.length);
assert.ok(results.includes(`The reference tree alone failed strict rechecking on ${referenceOnly.length} project`));
assert.deepEqual(tableRows('| Project declaration outcome | Projects |').map(row => Number(row.split('|')[2])),
  dtsOutcomes.map(key => pc[key]));

const rows = results.split('\n').filter(line => /^\| \[.*?\]\(results\/(?:current\/|credo-web|credo-check)/.test(line));
const memory = json('credo-memory');
const web = json('credo-web');
const oldWeb = json(earlier + '/credo-web');
assert.equal(memory.previous, previous.binaries.typurs);
assert.deepEqual(oldWeb.binaries, previous.binaries);
for (const key of ['files','flags','outputs','sources','dependencyFiles','dependencySha256','outputHashes']) {
  assert.deepEqual(memory[key], web[key]);
  if (key !== 'outputHashes') assert.deepEqual(oldWeb[key], web[key]);
}
assert.equal(memory.previousOutputHash, oldWeb.outputHashes.typurs);
assert.equal(oldWeb.outputHashes.tsc, web.outputHashes.tsc);
assert.deepEqual(memory.binaries, corpus.binaries);
assert.deepEqual(memory.host, web.host);
assert.equal(memory.revision, revision);
assert.equal(memory.tool, '/usr/bin/time -l');
const rss = json('credo-rss');
const checkedProject = json('credo-check');
assert.equal(rss.previous, previous.binaries.typurs);
assert.deepEqual(rss.manifest, credo.manifest);
assert.ok(credo.manifest.clean && credo.matches && credo.typurs.status === 0);
for (const key of ['revision', 'binaries', 'command', 'dependencyFiles', 'dependencySha256', 'host', 'parallelism']) {
  assert.deepEqual(rss[key], checkedProject[key]);
}
// Credo series with allocator diagnostics are independent of the
// uninstrumented TypeScript timings. A build may have different medians
// in consecutive runs. Keep each pair together.
{
  const columns = ' | A (ms) | B (ms) | A peak (MiB) | B peak (MiB) |';
  function measure(pair, legacy) {
    for (const key of ['command', 'sources', 'host', 'dependencyFiles', 'dependencySha256', 'rounds', 'warmupRounds']) {
      assert.deepEqual(pair[key], checkedProject[key], key);
    }
    const names = ['before', legacy ? 'after' : 'typurs'];
    if (legacy) {
      // The first experiment stored the two readings as parallel arrays.
      assert.equal(pair.env.MIMALLOC_SHOW_STATS, '1');
    } else {
      assert.equal(pair.binaries.tsc, checkedProject.binaries.tsc);
      for (const key of ['revision', 'node', 'parallelism', 'resolutionCache']) {
        assert.deepEqual(pair[key], checkedProject[key], key);
      }
      assert.equal(pair.MIMALLOC_SHOW_STATS, '1');
    }
    assert.equal(pair.series.length, 2);
    for (const [i, run] of pair.series.entries()) {
      if (legacy) assert.equal(run.firstMeasured, names[i]);
      else {
        const order = Array.from({ length: pair.rounds }, (_, j) => (i + j) % 2 ? names.toReversed() : names);
        assert.deepEqual(run.order, order);
        assert.deepEqual(Object.keys(run.samples).sort(), names);
      }
    }
    return names.map(key => {
      const hash = pair.binaries[key];
      assert.match(hash, /^[a-f0-9]{64}$/);
      assert.notEqual(hash, checkedProject.binaries.tsc);
      const medians = [];
      for (const field of ['ms', 'peakMiB']) {
        for (const run of pair.series) {
          const values = legacy ? run[key][field] : run.samples[key].map(sample => sample[field]);
          assert.equal(values.length, pair.rounds);
          assert.ok(values.every(value => Number.isFinite(value) && value > 0));
          medians.push(summary(values).medianMs.toFixed(field === 'ms' ? 2 : 1));
        }
      }
      return { hash, short: hash.slice(0, 8), medians };
    });
  }
  const next = json('variadics/credo-pair');
  assert.deepEqual(next.binaries, { ...update.binaries, before: corpus.binaries.typurs });
  assert.deepEqual(tableRows('| Build' + columns, updateText), measure(next, false).map(({short, medians}) =>
    '| `' + short + '` | ' + medians.join(' | ') + ' |'));

  const pair = json('credo-pair');
  const { before, ...current } = pair.binaries;
  assert.deepEqual(current, checkedProject.binaries);
  assert.equal(before, priorCorpus.binaries.typurs);
  assert.notEqual(before, current.typurs);
  assert.ok(results.includes('](results/credo-pair.json)'));
  assert.deepEqual(tableRows('| Build' + columns), measure(pair, false).map(({short, medians}) =>
    '| `' + short + '` | ' + medians.join(' | ') + ' |'));

  // The intermediate build includes the declaration printer changes.
  // The second build also passes the origin of literal types across modules.
  const origins = json('credo-origins');
  const [printer, reader] = measure(origins, false);
  assert.notEqual(printer.hash, reader.hash);
  assert.ok(results.includes('](results/credo-origins.json)'));
  assert.deepEqual(tableRows('| Literal types' + columns), [printer, reader].map(({short, medians}) =>
    '| `' + short + '` | ' + medians.join(' | ') + ' |'));

  const archives = readdirSync(new URL('./results/', import.meta.url))
    .filter(file => /^credo-[a-f0-9]{8}-[a-f0-9]{8}\.json$/.test(file));
  const history = new Map();
  for (const file of archives) {
    const report = json(file.slice(0, -5));
    const [left, right] = measure(report, 'after' in report.binaries);
    assert.equal(file, 'credo-' + left.short + '-' + right.short + '.json');
    assert.ok(!history.has(right.hash));
    const label = '[' + left.short + ' → ' + right.short + '](results/' + file + ')';
    const cells = left.medians.map((value, i) => value + ' → ' + right.medians[i]);
    history.set(right.hash, { previous: left.hash, row: '| ' + label + ' | ' + cells.join(' | ') + ' |' });
  }
  // The reader is a previously measured build. The printer is the
  // intermediate build used only to isolate this change.
  assert.ok(history.has(reader.hash));
  assert.ok(!history.has(printer.hash));
  assert.notEqual(printer.hash, current.typurs);
  assert.notEqual(reader.hash, current.typurs);
  // An isolated experiment starts from a known release. Its second
  // binary is separate from the chain of releases.
  for (const [file, header] of [
    ['credo-projection', 'Isolated build'],
    ['credo-scanner', 'Scanner build'],
    ['credo-imports', 'Import collection build'],
    ['credo-name-index', 'Name index build'],
    ['credo-qualification', 'Export qualification build'],
    ['credo-deferred', 'Deferred lookup build'],
    ['credo-intersections', 'Intersection build'],
    ['credo-demand', 'Namespace build'],
    ['credo-relations', 'Generic comparison build'],
    ['credo-scope', 'Qualification scope build'],
  ]) {
    const builds = measure(json(file), false);
    assert.ok(builds[0].hash === before || history.has(builds[0].hash), file);
    assert.notEqual(builds[0].hash, builds[1].hash);
    assert.ok(results.includes('](results/' + file + '.json)'));
    assert.deepEqual(tableRows('| ' + header + columns), builds.map(({short, medians}) =>
      '| `' + short + '` | ' + medians.join(' | ') + ' |'));
  }
  let end = before;
  const rows = [];
  while (history.has(end)) {
    const { previous, row } = history.get(end);
    history.delete(end);
    rows.unshift(row);
    end = previous;
  }
  assert.equal(history.size, 0, 'Disconnected Credo comparisons');
  assert.deepEqual(tableRows('| Earlier builds' + columns), rows);
}

assert.equal(rss.tool, '/usr/bin/time -l');
assert.equal(rss.warmupRounds, 1);
assert.equal(rss.rounds, 6);
assert.equal(rss.order.length, 6);
assert.equal(new Set(rss.order.map(row => row.join(','))).size, 6);
const roles = ['previous', 'tsc', 'typurs'];
assert.deepEqual(Object.keys(rss.peakResidentBytes).sort(), roles);
for (const row of rss.order) assert.deepEqual(row.toSorted(), roles);
for (const [probe, heading] of [[memory, 'Credo Web'], [rss, 'Full Credo project']]) {
  const marker = '| ' + heading + ' | Peak RSS (MiB) |';
  assert.ok(results.includes(marker));
  const table = results.split(marker)[1].split('\n\n')[0];
  for (const [key,label] of [['previous','Previous typurs'],['typurs','Current typurs'],['tsc','TypeScript 7']]) {
    const values = probe.peakResidentBytes[key].toSorted((a, b) => a - b);
    assert.equal(values.length, 6);
    assert.ok(values.every(x => Number.isSafeInteger(x) && x > 0));
    const mib = ((values[2] + values[3]) / (2 * 1048576)).toFixed(1);
    const cells = [label, mib];
    if (probe === rss) {
      // Only compare builds that checked the same source and dependency tree.
      for (const id of ['credo-check', 'credo-check-repeat']) {
        const path = key === 'previous' ? earlier + '/' + id : id;
        const run = json(path);
        assert.deepEqual(run.binaries, key === 'previous' ? previous.binaries : corpus.binaries);
        for (const field of ['host', 'parallelism', 'node', 'revision', 'sources',
          'dependencyFiles', 'dependencySha256', 'command', 'rounds', 'warmupRounds']) {
          assert.deepEqual(run[field], checkedProject[field]);
        }
        const series = run[key === 'previous' ? 'typurs' : key];
        assert.equal(series.samplesMs.length, run.rounds);
        assert.ok(series.samplesMs.every(n => Number.isFinite(n) && n > 0));
        assert.deepEqual(summary(series.samplesMs), series);
        cells.push(`[${series.medianMs.toFixed(2)}](results/${path}.json)`);
      }
    }
    assert.ok(table.split('\n').includes(`| ${cells.join(' | ')} |`));
  }
}

const linked = rows.map(row => row.match(/\]\(results\/([^)]*)\.json\)/)[1]);
assert.deepEqual(linked.toSorted(), names.toSorted(), 'Timing reports must have exactly one table row each');

const enums = process.argv.includes('--upstream') ? enumSources() : null;
if (enums) {
  verifyCheckout();
  assert.equal(stress.runs.find(r => r.name === recursiveFile).input, sha256(recursiveSource(recursiveFile)));
  const inputs = Array.from(projectCases(), ([name, project]) => ({ name, project }));
  assert.equal(inputs.length, projects.tested);
  assert.equal(inputs.reduce((sum, p) => sum + p.project.units.length, 0), projects.units);
  assert.equal(sha256(JSON.stringify(inputs)), projects.inputs);
  const projectsByName = new Map(inputs.map(({ name, project }) => [name, project.units]));
  for (const { name, files } of coverage.sources) {
    const units = projectsByName.get(name);
    assert.ok(units?.filter(u => !u.name.endsWith('.d.ts')).length >= 2, name);
    for (const file of files) assert.ok(units.some(u => u.name === file), name + ' ' + file);
  }
  for (const issue of [...projectDts.issues, ...values]) {
    const units = projectsByName.get(issue.name);
    assert.ok(units, issue.name);
    const outputs = new Set(units.filter(u => !u.name.endsWith('.d.ts')).map(u => u.name.slice(0, -3) + '.d.ts'));
    for (const file of issue.files ?? []) assert.ok(outputs.has(file), issue.name + ' ' + file);
  }
  for (const issue of projects.emission.issues) {
    const units = projectsByName.get(issue.name);
    assert.ok(units, issue.name);
    if (issue.file) assert.ok(units.some(u => u.name === issue.file.replace(/\.js$/, '.ts')), issue.file);
  }
  for (const [file, messages] of Object.entries(projectProgress.missedErrors)) {
    const units = projectsByName.get(file);
    assert.ok(units, file);
    for (const message of messages) assert.ok(units.some(u => message.startsWith(u.name + '(')), message);
  }
  const sources = standaloneFiles();
  assert.equal(sources.length, corpus.eligible);
  const candidates = new Set(sources.filter(name => /\bexport\b/.test(readFileSync(join(cases, name), 'utf8'))));
  assert.equal(candidates.size, declarations.eligible);
  assert.deepEqual(declarationInputs, candidates);
  assert.deepEqual(explicitInputs, new Set(standaloneFiles({ explicitDeclaration: true })));
  const eligible = new Set(sources);
  for (const name of explicitInputs) assert.ok(!eligible.has(name), name);
  for (const { name } of issues) assert.ok(eligible.has(name), name);
}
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
// Compare both builds on identical inputs and negative controls.
function compareBuilds(title, scenario, shape, width, prior, reference = previous) {
  const rows = tableRows('| ' + title + ' | Series A (ms) | Series B (ms) |');
  const labels = ['Previous typurs', 'Current typurs'];
  assert.equal(rows.length, labels.length);
  for (const [index, folder] of [prior, 'current'].entries()) {
    const values = [];
    for (const id of [scenario, scenario + '-repeat']) {
      const key = folder + '/' + id;
      const run = json(key);
      const baseline = json('current/' + scenario);
      assert.deepEqual(run.binaries, index ? corpus.binaries : reference.binaries);
      for (const field of ['host', 'node', 'parallelism', 'shape', 'size', 'file', 'revision', 'modules', 'rounds', 'warmupRounds']) {
        assert.deepEqual(run[field], baseline[field]);
      }
      assert.equal(run.shape, shape);
      assert.equal(run.size, width);
      for (const mode of ['minimal', 'defaultLib']) {
        const pair = run[mode];
        assert.equal(pair.negativeDiagnostic, baseline[mode].negativeDiagnostic);
        assert.equal(pair.sha256, baseline[mode].sha256);
        checkInputs(pair, run, mode === 'minimal');
        for (const tool of ['typurs', 'tsc']) {
          const {args, ...measurements} = pair[tool];
          assert.deepEqual(args, baseline[mode][tool].args);
          assert.equal(measurements.samplesMs.length, run.rounds);
          assert.ok(measurements.samplesMs.every(n => Number.isFinite(n) && n > 0));
          assert.deepEqual(summary(measurements.samplesMs), measurements);
        }
      }
      values.push(`[${run.minimal.typurs.medianMs.toFixed(2)}](results/${key}.json)`);
    }
    assert.equal(rows[index], `| ${labels[index]} | ${values.join(' | ')} |`);
  }
}
compareBuilds('Build', 'mapped-2500', 'mapped properties', 2500, 'generics-esnext');
compareBuilds('Filtered schema', 'filtered-512', 'filtered properties', 512, 'generics-esnext');
compareBuilds('Dependency chain', 'chain-35', 'dependency chain', 32, 'scripts', priorProjects);

// The cache comparison uses one executable and changes one environment
// variable. Validate both sets of samples and compare every input and
// compiler flag again, including the negative control on the last read.
const cacheRows = tableRows('| Resolution cache |');
const cacheEntries = [];
for (const [label, scenario] of [['96 records', 'indexed-96'], ['Credo', 'credo-check']]) {
  const values = [];
  for (const suffix of ['', '-repeat']) {
    const key = scenario + suffix;
    const enabled = scenario === 'indexed-96' ? 'current/' + key : key;
    const disabled = 'uncached/' + key;
    const current = json(enabled);
    const cold = json(disabled);
    assert.equal(current.resolutionCache, true);
    assert.equal(cold.resolutionCache, false);
    const inputs = report => JSON.parse(JSON.stringify(report, (key, value) =>
      ['resolutionCache', 'medianMs', 'minMs', 'maxMs', 'samplesMs'].includes(key) ? undefined : value));
    assert.deepEqual(inputs(cold), inputs(current));
    for (const pair of cold.minimal ? [cold.minimal, cold.defaultLib] : [cold]) {
      for (const tool of ['typurs', 'tsc']) {
        const {args, ...measurements} = pair[tool];
        assert.equal(measurements.samplesMs.length, cold.rounds);
        assert.ok(measurements.samplesMs.every(n => Number.isFinite(n) && n > 0));
        assert.deepEqual(summary(measurements.samplesMs), measurements);
      }
    }
    for (const [path, report] of [[disabled, cold], [enabled, current]]) {
      const ms = (report.minimal ?? report).typurs.medianMs.toFixed(2);
      values.push(`[${ms}](results/${path}.json)`);
    }
  }
  cacheEntries.push(`| ${label} | ${values.join(' | ')} |`);
}
assert.deepEqual(cacheRows, cacheEntries);

const npmReports = ['npm-sources', 'npm-sources-repeat'].map(json);
const npmRows = results.split('\n').filter(line => /^\| \[.*?\]\(results\/npm-sources/.test(line));
assert.equal(npmRows.length, npmReports.length * packages.length);
for (const [run, report] of npmReports.entries()) {
  assert.deepEqual(report.binaries, corpus.binaries);
  assert.equal(report.revision, revision);
  assert.equal(report.rounds, 10);
  assert.equal(report.warmupRounds, 1);
  assert.equal(report.packages.length, packages.length);
  assert.deepEqual(report.host, npmReports[0].host);
  assert.deepEqual(report.parallelism, npmReports[0].parallelism);
  for (const [i, pkg] of packages.entries()) {
    const { typurs, tsc, ...manifest } = report.packages[i];
    const { typurs: firstTypurs, tsc: firstTsc, ...first } = npmReports[0].packages[i];
    assert.deepEqual(manifest, first);
    assert.equal(manifest.name, pkg.name);
    assert.equal(manifest.version, pkg.version);
    assert.equal(manifest.sourceSha256, pkg.hash);
    assert.equal(manifest.globalsSha256, sha256(readFileSync(runtime)));
    assert.match(manifest.inputSha256, /^[0-9a-f]{64}$/);
    assert.equal(manifest.consumerSha256, sha256(JSON.stringify([pkg.valid, pkg.invalid])));
    assert.deepEqual(manifest.controls, pkg.diagnostics);
    assert.deepEqual(manifest.outputs, pkg.files.flatMap(file => {
      const stem = basename(file, '.ts');
      return [stem + '.js', stem + '.d.ts'];
    }).sort());
    const inputs = [...pkg.files, 'runtime.d.ts'];
    if (pkg.dependency) inputs.push(...pkg.dependency.files.map(f => join('node_modules', pkg.dependency.name, f)));
    assert.deepEqual(manifest.files, inputs);
    if (process.argv.includes('--npm-sources')) {
      for (const source of [pkg, pkg.dependency].filter(Boolean)) {
        assert.equal(hashFiles(join(root, source.name), source.files), source.hash);
      }
      const input = file => readFileSync(file === 'runtime.d.ts' ? runtime :
        file.startsWith('node_modules/') ? join(root, file.slice('node_modules/'.length)) : join(root, pkg.name, file));
      assert.equal(hashInputs(inputs, input), manifest.inputSha256);
    }
    assert.match(manifest.normalizedJsSha256, /^[0-9a-f]{64}$/);
    for (const [tool, timings] of Object.entries({ tsc, typurs })) {
      assert.match(manifest.outputHashes[tool], /^[0-9a-f]{64}$/);
      const { args, ...values } = timings;
      assert.deepEqual(args, options(pkg, tool, true));
      assert.equal(values.samplesMs.length, report.rounds);
      assert.ok(values.samplesMs.every(ms => Number.isFinite(ms) && ms > 0));
      assert.deepEqual(values, summary(values.samplesMs));
    }
    const row = npmRows[run * packages.length + i];
    const label = pkg.name + ' ' + pkg.version + (run ? ', repeat' : '');
    const file = 'npm-sources' + (run ? '-repeat' : '') + '.json';
    const delta = 100 * (typurs.medianMs / tsc.medianMs - 1);
    const pct = (delta >= 0 ? '+' : '−') + Math.abs(delta).toFixed(1) + '%';
    assert.equal(row, `| [${label}](results/${file}) | ${typurs.medianMs.toFixed(2)} | ${tsc.medianMs.toFixed(2)} | ${pct} |`);
  }
}

function followUpCells({ file, report }) {
  const row = report.minimal ?? report.packages.find(pkg => pkg.name === '@stablelib/int');
  return `[${row.typurs.medianMs.toFixed(2)}](results/${file}.json) | ${row.tsc.medianMs.toFixed(2)}`;
}
assert.deepEqual(tableRows('| Follow-up |'), followUps.map(({ index, npm, emit }) =>
  `| ${index} | ${followUpCells(npm)} | ${followUpCells(emit)} |`));
const live = read('./results/repeats/live.txt').toString();
const demo = live.match(/500 synthetic report modules, checking and JavaScript emission\n +Typurs +(\d+\.\d+) ms\n +TypeScript 7 +(\d+\.\d+) ms/);
assert.ok(demo && results.includes(`typurs took ${demo[1]} ms and TypeScript 7 took ${demo[2]} ms`));
const auditedRows = names.length + npmRows.length + followUps.length;

// Keep the subsequent compatibility run separate from the chart's release.
// Unchanged reports can be recovered exactly by replacing only the hashes.
const reruns = json('variadics/reruns');
const changes = json('variadics/progress');
assert.deepEqual(reruns.binaries, update.binaries);
assert.equal(reruns.revision, revision);
assert.equal(reruns.bootstrap, '52a5b9f851d504f42fb9f1ffb59d8b6d12a3c98d');
assert.match(reruns.source, /^[a-f0-9]{64}$/);
if (process.argv.includes('--local')) {
  const sources = readdirSync(new URL('../src/', import.meta.url), { recursive: true })
    .filter(name => /\.(purs|rs|js)$/.test(name)).sort();
  const manifest = sources.map(name => sha256(read('../src/' + name)) + '  src/' + name + '\n');
  assert.equal(sha256(manifest.join('')), reruns.source);
}
assert.deepEqual(reruns.hosts, [
  '337 local cases matched on both hosts',
  update.tested + ' upstream files matched on both hosts',
  projects.tested + ' upstream projects matched on both hosts',
  'Identical output paths and bytes on both hosts { programs: 2181, js: 2527, maps: 2527, declarations: 2527 }',
]);
assert.match(update.binaries.typurs, /^[a-f0-9]{64}$/);
assert.notEqual(update.binaries.typurs, corpus.binaries.typurs);
assert.ok(updateText.includes('Build `' + update.binaries.typurs.slice(0, 8) + '`'));
for (const name of ['projects-current', 'project-declarations', 'credo', 'credo-emit', 'credo-types']) {
  const report = { ...json(name), binaries: update.binaries };
  assert.equal(sha256(JSON.stringify(report)), reruns.digests[name], name);
}
verifyChanges(corpus, update, changes, /^case[.]ts\(\d+,\d+\) TS\d+$/);
assert.equal(changes.improvements.length, changes.gained);
assert.deepEqual([...new Set(changes.improvements)].sort(), changes.improvements);
if (enums) {
  const inputs = new Set(standaloneFiles());
  for (const name of changes.improvements) assert.ok(inputs.has(name), name);
}
assert.equal(changes.lost + update.stats.falseAccept + update.stats.falseReject, 0);
for (const kind of ['missing', 'extra']) {
  assert.equal(changes.diagnostics[kind].previous, progress.diagnostics[kind].current);
  assert.equal(changes.diagnostics[kind].added, 0);
}
assert.deepEqual(update.emission, corpus.emission);
assert.ok(Object.values(changes.emission).every(list => list.length === 0));
const format = count => count.toLocaleString('en-US');
assert.deepEqual(tableRows('| Strict ESNext |', updateText), [update, projects].map((r, i) =>
  `| ${i ? 'Projects' : 'Files'} | ${format(r.tested)} | ${format(r.stats.validMatch)} | ${format(r.stats.errorMatch)} | ${format(agreements(r))} (${(agreements(r) * 100 / r.tested).toFixed(1)}%) | ${r.stats.differentDiagnostics} |`));

function updatedDeclarations(name) {
  const diff = json('variadics/' + name);
  assert.deepEqual(diff.binaries, update.binaries);
  const api = applyChanges(json(name), diff);
  const { identical, normalized, different, emptyExport } = api.counts;
  checkValues(api, identical + normalized + different + emptyExport, true);
  return api;
}
const standard = updatedDeclarations('declarations');
const requested = updatedDeclarations('explicit-declarations');
assert.deepEqual(tableRows('| Declaration sample |', updateText), [standard, requested].map(({ tested, counts: c }, i) => {
  const imported = c.identical + c.normalized + c.markerOnly + c.emptyExport + c.different;
  assert.equal(c.invalidDeclaration + c.invalidReference + c.referenceRejected, 0);
  return `| ${i ? 'Explicit request' : 'Standalone exports'} | ${tested} | ${c.bothRejected} | ${c.typursRejected} | ${imported} | ${c.markerOnly} | ${c.different} |`;
}));

// Each new series must use the same commands, inputs, controls and outputs.
const runs = ['', '-repeat'].map(suffix => {
  const run = (name, original = name) =>
    repeat('variadics/' + name + suffix, json(original), update.binaries).report;
  const npm = run('npm-sources'), emit = run('emit-500', 'current/emit-500');
  return [...npm.packages, emit.minimal, emit.defaultLib, run('credo-check')];
});
const ratio = row => row.typurs.medianMs / row.tsc.medianMs;
const times = runs[0].map((row, i) => {
  const label = row.name ?? ['500 modules · minimal', '500 modules · default', 'Credo · default'][i - packages.length];
  const reports = runs.map(run => run[i]);
  return { label, reports, shared: i <= packages.length, ratio: Math.max(...reports.map(ratio)) };
}).sort((a, b) => b.shared - a.shared || a.ratio - b.ratio);
assert.deepEqual(tableRows('| Workload |', updateText), times.map(({ label, reports, shared }) => {
  const cells = reports.flatMap(({ typurs, tsc }) => {
    const cell = (a, b) => {
      const ms = a.medianMs.toFixed(2);
      return shared && a.medianMs < b.medianMs ? '**' + ms + '**' : ms;
    };
    return [cell(typurs, tsc), cell(tsc, typurs)];
  });
  return '| ' + [label, ...cells].join(' | ') + ' |';
}));
export const latest = { corpus: update, standard, requested, times };
console.log(`Verified both compatibility reports, ${auditedRows} timing rows and ${times.length} repeated comparisons.`);
