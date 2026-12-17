// Audit a published run without requiring either compiler. --local also
// verifies that the local executables are the ones used for the reports.
import assert from 'node:assert/strict';
import { isDeepStrictEqual } from 'node:util';
import { readFileSync, readdirSync } from 'node:fs';
import { basename, join } from 'node:path';
import { options, packages, root, runtime } from './npm-workloads.mjs';
import { hashFiles, hashInputs, sha256 } from './hash.mjs';
import { summary } from './stats.mjs';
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

  const { missing, extra, newlyMissing } = progress.diagnostics;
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
  assert.equal(sha256(read('../bin/typurs')), corpus.binaries.typurs);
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
function tableRows(prefix) {
  const tables = results.split('\n\n').filter(t => t.startsWith(prefix));
  assert.equal(tables.length, 1, 'Expected one results table starting with ' + prefix);
  return tables[0].trim().split('\n').slice(2);
}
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
assert.deepEqual(declarations.binaries, corpus.binaries);
assert.equal(declarations.revision, revision);
assert.equal(declarations.eligible, declarations.tested);
assert.ok(declarations.tested > 0 && declarations.tested <= corpus.tested);
const declarationKeys = ['bothRejected', 'referenceRejected', 'typursRejected', 'invalidReference',
  'invalidDeclaration', 'markerOnly', 'identical', 'normalized', 'emptyExport', 'different', 'failedRun'];
const dc = declarations.counts;
assert.deepEqual(Object.keys(dc).sort(), declarationKeys.toSorted());
assert.ok(Object.values(dc).every(n => Number.isSafeInteger(n) && n >= 0));
assert.equal(Object.values(dc).reduce((a,b) => a + b, 0), declarations.tested);
assert.equal(dc.failedRun, 0);
const declNames = new Set(declarations.issues.map(i => i.name));
assert.equal(declNames.size, declarations.issues.length);
assert.equal(declNames.size, declarations.tested - dc.bothRejected - dc.markerOnly - dc.identical - dc.normalized);
const declRows = tableRows('| Declaration outcome | Files |').map(row => Number(row.split('|')[2]));
assert.deepEqual(declRows, declarationKeys.map(key => dc[key]));
for (const key of declarationKeys.filter(k => !['bothRejected', 'markerOnly', 'identical', 'normalized'].includes(k))) {
  assert.equal(declarations.issues.filter(i => i.category === key).length, dc[key]);
}
const passing = dc.markerOnly + dc.identical + dc.normalized + dc.emptyExport + dc.different;
assert.ok(results.includes('**' + passing + ' of ' +
  (passing + dc.invalidReference + dc.invalidDeclaration) + ' files**'));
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
const values = projectDts.values;
assert.equal(values.length, pc.identical + pc.normalized + pc.different + pc.emptyExport + pc.markerOnly);
assert.equal(new Set(values.map(v => v.name)).size, values.length);
for (const { name, outcome, files, diagnostics, stage } of values) {
  const category = projectDts.issues.find(i => i.name === name)?.category;
  assert.ok(!category || category === 'emptyExport' || category === 'different');
  assert.ok(['compatible', 'different', 'inconclusive', 'noValues'].includes(outcome));
  assert.ok(Array.isArray(diagnostics));
  assert.equal(!!diagnostics.length, outcome === 'different' || outcome === 'inconclusive');
  if (outcome === 'inconclusive') assert.ok(['reference', 'typurs'].includes(stage));
  else assert.equal(stage, undefined);
  assert.equal(new Set(files).size, files.length);
  assert.ok(files.every(file => file.endsWith('.d.ts')));
  if (outcome === 'compatible') assert.ok(files.length);
  if (outcome === 'noValues') assert.equal(files.length, 0);
}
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
  const pair = json('credo-pair');
  const { before, ...current } = pair.binaries;
  assert.deepEqual(current, checkedProject.binaries);
  assert.notEqual(before, current.typurs);
  assert.ok(results.includes('](results/credo-pair.json)'));
  assert.deepEqual(tableRows('| Build' + columns), measure(pair, false).map(({short, medians}) =>
    '| `' + short + '` | ' + medians.join(' | ') + ' |'));

  const isolated = json('credo-projection');
  const projection = measure(isolated, false);
  assert.notEqual(projection[0].hash, projection[1].hash);
  assert.ok(results.includes('](results/credo-projection.json)'));
  assert.deepEqual(tableRows('| Isolated build' + columns), projection.map(({short, medians}) =>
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
  for (const name of declNames) assert.ok(candidates.has(name), name);
  const eligible = new Set(sources);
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
compareBuilds('Build', 'mapped-2500', 'mapped properties', 2500, earlier);
compareBuilds('Filtered schema', 'filtered-512', 'filtered properties', 512, earlier);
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
console.log('Verified corpus counts, inputs, repeat consistency and ' + (names.length + npmRows.length) + ' timing rows.');
