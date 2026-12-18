// Store only changes to a standalone declaration probe. The digest covers
// every outcome, including unchanged files and diagnostics on both sides.
import assert from 'node:assert/strict';
import { readFileSync } from 'node:fs';
import { fileURLToPath } from 'node:url';
import { isDeepStrictEqual } from 'node:util';
import { sha256 } from './hash.mjs';

function outcomes(report) {
  const rows = new Map();
  function insert(name, outcome) {
    assert.ok(!rows.has(name), name);
    rows.set(name, outcome);
  }
  for (const [category, names] of Object.entries(report.grouped)) {
    for (const name of names) insert(name, { category });
  }
  for (const { name, ...issue } of report.issues) insert(name, issue);
  for (const key of ['values', 'rejections']) {
    for (const { name, ...details } of report[key]) {
      const row = rows.get(name);
      assert.ok(row && !row[key], name);
      row[key] = details;
    }
  }
  assert.equal(rows.size, report.tested);
  assert.equal(report.tested, report.eligible);
  return rows;
}

function digest(rows) {
  return sha256(JSON.stringify([...rows.keys()].sort().map(name => [name, rows.get(name)])));
}

export function applyChanges(original, update) {
  const rows = outcomes(original);
  assert.equal(update.previous, original.binaries.typurs);
  assert.equal(update.binaries.tsc, original.binaries.tsc);
  for (const key of ['tested', 'revision', 'explicitDeclaration']) assert.equal(update[key], original[key]);
  for (const [name, outcome] of Object.entries(update.changes)) {
    assert.ok(rows.has(name), name);
    assert.notDeepEqual(rows.get(name), outcome, name);
    rows.set(name, outcome);
  }
  assert.equal(digest(rows), update.sha256);
  const counts = Object.fromEntries(Object.keys(original.counts).map(key => [key, 0]));
  const values = [], issues = [];
  for (const [name, row] of rows) {
    assert.ok(Object.hasOwn(counts, row.category), name);
    ++counts[row.category];
    assert.equal(!!row.rejections, row.category === 'bothRejected', name);
    assert.equal(!!row.values, ['identical', 'normalized', 'emptyExport', 'different'].includes(row.category), name);
    if (!Object.hasOwn(original.grouped, row.category)) issues.push({ name, category: row.category });
    if (row.values) values.push({ name, ...row.values });
  }
  assert.deepEqual(counts, update.counts);
  assert.equal(counts.failedRun, 0);
  return { counts, values, issues, tested: rows.size };
}

export function compareReports(original, current) {
  const before = outcomes(original);
  const after = outcomes(current);
  const { revision, binaries, explicitDeclaration, tested, counts } = current;
  const changes = Object.fromEntries([...after].filter(([name, row]) => !isDeepStrictEqual(before.get(name), row)));
  const update = { revision, binaries, previous: original.binaries.typurs, explicitDeclaration,
    tested, counts, sha256: digest(after), changes };
  applyChanges(original, update);
  return update;
}

if (process.argv[1] === fileURLToPath(import.meta.url)) {
  assert.equal(process.argv.length, 4, 'Pass the earlier and later reports from corpus-declarations.mjs --values');
  const [original, current] = process.argv.slice(2).map(file => JSON.parse(readFileSync(file)));
  console.log(JSON.stringify(compareReports(original, current), null, 2));
}
