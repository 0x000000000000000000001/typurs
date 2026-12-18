// Exercise the oracle itself, including invalid JS and stale outputs.
import assert from 'node:assert/strict';
import { execFileSync } from 'node:child_process';
import { fileURLToPath } from 'node:url';
import { mkdtempSync, writeFileSync, rmSync, readdirSync } from 'node:fs';
import { join } from 'node:path';
import { tmpdir } from 'node:os';
import { compilers } from '../tools/reference.mjs';
import { compareEmit } from '../tools/corpus-emit.mjs';

const { tsc, typurs } = compilers();
const cwd = mkdtempSync(join(tmpdir(), 'typurs-emit-check-'));

// The stub writes its argument verbatim. It does not evaluate the module.
function stub(source) {
  const script = `
    const fs = require('node:fs');
    const dir = process.argv.at(-2);
    fs.mkdirSync(dir);
    fs.writeFileSync(dir + '/case.js', process.argv[1]);
  `;
  return { path: process.execPath, args: ['-e', script, '--', source] };
}
function compare(reference, tool) {
  const result = compareEmit(reference, tool, cwd, 'case.ts');
  assert.deepEqual(readdirSync(cwd), ['case.ts']);
  return result.category;
}
try {
  writeFileSync(join(cwd, 'case.ts'), '// comment\nexport const g: number = 1;\n');
  assert.ok(['normalized', 'identical'].includes(compare(tsc, typurs)));
  assert.equal(compare(tsc, tsc), 'identical');
  assert.equal(compare(tsc, stub('  export const g = 1;  ')), 'normalized');
  assert.equal(compare(tsc, stub('export const g = 2;')), 'different');
  assert.equal(compare(tsc, stub('export const = 1;')), 'invalidJs');
  // A failure in the secondary printer must not hide the original
  // reference parse error, even if the other compiler emitted valid JS.
  const unparsed = compareEmit(stub('export {}{}('), tsc, cwd, 'case.ts');
  assert.equal(unparsed.category, 'unparsedReference');
  assert.equal(unparsed.textComparison, 'failedEmit');
  assert.ok(unparsed.reason && unparsed.reprintError);
  assert.deepEqual(readdirSync(cwd), ['case.ts']);

  // Both compilers must receive an explicit ESNext target. Reprinting
  // still verifies the decorator on hosts that cannot parse its syntax.
  writeFileSync(join(cwd, 'case.ts'), 'declare function d(fn: Function): void; export class Box { @d run() {} }');
  const decorated = compareEmit(tsc, typurs, cwd, 'case.ts');
  assert.ok(['normalized', 'identical'].includes(decorated.textComparison ?? decorated.category));
  assert.deepEqual(readdirSync(cwd), ['case.ts']);

  writeFileSync(join(cwd, 'case.ts'), 'export class Box { accessor value = 2; }');
  for (const [source, expected] of [
    ['export class Box{accessor value=2;}', 'normalized'],
    ['export class Box { accessor value = 1; }', 'different'],
    ['export class Box { value = 2; }', 'different'],
  ]) {
    const report = compareEmit(tsc, stub(source), cwd, 'case.ts');
    if (report.category === 'unparsedReference') {
      assert.ok(report.reason);
      assert.equal(report.textComparison, expected);
    } else assert.equal(report.category, expected);
    assert.deepEqual(readdirSync(cwd), ['case.ts']);
  }
  assert.equal(compare(tsc, { path: process.execPath, args: ['-e', 'process.exit(1)', '--'] }), 'failedEmit');
  const inert = stub('throw new Error("the verifier must only parse");');
  assert.equal(compare(inert, inert), 'identical');
  for (const body of [
    'export const item = <{id: number}> {id: 4};',
    'export const get = <() => number>function () { return 7; };',
    'export const make = () => <{ok: boolean}>{ ok: true };',
    'export const make = () => (<{ok: boolean}>{ ok: true });',
    'export class Box { constructor(public n: number) {} }',
    'export class Base {} export class Item extends Base { constructor(public id: number){ super(); } }',
    'export namespace X { export let n = 1; export function inc() { return ++n; } }',
    'export namespace X { const X_1 = 1; export const X = X_1; }',
  ]) {
    writeFileSync(join(cwd, 'case.ts'), body);
    assert.ok(['normalized', 'identical'].includes(compare(tsc, typurs)), body);
  }
  // Both reports have the same number of issues. The emitter fixed a
  // difference, introduced another and exchanged two accepted inputs.
  function report(name, rejected, issues) {
    const file = join(cwd, name + '.json');
    const counts = { identical: 0, normalized: 1, different: 0, invalidJs: 0, failedEmit: 0 };
    for (const [, category] of issues) ++counts[category];
    writeFileSync(file, JSON.stringify({
      eligible: 5, tested: 5, binaries: {tsc: 'reference', typurs: name},
      stats: {validMatch: 4, errorMatch: 0, falseAccept: 0, falseReject: 1,
        differentDiagnostics: 0, failedRun: 0, failedReference: 0},
      mismatches: [{name: rejected, category: 'falseReject', expected: {status: 0, diagnostics: []},
        actual: {status: 2, diagnostics: ['case.ts(1,1) TS2351']}}],
      emission: {node: process.version, counts, issues: issues.map(([name, category]) => ({ name, category }))},
    }));
    return file;
  }
  const previous = report('previous', 'e', [['a','different'], ['b','different'], ['c','invalidJs']]);
  const current = report('current', 'b', [['c','failedEmit'], ['d','different'], ['e','different']]);
  const script = fileURLToPath(new URL('../tools/compare-corpus.mjs', import.meta.url));
  const result = JSON.parse(execFileSync(process.execPath, [script, previous, current], {encoding: 'utf8'}));
  assert.deepEqual(result.improvements, ['e']);
  assert.deepEqual(result.regressions, ['b']);
  assert.deepEqual(result.emission, {
    fixed: ['a'], regressions: ['d'], newDifferences: ['e'], noLongerEmitted: ['b'], changed: ['c'],
  });
  assert.deepEqual(result.diagnostics.extra, { previous: 1, current: 1, added: 1, removed: 1 });

  // Identical totals can conceal the loss of one expected error. Count
  // duplicate diagnostics separately, including those at the same offset.
  const one = 'case.ts(2,5) TS2322', two = 'case.ts(2,6) TS2322';
  function mismatch(path, diagnostics) {
    writeFileSync(path, JSON.stringify({
      eligible: 1, tested: 1, binaries: {tsc: 'reference', typurs: path},
      stats: {validMatch: 0, errorMatch: 0, falseAccept: 0, falseReject: 0,
        differentDiagnostics: 1, failedRun: 0, failedReference: 0},
      mismatches: [{name: 'input', category: 'differentDiagnostics',
        expected: {status: 2, diagnostics: [one, one, two]}, actual: {status: 2, diagnostics}}],
    }));
  }
  mismatch(previous, [one, one, one]);
  mismatch(current, [one, two, two]);
  const same = JSON.parse(execFileSync(process.execPath, [script, previous, current], {encoding: 'utf8'}));
  assert.equal(same.lost, 0);
  assert.equal(same.gained, 0);
  assert.deepEqual(same.improvements, []);
  assert.deepEqual(same.diagnostics, {
    missing: { previous: 1, current: 1, added: 1, removed: 1 },
    extra: { previous: 1, current: 1, added: 1, removed: 1 },
    newlyMissing: [{ name: 'input', message: one, count: 1 }],
  });
  assert.deepEqual(same.rejectedDifferences, { missingOnly: 0, extraOnly: 0, locationsOnly: 1, mixed: 0 });
  for (const [messages, key] of [
    [[one, two], 'missingOnly'],
    [[one, one, two, two], 'extraOnly'],
    [[one, one, 'case.ts(2,6) TS2345'], 'mixed'],
  ]) {
    mismatch(current, messages);
    const report = JSON.parse(execFileSync(process.execPath, [script, previous, current], { encoding: 'utf8' }));
    assert.equal(report.rejectedDifferences[key], 1);
    assert.equal(Object.values(report.rejectedDifferences).reduce((a, b) => a + b), 1);
  }
  assert.deepEqual(result.rejectedDifferences, { missingOnly: 0, extraOnly: 0, locationsOnly: 0, mixed: 0 });
  console.log('Corpus emission checks distinguish syntax errors, output differences and failed runs');
} finally {
  rmSync(cwd, { recursive: true, force: true });
}
