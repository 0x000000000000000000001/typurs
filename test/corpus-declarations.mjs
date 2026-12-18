import { strict as assert } from 'node:assert';
import { applyChanges, compareReports } from '../bench/declaration-changes.mjs';
import { compilers } from '../tools/reference.mjs';
import { compareDeclarations } from '../tools/corpus-declarations.mjs';
import { standaloneSource } from '../tools/corpus-inputs.mjs';

// Files with an explicit declaration request form a disjoint sample.
// Keep the original flags and file-system exclusions in both modes.
const strict = '// @strict: true\n// @target: es2015\n';
const request = strict + '// @Declaration: true\n';
assert.ok(standaloneSource(strict));
assert.ok(!standaloneSource(strict, true));
assert.ok(standaloneSource(request + 'const x = 1;', true));
assert.ok(!standaloneSource(request));
for (const suffix of ['// @declaration: false', '// @filename: other.ts', '// @strict: false',
  '/// <reference path="other.ts" />', 'import "./other";', 'export * from "./other";']) {
  assert.ok(!standaloneSource(request + suffix, true), suffix);
}
assert.ok(!standaloneSource('// @declaration: false', true));

// Equal totals can hide one repaired declaration and one new rejection.
function snapshot(typurs, valid, refused) {
  return {
    binaries: { typurs, tsc: 'reference' }, revision: 'same', tested: 3, eligible: 3,
    counts: { markerOnly: 2, typursRejected: 1, failedRun: 0 },
    grouped: { markerOnly: ['unchanged.ts', valid] }, values: [], rejections: [],
    issues: [{ name: refused, category: 'typursRejected', diagnostics: ['case.ts(1,1) TS2322'] }],
  };
}
const earlier = snapshot('earlier', 'a.ts', 'b.ts');
const later = snapshot('later', 'b.ts', 'a.ts');
const delta = compareReports(earlier, later);
assert.deepEqual(Object.keys(delta.changes).sort(), ['a.ts', 'b.ts']);
assert.deepEqual(applyChanges(earlier, delta).counts, earlier.counts);
assert.throws(() => compareReports(earlier, snapshot('later', 'other.ts', 'a.ts')));
assert.throws(() => compareReports(earlier, { ...later, explicitDeclaration: true }));
assert.throws(() => applyChanges(earlier, { ...delta, changes: {} }));
const modified = structuredClone(delta);
modified.changes['a.ts'].diagnostics[0] = 'case.ts(2,1) TS2322';
assert.throws(() => applyChanges(earlier, modified));

const { tsc, typurs } = compilers();
const source = 'export interface Public { id: number }\nexport const point = {x : 3};\n';
const compare = (compiler, input = source) => compareDeclarations(tsc, compiler, input);
function fixture(body) {
  const script = `
    const fs = require('node:fs');
    const dir = process.argv.at(-2);
    fs.mkdirSync(dir);
    fs.writeFileSync(dir + '/case.d.ts', process.argv[1]);
  `;
  return { path: process.execPath, args: ['-e', script, '--', body] };
}

assert.equal(compare(tsc).category, 'identical');
assert.equal(compare(typurs, 'namespace Private { export const id = 1; }').category, 'markerOnly');
assert.equal(compare(fixture('export {};')).category, 'different');
const printed = 'export interface Public { id: number }\nexport declare const point: { x : number };';
assert.ok(['normalized', 'identical', 'emptyExport'].includes(compare(typurs).category));
assert.equal(compare(fixture(printed)).category, 'normalized');
assert.equal(compare(fixture(printed + '\nexport {};')).category, 'emptyExport');
assert.equal(compare(fixture('export declare const point: { x : number };')).category, 'different');
const broken = compare(fixture('export declare const x: UnknownName;'));
assert.equal(broken.category, 'invalidDeclaration');
assert.deepEqual(broken.diagnostics, ['actual/case.d.ts(1,25) TS2304']);
assert.equal(compare(fixture('export interface Broken {')).category, 'invalidDeclaration');
const bad = 'export const x: string = 0;';
const rejected = compare(tsc, bad);
assert.equal(rejected.category, 'bothRejected');
assert.deepEqual(rejected.rejection.expected, rejected.rejection.actual);
assert.deepEqual(rejected.rejection.expected, { status: 1, diagnostics: ['case.ts(1,14) TS2322'] });
const divergent = compare({
  path: process.execPath,
  args: ['-e', 'console.error("case.ts(1,10): error TS1234: other"); process.exit(2)', '--'],
}, bad);
assert.equal(divergent.category, 'bothRejected');
assert.deepEqual(divergent.rejection.expected, rejected.rejection.expected);
assert.deepEqual(divergent.rejection.actual, { status: 2, diagnostics: ['case.ts(1,10) TS1234'] });
assert.equal(compare(fixture('export {};'), 'export const x: string = 0;').category, 'referenceRejected');
assert.equal(compare({ path: process.execPath, args: ['-e', 'process.exit(1)', '--'] }).category, 'failedRun');
console.log('Declaration probe checks consumers, missing types, different APIs and failed processes');

const api = (compiler, input = source) => compareDeclarations(tsc, compiler, input, { values: true });
assert.equal(api(tsc).values.outcome, 'compatible');
assert.equal(api(fixture(printed)).values.outcome, 'compatible');
assert.equal(api(tsc, 'export type Id = string;').values.outcome, 'noValues');
assert.equal(api(tsc, 'export {};').values, undefined);
const missing = api(fixture('export {};'));
assert.equal(missing.values.outcome, 'different');
assert.deepEqual(missing.values.files, ['case.d.ts']);
assert.match(missing.values.diagnostics.join('\n'), /right-to-left/);
const changed = api(fixture('export declare const amount: number;'), 'export const amount = 5 as const;');
assert.equal(changed.values.outcome, 'different');
assert.deepEqual(changed.values.diagnostics, ['case.d.ts right-to-left TS2322']);
const unique = api(tsc, 'export declare const identity: unique symbol;');
assert.equal(unique.values.outcome, 'inconclusive');
assert.equal(unique.values.stage, 'reference');
assert.equal(api(fixture('export const v: Missing;')).values, undefined);
console.log('Standalone declarations checked for exported values, independent controls and empty modules');
