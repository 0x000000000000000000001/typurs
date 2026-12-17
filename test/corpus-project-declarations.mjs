import assert from 'node:assert/strict';
import { compilers } from '../tools/reference.mjs';
import { splitProject } from '../tools/corpus-projects.mjs';
import { compareProjectDeclarations } from '../tools/corpus-project-declarations.mjs';

const { tsc, typurs } = compilers({ project: true, script: true });
const compare = (project, compiler = typurs) => compareProjectDeclarations(tsc, compiler, project);
const files = splitProject(`// @filename: lib/model.ts
export interface Point { n: number; }
// @filename: api.ts
export interface Origin { title: string; }`);

// Simulate the output of a compiler that accepts the source. The reference
// still checks the original project and each generated declaration tree.
function output(files) {
  const script = `
    const fs = require('node:fs'), path = require('node:path');
    if (!process.argv.includes('--emitDeclarationOnly')) process.exit(0);
    const out = process.argv[process.argv.indexOf('--outDir') + 1];
    for (const [file, text] of Object.entries(JSON.parse(process.argv[1]))) {
      fs.mkdirSync(path.dirname(path.join(out, file)), { recursive: true });
      fs.writeFileSync(path.join(out, file), text);
    }
  `;
  return { path: process.execPath, args: ['-e', script, '--', JSON.stringify(files), '--project'] };
}

const declarations = {
  'lib/model.d.ts': 'export interface Point {n:number;}',
  'api.d.ts': 'export interface Origin { title: string; }',
};
assert.equal(compare(files, tsc).category, 'identical');
const result = compare(files);
assert.ok(['identical', 'normalized', 'emptyExport'].includes(result.category), JSON.stringify(result));
assert.equal(compare(files, output(declarations)).category, 'normalized');
assert.equal(compare(files, output({ ...declarations, 'lib/model.d.ts': 'export interface Point { n: string; }' })).category, 'different');
assert.equal(compare(files, output({ 'api.d.ts': declarations['api.d.ts'] })).category, 'differentPaths');
const unresolved = compare(files, output({ ...declarations, 'lib/model.d.ts': 'export interface Point { n: Missing; }' }));
assert.equal(unresolved.category, 'invalidDeclaration');
assert.match(JSON.stringify(unresolved), /TS2304/);

// Declarations shipped with the source still have to resolve after emission.
const ambient = splitProject(`// @filename: lib/input.d.ts
export interface Task { label: string }
// @filename: task.ts
import type { Task } from "./lib/input";
export declare const start: Task;`);
assert.equal(compare(ambient, tsc).category, 'identical');
// The generated and original declaration have the same relative path.
// Both must participate in the consumer check.
const collision = splitProject(`// @filename: lib.d.ts
interface Item { key: string }
// @filename: lib.ts
export type Public = Item;`);
const consumed = compare(collision, tsc);
assert.equal(consumed.category, 'identical', JSON.stringify(consumed));
const referenced = splitProject(`// @filename: library.d.ts
interface User { id: string }
// @filename: unused.d.ts
interface Bad { content: Missing }
// @filename: main.ts
/// <reference path="./library.d.ts" />
export interface Account { user: User }`);
assert.equal(compare(referenced, tsc).category, 'identical');
const broken = splitProject(`// @filename: defs.d.ts
interface Bad { content: Missing }
// @filename: main.ts
export interface API { field: Bad }`);
assert.equal(compare(broken, tsc).category, 'invalidReference');
const malicious = { ...files, units: [...files.units, {name: '../fail.ts', text: ''}] };
assert.equal(compare(malicious).category, 'failedRun');
// An unreferenced implementation must be unavailable during rechecking.
const isolated = splitProject(`// @noImplicitReferences: true
// @filename: unused.ts
export interface Hidden { n: number }
// @filename: entry.ts
export const id = 4;`);
const leaked = compare(isolated, output({ 'entry.d.ts': 'export { Hidden } from "./unused";' }));
assert.equal(leaked.category, 'invalidDeclaration');
assert.match(JSON.stringify(leaked), /TS2307/);
const invalid = splitProject(`// @filename: a.ts
export const item = 1;
// @filename: b.ts
import { item } from "./a";
const x: string = item;`);
assert.equal(compare(invalid, tsc).category, 'sourceErrors');
assert.equal(compare(invalid, output({})).category, 'referenceSourceErrors');

// A declaration tree can be well-formed even when it breaks its consumers.
// Swap in only one real source at a time, keeping siblings as declarations.
const withUsers = splitProject(`// @filename: lib/model.ts
export interface Point { n: number; }
export const origin: Point = { n: 1 };
// @filename: api.ts
import { origin } from "./lib/model.js";
export const value: number = origin.n;
// @filename: types.ts
import type { Point } from "./lib/model.js";
export const item: Point = { n: 1 };
// @filename: script.ts
type Global = import("./lib/model.js").Point;
// @filename: independent.ts
// import { origin } from "./lib/model.js";
export const value = "independent";`);
const emitted = {
  'lib/model.d.ts': 'export interface Point { n: number } export declare const origin: Point;',
  'api.d.ts': 'export declare const value: number;',
  'types.d.ts': 'import type { Point } from "./lib/model.js"; export declare const item: Point;',
  'script.d.ts': 'type Global = import("./lib/model.js").Point;',
  'independent.d.ts': 'export declare const value: "independent";',
};
const audit = (project, compiler = tsc) => compareProjectDeclarations(tsc, compiler, project, { consumers: true });
assert.ok(!('consumers' in compare(withUsers, tsc)));
assert.deepEqual(audit(ambient).consumers, []);
assert.deepEqual(audit(isolated).consumers, []);
assert.deepEqual(audit(withUsers).consumers, [
  { file: 'api.ts', reference: [], actual: [] },
  { file: 'types.ts', reference: [], actual: [] },
]);
const wrong = output({ ...emitted, 'lib/model.d.ts': emitted['lib/model.d.ts'].replace('number', 'string') });
const detected = audit(withUsers, wrong);
assert.equal(detected.category, 'different');
assert.deepEqual(detected.consumers.map(c => c.reference), [[], []]);
assert.equal(detected.consumers.length, 2);
assert.match(detected.consumers[0].actual.join(), /^emitted\/api\.ts\(2,\d+\) TS2322$/);
assert.match(detected.consumers[1].actual.join(), /^emitted\/types\.ts\(2,\d+\) TS2322$/);
const lost = audit(withUsers, output({ ...emitted, 'lib/model.d.ts': 'export interface Point { n: number }' }));
assert.equal(lost.category, 'different');
assert.match(lost.consumers[0].actual.join(), /^emitted\/api\.ts\(1,\d+\) TS2305$/);
assert.deepEqual(lost.consumers[1].actual, []);

// The other declaration may refer back to the source under test.
const cycle = splitProject(`// @filename: a.ts
import type { B } from "./b";
export interface A { next?: B }
// @filename: b.ts
import type { A } from "./a";
export interface B { next?: A }`);
assert.deepEqual(audit(cycle).consumers, [
  { file: 'a.ts', reference: [], actual: [] },
  { file: 'b.ts', reference: [], actual: [] },
]);
// The two declaration trees can each pass strict checking while exposing
// different values. Check both directions and ignore erased interfaces.
const values = splitProject(`// @filename: lib/model.ts
export interface Point { n: number; }
// @filename: api.ts
export const code: number = 1;`);
const checkValues = (source, peer = tsc) =>
  compareProjectDeclarations(tsc, peer, source, { values: true }).values;
assert.deepEqual(checkValues(values), { outcome: 'compatible', files: ['api.d.ts'], diagnostics: [] });
assert.deepEqual(checkValues(files), { outcome: 'noValues', files: [], diagnostics: [] });
const narrowed = output({ ...declarations, 'api.d.ts': 'export declare const code: 1;' });
assert.deepEqual(checkValues(values, narrowed), {
  outcome: 'different', files: ['api.d.ts'], diagnostics: ['api.d.ts left-to-right TS2322'],
});
const widened = output({ ...declarations, 'api.d.ts': 'export declare const code: string | number;' });
assert.deepEqual(checkValues(values, widened), {
  outcome: 'different', files: ['api.d.ts'], diagnostics: ['api.d.ts right-to-left TS2322'],
});
const nominal = splitProject(`// @filename: owner.ts
export class Token { private id = 0; }
// @filename: main.ts
export {};`);
assert.equal(checkValues(nominal).outcome, 'inconclusive');
assert.equal(checkValues(nominal).stage, 'reference');
const scriptOnly = splitProject(`// @filename: global.ts
interface Thing { code: string; }
// @filename: main.ts
export {};`);
assert.equal(checkValues(scriptOnly).outcome, 'noValues');
console.log('Project declarations checked for path coverage, missing dependencies and invalid signatures');
