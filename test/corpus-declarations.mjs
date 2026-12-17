import { strict as assert } from 'node:assert';
import { compilers } from '../tools/reference.mjs';
import { compareDeclarations } from '../tools/corpus-declarations.mjs';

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
assert.equal(compare(tsc, 'export const x: string = 0;').category, 'bothRejected');
assert.equal(compare(fixture('export {};'), 'export const x: string = 0;').category, 'referenceRejected');
assert.equal(compare({ path: process.execPath, args: ['-e', 'process.exit(1)', '--'] }).category, 'failedRun');
console.log('Declaration probe checks consumers, missing types, different APIs and failed processes');
