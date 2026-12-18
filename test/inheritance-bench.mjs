import assert from 'node:assert/strict';
import {
  inheritanceCases, inheritanceControl, inheritanceSources, smokeInheritance,
  objectCases, objectControl, objectSources, smokeObjects, smokeIntersections,
} from '../bench/inheritance.mjs';
import { intersectionCases, intersectionControl, intersectionSources } from '../bench/intersections.mjs';

for (const width of inheritanceCases) {
  const sources = inheritanceSources(width);
  const fields = [...sources['wide.d.ts'].matchAll(/(base|own|extra)\d+: number;/g)];
  assert.equal(new Set(fields.map(([field]) => field)).size, width * 3);
  const { text, diagnostics } = inheritanceControl(width);
  assert.equal(diagnostics.length, 3);
  for (const prefix of ['base', 'own', 'extra']) {
    assert.ok(sources['read.ts'].includes('child.' + prefix));
    assert.ok(text.includes('child.' + prefix));
  }
}
smokeInheritance(process.env.TYPURS || 'bin/typurs');
console.log('Inherited and merged fields passed positive and negative checks');

for (const { width, order } of objectCases) {
  const sources = objectSources(width, order);
  const names = text => Array.from(text.matchAll(/(p[0-9]+): /g), m => m[1]);
  const declared = names(sources['wide.d.ts']);
  const actual = names(sources['read.ts']);
  assert.equal(new Set(declared).size, width);
  assert.deepEqual(actual, order === 'forward' ? declared : declared.toReversed());
  const { text, diagnostics } = objectControl(width, order);
  assert.equal(diagnostics.length, 4);
  assert.ok(text.includes(actual.at(-1) + ': "invalid"'));
  for (const i of [0, width / 2, width - 1]) assert.ok(text.includes('x.' + declared[i] + ';'));
}
smokeObjects(process.env.TYPURS || 'bin/typurs');
console.log('Wide object literals passed both property orders and negative controls');

for (const { width, keys } of intersectionCases) {
  const sources = intersectionSources(width, keys);
  const [left, right] = sources['wide.d.ts'].split('type Right');
  const names = text => Array.from(text.matchAll(/([ab]\d+): number/g), m => m[1]);
  const first = names(left);
  const second = names(right);
  assert.equal(first.length, width);
  assert.equal(second.length, width);
  assert.equal(new Set([...first, ...second]).size, keys === 'shared' ? width : width * 2);
  if (keys === 'shared') assert.deepEqual(first, second.toReversed());
  assert.equal(intersectionControl().diagnostics.length, 2);
}
smokeIntersections(process.env.TYPURS || 'bin/typurs');
console.log('Wide intersections passed both name distributions and negative controls');
