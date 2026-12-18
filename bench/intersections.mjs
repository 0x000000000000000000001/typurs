import assert from 'node:assert/strict';
import { globals } from './workload.mjs';

export const intersectionCases = [8, 64, 512, 2048, 4096].flatMap(width =>
  ['distinct', 'shared'].map(keys => ({ width, keys })));

// Both shapes carry the discriminant last. Reverse the second declaration
// so matching by declaration position is insufficient when names overlap.
export function intersectionSources(width, keys) {
  assert.ok(keys === 'distinct' || keys === 'shared');
  const indices = Array.from({ length: width }, (_, i) => i);
  const fields = (prefix, order) => order.map(i => '  ' + prefix + i + ': number;\n').join('');
  return {
    'globals.ts': globals,
    'wide.d.ts': `type Left = {
${fields('a', indices)}  value: string;
  kind: "open";
};
type Right<K> = {
${fields(keys === 'shared' ? 'a' : 'b', indices.toReversed())}  kind: K;
};
type Keep<T> = T extends { value: string } ? 1 : 0;
`,
    'read.ts': 'const ok: Keep<Left & Right<"open">> = 1;\n',
  };
}

export function intersectionControl() {
  // A contradictory tag reduces the intersection to never. A compatible
  // tag preserves the required value and selects the positive branch.
  const text = `const conflict: Keep<Left & Right<"closed">> = 1;
const wrong: Keep<Left & Right<"open">> = 0;
`;
  return { text, diagnostics: ['read.ts(2,7) TS2322', 'read.ts(3,7) TS2322'] };
}
