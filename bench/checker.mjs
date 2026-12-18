// Test sparse and dense namespace use with local export lists, then vary
// how often adjacent keys share a type without changing the result size.
import assert from 'node:assert/strict';
import { fileURLToPath } from 'node:url';
import { runImportCases } from './imports.mjs';
import { namespaceArgs, namespaceControl, namespaceSources } from './namespaces.mjs';
import { globals } from './workload.mjs';

export const checkerCases = [
  ...[1, 32, 512].map(uses => ({ width: 512, users: 32, uses })),
  ...[1, 16, 256].map(group => ({ width: 512, group })),
];

export function checkerWorkload({ width, users, uses, group }) {
  if (users) {
    const files = namespaceSources(width, users, uses, true);
    return { files, control: namespaceControl(users, uses) };
  }
  assert.equal(width % (2 * group), 0);
  const fields = Array.from({ length: width }, (_, index) =>
    '  k' + index + ': Column<' + (Math.floor(index / group) % 2 ? 'Hidden' : 'Visible') + '>;');
  const last = width - group - 1;
  const lines = [
    'type Visible = "show"; type Hidden = "hide";',
    'interface Column<T> { mode: T }',
    'interface Display { mode: Visible }',
    'type Keys<T> = { [K in keyof T as T[K] extends Display ? K : never]: K };',
    'interface Row {', ...fields, '}',
    'declare const keys: Keys<Row>;',
    'const first: "k0" = keys.k0;',
    `const last: "k${last}" = keys.k${last};`,
    `declare const hidden: "k${width - 1}" extends keyof Keys<Row> ? true : false;`,
    'const excluded: false = hidden;',
  ];
  const text = 'const wrong: "other" = last;\nconst included: true = hidden;\n';
  const diagnostics = [1, 2].map(n => `main.mts(${lines.length + n},7) TS2322`);
  return {
    files: { 'globals.ts': globals, 'main.mts': lines.join('\n') + '\n' },
    control: { text, diagnostics },
  };
}

if (process.argv[1] === fileURLToPath(import.meta.url)) {
  const args = process.argv.slice(2);
  const smoke = args.includes('--smoke');
  const previous = args.filter(arg => arg !== '--smoke');
  assert.ok(previous.length === 1 && !previous[0].startsWith('--') && args.length === (smoke ? 2 : 1),
    'Usage: node bench/checker.mjs [--smoke] previous-binary');
  const report = runImportCases({ before: previous[0], smoke, cases: checkerCases,
    workload: checkerWorkload, args: namespaceArgs, mode: 'checker' });
  if (smoke) console.log('Namespace exports and mapped key filters passed positive and negative checks.');
  else console.log(JSON.stringify(report, null, 2));
}
