// Vary the number of declarations visited by each client while keeping
// the producer and the number of checked expressions per client fixed.
import assert from 'node:assert/strict';
import { fileURLToPath } from 'node:url';
import { globals } from './workload.mjs';
import { importArgs, runImportCases } from './imports.mjs';

export const namespaceArgs = {
  tsc: ['--skipLibCheck', ...importArgs.tsc],
  typurs: ['--skipLibCheck', ...importArgs.typurs],
};
export const namespaceCases = [1, 32].flatMap(users =>
  [1, 32, 512].map(uses => ({ width: 512, users, uses })));

export function namespaceSources(width, users, uses, localExports = false) {
  assert.ok([width, users, uses].every(n => Number.isSafeInteger(n) && n > 0) && uses <= width);
  const files = { 'globals.ts': globals };
  files['catalog.d.ts'] = Array.from({ length: width }, (_, i) =>
    `export interface Item${i} { id: ${i} }\n`).join('');
  const main = [];
  for (let user = 0; user < users; ++user) {
    // Each client reads a distinct window of the same namespace. The
    // window wraps around so dense clients still reference every member.
    const start = Math.floor(width * user / users);
    const item = index => (start + index) % width;
    const fields = Array.from({ length: uses }, (_, i) =>
      `  slot${i}: Catalog.Item${item(i)};\n`).join('');
    files[`client${user}.d.ts`] = 'import type * as Catalog from "./catalog";\n' +
      (localExports ? '' : 'export ') + 'interface View {\n' + fields + '}\n' +
      (localExports ? 'export { View };\n' : '');
    const slot = user % uses;
    main.push(`import type { View as V${user} } from "./client${user}";`,
      `declare const view${user}: V${user};`,
      `const id${user}: ${item(slot)} = view${user}.slot${slot}.id;`);
  }
  files['main.mts'] = main.join('\n') + '\n';
  return files;
}

export function namespaceControl(users, uses) {
  const lines = [...new Set([0, 0.5, 1].map(f => {
    const user = Math.min(users - 1, Math.floor(f * users));
    const slot = Math.min(uses - 1, Math.floor(f * uses));
    return `const bad${user}_${slot}: -1 = view${user}.slot${slot}.id;\n`;
  }))];
  const diagnostics = lines.map((_, i) => `main.mts(${3 * users + i + 1},7) TS2322`);
  return { text: lines.join(''), diagnostics: diagnostics.sort() };
}

function workload({ width, users, uses }) {
  return { files: namespaceSources(width, users, uses), control: namespaceControl(users, uses) };
}

if (process.argv[1] === fileURLToPath(import.meta.url)) {
  const args = process.argv.slice(2);
  const smoke = args.includes('--smoke');
  const previous = args.filter(arg => arg !== '--smoke');
  assert.ok(previous.length === 1 && !previous[0].startsWith('--') && args.length === (smoke ? 2 : 1),
    'Usage: node bench/namespaces.mjs [--smoke] previous-binary');
  const report = runImportCases({ before: previous[0], smoke, cases: namespaceCases,
    workload, args: namespaceArgs, mode: 'namespaces' });
  if (smoke) console.log('Namespace imports and negative controls passed');
  else console.log(JSON.stringify(report, null, 2));
}
