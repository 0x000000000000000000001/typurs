import assert from 'node:assert/strict';
import { mkdirSync, mkdtempSync, readdirSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { dirname, join } from 'node:path';
import { compilers } from '../tools/reference.mjs';
import { compareProjectEmit } from '../tools/corpus-project-emit.mjs';

const scratch = mkdtempSync(join(tmpdir(), 'typurs-project-emit-'));
const cwd = join(scratch, 'source');
const { tsc, typurs } = compilers({ project: true, script: true });

function project(files, roots = Object.keys(files)) {
  rmSync(cwd, { force: true, recursive: true });
  for (const [file, text] of Object.entries(files)) {
    const path = join(cwd, file);
    mkdirSync(dirname(path), { recursive: true });
    writeFileSync(path, text);
  }
  writeFileSync(join(cwd, 'tsconfig.json'), JSON.stringify({ files: roots,
    compilerOptions: { strict: true, target: 'esnext', module: 'esnext', types: [], skipLibCheck: true } }));
}

// The fake compiler writes the requested paths verbatim. It does not
// evaluate the code. Reprinting always uses the real reference compiler.
function stub(files) {
  const script = `
    const fs = require('node:fs'), path = require('node:path');
    const dir = process.argv[process.argv.indexOf('--outDir') + 1];
    for (const [name,text] of Object.entries(JSON.parse(process.argv[1]))) {
      const file = path.join(dir,name);
      fs.mkdirSync(path.dirname(file),{ recursive: true });
      fs.writeFileSync(file,text);
    }
  `;
  return { path: process.execPath, args: ['-e', script, '--', JSON.stringify(files), '--project'] };
}

function compare(tool = typurs, reference = tsc) {
  const result = compareProjectEmit(reference, tool, cwd, 'tsconfig.json');
  assert.deepEqual(readdirSync(scratch), ['source']);
  return result;
}
function match() {
  const result = compare();
  assert.ok(['normalized', 'identical'].includes(result.category), JSON.stringify(result));
}

try {
  const left = 'src/a/index.js', right = 'src/b/index.js';
  const moduleA = 'export const a = 1;';
  const moduleB = 'export const b = 2;';
  const files = { [left]: moduleA, [right]: moduleB };
  project({ 'src/a/index.ts': moduleA, 'src/b/index.ts': moduleB, 'src/types.d.ts': 'type N = number;' });
  match();
  assert.equal(compare(tsc).category, 'identical');
  assert.equal(compare(stub({ ...files, [left]: 'export const a=1; // comment' })).category, 'normalized');
  assert.deepEqual(compare(stub({ [left]: moduleA, 'index.js': moduleB })),
    { category: 'differentPaths', missing: [right], extra: ['index.js'] });
  assert.deepEqual(compare(stub({ ...files, [right]: moduleA })), { category: 'different', files: [right] });
  assert.equal(compare(stub({ ...files, [left]: 'export let =' })).category, 'invalidJs');
  assert.equal(compare(stub({}), stub({})).category, 'noOutput');
  project({ 'source.ts': 'export const y = 1;', 'x.ts': 'import.defer("./source");' });
  const unsupported = compare(stub({
    'x.js': '"use strict"; import.defer( "./source" );', 'source.js': 'export const y = 1;',
  }));
  if (unsupported.category === 'unparsedReference') assert.equal(unsupported.textComparison, 'normalized');
  else assert.equal(unsupported.category, 'normalized');
  const inert = stub({ 'x.js': 'throw new Error("never execute");' });
  assert.equal(compare(inert, inert).category, 'identical');
  project({ 'script.ts': 'var x = 1;', 'unused.ts': 'export const y = 2;' }, ['script.ts']);
  match();
  assert.equal(compare(stub({ 'script.js': 'var x = 1;' })).category, 'different');
  assert.equal(compare(stub({ 'script.js': '/* hello */ "use strict";var x=1;' })).category, 'normalized');
  project({
    'values.ts': 'export default 0; export const x = 1, y = 2, z = 3; export type T = number;',
    'main.ts': `import unused, { x, y, } from "./values";
      import { z, type T, } from "./values";
      import { x as item, y as gone } from "./values";
      (x as number);
      (item satisfies number);
      const n: T = z;
      function f() { (x as unknown); }
      export { n, f };`,
  });
  match();
  project({ 'groups.ts': `declare let obj: { value?: string };
    declare function read(): typeof obj;
    const a = typeof(obj as any).value;
    const b = typeof (obj satisfies object);
    const c = void (read() as any).value;
    const d = delete(obj as any).value;
    const e = typeof (read() && read() as any);
    const f = typeof ((obj as any)?.value as any).length;
    const g = typeof
      (obj as any).value;` });
  match();
  console.log('Project JavaScript comparison checks paths, syntax, strict directives and reprinted outputs');
} finally {
  rmSync(scratch, { recursive: true, force: true });
}
