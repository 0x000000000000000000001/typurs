import assert from 'node:assert/strict';
import { mkdirSync, mkdtempSync, readdirSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { dirname, join } from 'node:path';
import { fileURLToPath, pathToFileURL } from 'node:url';
import { globals } from '../bench/workload.mjs';
import { check, compilers } from './reference.mjs';

// Each report resolves the same model through an ESM .js import. The first
// and last reports are also imported by the entry point; the rest are roots
// discovered only through the project glob.
export function projectFiles(modules, rows, minimal, negative) {
  if (!Number.isSafeInteger(modules) || modules < 2) throw new Error('Need at least two reports');
  if (!Number.isSafeInteger(rows) || rows < 1) throw new Error('Need at least one row per report');
  const files = {
    'tsconfig.json': JSON.stringify({
      compilerOptions: { strict: true, skipLibCheck: true, pretty: false,
        target: 'esnext', module: 'esnext', rootDir: 'src' },
      include: ['src/**/*.ts'], exclude: ['src/ignored'],
    }),
    'src/ignored/broken.ts': 'const excluded: string = 7;\n',
    'src/model.ts': `export interface Entry { amount: number; label: string; }
export function describe(item: Entry, limit: number): string {
  return item.amount > limit ? item.label : "low";
}
`,
    'src/main.ts': `import { status0 as first } from "./reports/part0.js";
import { status${rows - 1} as last } from "./reports/part${modules - 1}.js";
export const report = first + "/" + last;
`,
  };
  if (minimal) files['src/globals.ts'] = globals;
  for (let part = 0; part < modules; part++) {
    const lines = ['import { type Entry as Row, describe as classify } from "../model.js";'];
    for (let i = 0; i < rows; i++) {
      const bad = negative && part === modules - 1 && i === rows - 1;
      lines.push(`const row${i}: Row = { amount: ${(part + i) % 17}, label: "high" };`);
      lines.push(`export const status${i}: string = classify(row${i}, ${bad ? '"bad"' : '3'});`);
    }
    files[`src/reports/part${part}.ts`] = lines.join('\n') + '\n';
  }
  return files;
}

export function writeInputs(dir, files) {
  for (const [file, text] of Object.entries(files)) {
    const path = join(dir, file);
    mkdirSync(dirname(path), { recursive: true });
    writeFileSync(path, text);
  }
}

async function testProject(dir) {
  const pair = compilers({ project: true });
  const config = 'tsconfig.json';
  const negative = projectFiles(3, 4, false, true);
  writeInputs(dir, negative);
  const expected = check(pair.tsc, dir, config).result;
  assert.equal(expected.status, 2);
  assert.equal(expected.diagnostics.length, 1);
  assert.match(expected.diagnostics[0], /^src\/reports\/part2\.ts\(9,\d+\) TS2345$/);
  assert.deepEqual(check(pair.typurs, dir, config).result, expected);

  writeInputs(dir, { ...projectFiles(3, 4, false, false), 'package.json': '{"type":"module"}' });
  const outputs = {};
  for (const [tool, compiler] of Object.entries(pair)) {
    const args = ['--outDir', tool, ...compiler.args.filter(option => option !== '--noEmit')];
    const { result } = check({ ...compiler, args }, dir, config);
    assert.deepEqual(result, { status: 0, diagnostics: [] });
    const output = join(dir, tool);
    const files = readdirSync(output, { recursive: true }).filter(f => f.endsWith('.js')).sort();
    const { report } = await import(pathToFileURL(join(output, 'main.js')).href);
    outputs[tool] = { files, report };
  }
  assert.equal(outputs.tsc.report, 'low/high');
  assert.equal(outputs.tsc.files.length, 5);
  assert.deepEqual(outputs.typurs, outputs.tsc);
  console.log('Project matches TypeScript 7 on imported call diagnostics, output tree and runtime report');
}

if (process.argv[1] === fileURLToPath(import.meta.url)) {
  const dir = mkdtempSync(join(tmpdir(), 'typurs-project-'));
  try {
    await testProject(dir);
  } finally {
    rmSync(dir, { recursive: true, force: true });
  }
}
