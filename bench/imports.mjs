// Isolate the cost of accumulating import clauses. The source grows with
// the number of aliases. Compare imports from a small set of shared files
// with imports from distinct files, holding the number of clauses fixed.
import assert from 'node:assert/strict';
import { mkdtempSync, rmSync, readFileSync, writeFileSync } from 'node:fs';
import { cpus, tmpdir } from 'node:os';
import { join, resolve } from 'node:path';
import { fileURLToPath } from 'node:url';
import { check, compilers, revision } from '../tools/reference.mjs';
import { sha256, hashInputs } from './hash.mjs';
import { globals } from './workload.mjs';
import { summary } from './stats.mjs';

const flags = ['--ignoreConfig', '--noEmit', '--strict', '--module', 'esnext',
  '--target', 'esnext', '--pretty', 'false', '--moduleDetection', 'legacy'];
export const importArgs = { tsc: [...flags, '--noLib', 'globals.ts'], typurs: [...flags, 'globals.ts'] };
export const importCases = [16, 128, 512, 1024].flatMap(width =>
  [...new Set([16, width])].map(modules => ({ width, modules })));

export function importSources(width, modules) {
  const files = { 'globals.ts': globals };
  const steps = [];
  for (let i = 0; i < width; ++i) {
    const id = i % modules;
    files[`dep${id}.mts`] = `export const id = ${id} as const;\nexport class Box { id: ${id} = id; }\n`;
    steps.push(`import { id as n${i}, Box as B${i} } from "./dep${id}.mjs";`);
  }
  for (let i = width - 1; i >= 0; --i) steps.push(`const r${i}: B${i} = { id: n${i} };`);
  files['main.mts'] = steps.join('\n') + '\n';
  return files;
}

export function importControl(width) {
  // Probe the type side at the start, the value side in the middle and
  // both at the end. Use an impossible literal, independent of file count.
  const text = `const first: B0 = { id: -1 };
const middle: -1 = n${width / 2};
const last: B${width - 1} = { id: n0 };
`;
  const diagnostics = [text.indexOf('id:') + 1, 7, text.split('\n')[2].indexOf('id:') + 1].map((column, i) =>
    `main.mts(${2 * width + i + 1},${column}) TS2322`);
  return { text, diagnostics: diagnostics.sort() };
}

// Hold the producer fixed across clients of the same width. An odd
// stride visits every member of these power-of-two export sets before
// reusing a member. Every clause creates its own local name.
export const exportCases = [32, 1024].flatMap(width =>
  [1, 32, 512].map(uses => ({ width, uses })));

export function exportSources(width, uses) {
  const producer = Array.from({ length: width }, (_, i) =>
    `export const item${i} = ${i} as const;`);
  const client = [];
  for (let i = 0; i < uses; i++) {
    const id = (17 * i + Math.floor(width / 2)) % width;
    client.push(`import { item${id} as v${i} } from "./producer.mjs";`,
      `const value${i}: ${id} = v${i};`);
  }
  return {
    'globals.ts': globals,
    'producer.mts': producer.join('\n') + '\n',
    'main.mts': client.join('\n') + '\n',
  };
}

export function exportControl(uses) {
  const names = [...new Set([0, Math.floor(uses / 2), uses - 1])];
  const text = names.map(i => `const bad${i}: -1 = v${i};\n`).join('');
  const diagnostics = names.map((_, i) => `main.mts(${2 * uses + i + 1},7) TS2322`);
  return { text, diagnostics: diagnostics.sort() };
}

function importWorkload(dimensions) {
  const { width, modules, uses } = dimensions;
  const exportsMode = uses !== undefined;
  const files = exportsMode ? exportSources(width, uses) : importSources(width, modules);
  const control = exportsMode ? exportControl(uses) : importControl(width);
  return { files, control };
}

function exercise(dimensions, tools, smoke, { files, control }, args, mode) {
  const cwd = mkdtempSync(join(tmpdir(), 'typurs-imports-'));
  const diskHash = () => hashInputs(Object.keys(files), name => readFileSync(join(cwd, name)));
  const run = name => check({ path: tools[name].path, args: name === 'tsc' ? args.tsc : args.typurs }, cwd, 'main.mts');
  const positive = name => {
    const { ms, result } = run(name);
    assert.deepEqual(result, { status: 0, diagnostics: [] }, name);
    return ms;
  };
  const names = ['tsc', 'typurs', 'before'];
  try {
    for (const [file, text] of Object.entries(files)) writeFileSync(join(cwd, file), text);
    const { text, diagnostics } = control;
    const invalid = { ...files, 'main.mts': files['main.mts'] + text };
    const controlInput = hashInputs(Object.keys(invalid), name => invalid[name]);
    writeFileSync(join(cwd, 'main.mts'), invalid['main.mts']);
    const expected = { status: 2, diagnostics };
    for (const name of names) assert.deepEqual(run(name).result, expected, name);
    assert.equal(diskHash(), controlInput);
    writeFileSync(join(cwd, 'main.mts'), files['main.mts']);
    const input = hashInputs(Object.keys(files), name => files[name]);
    if (smoke) {
      for (const name of names) positive(name);
      assert.equal(diskHash(), input);
      return;
    }
    // Each binary runs first, second and third twice per series.
    const series = [names, names.toReversed()].map(order => {
      for (const name of order) positive(name);
      const samples = Object.fromEntries(order.map(name => [name, []]));
      for (let round = 0; round < 6; ++round) {
        for (const i of [0, 1, 2]) {
          const name = order[(i + round) % 3];
          samples[name].push(positive(name));
        }
      }
      return Object.fromEntries(order.map(name => [name, summary(samples[name])]));
    });
    assert.equal(diskHash(), input);
    return { ...dimensions, input, ...(mode ? { controlInput } : {}), diagnostics, series };
  } finally { rmSync(cwd, { force: true, recursive: true }); }
}

export function parseImportArgs(args) {
  const previous = args.filter(arg => arg !== '--exports');
  const exportsMode = args.includes('--exports');
  assert.ok(previous.length === 1 && !previous[0].startsWith('--') && args.length === (exportsMode ? 2 : 1),
    'Usage: node bench/imports.mjs [--exports] previous-binary');
  return { before: previous[0], exportsMode };
}

export function smokeImports(args) {
  measure(parseImportArgs(args), true);
}

function measure({ before, exportsMode }, smoke = false) {
  const cases = exportsMode ? exportCases : smoke ? importCases.slice(0, 2) : importCases;
  return runImportCases({ before, smoke, cases, workload: importWorkload, args: importArgs,
    mode: exportsMode ? 'exports' : undefined });
}

// Keep controls, process order and timing identical across module workloads.
export function runImportCases({ before, smoke, cases, workload, args, mode }) {
  const tools = { ...compilers(), before: { path: resolve(before) } };
  const run = dimensions => exercise(dimensions, tools, smoke, workload(dimensions), args, mode);
  if (smoke) {
    for (const dimensions of cases) run(dimensions);
    return;
  }
  const signatures = () => Object.fromEntries(Object.entries(tools).map(([k, v]) => [k, sha256(readFileSync(v.path))]));
  const binaries = signatures();
  assert.equal(new Set(Object.values(binaries)).size, 3);
  const runs = cases.map(run);
  assert.deepEqual(binaries, signatures());
  return { revision, binaries, args, cpu: cpus()[0].model, rounds: 6, warmupRounds: 1, ...(mode ? { mode } : {}), runs };
}

if (process.argv[1] === fileURLToPath(import.meta.url)) {
  console.log(JSON.stringify(measure(parseImportArgs(process.argv.slice(2))), null, 2));
}
