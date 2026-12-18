import assert from 'node:assert/strict';
import { mkdtempSync, readFileSync, rmSync, writeFileSync } from 'node:fs';
import { cpus, tmpdir } from 'node:os';
import { join, resolve } from 'node:path';
import { fileURLToPath } from 'node:url';
import { check, compilers, revision, verifyCheckout } from '../tools/reference.mjs';
import { hashFiles, hashInputs, sha256 } from './hash.mjs';
import { summary } from './stats.mjs';
import { globals } from './workload.mjs';
import { intersectionCases, intersectionControl, intersectionSources } from './intersections.mjs';

export const inheritanceCases = [8, 64, 256, 1024];
export const objectCases = [64, 512, 2048, 4096].flatMap(width =>
  ['forward', 'reverse'].map(order => ({ width, order })));

const flags = ['--ignoreConfig', '--noEmit', '--strict', '--module', 'esnext',
  '--target', 'esnext', '--pretty', 'false', '--moduleDetection', 'legacy'];
const roots = ['globals.ts', 'wide.d.ts'];
// Both typurs binaries use the same flags and minimal globals as TS7.
// Only TS7 needs --noLib to turn off its default library files.
export const inheritanceArgs = {
  tsc: [...flags, '--noLib', ...roots],
  typurs: [...flags, ...roots],
};

// Check a base class, its subclass and an interface merged into the
// subclass. Each declaration adds a separate group of equally many fields.
// Keep the reader small so the varied cost is checking the declarations.
export function inheritanceSources(width) {
  const fields = prefix => Array.from({ length: width }, (_, i) =>
    `  ${prefix}${i}: number;\n`).join('');
  return {
    'globals.ts': globals,
    'wide.d.ts': `declare class Base {
${fields('base')}}
declare class Child extends Base {
${fields('own')}}
interface Child {
${fields('extra')}}
declare const child: Child;
`,
    'read.ts': `const inherited: number = child.base${width - 1};
const local: number = child.own${width - 1};
const merged: number = child.extra${width - 1};
`,
  };
}

export function inheritanceControl(width) {
  // Probe each source of fields independently. A missing field would
  // report TS2339, and a field widened to any would yield no error.
  const text = `const badBase: string = child.base0;
const badOwn: string = child.own${width / 2};
const badExtra: string = child.extra${width - 1};
`;
  return { text, diagnostics: [4, 5, 6].map(line => `read.ts(${line},7) TS2322`) };
}

// Hold the declaration and each key/value pair fixed. Only the order
// of the literal changes. Keys have equal length at all tested widths.
const key = i => `p${10000 + i}`;
function literal(width, order, negative) {
  assert.ok(order === 'forward' || order === 'reverse');
  const fields = Array.from({ length: width }, (_, position) => {
    const i = order === 'forward' ? position : width - position - 1;
    const value = negative && position === width - 1 ? '"invalid"' : i % 37;
    return `  ${key(i)}: ${value},\n`;
  });
  return `const x: Payload = {\n${fields.join('')}};\n`;
}

export function objectSources(width, order) {
  const fields = Array.from({ length: width }, (_, i) => `  ${key(i)}: number;\n`);
  return {
    'globals.ts': globals,
    'wide.d.ts': `interface Payload {\n${fields.join('')}}\n`,
    'read.ts': literal(width, order, false),
  };
}

export function objectControl(width, order) {
  // Replace the final value in source order. Also check the declared
  // type of the first, middle and last keys independently of that order.
  const text = literal(width, order, true) + `const first: string = x.${key(0)};
const middle: string = x.${key(width / 2)};
const last: string = x.${key(width - 1)};
`;
  const diagnostics = [`read.ts(${width + 1},3) TS2322`,
    ...[3, 4, 5].map(offset => `read.ts(${width + offset},7) TS2322`)];
  return { text, diagnostics: diagnostics.sort() };
}

const names = ['tsc', 'typurs', 'before'];
const rounds = 6;
function exercise(dimensions, tools, smoke) {
  const { width, order, keys: overlap } = dimensions;
  const [sources, control] = overlap ? [intersectionSources, intersectionControl]
    : order ? [objectSources, objectControl] : [inheritanceSources, inheritanceControl];
  const files = sources(width, order ?? overlap);
  const { text, diagnostics } = control(width, order ?? overlap);
  const invalid = { ...files, 'read.ts': order ? text : files['read.ts'] + text };
  const keys = Object.keys(files);
  const input = hashInputs(keys, name => files[name]);
  const controlInput = hashInputs(keys, name => invalid[name]);
  const cwd = mkdtempSync(join(tmpdir(), order ? 'typurs-object-' : 'typurs-inheritance-'));
  const run = name => check({
    path: tools[name].path,
    args: name === 'tsc' ? inheritanceArgs.tsc : inheritanceArgs.typurs,
  }, cwd, 'read.ts');
  const positive = name => {
    const { ms, result } = run(name);
    assert.deepEqual(result, { status: 0, diagnostics: [] }, name);
    return ms;
  };
  try {
    for (const file of keys) writeFileSync(join(cwd, file), invalid[file]);
    for (const name of names) assert.deepEqual(run(name).result, { status: 2, diagnostics }, name);
    assert.equal(hashFiles(cwd, keys), controlInput);
    writeFileSync(join(cwd, 'read.ts'), files['read.ts']);
    assert.equal(hashFiles(cwd, keys), input);
    if (smoke) {
      for (const name of names) positive(name);
      return;
    }
    const series = [names, names.toReversed()].map(start => {
      for (const name of start) positive(name);
      const samples = Object.fromEntries(names.map(name => [name, []]));
      // Each compiler runs first, second and third twice per series.
      const schedule = Array.from({ length: rounds }, (_, round) =>
        start.map((_, i) => start[(i + round) % start.length]));
      for (const row of schedule) for (const name of row) samples[name].push(positive(name));
      assert.equal(hashFiles(cwd, keys), input);
      return { order: schedule, ...Object.fromEntries(names.map(name => [name, summary(samples[name])])) };
    });
    return { ...dimensions, input, controlInput, diagnostics, series };
  } finally { rmSync(cwd, { force: true, recursive: true }); }
}

export function smokeInheritance(before) {
  const tools = { ...compilers(), before: { path: resolve(before) } };
  for (const width of inheritanceCases.slice(0, 2)) exercise({ width }, tools, true);
}

export function smokeObjects(before) {
  const tools = { ...compilers(), before: { path: resolve(before) } };
  for (const dimensions of objectCases) exercise(dimensions, tools, true);
}

export function smokeIntersections(before) {
  const tools = { ...compilers(), before: { path: resolve(before) } };
  for (const dimensions of intersectionCases.filter(row => row.width <= 64)) exercise(dimensions, tools, true);
}

if (process.argv[1] === fileURLToPath(import.meta.url)) {
  const args = process.argv.slice(2);
  const mode = args.length === 2 && ['--object', '--intersections'].includes(args[0])
    ? args.shift().slice(2) : 'inheritance';
  const cases = { inheritance: inheritanceCases.map(width => ({ width })), object: objectCases,
    intersections: intersectionCases }[mode];
  assert.ok(Array.isArray(cases) && args.length === 1 && !args[0].startsWith('--'),
    'Usage: node bench/inheritance.mjs [--object|--intersections] previous-binary');
  verifyCheckout();
  const tools = { ...compilers(), before: { path: resolve(args[0]) } };
  const hashes = () => Object.fromEntries(Object.entries(tools).map(([k, v]) => [k, sha256(readFileSync(v.path))]));
  const binaries = hashes();
  assert.equal(new Set(Object.values(binaries)).size, 3);
  const runs = cases.map(dimensions => exercise(dimensions, tools, false));
  assert.deepEqual(hashes(), binaries);
  console.log(JSON.stringify({ revision, binaries, args: inheritanceArgs, cpu: cpus()[0].model,
    rounds, warmupRounds: 1, ...(mode === 'inheritance' ? {} : { mode }), runs }, null, 2));
}
