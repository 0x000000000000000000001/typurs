// Probe the virtual projects in the same fixed mode as corpus.mjs --projects.
// Each check uses real files. No module is loaded or executed.
import assert from 'node:assert/strict';
import { execFileSync } from 'node:child_process';
import { createHash } from 'node:crypto';
import { existsSync, lstatSync, mkdirSync, mkdtempSync, readdirSync, readFileSync, realpathSync,
  rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { dirname, join, relative, resolve, sep } from 'node:path';
import { fileURLToPath } from 'node:url';
import { isDeepStrictEqual } from 'node:util';
import { projectCases } from './corpus-projects.mjs';
import { check, compilers, revision, verifyCheckout } from './reference.mjs';

const config = 'tsconfig.json';
const mode = { strict: true, target: 'esnext', module: 'esnext',
  moduleResolution: 'bundler', types: [], skipLibCheck: true };
const emitFlags = ['--declaration', '--emitDeclarationOnly', '--noEmitOnError', '--rootDir', '.'];
const categories = ['sourceErrors', 'differentSourceDiagnostics', 'referenceSourceErrors', 'typursSourceErrors',
  'failedReference', 'failedRun', 'referenceRejected', 'typursRejected', 'bothRejected', 'noOutput',
  'differentPaths', 'invalidReference', 'invalidDeclaration', 'markerOnly', 'identical', 'normalized',
  'emptyExport', 'different'];

function put(root, name, text) {
  const file = join(root, name);
  const path = relative(root, file);
  assert.ok(path === name && !path.split(sep).includes('..'), 'Unsafe project path ' + name);
  mkdirSync(dirname(file), { recursive: true });
  writeFileSync(file, text, { flag: 'wx' });
}

// Walk one directory at a time. Never follow links or read arbitrary files
// supplied in place of declarations by a broken emitter.
function outputs(root, allowed) {
  const result = new Map();
  function visit(path) {
    const stat = lstatSync(path);
    if (stat.isDirectory()) {
      for (const name of readdirSync(path).sort()) visit(join(path, name));
      return;
    }
    const name = relative(root, path);
    assert.ok(stat.isFile() && stat.nlink === 1 && allowed.has(name), 'Unexpected output ' + name);
    result.set(name, readFileSync(path, 'utf8'));
  }
  if (lstatSync(root, { throwIfNoEntry: false })) visit(root);
  return result;
}

function checkProject(compiler, cwd, extra = []) {
  const args = compiler.args.filter(a => a !== '--project' && (!extra.length || a !== '--noEmit'));
  args.push(...extra, '--project');
  const { result } = check({ ...compiler, args }, cwd, config);
  assert.equal(result.status === 0, !result.diagnostics.length, 'Inconsistent compiler status and diagnostics');
  return result;
}

// A .d.ts source is not emitted. Restore only declarations in the actual
// input program, including dependencies reached via triple-slash directives.
// In particular, never turn an unused virtual file into a new global root.
function supportFiles(tsc, cwd, units, files) {
  const declarations = units.filter(u => u.name.endsWith('.d.ts'));
  if (declarations.every(u => files.includes(u.name))) return declarations;
  const args = [...tsc.args.filter(a => a !== '--project'), '--listFilesOnly', '--project', config];
  const list = execFileSync(tsc.path, args, { cwd, encoding: 'utf8', timeout: tsc.timeout ?? 30000,
    killSignal: 'SIGKILL', maxBuffer: 8 * 1024 * 1024 });
  const active = new Set(list.split(/\r?\n/).filter(Boolean).map(name => resolve(cwd, name)));
  const real = realpathSync(cwd);
  return declarations.filter(u => active.has(join(cwd, u.name)) || active.has(join(real, u.name)));
}

function consume(tsc, root, declarations, support) {
  // A fresh tree contains neither the source .ts files nor the other
  // compiler's declarations. Keep module resolution enabled between siblings.
  // A project may contain both a.ts and a.d.ts. Keep the two physical
  // trees and use TS rootDirs to resolve imports across their common
  // layout without letting an input declaration overwrite an output.
  const files = [];
  for (const [name, text] of declarations) {
    const file = join('emitted', name);
    put(root, file, text);
    files.push(file);
  }
  for (const { name, text } of support) {
    const file = join('support', name);
    put(root, file, text);
    files.push(file);
  }
  const compilerOptions = { ...mode, skipLibCheck: false, skipDefaultLibCheck: true, rootDirs: ['emitted', 'support'] };
  put(root, config, JSON.stringify({ compilerOptions, files }));
  return checkProject(tsc, root).diagnostics;
}

// TS7 skips .d.ts inputs when emitting. Reprint .ts copies only after
// strict checks of both unmodified trees. Preserve scripts and path layout.
function reprint(tsc, root, declarations, changed) {
  const files = changed.map(name => name.replace(/\.d\.ts$/, '.ts'));
  changed.forEach((name, i) => put(root, files[i], declarations.get(name)));
  put(root, config, JSON.stringify({ compilerOptions: { ...mode, noResolve: true }, files }));
  const out = join(root, 'printed');
  const result = checkProject(tsc, root, [...emitFlags, '--noCheck', '--removeComments', '--outDir', out]);
  assert.deepEqual(result.diagnostics, []);
  const printed = outputs(out, new Set(changed));
  assert.equal(printed.size, changed.length, 'Incomplete TS7 reprint');
  return printed;
}

// Ask the pinned compiler which implementation files actually resolve
// imports of another emitted module. This includes type-only imports,
// side effects and re-exports, and ignores comments and unresolved text.
function projectConsumers(tsc, source, units, declarations) {
  if (declarations.size < 2) return [];
  const args = [...tsc.args.filter(a => a !== '--project'), '--locale', 'en',
    '--explainFiles', '--listFilesOnly', '--project', config];
  const list = execFileSync(tsc.path, args, { cwd: source, encoding: 'utf8', timeout: tsc.timeout ?? 30000,
    killSignal: 'SIGKILL', maxBuffer: 8 * 1024 * 1024 });
  const emitted = new Map([...declarations].map(([name, text]) => [name.slice(0, -5) + '.ts', text]));
  const selected = new Set();
  let dependency;
  for (const line of list.split(/\r?\n/)) {
    if (!/^\s/.test(line)) dependency = line;
    else if (emitted.has(dependency)) {
      const match = /^\s+Imported via .* from file '([^']+)'$/.exec(line);
      if (match && match[1] !== dependency && emitted.has(match[1])) selected.add(match[1]);
    }
  }
  // With legacy detection TS7 marks modules, including those whose imports
  // were elided, with a top-level import or export in the reference output.
  // An import() type by itself does not make a script a module.
  return units.filter(({ name }) => selected.has(name) &&
    /^(?:import|export)\b/m.test(emitted.get(name).replace(/\/\*[\s\S]*?\*\//g, '')));
}

// Each time, exactly one original source replaces its own declaration.
// Dependencies, including circular references back to it, resolve in an
// otherwise declaration-only tree. Never load the generated modules.
function consumeSources(tsc, source, directory, units, before, after, support) {
  const candidates = projectConsumers(tsc, source, units, before);
  return candidates.map(({ name, text }) => {
    const test = declarations => {
      const tree = new Map(declarations);
      assert.ok(tree.delete(name.slice(0, -3) + '.d.ts'));
      tree.set(name, text);
      return consume(tsc, directory(), tree, support);
    };
    return { file: name, reference: test(before), actual: test(after) };
  });
}

// A pair of valid declarations can still disagree on exported values.
// Use TS7 for both directions. Check two copies of the reference first,
// since private fields and unique symbols can differ even across copies.
export function compareValues(tsc, directory, before, after, support) {
  const names = [...before.keys()].sort();
  const trial = (base, peer) => {
    const root = directory(), files = [];
    function add(file, text) {
      put(root, file, text);
      files.push(file);
    }
    for (const [name, text] of base) add(join('left', name), text);
    for (const [name, text] of peer) add(join('right', name), text);
    for (const { name, text } of support) add(join('support', name), text);
    for (const [i, name] of names.entries()) {
      const file = name.slice(0, -5) + '.js';
      const type = side => 'typeof import(' + JSON.stringify('./' + side + '/' + file) + ')';
      // Only modules with at least one value export contribute to the
      // count. A single intentional mismatch on line 4 identifies them.
      add('probe' + i + '.ts', [
        'export {};',
        'declare const a: ' + type('left') + ';',
        'declare const b: ' + type('right') + ';',
        'const empty: keyof typeof a | keyof typeof b extends never ? 0 : 1 = 0;',
        'const expected: typeof a = b;',
        'const actual: typeof b = a;',
      ].join('\n'));
    }
    const compilerOptions = { ...mode, skipLibCheck: false, skipDefaultLibCheck: true,
      rootDirs: ['left', 'support', 'right'] };
    put(root, config, JSON.stringify({ compilerOptions, files }));
    const visible = new Set(), diagnostics = [];
    const scripts = new Map();
    for (const item of checkProject(tsc, root).diagnostics) {
      const m = /^probe(\d+)\.ts\((\d+),\d+\) TS(\d+)$/.exec(item);
      if (!m) {
        diagnostics.push(item);
        continue;
      }
      const [, index, line, code] = m;
      const name = names[Number(index)];
      const detail = name + ' ' + ({ 2: 'left', 3: 'right', 5: 'right-to-left', 6: 'left-to-right' }[line] ?? 'probe')
        + ' TS' + code;
      if (code === '2322' && line === '4') visible.add(name);
      else if (code === '2306' && (line === '2' || line === '3')) {
        const pair = scripts.get(name) || [];
        pair.push(detail);
        scripts.set(name, pair);
      } else diagnostics.push(detail);
    }
    // TS2306 on both sides means a global script. One missing module
    // is a real difference and must not disappear along with the scripts.
    for (const [name, pair] of scripts) {
      if (pair.length === 2) visible.delete(name);
      else diagnostics.push(...pair);
    }
    return { files: [...visible].sort(), diagnostics };
  };
  const control = trial(before, before);
  if (control.diagnostics.length) return { outcome: 'inconclusive', stage: 'reference', ...control };
  const cross = trial(before, after);
  if (!cross.diagnostics.length) return { outcome: cross.files.length ? 'compatible' : 'noValues', ...cross };
  const repeat = trial(after, after);
  if (repeat.diagnostics.length) return { outcome: 'inconclusive', stage: 'typurs', ...repeat };
  return { outcome: 'different', ...cross };
}

export function compareProjectDeclarations(tsc, typurs, project, { consumers = false, values = false } = {}) {
  const scratch = mkdtempSync(join(tmpdir(), 'typurs-project-dts-'));
  const directory = () => mkdtempSync(join(scratch, 'tree-'));
  const source = directory();
  let stage = 'prepare', compiler = 'actual';
  try {
    const { units } = project;
    const { files, compilerOptions } = JSON.parse(project.config);
    assert.deepEqual(compilerOptions, mode);
    assert.ok(files.length && files.every(name => units.some(u => u.name === name)));
    // Reconstruct from the supported options and checked paths only. No
    // external config, plugins, references or inherited output settings.
    for (const { name, text } of units) {
      assert.match(name, /^(?:[\w@.-]+\/)*[\w.-]+\.ts$/);
      assert.ok(!name.toLowerCase().split('/').includes('node_modules'));
      put(source, name, text);
    }
    put(source, config, JSON.stringify({ compilerOptions, files }));
    stage = 'source';
    compiler = 'reference';
    const expected = checkProject(tsc, source);
    compiler = 'actual';
    const actual = checkProject(typurs, source);
    if (expected.status || actual.status) {
      const category = isDeepStrictEqual(expected, actual) ? 'sourceErrors'
        : !expected.status ? 'typursSourceErrors' : !actual.status ? 'referenceSourceErrors'
        : 'differentSourceDiagnostics';
      return { category, source: { reference: expected.diagnostics, actual: actual.diagnostics } };
    }

    stage = 'emit';
    const allowed = new Set(units.filter(u => !u.name.endsWith('.d.ts')).map(u => u.name.slice(0, -3) + '.d.ts'));
    function emit(driver) {
      const out = directory();
      const { diagnostics } = checkProject(driver, source, [...emitFlags, '--outDir', out]);
      return { diagnostics, declarations: outputs(out, allowed) };
    }
    compiler = 'reference';
    const left = emit(tsc);
    compiler = 'actual';
    const right = emit(typurs);
    if (left.diagnostics.length || right.diagnostics.length) {
      const category = left.diagnostics.length && right.diagnostics.length ? 'bothRejected'
        : left.diagnostics.length ? 'referenceRejected' : 'typursRejected';
      return { category, emit: { reference: left.diagnostics, actual: right.diagnostics } };
    }
    const before = left.declarations, after = right.declarations;
    if (!before.size || !after.size) return { category: 'noOutput', output: { reference: before.size, actual: after.size } };

    stage = 'consume';
    compiler = 'reference';
    const support = supportFiles(tsc, source, units, files);
    const diagnostics = { reference: consume(tsc, directory(), before, support),
      actual: consume(tsc, directory(), after, support) };
    const missing = [...before.keys()].filter(name => !after.has(name));
    const extra = [...after.keys()].filter(name => !before.has(name));
    const paths = missing.length || extra.length;
    if (diagnostics.reference.length || diagnostics.actual.length || paths) {
      const category = diagnostics.reference.length ? 'invalidReference' : paths ? 'differentPaths' : 'invalidDeclaration';
      return { category, consume: diagnostics, ...(paths && { missing, extra }) };
    }

    stage = 'consumers';
    const extraChecks = consumers ? { consumers: consumeSources(tsc, source, directory, units, before, after, support) } : {};
    if (values) extraChecks.values = compareValues(tsc, directory, before, after, support);
    const names = [...before.keys()];
    const marker = text => /^\s*export\s*\{\s*\}\s*;?\s*$/.test(text);
    if (names.every(name => marker(before.get(name)) && marker(after.get(name)))) return { category: 'markerOnly', ...extraChecks };
    const changed = names.filter(name => before.get(name) !== after.get(name));
    if (!changed.length) return { category: 'identical', ...extraChecks };
    stage = 'reprint';
    const a = reprint(tsc, directory(), before, changed);
    const b = reprint(tsc, directory(), after, changed);
    const differing = changed.filter(name => a.get(name) !== b.get(name));
    if (!differing.length) return { category: 'normalized', ...extraChecks };
    const ending = 'export {};\n';
    const empty = differing.every(name => a.get(name) + ending === b.get(name) || b.get(name) + ending === a.get(name));
    return { category: empty ? 'emptyExport' : 'different', files: differing, ...extraChecks };
  } catch (error) {
    return { category: compiler === 'reference' ? 'failedReference' : 'failedRun', stage, reason: error.message };
  } finally {
    rmSync(scratch, { recursive: true, force: true });
  }
}

if (process.argv[1] && existsSync(process.argv[1]) && realpathSync(process.argv[1]) === fileURLToPath(import.meta.url)) {
  const options = process.argv.slice(2);
  const consumers = options.includes('--consumers');
  const values = options.includes('--values');
  const args = options.filter(a => a !== '--consumers' && a !== '--values');
  const exports = [];
  const limit = Number(args[0] ?? 100);
  assert.ok(Number.isSafeInteger(limit) && limit > 0 && args.length <= 1,
    'Usage: node tools/corpus-project-declarations.mjs [limit] [--consumers] [--values]');
  verifyCheckout();
  const { tsc, typurs } = compilers({ project: true, script: true });
  const hash = data => createHash('sha256').update(data).digest('hex');
  const hashes = () => ({ tsc: hash(readFileSync(tsc.path)), typurs: hash(readFileSync(typurs.path)) });
  const binaries = hashes();
  const projects = projectCases();
  const sample = Array.from(projects, ([name, project]) => ({ name, project })).slice(0, limit);
  assert.ok(sample.length);
  const counts = Object.fromEntries(categories.map(name => [name, 0]));
  const issues = [];
  const coverage = { projects: 0, files: 0, passed: 0, referenceRejected: 0, typursRejected: 0, sources: [], issues: [] };
  for (const { name, project } of sample) {
    const { consumers: checks = [], values: comparison, ...outcome } =
      compareProjectDeclarations(tsc, typurs, project, { consumers, values });
    if (comparison) exports.push({ name, ...comparison });
    if (checks.length) {
      coverage.projects++;
      coverage.sources.push({ name, files: checks.map(check => check.file) });
    }
    for (const check of checks) {
      coverage.files++;
      const category = check.reference.length ? 'referenceRejected' : check.actual.length ? 'typursRejected' : 'passed';
      coverage[category]++;
      if (category !== 'passed') coverage.issues.push({ name, category, ...check });
    }
    counts[outcome.category]++;
    if (!['sourceErrors', 'markerOnly', 'identical', 'normalized'].includes(outcome.category)) issues.push({ name, ...outcome });
  }
  assert.deepEqual(binaries, hashes());
  assert.equal(Object.values(counts).reduce((a, b) => a + b, 0), sample.length);
  console.log(JSON.stringify({ revision, binaries, mode: 'Strict ESNext, bundler, legacy detection, normalized multi-file projects',
    inputs: hash(JSON.stringify(sample)), units: sample.reduce((n, item) => n + item.project.units.length, 0),
    eligible: projects.size, tested: sample.length, counts, issues, ...(consumers ? { consumers: coverage } : {}), ...(values ? { values: exports } : {}) }, null, 2));
  if (issues.length || coverage.issues.length || exports.some(x => x.outcome === 'different')) process.exitCode = 1;
}
