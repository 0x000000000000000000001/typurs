// Probe standalone declaration files without loading any upstream JavaScript.
import { strict as assert } from 'node:assert';
import { isDeepStrictEqual } from 'node:util';
import { createHash } from 'node:crypto';
import { copyFileSync, mkdtempSync, readdirSync, readFileSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { fileURLToPath } from 'node:url';
import { compareValues } from './corpus-project-declarations.mjs';
import { cases, standaloneFiles } from './corpus-inputs.mjs';
import { check, compilers, revision, verifyCheckout } from './reference.mjs';

export function compareDeclarations(tsc, typurs, source, { values = false } = {}) {
  const cwd = mkdtempSync(join(tmpdir(), 'typurs-declarations-'));
  const emitOptions = ['--declaration', '--emitDeclarationOnly', '--noEmitOnError'];
  const emit = (compiler, dir) => {
    const args = [...compiler.args.filter(a => a !== '--noEmit'), ...emitOptions, '--outDir', dir];
    const { result } = check({ ...compiler, args }, cwd, 'case.ts');
    if (result.status !== 0) {
      assert.ok(result.diagnostics.length, 'Declaration emission failed without diagnostics');
      return result;
    }
    assert.deepEqual(result.diagnostics, []);
    assert.deepEqual(readdirSync(join(cwd, dir), { recursive: true }), ['case.d.ts']);
    return null;
  };
  const consume = dir => {
    // Check each API by itself. Importing two versions together can merge
    // global declarations and comparing private fields can fail on identical APIs.
    writeFileSync(join(cwd, 'use.ts'), 'import * as API from "./' + dir + '/case.js";\nexport { API };\n');
    const args = tsc.args.map(a => a === '--skipLibCheck' ? '--skipDefaultLibCheck' : a);
    const { result } = check({ ...tsc, args }, cwd, 'use.ts');
    assert.equal(result.status === 0, !result.diagnostics.length);
    return result.diagnostics;
  };
  try {
    writeFileSync(join(cwd, 'case.ts'), source);
    const expected = emit(tsc, 'reference');
    const actual = emit(typurs, 'actual');
    if (expected || actual) {
      if (expected && actual) return { category: 'bothRejected', rejection: { expected, actual } };
      return { category: expected ? 'referenceRejected' : 'typursRejected', diagnostics: (expected ?? actual).diagnostics };
    }
    for (const dir of ['reference', 'actual']) {
      const diagnostics = consume(dir);
      if (diagnostics.length) return {
        category: dir === 'reference' ? 'invalidReference' : 'invalidDeclaration', diagnostics,
      };
    }
    const read = name => readFileSync(join(cwd, name), 'utf8');
    const before = read('reference/case.d.ts');
    const after = read('actual/case.d.ts');
    // A word match on "export" also selects local namespaces. Do not
    // conflate two empty module markers with agreement on a public API.
    const empty = text => /^\s*export\s*\{\s*\}\s*;?\s*$/.test(text);
    if (empty(before) && empty(after)) return { category: 'markerOnly' };
    // Namespace imports alone cannot detect divergent exported values.
    // Run each direction and its controls in a fresh project so the
    // standalone --ignoreConfig and --skipLibCheck flags do not leak in.
    const extra = {};
    if (values) {
      // Comparing two recursive declarations can take longer than either import.
      const project = { ...tsc, timeout: tsc.timeout ?? 180000, args: ['--noEmit', '--moduleDetection', 'force'] };
      const directory = () => mkdtempSync(join(cwd, 'tree-'));
      extra.values = compareValues(project, directory,
        new Map([['case.d.ts', before]]), new Map([['case.d.ts', after]]), []);
    }
    if (before === after) return { category: 'identical', ...extra };
    // A .d.ts input is never re-emitted by tsc. Reprint a .ts copy only
    // after the unmodified declarations have passed separate consumer checks.
    for (const dir of ['actual', 'reference']) {
      copyFileSync(join(cwd, dir, 'case.d.ts'), join(cwd, dir + '.ts'));
    }
    const args = [...tsc.args.filter(a => a !== '--noEmit'), '--noCheck', '--declaration',
      '--emitDeclarationOnly', '--removeComments', '--outDir', 'printed', 'reference.ts'];
    const { result } = check({ ...tsc, args }, cwd, 'actual.ts');
    assert.deepEqual(result, { status: 0, diagnostics: [] });
    const left = read('printed/reference.d.ts');
    const right = read('printed/actual.d.ts');
    if (left === right) return { category: 'normalized', ...extra };
    // An empty export at the end of a declaration can affect visibility.
    // Count such differences separately and keep the raw comparison strict.
    if (left + 'export {};\n' === right || right + 'export {};\n' === left) return { category: 'emptyExport', ...extra };
    return { category: 'different', ...extra };
  } catch (error) {
    return { category: 'failedRun', reason: error.message };
  } finally {
    rmSync(cwd, { force: true, recursive: true });
  }
}

if (process.argv[1] === fileURLToPath(import.meta.url)) {
  const options = process.argv.slice(2);
  const values = options.includes('--values');
  const explicitDeclaration = options.includes('--explicit');
  const args = options.filter(a => a !== '--values' && a !== '--explicit');
  const limit = Number(args[0] ?? Number.MAX_SAFE_INTEGER);
  assert.ok(Number.isSafeInteger(limit) && limit > 0 && args.length <= 1,
    'Usage: node tools/corpus-declarations.mjs [limit] [--values] [--explicit]');
  verifyCheckout();
  const { tsc, typurs } = compilers();
  const digest = path => createHash('sha256').update(readFileSync(path)).digest('hex');
  const hashes = () => ({ tsc: digest(tsc.path), typurs: digest(typurs.path) });
  const binaries = hashes();
  const files = explicitDeclaration ? standaloneFiles({ explicitDeclaration })
    : standaloneFiles().filter(name => /\bexport\b/.test(readFileSync(join(cases, name), 'utf8')));
  assert.ok(files.length > 0);
  const counts = {
    bothRejected: 0, referenceRejected: 0, typursRejected: 0, invalidReference: 0, invalidDeclaration: 0,
    markerOnly: 0, identical: 0, normalized: 0, emptyExport: 0, different: 0, failedRun: 0,
  };
  const issues = [], comparisons = [], rejections = [];
  // Keep the selection independent of the value check so a missing
  // comparison cannot be hidden by substituting a rejected input.
  const grouped = { bothRejected: [], markerOnly: [], identical: [], normalized: [] };
  const selected = files.slice(0, limit);
  for (const name of selected) {
    const { values: comparison, rejection, ...outcome } =
      compareDeclarations(tsc, typurs, readFileSync(join(cases, name)), { values });
    if (rejection) rejections.push({ name, ...rejection });
    if (comparison) comparisons.push({ name, ...comparison });
    counts[outcome.category]++;
    if (Object.hasOwn(grouped, outcome.category)) grouped[outcome.category].push(name);
    else issues.push({ name, ...outcome });
  }
  assert.deepEqual(binaries, hashes());
  assert.equal(Object.values(counts).reduce((a, b) => a + b, 0), selected.length);
  console.log(JSON.stringify({ revision, binaries, eligible: files.length, tested: selected.length,
    ...(explicitDeclaration ? { explicitDeclaration } : {}), counts, issues, rejections,
    ...(values ? { grouped, values: comparisons } : {}) }, null, 2));
  const differs = rejections.some(({ expected, actual }) => !isDeepStrictEqual(expected, actual));
  if (issues.length || differs || comparisons.some(c => c.outcome === 'different')) process.exitCode = 1;
}
