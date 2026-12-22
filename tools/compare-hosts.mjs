// Exercise the complete CLI on both hosts. Reuse the JS process to avoid
// reloading all generated modules thousands of times. Each input gets a
// clean directory and the native process sees the very same paths.
import assert from 'node:assert/strict';
import { spawnSync } from 'node:child_process';
import { copyFileSync, mkdirSync, mkdtempSync, readdirSync, readFileSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { dirname, join, relative, resolve } from 'node:path';
import { fileURLToPath } from 'node:url';
import { main } from '../output/portable/Main/index.js';
import { cases, standaloneFiles } from './corpus-inputs.mjs';
import { projectCases } from './corpus-projects.mjs';
import { verifyCheckout } from './reference.mjs';

const native = resolve(process.env.TYPURS || fileURLToPath(new URL('../bin/typurs', import.meta.url)));
const local = fileURLToPath(new URL('../test/differential/', import.meta.url));
const root = process.cwd();
function portable(cwd, args) {
  const { argv, exitCode } = process;
  const { log, error } = console;
  const result = { stdout: '', stderr: '' };
  try {
    process.chdir(cwd);
    process.argv = [process.execPath, 'typurs', ...args];
    process.exitCode = 0;
    console.log = text => { result.stdout += text + '\n'; };
    console.error = text => { result.stderr += text + '\n'; };
    main();
    // Encode just as Node does when it writes a diagnostic to a pipe.
    // In particular a lone UTF-16 surrogate cannot appear in UTF-8.
    return { stdout: Buffer.from(result.stdout), stderr: Buffer.from(result.stderr), status: process.exitCode };
  } finally {
    process.chdir(root);
    process.argv = argv;
    process.exitCode = exitCode;
    console.log = log;
    console.error = error;
  }
}
const emit = process.argv[2] === '--emit';
if (process.argv.length !== (emit ? 3 : 2)) throw new Error('Usage: compare-hosts.mjs [--emit]');
const totals = { programs: 0, js: 0, maps: 0, declarations: 0 };

// Keep the same paths in both runs, including the sources embedded in
// maps. Discard the first output tree before the second host starts so a
// missing file cannot be masked by a leftover from the native compiler.
function outputs(dir, status) {
  const files = new Map();
  for (const entry of readdirSync(dir, { recursive: true, withFileTypes: true })) {
    if (!entry.isFile()) continue;
    const file = join(entry.parentPath, entry.name);
    files.set(relative(dir, file), readFileSync(file));
  }
  assert.equal(files.size > 0, status === 0);
  return files;
}

function compare(name, args, setup) {
  const work = mkdtempSync(join(tmpdir(), 'typurs-hosts-'));
  const cwd = join(work, 'src');
  const out = join(work, 'out');
  try {
    mkdirSync(cwd);
    setup(cwd);
    if (emit) mkdirSync(out);
    const flags = emit
      ? ['--declaration', '--sourceMap', '--noEmitOnError', '--rootDir', '.', '--outDir', out]
      : ['--noEmit'];
    const command = [...flags, ...args];
    const run = spawnSync(native, command, { cwd, timeout: 30000 });
    assert.ifError(run.error);
    const { stdout, stderr, status, signal } = run;
    assert.equal(signal, null);
    const expected = emit && outputs(out, status);
    if (emit) {
      rmSync(out, { recursive: true });
      mkdirSync(out);
    }
    const t0 = Date.now();
    const got = portable(cwd, command);
    const ms = Date.now() - t0;
    if (ms > 2000) process.stderr.write(`[compare-hosts] slow portable (${ms} ms): ${name}\n`);
    assert.deepEqual(got, { stdout, stderr, status });
    if (emit) {
      const actual = outputs(out, status);
      assert.deepEqual([...actual.keys()].sort(), [...expected.keys()].sort());
      for (const [file, bytes] of expected) {
        assert.ok(bytes.equals(actual.get(file)), 'Different output bytes for ' + file);
        if (file.endsWith('.js')) totals.js++;
        else if (file.endsWith('.js.map')) totals.maps++;
        else if (file.endsWith('.d.ts')) totals.declarations++;
        else assert.fail('Unexpected output ' + file);
      }
      if (!status) totals.programs++;
    }
  } catch (error) {
    console.error(name);
    throw error;
  } finally { rmSync(work, { force: true, recursive: true }); }
}

verifyCheckout();
for (const [dir, names] of [[local, readdirSync(local).filter(name => name.endsWith('.ts'))],
  [cases, standaloneFiles()]]) {
  let done = 0;
  for (const name of names) {
    compare(name, ['--target', 'esnext', '--moduleDetection', 'force', 'case.ts'],
      cwd => copyFileSync(join(dir, name), join(cwd, 'case.ts')));
    done++;
    if (names.length > 500 && done % 500 === 0) {
      process.stderr.write(`[compare-hosts] ${done}/${names.length} files\n`);
    }
  }
  console.log(names.length, dir === local ? 'local cases' : 'upstream files', 'matched on both hosts');
}
const projects = projectCases();
let pDone = 0;
for (const [name, { units, config }] of projects) {
  compare(name, ['--moduleDetection', 'legacy', '--project', 'tsconfig.json'], cwd => {
    for (const unit of units) {
      const file = join(cwd, unit.name);
      mkdirSync(dirname(file), { recursive: true });
      writeFileSync(file, unit.text, { flag: 'wx' });
    }
    writeFileSync(join(cwd, 'tsconfig.json'), config, { flag: 'wx' });
  });
  pDone++;
  if (pDone % 200 === 0) process.stderr.write(`[compare-hosts] ${pDone}/${projects.size} projects\n`);
}
console.log(projects.size, 'upstream projects matched on both hosts');
if (emit) {
  assert.ok(totals.programs > 0);
  assert.equal(totals.js, totals.maps);
  assert.equal(totals.js, totals.declarations);
  console.log('Identical output paths and bytes on both hosts', totals);
}
