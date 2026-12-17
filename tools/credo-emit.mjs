// Optional integration probe. Requires node --experimental-vm-modules.
// Parse and link the project's JavaScript without executing any of it.
import assert from 'node:assert/strict';
import { execFileSync } from 'node:child_process';
import { mkdtempSync, readFileSync, readdirSync, rmSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join, posix, relative, sep } from 'node:path';
import { fileURLToPath } from 'node:url';
import vm from 'node:vm';
import { check, compilers, revision } from './reference.mjs';
import { hashFiles, sha256 } from '../bench/hash.mjs';

assert.ok(vm.SourceTextModule, 'Run node --experimental-vm-modules tools/credo-emit.mjs');
const cwd = fileURLToPath(new URL('../../purescript-credo/', import.meta.url));
const tracked = execFileSync('git', ['ls-files', '--', '*.ts'], { cwd, encoding: 'utf8' })
  .trim().split('\n').sort();
const expected = tracked.map(name => name.replace(/\.ts$/, '.js')).sort();
const inputs = [...tracked, 'tsconfig.json', 'package.json', 'package-lock.json'];
const fingerprint = () => Object.fromEntries(inputs.map(name => [name, sha256(readFileSync(join(cwd, name)))]));

async function surface(root) {
  const sources = readdirSync(root, { recursive: true, withFileTypes: true })
    .filter(f => f.isFile())
    .map(f => relative(root, join(f.parentPath, f.name)).split(sep).join('/')).sort();
  assert.deepEqual(sources, expected);
  const modules = new Map();
  const ids = new Set(['default']);
  for (const identifier of sources) {
    const source = readFileSync(join(root, identifier), 'utf8');
    modules.set(identifier, new vm.SourceTextModule(source, { identifier }));
    for (const m of source.matchAll(/[A-Za-z_$][\w$]*/g)) ids.add(m[0]);
  }

  // Resolve local imports to the real emitted files. External modules
  // are inert stubs, so this test makes no claim about package exports.
  const packages = new Map();
  function link(specifier, parent) {
    if (specifier.startsWith('.')) {
      const file = posix.join(posix.dirname(parent.identifier), specifier);
      assert.ok(modules.has(file), file);
      return modules.get(file);
    }
    if (!packages.has(specifier)) packages.set(specifier, new vm.SyntheticModule([...ids], () => {}));
    return packages.get(specifier);
  }
  const result = {};
  for (const [file, mod] of modules) {
    if (mod.status === 'unlinked') await mod.link(link);
    result[file] = { imports: mod.dependencySpecifiers, exports: Object.getOwnPropertyNames(mod.namespace) };
  }
  return result;
}

const tmp = mkdtempSync(join(tmpdir(), 'typurs-credo-emit-'));
try {
  const binaries = {};
  const outputHashes = {};
  const sources = fingerprint();
  const results = {};
  for (const [name, { path }] of Object.entries(compilers())) {
    binaries[name] = sha256(readFileSync(path));
    const dir = join(tmp, name);
    const args = ['--pretty', 'false', '--outDir', dir, '--project'];
    const { result } = check({ path, args, timeout: 120000 }, cwd, 'tsconfig.json');
    assert.equal(binaries[name], sha256(readFileSync(path)));
    assert.deepEqual(result, { status: 0, diagnostics: [] });
    results[name] = await surface(dir);
    outputHashes[name] = hashFiles(dir, expected);
  }
  assert.deepEqual(sources, fingerprint());
  assert.deepEqual(results.typurs, results.tsc);
  const files = results.typurs;
  const exports = Object.values(files).reduce((n, file) => n + file.exports.length, 0);
  assert.ok(exports > 0);
  console.log(JSON.stringify({ revision, binaries, sources, outputHashes, files, exports }, null, 2));
} finally {
  rmSync(tmp, { recursive: true, force: true });
}
