// The release binary is native. The pinned purust checkout includes a JS
// host that can build it without a previously bootstrapped native compiler.
import { execFileSync } from 'node:child_process';
import { existsSync, lstatSync, mkdirSync, mkdtempSync, readFileSync, renameSync, rmSync } from 'node:fs';
import { join } from 'node:path';
import { fileURLToPath } from 'node:url';

const workspace = fileURLToPath(new URL('../../purust/', import.meta.url));
const revision = '52a5b9f851d504f42fb9f1ffb59d8b6d12a3c98d';
const url = 'https://github.com/0x000000000000000000001/purust.git';
const lock = JSON.parse(readFileSync(new URL('../spago.lock', import.meta.url)));
const libraries = Object.entries(lock.packages).filter(([, p]) => p.type === 'local').map(([name, p]) => {
  if (!/^[a-z0-9-]+$/.test(name) || p.path !== '../purust/purust-' + name) {
    throw new Error('Unexpected local dependency ' + name);
  }
  return name;
});

function git(dir, ...args) {
  return execFileSync('git', ['--no-optional-locks', '-C', dir, ...args], { encoding: 'utf8' }).trim();
}

function check(dir, rev) {
  // Documentation and illustrations are independent of both the compiler
  // and its library sources. A docs edit can coexist with this setup.
  if (!existsSync(join(dir, '.git')) || git(dir, 'rev-parse', 'HEAD') !== rev ||
      git(dir, 'status', '--porcelain', '--untracked-files=normal', '--', '.',
        ':(top,exclude)docs/', ':(top,exclude)assets/', ':(top,exclude)README.md')) {
    throw new Error('Expected a clean checkout of the build sources at ' + rev + ' in ' + dir + '. Use a separate workspace to keep local changes.');
  }
}

// Only ever run the dependency fetcher inside staging. Keep partial
// downloads and checkout operations away from existing sibling projects.
function setup(checkOnly) {
  let stage;
  const pending = [];
  function locate(name) {
    const dir = join(workspace, name);
    if (lstatSync(dir, { throwIfNoEntry: false })) return { path: dir, missing: false };
    if (checkOnly) throw new Error('Missing ' + dir);
    if (!stage) {
      mkdirSync(workspace, { recursive: true });
      stage = mkdtempSync(join(workspace, '.typurs-'));
    }
    const tmp = join(stage, name);
    pending.push({ tmp, dir });
    return { path: tmp, missing: true };
  }
  try {
    const { path: compiler, missing: fetchCompiler } = locate('purust');
    if (fetchCompiler) {
      mkdirSync(compiler);
      git(compiler, 'init', '-q');
      git(compiler, 'remote', 'add', 'origin', url);
      git(compiler, 'fetch', '-q', '--depth=1', 'origin', revision);
      git(compiler, 'checkout', '-q', '--detach', revision);
    }
    check(compiler, revision);
    const pins = JSON.parse(readFileSync(join(compiler, 'bootstrap-sources.json'))).libraries;
    const missing = [];
    for (const name of libraries) {
      if (!pins[name]) throw new Error('Missing purust pin for ' + name);
      const lib = locate('purust-' + name);
      if (lib.missing) missing.push(name);
      else check(lib.path, pins[name].rev);
    }
    if (missing.length) {
      execFileSync(process.execPath, [join(compiler, 'tools/ci/fetch-bootstrap.mjs'),
        '--lib-root', stage, '--libs', missing.join(',')], { stdio: 'inherit' });
      for (const name of missing) check(join(stage, 'purust-' + name), pins[name].rev);
    }
    for (const { tmp, dir } of pending) {
      if (lstatSync(dir, { throwIfNoEntry: false })) throw new Error('Destination appeared during setup ' + dir);
      renameSync(tmp, dir);
    }
    console.log('Verified purust ' + revision.slice(0, 12) + ' and ' + libraries.length + ' pinned libraries.');
  } finally {
    if (stage) rmSync(stage, { recursive: true, force: true });
  }
}

if (process.argv.length === 2) setup(false);
else if (process.argv.length === 3 && process.argv[2] === '--check') setup(true);
else throw new Error('Usage: node tools/bootstrap.mjs [--check]');
