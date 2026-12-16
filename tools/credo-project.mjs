// Optional full-project probe. Report compiler errors separately from
// process failures and preserve the original project configuration.
import { execFileSync } from 'node:child_process';
import { createHash } from 'node:crypto';
import { readFileSync } from 'node:fs';
import { join } from 'node:path';
import { fileURLToPath } from 'node:url';
import { isDeepStrictEqual } from 'node:util';
import { check, compilers, revision } from './reference.mjs';

const cwd = fileURLToPath(new URL('../../purescript-credo/', import.meta.url));
const sha = path => createHash('sha256').update(readFileSync(path)).digest('hex');
const git = (...args) => execFileSync('git', args, {cwd, encoding: 'utf8'}).trim();
const tracked = git('ls-files', '--', '*.ts').split('\n').filter(Boolean);
const manifest = {
  head: git('rev-parse', 'HEAD'),
  clean: git('status', '--porcelain') === '',
  inputs: Object.fromEntries([...tracked, 'tsconfig.json', 'package.json', 'package-lock.json']
    .map(file => [file, sha(join(cwd, file))])),
};
const pair = compilers({project: true});
const sources = {};
function summarize(result) {
  const codes = {};
  let dependencies = 0;
  for (const diagnostic of result.diagnostics) {
    const code = diagnostic.split(' ').at(-1);
    codes[code] = (codes[code] ?? 0) + 1;
    if (diagnostic.startsWith('node_modules/')) ++dependencies;
  }
  return { status: result.status, total: result.diagnostics.length, dependencies,
    project: result.diagnostics.length - dependencies, codes };
}
const results = {};
for (const [name, compiler] of Object.entries(pair)) {
  const hash = sha(compiler.path);
  const { result } = check({ path: compiler.path, args: ['--noEmit', '--project'] }, cwd, 'tsconfig.json');
  if (hash !== sha(compiler.path)) throw new Error(name + ' changed during verification');
  sources[name] = hash;
  results[name] = result;
}
const matches = isDeepStrictEqual(results.typurs, results.tsc);
console.log(JSON.stringify({ revision, binaries: sources, manifest,
  command: '--noEmit --project tsconfig.json', matches,
  diagnostics: { tsc: results.tsc.diagnostics, typurs: results.typurs.diagnostics },
  tsc: summarize(results.tsc), typurs: summarize(results.typurs) }, null, 2));
if (!matches) process.exitCode = 1;
