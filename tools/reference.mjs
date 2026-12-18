// Dev-only oracle. Typurs never invokes this compiler.
import { execFileSync, spawnSync } from 'node:child_process';
import { mkdirSync, realpathSync } from 'node:fs';
import { dirname, relative, resolve } from 'node:path';
import { fileURLToPath } from 'node:url';

const here = dirname(fileURLToPath(import.meta.url));
export const revision = '4ba2fafe7b605c38d963d3697128e34b9e9c7618';
export const checkout = resolve(process.env.TS_SOURCE || resolve(here, '../../TypeScript'));
const cache = resolve(here, '.cache');
const tsc = resolve(cache, 'tsc');
const typurs = process.env.TYPURS ? resolve(process.env.TYPURS) : resolve(here, '../bin/typurs');

function git(...args) {
  return execFileSync('git', args, { cwd: checkout, encoding: 'utf8' }).trim();
}

export function verifyCheckout() {
  if (git('rev-parse', 'HEAD') !== revision || git('status', '--porcelain', '--', 'tsc')) {
    throw new Error(`Point TS_SOURCE at a clean microsoft/TypeScript checkout of ${revision}`);
  }
}

function version() {
  const result = execFileSync(tsc, ['--version'], { encoding: 'utf8' }).trim();
  if (result !== 'Version 7.1.0-dev') throw new Error('Unexpected reference compiler: ' + result);
  return result;
}

if (process.argv[1] === fileURLToPath(import.meta.url)) {
  verifyCheckout();
  mkdirSync(cache, { recursive: true });
  execFileSync('go', ['build', '-mod=readonly', '-buildvcs=false', '-o', tsc, './cmd/tsc'], {
    cwd: resolve(checkout, 'tsc'), env: { ...process.env, GOWORK: 'off' }, stdio: 'inherit',
  });
  console.log(`${tsc} — ${version()} (${revision})`);
}

export function compilers({ script = false, noLib = false, project = false } = {}) {
  version();
  const options = ['--noEmit'];
  // An implicit target may require a downlevel decorator transform.
  // Projects supply their own target in tsconfig.json.
  const target = project ? [] : ['--target', 'esnext'];
  if (!project) options.push('--ignoreConfig', '--pretty', 'false', '--strict',
    '--skipLibCheck', '--module', 'esnext', ...target);
  const detection = ['--moduleDetection', script ? 'legacy' : 'force'];
  options.push(...detection);
  if (noLib) options.push('--noLib');
  if (project) options.push('--project');
  return {
    tsc: { path: tsc, args: options },
    typurs: { path: typurs, args: ['--noEmit', ...target, ...detection, ...(project ? ['--project'] : [])] },
  };
}

export function check(compiler, cwd, file) {
  const start = process.hrtime.bigint();
  const run = spawnSync(compiler.path, [...compiler.args, file], {
    cwd, encoding: 'utf8', timeout: compiler.timeout ?? 30000, killSignal: 'SIGKILL', maxBuffer: 8 * 1024 * 1024,
  });
  const ms = Number(process.hrtime.bigint() - start) / 1e6;
  if (run.error) throw run.error;
  if (run.signal) throw new Error(`${compiler.path} on ${file}: ${run.signal}`);
  // tsc writes to stdout. Only the location and code are compared, independently
  // of wording, continuation lines, ordering and diagnostic output channel.
  const text = run.stdout + '\n' + run.stderr;
  const diagnostics = [];
  for (const line of text.split(/\r?\n/)) {
    if (!line) continue;
    const match = /^(.+)\((\d+),(\d+)\): (error|message|warning|suggestion) TS(\d+):/.exec(line);
    if (!match && /^\s/.test(line)) continue;
    const global = /^(error|message|warning|suggestion) TS(\d+):/.exec(line);
    if (global) {
      diagnostics.push(`<global> ${global[1]} TS${global[2]}`);
      continue;
    }
    if (!match) throw new Error(`${compiler.path} on ${file} emitted: ${line}`);
    const [, name, row, column, severity, code] = match;
    const source = relative(realpathSync(cwd), realpathSync(resolve(cwd, name)));
    const prefix = severity === 'error' ? '' : severity + ' ';
    diagnostics.push(`${source}(${row},${column}) ${prefix}TS${code}`);
  }
  return { ms, result: { status: run.status, diagnostics: diagnostics.sort() } };
}
