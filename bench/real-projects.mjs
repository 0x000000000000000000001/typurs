#!/usr/bin/env node
// Reproducible equivalent-work diagnostic parity and wall-clock/RSS harness
// for pinned real-world pure TypeScript projects (no JSX/TSX).
import { execFileSync, spawn } from 'node:child_process';
import { createHash } from 'node:crypto';
import { cpSync, existsSync, mkdirSync, readFileSync, rmSync, writeFileSync } from 'node:fs';
import { dirname, join, relative, resolve } from 'node:path';
import { fileURLToPath } from 'node:url';

const ROOT = resolve(dirname(fileURLToPath(import.meta.url)), '..');
const CATALOG_PATH = resolve(ROOT, 'bench/real-projects.json');
const CACHE_ROOT = resolve(ROOT, 'tools/.cache/real-projects');
const TIMED_FLAGS = ['--noEmit', '--incremental', 'false', '--pretty', 'false'];

function sha256File(path) {
  return createHash('sha256').update(readFileSync(path)).digest('hex');
}

function median(values) {
  const sorted = [...values].sort((a, b) => a - b);
  const mid = Math.floor(sorted.length / 2);
  return sorted.length % 2 ? sorted[mid] : (sorted[mid - 1] + sorted[mid]) / 2;
}

function loadCatalog() {
  return JSON.parse(readFileSync(CATALOG_PATH, 'utf8'));
}

function selectProjects(catalog, names, tier) {
  let list = catalog.projects;
  if (tier !== null) list = list.filter(p => p.tier === tier);
  if (names.length) {
    const byName = new Map(catalog.projects.map(p => [p.name, p]));
    list = names.map(name => {
      const p = byName.get(name);
      if (!p) throw new Error(`Unknown project '${name}' in bench/real-projects.json`);
      return p;
    });
  }
  return list;
}

function ensureCheckout(dest, repo, commit) {
  if (existsSync(join(dest, '.git'))) {
    const head = execFileSync('git', ['-C', dest, 'rev-parse', 'HEAD'], { encoding: 'utf8' }).trim();
    if (head === commit) return;
  }
  rmSync(dest, { recursive: true, force: true });
  mkdirSync(dest, { recursive: true });
  execFileSync('git', ['init', '-q', dest], { stdio: 'inherit' });
  execFileSync('git', ['-C', dest, 'fetch', '-q', '--depth', '1', repo, commit], { stdio: 'inherit' });
  execFileSync('git', ['-C', dest, '-c', 'advice.detachedHead=false', 'checkout', '-q', 'FETCH_HEAD'], { stdio: 'inherit' });
}

function projectConfig(catalog, project) {
  if (project.suiteDir) {
    const base = join(CACHE_ROOT, 'suite', project.suiteDir);
    return { cwd: base, config: resolve(base, project.project), temporary: false };
  }
  const base = join(CACHE_ROOT, project.dir, project.workdir || '.');
  if (project.tsconfig) {
    const cfg = join(base, 'tsconfig.typurs-bench.json');
    writeFileSync(cfg, JSON.stringify(project.tsconfig, null, 2) + '\n');
    return { cwd: base, config: cfg, temporary: true };
  }
  return { cwd: base, config: resolve(base, project.project), temporary: false };
}

function parseDiagnostics(output, cwd) {
  const diags = [];
  for (const line of output.split('\n')) {
    const m = /^(.+?)\((\d+),(\d+)\): error (TS\d+):/.exec(line.trim());
    if (!m) continue;
    const file = relative(cwd, resolve(cwd, m[1])).replaceAll('\\', '/');
    diags.push(`${file}(${m[2]},${m[3]}) ${m[4]}`);
  }
  return diags.sort();
}

const activeChildPids = new Set();

function killProcessGroup(pid, signal) {
  if (!pid) return;
  try {
    process.kill(-pid, signal);
  } catch {
    try {
      process.kill(pid, signal);
    } catch {}
  }
}

function killAllActiveChildren() {
  for (const pid of activeChildPids) {
    killProcessGroup(pid, 'SIGKILL');
  }
  activeChildPids.clear();
}

process.on('exit', killAllActiveChildren);
for (const sig of ['SIGINT', 'SIGTERM', 'SIGHUP']) {
  process.on(sig, () => {
    killAllActiveChildren();
    process.exit(128);
  });
}

function runMeasured(bin, args, cwd, timeoutMs) {
  const isDarwin = process.platform === 'darwin';
  const cmd = isDarwin ? '/usr/bin/time' : bin;
  const cmdArgs = isDarwin ? ['-l', bin, ...args] : args;
  const t0 = performance.now();
  return new Promise((resolvePromise, rejectPromise) => {
    const child = spawn(cmd, cmdArgs, {
      cwd,
      detached: true,
      stdio: ['ignore', 'pipe', 'pipe'],
    });
    if (child.pid) activeChildPids.add(child.pid);
    const stdoutChunks = [];
    const stderrChunks = [];
    let timedOut = false;
    let killTimer = null;
    child.stdout.on('data', chunk => stdoutChunks.push(chunk));
    child.stderr.on('data', chunk => stderrChunks.push(chunk));
    const timer = setTimeout(() => {
      timedOut = true;
      killProcessGroup(child.pid, 'SIGTERM');
      killTimer = setTimeout(() => killProcessGroup(child.pid, 'SIGKILL'), 500);
      killTimer.unref();
    }, timeoutMs);
    timer.unref();
    child.on('error', err => {
      clearTimeout(timer);
      if (killTimer) clearTimeout(killTimer);
      killProcessGroup(child.pid, 'SIGKILL');
      if (child.pid) activeChildPids.delete(child.pid);
      rejectPromise(err);
    });
    child.on('close', (code, signal) => {
      clearTimeout(timer);
      if (killTimer) clearTimeout(killTimer);
      killProcessGroup(child.pid, 'SIGKILL');
      if (child.pid) activeChildPids.delete(child.pid);
      const wallMs = performance.now() - t0;
      if (timedOut) {
        const err = new Error(`ETIMEDOUT after ${timeoutMs} ms: ${bin} ${args.join(' ')}`);
        err.code = 'ETIMEDOUT';
        rejectPromise(err);
        return;
      }
      const stdout = Buffer.concat(stdoutChunks).toString('utf8');
      const stderr = Buffer.concat(stderrChunks).toString('utf8');
      const rssMatch = isDarwin ? /^\s*(\d+)\s+maximum resident set size/m.exec(stderr) : null;
      const insnMatch = isDarwin ? /^\s*(\d+)\s+instructions retired/m.exec(stderr) : null;
      const peakRssMiB = rssMatch ? Number(rssMatch[1]) / (1024 * 1024) : null;
      const instructions = insnMatch ? Number(insnMatch[1]) : null;
      resolvePromise({ status: code ?? (signal ? 128 : 1), stdout, stderr, wallMs, peakRssMiB, instructions });
    });
  });
}

async function main() {
  const argv = process.argv.slice(2);
  const cmd = argv[0] || 'check';
  let names = [];
  let tier = null;
  let runs = 5;
  let warmup = 1;
  let timeoutMs = 120000;
  let typursBin = resolve(ROOT, process.env.TYPURS || 'bin/typurs');
  let tscBin = resolve(ROOT, process.env.TSC || 'tools/.cache/tsc');
  let tsrsBin = null;

  for (let i = 1; i < argv.length; i++) {
    const a = argv[i];
    if (a === '--projects') names = argv[++i].split(',').filter(Boolean);
    else if (a === '--tier') tier = Number(argv[++i]);
    else if (a === '--runs') runs = Number(argv[++i]);
    else if (a === '--warmup') warmup = Number(argv[++i]);
    else if (a === '--timeout') timeoutMs = Number(argv[++i]) * 1000;
    else if (a === '--typurs') typursBin = resolve(argv[++i]);
    else if (a === '--tsc') tscBin = resolve(argv[++i]);
    else if (a === '--tsrs') tsrsBin = resolve(argv[++i]);
    else throw new Error(`Unknown flag: ${a}`);
  }

  const catalog = loadCatalog();
  const projects = selectProjects(catalog, names, tier);

  if (cmd === 'prepare') {
    for (const p of projects) {
      if (p.suiteDir) {
        ensureCheckout(join(CACHE_ROOT, 'suite'), catalog.suite.repo, catalog.suite.commit);
      } else {
        const dest = join(CACHE_ROOT, p.dir);
        ensureCheckout(dest, p.repo, p.commit);
        if (p.install && !existsSync(join(dest, 'node_modules'))) {
          execFileSync('sh', ['-lc', p.install], { cwd: dest, stdio: 'inherit' });
        }
        if (p.overlay) {
          cpSync(resolve(ROOT, p.overlay), dest, { recursive: true, force: true });
        }
      }
      process.stderr.write(`prepared ${p.name}\n`);
    }
    return;
  }

  const tools = [
    { id: 'tsc', bin: tscBin },
    { id: 'typurs', bin: typursBin },
    ...(tsrsBin ? [{ id: 'tsrs', bin: tsrsBin }] : []),
  ];

  const report = {
    command: cmd,
    flags: TIMED_FLAGS,
    binaries: Object.fromEntries(tools.map(t => [t.id, { path: t.bin, sha256: sha256File(t.bin) }])),
    projects: [],
  };

  for (const p of projects) {
    const { cwd, config, temporary } = projectConfig(catalog, p);
    const args = ['-p', config, ...TIMED_FLAGS];
    try {
      const entry = { name: p.name, tier: p.tier, commit: p.commit || catalog.suite.commit, results: {} };
      const allDiags = {};
      for (const t of tools) {
        const probe = await runMeasured(t.bin, args, cwd, timeoutMs);
        const diagnostics = parseDiagnostics(probe.stdout + '\n' + probe.stderr, cwd);
        allDiags[t.id] = diagnostics;
        entry.results[t.id] = { status: probe.status, diagnosticCount: diagnostics.length, sampleDiagnostics: diagnostics.slice(0, 10) };
      }
      entry.exactDiagnosticParity =
        entry.results.tsc.status === entry.results.typurs.status &&
        allDiags.tsc.length === allDiags.typurs.length &&
        allDiags.tsc.every((d, idx) => d === allDiags.typurs[idx]);

      if (cmd === 'bench') {
        const samples = Object.fromEntries(tools.map(t => [t.id, { wallMs: [], peakRssMiB: [], instructions: [] }]));
        for (let r = 0; r < warmup + runs; r++) {
          const order = r % 2 === 0 ? tools : [...tools].reverse();
          for (const t of order) {
            const m = await runMeasured(t.bin, args, cwd, timeoutMs);
            if (r >= warmup) {
              samples[t.id].wallMs.push(Number(m.wallMs.toFixed(2)));
              if (m.peakRssMiB !== null) samples[t.id].peakRssMiB.push(Number(m.peakRssMiB.toFixed(2)));
              if (m.instructions !== null) samples[t.id].instructions.push(m.instructions);
            }
          }
        }
        for (const t of tools) {
          const s = samples[t.id];
          entry.results[t.id].medianWallMs = Number(median(s.wallMs).toFixed(2));
          entry.results[t.id].samplesWallMs = s.wallMs;
          if (s.peakRssMiB.length) entry.results[t.id].medianPeakRssMiB = Number(median(s.peakRssMiB).toFixed(2));
          if (s.instructions.length) entry.results[t.id].medianInstructions = Math.round(median(s.instructions));
        }
      }
      report.projects.push(entry);
    } finally {
      if (temporary) rmSync(config, { force: true });
    }
  }
  console.log(JSON.stringify(report, null, 2));
}

main().catch(err => {
  process.stderr.write((err && err.stack ? err.stack : String(err)) + '\n');
  process.exit(1);
});
