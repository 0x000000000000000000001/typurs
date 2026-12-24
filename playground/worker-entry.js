// Browser Web Worker entry point for typurs (in-memory JS engine).
// Protocol is intentionally engine-agnostic so a future Rust/WASM (purust)
// worker can drop in without changing any UI code:
//
// Request:  { id, type: "compile", payload: { source?, files?, entry?, options? } }
// Response: { id, type: "result", engine, entry, js, dts, outputs, diagnostics, timingMs }
//       or: { id, type: "error", engine, error }

import { compile } from '../output/portable/Typurs.Compiler/index.js';
import { options as parseOptions, moduleErrors, version } from '../output/portable/Typurs.Options/index.js';
import { WORKSPACE_ROOT, resetVfs, resolvePosix } from './shims/vfs.js';
import { readTimings, resetTimings } from './shims/timing.js';

export const ENGINE_INFO = {
  kind: 'js',
  label: 'PureScript -> JS (browser)',
  version,
};

const WORKSPACE_PREFIX = WORKSPACE_ROOT + '/';
const DIAG_PATTERN = /^(.*)\((\d+),(\d+)\):\s+(error|warning)\s+TS(\d+):\s+([\s\S]*)$/;
const TS_SOURCE_EXT = /\.(?:[cm]?ts)$/i;

const now = () =>
  typeof performance !== 'undefined' && typeof performance.now === 'function'
    ? performance.now()
    : Date.now();

function toDisplayPath(filePath) {
  if (!filePath) return '';
  if (filePath.startsWith(WORKSPACE_PREFIX)) {
    return filePath.slice(WORKSPACE_PREFIX.length);
  }
  return filePath;
}

function parseDiagnostic(raw) {
  const match = DIAG_PATTERN.exec(raw);
  if (!match) {
    return {
      file: '',
      line: 1,
      column: 1,
      severity: 'error',
      code: 0,
      message: raw,
      raw,
    };
  }
  return {
    file: toDisplayPath(match[1]),
    line: Number(match[2]),
    column: Number(match[3]),
    severity: match[4],
    code: Number(match[5]),
    message: match[6],
    raw: `${toDisplayPath(match[1])}(${match[2]},${match[3]}): ${match[4]} TS${match[5]}: ${match[6]}`,
  };
}

function normalizeWorkspace(request) {
  const rawEntry = typeof request.entry === 'string' && request.entry.trim()
    ? request.entry.trim()
    : 'main.ts';

  const fileMap = {};
  if (request.files && typeof request.files === 'object') {
    for (const [name, content] of Object.entries(request.files)) {
      const cleanName = toDisplayPath(resolvePosix(WORKSPACE_ROOT, name));
      fileMap[cleanName] = String(content ?? '');
    }
  } else {
    const cleanEntry = toDisplayPath(resolvePosix(WORKSPACE_ROOT, rawEntry));
    fileMap[cleanEntry] = String(request.source ?? '');
  }

  const names = Object.keys(fileMap);
  const cleanEntry = toDisplayPath(resolvePosix(WORKSPACE_ROOT, rawEntry));
  const activeEntry = Object.prototype.hasOwnProperty.call(fileMap, cleanEntry)
    ? cleanEntry
    : (names.find(n => TS_SOURCE_EXT.test(n)) ?? names[0] ?? 'main.ts');

  if (names.length === 0) {
    fileMap[activeEntry] = '';
  }

  return { fileMap, activeEntry };
}

function buildCliArgs(fileMap, activeEntry, opts = {}) {
  const args = ['--ignoreConfig'];

  const target = typeof opts.target === 'string' && opts.target ? opts.target : 'esnext';
  args.push('--target', target);

  if (opts.declaration) args.push('--declaration');
  if (opts.noUncheckedIndexedAccess) args.push('--noUncheckedIndexedAccess');
  if (opts.noCheck) args.push('--noCheck');
  if (opts.noEmit) args.push('--noEmit');
  if (opts.noEmitOnError) args.push('--noEmitOnError');
  if (opts.skipLibCheck) args.push('--skipLibCheck');
  if (opts.sourceMap) args.push('--sourceMap');

  const sourceFiles = Object.keys(fileMap)
    .filter(name => TS_SOURCE_EXT.test(name))
    .sort((a, b) => {
      if (a === activeEntry) return -1;
      if (b === activeEntry) return 1;
      return a.localeCompare(b);
    });

  for (const name of sourceFiles) {
    args.push(resolvePosix(WORKSPACE_ROOT, name));
  }
  return args;
}

export function compileInMemory(request = {}) {
  const { fileMap, activeEntry } = normalizeWorkspace(request);
  const opts = request.options ?? {};

  resetVfs(fileMap);
  resetTimings();

  const args = buildCliArgs(fileMap, activeEntry, opts);
  const parsed = parseOptions(args);
  const configErrors = [];
  if (parsed.error) configErrors.push(parsed.error);
  const modErrs = moduleErrors(parsed);
  if (Array.isArray(modErrs) && modErrs.length) {
    configErrors.push(...modErrs);
  }

  if (configErrors.length > 0) {
    return {
      engine: ENGINE_INFO,
      entry: activeEntry,
      js: '',
      dts: '',
      outputs: {},
      diagnostics: configErrors.map(parseDiagnostic),
      timingMs: { parse: 0, check: 0, emit: 0, total: 0 },
    };
  }

  const t0 = now();
  const batch = compile(parsed)();
  const totalMs = now() - t0;
  const timingMs = readTimings(totalMs);

  const outputs = {};
  const diagnostics = [];
  const seenDiag = new Set();

  for (const item of batch) {
    const out = item.output;
    const displayFile = toDisplayPath(out.file);
    outputs[displayFile] = {
      js: out.js || '',
      dts: out.dts || '',
      mappings: out.mappings || '',
      canEmit: Boolean(out.canEmit),
      declarationError: out.declarationError || '',
    };
    if (Array.isArray(out.errors)) {
      for (const raw of out.errors) {
        const parsedDiag = parseDiagnostic(raw);
        if (!parsedDiag.file) parsedDiag.file = displayFile;
        const dedupKey = `${parsedDiag.file}:${parsedDiag.line}:${parsedDiag.column}:${parsedDiag.code}:${parsedDiag.message}`;
        if (!seenDiag.has(dedupKey)) {
          seenDiag.add(dedupKey);
          diagnostics.push(parsedDiag);
        }
      }
    }
  }

  diagnostics.sort((a, b) => {
    const aPrimary = a.file === activeEntry ? 0 : 1;
    const bPrimary = b.file === activeEntry ? 0 : 1;
    if (aPrimary !== bPrimary) return aPrimary - bPrimary;
    if (a.file !== b.file) return a.file.localeCompare(b.file);
    if (a.line !== b.line) return a.line - b.line;
    if (a.column !== b.column) return a.column - b.column;
    return a.code - b.code;
  });

  const activeOut = outputs[activeEntry] ?? { js: '', dts: '', mappings: '', canEmit: false, declarationError: '' };
  const hasErrors = diagnostics.length > 0;
  const suppressEmit = Boolean(opts.noEmitOnError) && hasErrors;

  if (suppressEmit) {
    for (const key of Object.keys(outputs)) {
      outputs[key] = { ...outputs[key], js: '', dts: '', mappings: '' };
    }
  }

  return {
    engine: ENGINE_INFO,
    entry: activeEntry,
    js: suppressEmit ? '' : activeOut.js,
    dts: suppressEmit ? '' : activeOut.dts,
    outputs,
    diagnostics,
    timingMs,
  };
}

// Expose a clean handle for sandboxed tests and register the Web Worker loop.
if (typeof globalThis !== 'undefined') {
  globalThis.__typursPlayground = {
    ENGINE_INFO,
    compileInMemory,
  };
}

if (typeof self !== 'undefined' && typeof self.postMessage === 'function' && typeof window === 'undefined') {
  self.onmessage = event => {
    const msg = event && event.data ? event.data : {};
    if (msg.type === 'compile') {
      try {
        const result = compileInMemory(msg.payload || {});
        self.postMessage({ id: msg.id, type: 'result', ...result });
      } catch (err) {
        self.postMessage({
          id: msg.id,
          type: 'error',
          engine: ENGINE_INFO,
          error: err && err.stack ? String(err.stack) : String(err),
        });
      }
    } else if (msg.type === 'ping') {
      self.postMessage({ id: msg.id, type: 'pong', engine: ENGINE_INFO });
    }
  };
  self.postMessage({ type: 'ready', engine: ENGINE_INFO });
}
