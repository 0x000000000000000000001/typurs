import assert from 'node:assert/strict';
import fs from 'node:fs';
import path from 'node:path';
import vm from 'node:vm';
import { fileURLToPath } from 'node:url';
import { PRESETS } from '../playground/presets.js';

const testDir = path.dirname(fileURLToPath(import.meta.url));
const repoRoot = path.resolve(testDir, '..');
const docsDir = path.join(repoRoot, 'docs');
const workerPath = path.join(docsDir, 'playground', 'worker.js');

// 1. Verify static GitHub Pages files and preserve existing benchmark assets.
for (const rel of [
  '.nojekyll',
  'index.html',
  'playground/worker.js',
  'playground/app.js',
  'playground/style.css',
  'assets/bench-ratio-ts7-dark.svg',
  'assets/bench-ratio-ts7-light.svg',
]) {
  const full = path.join(docsDir, rel);
  assert.ok(fs.existsSync(full), `Expected docs/${rel} to exist`);
}

// 2. Load the bundled worker inside a strict zero-Node browser-like sandbox.
const workerCode = fs.readFileSync(workerPath, 'utf8');
assert.ok(!workerCode.includes('node:fs'), 'worker.js must not reference node:fs');
assert.ok(!workerCode.includes('node:path'), 'worker.js must not reference node:path');

const inbox = [];
const sandbox = {
  console,
  TextEncoder,
  TextDecoder,
  performance,
  setTimeout,
  clearTimeout,
  URL,
  postMessage: msg => inbox.push(msg),
};
sandbox.self = sandbox;
sandbox.globalThis = sandbox;

vm.runInNewContext(workerCode, sandbox, { filename: 'docs/playground/worker.js' });

assert.equal(inbox.length, 1, 'Worker should emit a ready event on boot');
assert.equal(inbox[0].type, 'ready');
assert.equal(inbox[0].engine.kind, 'js');
assert.equal(typeof sandbox.onmessage, 'function', 'Worker should register self.onmessage');

let reqId = 1;
function compile(payload) {
  const id = reqId++;
  const before = inbox.length;
  sandbox.onmessage({ data: { id, type: 'compile', payload } });
  assert.equal(inbox.length, before + 1, 'Worker should respond synchronously to compile');
  const reply = inbox[before];
  assert.equal(reply.id, id);
  assert.equal(reply.type, 'result', `Unexpected worker reply: ${JSON.stringify(reply)}`);
  return reply;
}

function assertTiming(t, label) {
  for (const key of ['parse', 'check', 'emit', 'total']) {
    assert.equal(typeof t[key], 'number', `${label}: timingMs.${key} must be a number`);
    assert.ok(Number.isFinite(t[key]) && t[key] >= 0, `${label}: timingMs.${key} must be >= 0`);
  }
  assert.ok(t.total >= t.parse + t.emit - 0.05, `${label}: total timing must cover parse + emit`);
}

// 3. Valid single-file TypeScript with .d.ts emit.
{
  const res = compile({
    source: 'export const add = (a: number, b: number): number => a + b;\nexport const sum: number = add(20, 22);\n',
    options: { declaration: true },
  });
  assert.equal(res.diagnostics.length, 0, 'Valid TS should have 0 diagnostics');
  assert.match(res.js, /export const add = \(a, b\) => a \+ b;/);
  assert.match(res.js, /export const sum = add\(20, 22\);/);
  assert.match(res.dts, /export declare const add: \(a: number, b: number\) => number;/);
  assertTiming(res.timingMs, 'valid-ts');
}

// 4. Intentional type error detection (line, column, code, message).
{
  const res = compile({
    source: 'const count: number = "not a number";\n',
  });
  assert.ok(res.diagnostics.length >= 1, 'Invalid TS should produce at least one diagnostic');
  const first = res.diagnostics[0];
  assert.equal(first.file, 'main.ts');
  assert.equal(first.line, 1);
  assert.equal(first.column, 7);
  assert.equal(first.code, 2322);
  assert.match(first.message, /not assignable to type 'number'/);
  assertTiming(res.timingMs, 'invalid-ts');
}

// 5. --noEmitOnError suppresses JS output when diagnostics exist; --noCheck skips type errors.
{
  const suppressed = compile({
    source: 'export const broken: number = "oops";\n',
    options: { noEmitOnError: true },
  });
  assert.ok(suppressed.diagnostics.length >= 1);
  assert.equal(suppressed.js, '');

  const unchecked = compile({
    source: 'export const broken: number = "oops";\n',
    options: { noCheck: true },
  });
  assert.equal(unchecked.diagnostics.length, 0);
  assert.match(unchecked.js, /export const broken = "oops";/);
}

// 6. Multi-file virtual project (valid + cross-file type error).
{
  const ok = compile({
    files: {
      'math.ts': 'export function square(n: number): number { return n * n; }\n',
      'main.ts': 'import { square } from "./math";\nexport const result: number = square(9);\n',
    },
    entry: 'main.ts',
    options: { declaration: true },
  });
  assert.equal(ok.diagnostics.length, 0);
  assert.match(ok.js, /square\(9\)/);
  assert.match(ok.outputs['math.ts'].js, /return n \* n;/);

  const broken = compile({
    files: {
      'math.ts': 'export function square(n: number): number { return n * n; }\n',
      'main.ts': 'import { square } from "./math";\nexport const result: number = square("nine");\n',
    },
    entry: 'main.ts',
  });
  assert.ok(broken.diagnostics.length >= 1, 'Cross-file type mismatch must be reported');
  assert.equal(broken.diagnostics[0].file, 'main.ts');
  assert.equal(broken.diagnostics[0].line, 2);
  assert.equal(broken.diagnostics[0].code, 2345);
}

// 7. All playground presets match their expected diagnostic status.
for (const preset of PRESETS) {
  const res = compile({
    files: preset.files,
    entry: preset.entry,
    options: preset.options,
  });
  assertTiming(res.timingMs, `preset:${preset.id}`);
  if (preset.expectErrors) {
    assert.ok(res.diagnostics.length > 0, `Preset '${preset.id}' should report diagnostics`);
  } else {
    assert.equal(
      res.diagnostics.length,
      0,
      `Preset '${preset.id}' had unexpected diagnostics: ${res.diagnostics.map(d => d.raw).join('; ')}`
    );
    assert.ok(res.js.trim().length > 0, `Preset '${preset.id}' should emit JavaScript`);
  }
}

console.log(`playground smoke tests passed (${PRESETS.length} presets + 6 core checks)`);
