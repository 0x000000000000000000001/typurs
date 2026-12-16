// Optional integration test. Run node tools/credo-web.mjs with the neighboring
// purescript-credo checkout and its npm dependencies already installed.
// TYPURS selects the executable, as in tools/differential.mjs.
import assert from 'node:assert/strict';
import { existsSync, mkdirSync, mkdtempSync, readdirSync, rmSync, symlinkSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { fileURLToPath, pathToFileURL } from 'node:url';
import { check, compilers } from './reference.mjs';

const credo = fileURLToPath(new URL('../../purescript-credo/', import.meta.url));
const web = 'examples/web/src/Web';
const qrPackage = join(credo, 'node_modules/qrcode');
for (const file of [web + '/Qr.ts', web + '/Http.ts', 'node_modules/qrcode/package.json', 'node_modules/@types/qrcode/index.d.ts']) {
  assert.ok(existsSync(join(credo, file)), 'Missing purescript-credo/' + file);
}

const pair = compilers();
const strict = ['--ignoreConfig', '--pretty', 'false', '--strict', '--module', 'nodenext',
  '--moduleResolution', 'nodenext', '--target', 'es2022', '--noUncheckedIndexedAccess', '--experimentalDecorators'];
const clean = { status: 0, diagnostics: [] };
const imports = `import { toDataUrlImpl } from "./Qr.js";
import { requestJsonImpl, getTextImpl, postFormImpl } from "./Http.js";
`;

// Each consumer sees only the emitted declarations and JS. Check both sets
// with both compilers, including declaration diagnostics without skipLibCheck.
function consume(dir) {
  writeFileSync(join(dir, 'use.ts'), imports + `const qr: string = await toDataUrlImpl("local");
const json: { status: number; body: unknown } = await requestJsonImpl("GET", "/data", undefined);
const text: string = (await getTextImpl("/text")).body;
const link: string = (await postFormImpl("/login", { value: "ok" })).location;
`);
  writeFileSync(join(dir, 'errors.ts'), imports + `toDataUrlImpl(123);
const qr: number = await toDataUrlImpl("local");
const json: string = (await requestJsonImpl("GET", "/data", null)).body;
const text: number = (await getTextImpl("/text")).body;
postFormImpl("/login", { value: false });
`);
  const run = (compiler, file) => check({ ...compiler, args: [...strict, '--noEmit'] }, dir, file).result;
  const expected = run(pair.tsc, 'errors.ts');
  assert.equal(expected.status, 2);
  assert.deepEqual(expected.diagnostics.map(d => d.split(' ').at(-1)), ['TS2345', 'TS2322', 'TS2322', 'TS2322', 'TS2322']);
  assert.deepEqual(run(pair.typurs, 'errors.ts'), expected);
  for (const compiler of Object.values(pair)) assert.deepEqual(run(compiler, 'use.ts'), clean);
}

// Only the two named example modules are executed. Relative URLs go to
// this local fetch stub, which also verifies the request options.
async function exercise(dir) {
  const requests = [];
  const previous = globalThis.fetch;
  globalThis.fetch = async (url, init) => {
    const form = init?.body instanceof URLSearchParams;
    requests.push([url, form ? { ...init, body: init.body.toString() } : init]);
    if (url === '/data') return Response.json({ ok: true }, { status: 201 });
    if (url === '/text') return new Response('hello');
    if (url === '/login') return new Response(null, { status: 303, headers: { location: '/next' } });
    if (url === '/empty') return new Response(null, { status: 204 });
    assert.fail('Unexpected fetch URL ' + url);
  };
  try {
    const qr = await import(pathToFileURL(join(dir, 'Qr.js')).href);
    const http = await import(pathToFileURL(join(dir, 'Http.js')).href);
    const png = await qr.toDataUrlImpl('local');
    assert.match(png, /^data:image\/png;base64,iVBORw0KGgo/);
    const json = { status: 201, body: { ok: true } };
    assert.deepEqual(await http.requestJsonImpl('POST', '/data', { n: 1 }), json);
    assert.deepEqual(await http.requestJsonImpl('GET', '/data', undefined), json);
    assert.deepEqual(await http.getTextImpl('/text'), { status: 200, body: 'hello' });
    assert.deepEqual(await http.postFormImpl('/login', { key: 'a & b' }), { status: 303, location: '/next' });
    assert.deepEqual(await http.postFormImpl('/empty', {}), { status: 204, location: '' });
    assert.deepEqual(requests, [
      ['/data', { method: 'POST', headers: { 'content-type': 'application/json' }, body: '{"n":1}' }],
      ['/data', { method: 'GET' }],
      ['/text', undefined],
      ['/login', { method: 'POST', body: 'key=a+%26+b', redirect: 'manual' }],
      ['/empty', { method: 'POST', body: '', redirect: 'manual' }],
    ]);
    return png;
  } finally {
    globalThis.fetch = previous;
  }
}

const scratch = mkdtempSync(join(tmpdir(), 'typurs-credo-web-'));
try {
  writeFileSync(join(scratch, 'package.json'), '{"type":"module"}');
  mkdirSync(join(scratch, 'node_modules'));
  symlinkSync(qrPackage, join(scratch, 'node_modules/qrcode'), 'junction');
  const results = {};
  for (const [tool, compiler] of Object.entries(pair)) {
    const dir = join(scratch, tool);
    const args = [...strict, '--skipLibCheck', '--declaration', '--rootDir', web, '--outDir', dir, web + '/Qr.ts'];
    const { result } = check({ ...compiler, args }, credo, web + '/Http.ts');
    assert.deepEqual(result, clean, tool + ' failed to compile the web examples');
    assert.deepEqual(readdirSync(dir).sort(), ['Http.d.ts', 'Http.js', 'Qr.d.ts', 'Qr.js']);
    consume(dir);
    results[tool] = await exercise(dir);
  }
  assert.equal(results.typurs, results.tsc);
  console.log('Credo Web Qr.ts and Http.ts match TypeScript 7 on strict NodeNext emit, declaration consumers, local QR and mocked HTTP');
} finally {
  rmSync(scratch, { recursive: true, force: true });
}
