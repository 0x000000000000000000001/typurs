// Optional integration test. Run node tools/credo-web.mjs with the neighboring
// purescript-credo checkout and its npm dependencies already installed.
// TYPURS selects the executable, as in tools/differential.mjs.
// With --bench N, verify both warm-ups and check output hashes on each run.
import assert from 'node:assert/strict';
import { spawnSync } from 'node:child_process';
import { existsSync, mkdirSync, mkdtempSync, readdirSync, readFileSync, rmSync, symlinkSync, writeFileSync } from 'node:fs';
import { availableParallelism, cpus, release, tmpdir } from 'node:os';
import { join, resolve } from 'node:path';
import { fileURLToPath, pathToFileURL } from 'node:url';
import { check, compilers, revision } from './reference.mjs';
import { hashFiles, sha256 } from '../bench/hash.mjs';
import { summary } from '../bench/stats.mjs';

const rounds = process.argv[2] === '--bench' ? Number(process.argv[3] ?? 10) : 0;
const memory = process.argv[2] === '--memory';
if (memory) {
  assert.equal(process.platform, 'darwin', 'The memory probe uses macOS /usr/bin/time -l');
  assert.ok(process.argv.length <= 4, 'Usage: node tools/credo-web.mjs --memory [previous-binary]');
} else if (process.argv.length > 2) {
  assert.ok(Number.isSafeInteger(rounds) && rounds >= 3 && process.argv.length <= 4,
    'Usage: node tools/credo-web.mjs [--bench rounds] with at least three rounds');
}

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

const files = [web + '/Qr.ts', web + '/Http.ts'];
const flags = [...strict, '--skipLibCheck', '--declaration', '--rootDir', web];
const outputs = ['Http.d.ts', 'Http.js', 'Qr.d.ts', 'Qr.js'];
function fingerprints() {
  const sources = [...files, 'package.json', 'package-lock.json'];
  const dependencies = ['@types/node', '@types/qrcode', 'undici-types', 'qrcode'].flatMap(pkg => {
    const dir = 'node_modules/' + pkg;
    return readdirSync(join(credo, dir), {recursive: true})
      .filter(f => /(?:^|\/)package\.json$|\.d\.[cm]?ts$/.test(f))
      .map(f => dir + '/' + f);
  }).sort();
  return {
    binaries: Object.fromEntries(Object.entries(pair).map(([name, compiler]) =>
      [name, sha256(readFileSync(compiler.path))])),
    sources: Object.fromEntries(sources.map(file => [file, sha256(readFileSync(join(credo, file)))])),
    dependencyFiles: dependencies.length,
    dependencySha256: hashFiles(credo, dependencies),
  };
}

// Separate from wall-clock measurements. On macOS, time -l reports the
// child process's maximum resident set size in bytes. Use fresh output
// directories and validate each run against the corresponding warm-up.
async function measureMemory(scratch, initial, outputHashes, expectedResults) {
  const prior = process.argv[3] && resolve(process.argv[3]);
  const paths = { typurs: pair.typurs.path, tsc: pair.tsc.path };
  if (prior) paths.previous = prior;
  const previous = prior && sha256(readFileSync(prior));
  // A change in the declaration printer can change the bytes without
  // changing this API. Check the prior binary with the same consumers and
  // runtime cases before using its own output digest for the memory runs.
  let previousOutputHash;
  if (prior) {
    const dir = join(scratch, 'prior-warmup');
    const args = [...flags, '--outDir', dir, files[0]];
    const { result } = check({ path: prior, args }, credo, files[1]);
    assert.deepEqual(result, clean);
    assert.deepEqual(readdirSync(dir).sort(), outputs);
    previousOutputHash = hashFiles(dir, outputs);
    consume(dir);
    assert.deepEqual(await exercise(dir), expectedResults);
  }
  const names = Object.keys(paths);
  const bytes = Object.fromEntries(names.map(name => [name, []]));
  for (let i = 0; i < 6; ++i) {
    for (const name of names) {
      const dir = join(scratch, 'rss', name + i);
      const args = ['-l', paths[name], ...flags, '--outDir', dir, ...files];
      const proc = spawnSync('/usr/bin/time', args, { cwd: credo, encoding: 'utf8', timeout: 30000 });
      assert.ifError(proc.error);
      assert.equal(proc.status, 0, proc.stderr + proc.stdout);
      const match = proc.stderr.match(/^\s*(\d+)\s+maximum resident set size$/m);
      assert.ok(match, proc.stderr);
      bytes[name].push(Number(match[1]));
      assert.deepEqual(readdirSync(dir).sort(), outputs);
      const expected = name === 'previous' ? previousOutputHash : outputHashes[name];
      assert.equal(hashFiles(dir, outputs), expected);
    }
    names.reverse();
  }
  assert.deepEqual(fingerprints(), initial);
  if (prior) assert.equal(previous, sha256(readFileSync(prior)));
  return { revision, ...initial, previous, previousOutputHash, flags, files, outputs, outputHashes,
    host: [process.platform, release(), process.arch, cpus()[0]?.model],
    tool: '/usr/bin/time -l', peakResidentBytes: bytes };
}

const scratch = mkdtempSync(join(tmpdir(), 'typurs-credo-web-'));
try {
  writeFileSync(join(scratch, 'package.json'), '{"type":"module"}');
  mkdirSync(join(scratch, 'node_modules'));
  symlinkSync(qrPackage, join(scratch, 'node_modules/qrcode'), 'junction');
  const initial = rounds || memory ? fingerprints() : null;
  const results = {};
  const outputHashes = {};
  const samples = { typurs: [], tsc: [] };
  for (let round = 0; round <= rounds; ++round) {
    for (const tool of round % 2 ? ['typurs', 'tsc'] : ['tsc', 'typurs']) {
      const dir = join(scratch, tool);
      rmSync(dir, { recursive: true, force: true });
      const args = [...flags, '--outDir', dir, files[0]];
      const { result, ms } = check({ ...pair[tool], args }, credo, files[1]);
      assert.deepEqual(result, clean, tool + ' failed to compile the web examples');
      assert.deepEqual(readdirSync(dir).sort(), outputs);
      const hash = hashFiles(dir, outputs);
      if (round === 0) {
        outputHashes[tool] = hash;
        consume(dir);
        results[tool] = await exercise(dir);
      } else {
        assert.equal(hash, outputHashes[tool], tool + ' changed its output');
        samples[tool].push(ms);
      }
    }
    if (!round) assert.equal(results.typurs, results.tsc);
  }
  if (memory) {
    console.log(JSON.stringify(await measureMemory(scratch, initial, outputHashes, results.tsc), null, 2));
  } else if (rounds) {
    assert.deepEqual(fingerprints(), initial);
    console.log(JSON.stringify({
      scope: 'Credo Web. Check and emit JS and declarations with installed packages and default libraries.',
      revision, ...initial, flags, files, outputs, outputHashes, rounds, warmupRounds: 1,
      node: process.version, host: [process.platform, release(), process.arch, cpus()[0]?.model],
      parallelism: { available: availableParallelism(), TYPURS_JOBS: process.env.TYPURS_JOBS ?? null,
        GOMAXPROCS: process.env.GOMAXPROCS ?? null },
      tsc: summary(samples.tsc), typurs: summary(samples.typurs),
    }, null, 2));
  } else {
    console.log('Credo Web Qr.ts and Http.ts match TypeScript 7 on strict NodeNext emit, declaration consumers, local QR and mocked HTTP');
  }
} finally {
  rmSync(scratch, { recursive: true, force: true });
}
