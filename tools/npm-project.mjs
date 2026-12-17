// Compile five unmodified npm packages in one strict project. Keep the
// published dependency types separate from the sources under test.
// No package code, scripts or generated JavaScript are executed.
import assert from 'node:assert/strict';
import { execFileSync } from 'node:child_process';
import {
  copyFileSync, mkdirSync, mkdtempSync, readFileSync, readdirSync, rmSync, writeFileSync,
} from 'node:fs';
import { tmpdir } from 'node:os';
import { dirname, join, relative } from 'node:path';
import { hashFiles } from '../bench/hash.mjs';
import { flags, root } from '../bench/npm-workloads.mjs';
import { check, compilers, verifyCheckout } from './reference.mjs';

const entries = ['hash', 'wipe', 'random', 'sha512', 'ed25519'].map(name => name + '/' + name + '.ts');
const sources = [...entries, 'random/source/index.ts', 'random/source/system.ts'];
const dependencies = [
  ...['hash', 'wipe', 'random', 'sha512', 'binary'].flatMap(name => [name + '/package.json', name + '/lib/' + name + '.d.ts']),
  'random/lib/source/index.d.ts', 'random/lib/source/system.d.ts',
];
const js = sources.map(file => file.replace(/\.ts$/, '.js')).sort();
const declarations = sources.map(file => file.replace(/\.ts$/, '.d.ts'));
const imports = `import type { Hash } from "./hash/hash.js";
import { wipe } from "./wipe/wipe.js";
import { defaultRandomSource, type RandomSource } from "./random/random.js";
import { SHA512 } from "./sha512/sha512.js";
import { PUBLIC_KEY_LENGTH, type KeyPair } from "./ed25519/ed25519.js";
declare const state: SHA512;
declare const pair: KeyPair;
`;
const valid = imports + `const size: 32 = PUBLIC_KEY_LENGTH;
const provider: RandomSource = defaultRandomSource;
const bytes: Uint8Array = pair.publicKey;
const view: Hash = state;
const words: number = view.digestLength;
const clear: (x: Uint8Array) => unknown = wipe;
`;
const invalid = imports + `declare const view: Hash;
const size: 31 = PUBLIC_KEY_LENGTH;
const enabled: string = defaultRandomSource.isAvailable;
const bytes: string = pair.publicKey;
state.digestLength = 0;
const words: string = view.blockSize;
wipe("bad");
`;
const controls = [
  'invalid.ts(9,7) TS2322', 'invalid.ts(10,7) TS2322', 'invalid.ts(11,7) TS2322',
  'invalid.ts(12,7) TS2540', 'invalid.ts(13,7) TS2322', 'invalid.ts(14,6) TS2345',
].sort();

function copy(from, to, files) {
  for (const file of files) {
    mkdirSync(dirname(join(to, file)), { recursive: true });
    copyFileSync(join(from, file), join(to, file));
  }
}

function outputs(dir) {
  return readdirSync(dir, { recursive: true, withFileTypes: true })
    .filter(entry => entry.isFile())
    .map(entry => relative(dir, join(entry.parentPath, entry.name)).replaceAll('\\', '/')).sort();
}

function run(tool, cwd, args, expected = { status: 0, diagnostics: [] }) {
  const { result } = check({ path: pair[tool].path, args: [...flags, ...args.slice(0, -1)] }, cwd, args.at(-1));
  assert.deepEqual(result, expected, [tool, cwd, ...args].join(' '));
}

function compile(tool) {
  const out = join(project, tool);
  run(tool, project, ['--declaration', '--noEmitOnError', '--outDir', tool, ...entries]);
  assert.deepEqual(outputs(out), [...js, ...declarations].sort(), tool + ' emitted files');

  // Consumers see only the emitted declarations and the published dependencies.
  const api = join(out, 'api');
  copy(out, api, declarations);
  writeFileSync(join(api, 'valid.ts'), valid);
  writeFileSync(join(api, 'invalid.ts'), invalid);
  for (const consumer of Object.keys(pair)) {
    run(consumer, api, ['--noEmit', 'valid.ts']);
    run(consumer, api, ['--noEmit', 'invalid.ts'], { status: 2, diagnostics: controls });
  }

  const emit = join(out, 'js');
  copy(out, emit, js);
  for (const file of js) {
    execFileSync(process.execPath, ['--input-type=module', '--check'], { input: readFileSync(join(emit, file)) });
  }
  run('tsc', emit, ['--allowJs', '--removeComments', '--outDir', 'normalized', ...js]);
  const normalized = join(emit, 'normalized');
  assert.deepEqual(outputs(normalized), js, tool + ' normalized files');
  return normalized;
}

verifyCheckout();
const pair = compilers();
const project = mkdtempSync(join(tmpdir(), 'typurs-npm-project-'));
try {
  const published = join(project, 'node_modules', '@stablelib');
  copy(join(root, '@stablelib'), project, sources);
  copy(join(root, '@stablelib'), published, dependencies);
  assert.equal(hashFiles(project, sources), '5f89fc8724584802fd7c151b6245bef438fe60c86de88f26f665edf7e9bab9ae', 'source hash');
  assert.equal(hashFiles(published, dependencies), '7038f1bb6f3f3b5fbbcef593e049bafb33456220c18cb0f8ba0b51fd3f71858b', 'dependency hash');

  const reference = compile('tsc');
  const actual = compile('typurs');
  const different = js.filter(file => !readFileSync(join(reference, file)).equals(readFileSync(join(actual, file))));
  assert.deepEqual(different, [], 'JavaScript differs after TypeScript 7 reprint');
  console.log('Five npm packages passed strict compilation, JS comparison and declaration checks with both compilers');
} finally {
  rmSync(project, { recursive: true, force: true });
}
