// Package sources and declarations are pinned by content. The checks
// consume declarations separately from the original implementations.
import { resolve } from 'node:path';
import { fileURLToPath } from 'node:url';

export const root = resolve(process.env.TYPURS_NPM_SOURCE ||
  fileURLToPath(new URL('../../purescript-credo/node_modules/', import.meta.url)));
export const runtime = new URL('./npm-globals.d.ts', import.meta.url);
export const flags = ['--ignoreConfig', '--strict', '--pretty', 'false', '--target', 'es2022', '--module', 'esnext'];
// binary.ts imports the published int declarations. Do not silently use
// those from the other workload or include the package's precompiled JS.
const intDependency = {
  name: '@stablelib/int',
  files: ['lib/int.d.ts', 'package.json'],
  hash: '5508321c452fa8005b2153be67cef8ced801a54ce57e4c941b7ed41325babd7f',
};

export const packages = [
  {
    name: 'compare-versions', version: '6.1.1', entry: 'src/index.ts',
    files: ['src/compare.ts', 'src/compareVersions.ts', 'src/index.ts', 'src/satisfies.ts', 'src/utils.ts', 'src/validate.ts'],
    hash: '0b6e4959dee14b2a54e8362f6e412b6f3fdde61d659c0cd76bf2fe46dc6612c1',
    valid: `import { compare, compareVersions, satisfies, validate, validateStrict } from "./index.js";
import type { CompareOperator } from "./index.js";
const op: CompareOperator = "!=";
const value: -1 | 0 | 1 = compareVersions("1", "2");
const tests: boolean[] = [compare("1", "2", op), satisfies("1.2", "1.x"), validate("1"), validateStrict("1.2.3")];
`,
    invalid: `import { compare, compareVersions, validate } from "./index.js";
compare("1", "2", "*");
const fixed: 0 = compareVersions("1", "2");
const wrong: string = compare("1", "2", ">");
const bad: number = validate("1");
`,
    diagnostics: ['invalid.ts(2,19) TS2345', 'invalid.ts(3,7) TS2322', 'invalid.ts(4,7) TS2322', 'invalid.ts(5,7) TS2322'],
  },
  {
    name: '@stablelib/int', version: '2.0.1', entry: 'int.ts', files: ['int.ts'],
    hash: 'ca2aef353d01ec3fd2ccf0c49b7eecfa524aeda47027d17d8318f6767c25262b',
    valid: `import { add, sub, mul, rotl, rotr, isInteger, isSafeInteger, MAX_SAFE_INTEGER } from "./int.js";
const n: number = rotl(rotr(mul(add(1, sub(3, 4)), MAX_SAFE_INTEGER), 5), 1);
const ok: boolean = isInteger(n) && isSafeInteger(n);
`,
    invalid: `import { mul, rotl, isInteger } from "./int.js";
mul("1", 2);
const wrong: string = rotl(1, 2);
const bad: number = isInteger(3);
`,
    diagnostics: ['invalid.ts(2,5) TS2345', 'invalid.ts(3,7) TS2322', 'invalid.ts(4,7) TS2322'],
  },
  {
    name: '@stablelib/binary', version: '2.0.1', entry: 'binary.ts', files: ['binary.ts'],
    hash: '0d0fd98820a9701f669388aee6438d7eb8a8dfe736cf02fda051ae08d11254c2',
    dependency: intDependency,
    valid: `import { readInt16LE, writeInt16BE, readUintBE, writeUintLE, readFloat32BE, writeFloat64LE } from "./binary.js";
const bytes: Uint8Array = writeInt16BE(42);
const n: number = readInt16LE(bytes, 0);
const encoded: Uint8Array = writeUintLE(16, n, new Uint8Array(2));
const size: number = readUintBE(16, encoded);
const value: number = readFloat32BE(writeFloat64LE(size));
`,
    invalid: `import { readInt16LE, writeInt16BE, readUintBE } from "./binary.js";
readInt16LE(42);
const wrong: number = writeInt16BE(1);
readUintBE(16, writeInt16BE(1), "offset");
`,
    diagnostics: ['invalid.ts(2,13) TS2345', 'invalid.ts(3,7) TS2322', 'invalid.ts(4,33) TS2345'],
  },
];

export const options = (pkg, tool, minimal) => [
  ...flags, '--declaration', '--noEmitOnError', '--outDir', tool,
  ...(minimal ? ['--skipLibCheck', ...(tool === 'tsc' ? ['--noLib'] : []), 'runtime.d.ts'] : []),
  pkg.entry,
];
