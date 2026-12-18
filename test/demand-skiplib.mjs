import assert from 'node:assert/strict';
import { spawnSync } from 'node:child_process';
import { mkdirSync, mkdtempSync, realpathSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { dirname, join, resolve } from 'node:path';
import { fileURLToPath } from 'node:url';

const cli = resolve(process.env.TYPURS || fileURLToPath(new URL('../bin/typurs', import.meta.url)));
const reference = process.argv[2] && resolve(process.argv[2]);
const root = mkdtempSync(join(tmpdir(), 'typurs-demand-skiplib-'));

function writeFiles(dir, files) {
  for (const [rel, content] of Object.entries(files)) {
    const full = join(dir, rel);
    mkdirSync(dirname(full), { recursive: true });
    writeFileSync(full, content);
  }
}

function runCase(bin, cwd, extraArgs = []) {
  const args = ['--pretty', 'false', '--noEmit', '--project', 'tsconfig.json', ...extraArgs];
  const proc = spawnSync(bin, args, { cwd, encoding: 'utf8', timeout: 20000 });
  assert.ifError(proc.error);
  const output = (proc.stdout + proc.stderr).trim();
  const realCwd = realpathSync(cwd).replace(/\\/g, '/') + '/';
  const rawCwd = cwd.replace(/\\/g, '/') + '/';
  const errors = [...output.matchAll(/([^\s:(]+\.(?:ts|d\.ts)\(\d+,\d+\)): error (TS\d+):/g)]
    .map(([, pos, code]) => {
      let norm = pos.replace(/\\/g, '/');
      if (norm.startsWith(realCwd)) norm = norm.slice(realCwd.length);
      else if (norm.startsWith(rawCwd)) norm = norm.slice(rawCwd.length);
      return norm + ' ' + code;
    })
    .sort();
  return { status: proc.status, errors, output };
}

function checkDifferential(name, files, expectStatus, expectCodes, extraArgs = []) {
  const dir = join(root, name);
  writeFiles(dir, files);
  const actual = runCase(cli, dir, extraArgs);
  assert.equal(actual.status, expectStatus, `${name}: status mismatch:\n${actual.output}`);
  for (const code of expectCodes) {
    assert.ok(actual.errors.some((e) => e.endsWith(' ' + code)), `${name}: expected ${code} in:\n${actual.output}`);
  }
  if (reference) {
    const expected = runCase(reference, dir, extraArgs);
    assert.equal(actual.status, expected.status, `${name}: status vs tsc:\ntypurs:\n${actual.output}\ntsc:\n${expected.output}`);
    assert.deepEqual(actual.errors, expected.errors, `${name}: errors vs tsc:\ntypurs:\n${actual.output}\ntsc:\n${expected.output}`);
  }
}

try {
  // 1. Named + star barrels, transitive local closure, unused external .d.ts with type error, and declare global via reference.
  checkDifferential('barrel-and-global', {
    'tsconfig.json': JSON.stringify({
      compilerOptions: {
        strict: true,
        target: 'esnext',
        module: 'nodenext',
        moduleResolution: 'nodenext',
        skipLibCheck: true,
        noEmit: true,
      },
      include: ['src/**/*'],
    }),
    'node_modules/pkg/package.json': JSON.stringify({ name: 'pkg', version: '1.0.0', types: './index.d.ts' }),
    'node_modules/pkg/index.d.ts': [
      '/// <reference path="./side-global.d.ts" />',
      '/// <reference path="./unused-ref.d.ts" />',
      'export { UsedBox, UsedTag } from "./used.js";',
      'export { DeadType } from "./dead.js";',
      'export * from "./star.js";',
    ].join('\n') + '\n',
    'node_modules/pkg/used.d.ts': [
      'interface Helper { count: number; label: string; ok: boolean; }',
      'interface UnreferencedLocal { nope: DoesNotExist; }',
      'export interface UsedBox<T> { value: T; meta: Helper; }',
      'export type UsedTag = "a" | "b";',
      'export interface UnusedExport { bad: MissingSymbol; }',
    ].join('\n') + '\n',
    'node_modules/pkg/dead.d.ts': 'export interface DeadType { broken: UnknownExternalType; }\n',
    'node_modules/pkg/star.d.ts': 'export interface StarRecord { id: number; flag: boolean; }\nexport type UnusedStar = BadType;\n',
    'node_modules/pkg/unused-ref.d.ts': 'export interface RefOnly { x: MissingRefType; }\n',
    'node_modules/pkg/side-global.d.ts': 'export {};\ndeclare global { interface SideGlobalFlag { active: boolean; level: number; } }\n',
    'src/main.ts': [
      'import type { UsedBox, UsedTag, StarRecord } from "pkg";',
      'export const good: UsedBox<UsedTag> = { value: "a", meta: { count: 1, label: "ok", ok: true } };',
      'export const bad: UsedBox<UsedTag> = { value: "c", meta: { count: 1, label: "ok", ok: true } };',
      'export const starOk: StarRecord = { id: 7, flag: false };',
      'export const starBad: StarRecord = { id: "seven", flag: false };',
      'export const gOk: SideGlobalFlag = { active: true, level: 2 };',
      'export const gBad: SideGlobalFlag = { active: "yes", level: 2 };',
    ].join('\n') + '\n',
  }, 2, ['TS2322']);

  // 2. Hard syntax error in an un-demanded external .d.ts must still be reported under --skipLibCheck.
  checkDifferential('unused-syntax-error', {
    'tsconfig.json': JSON.stringify({
      compilerOptions: {
        strict: true,
        target: 'esnext',
        module: 'nodenext',
        moduleResolution: 'nodenext',
        skipLibCheck: true,
        noEmit: true,
      },
      include: ['src/**/*'],
    }),
    'node_modules/broken-pkg/package.json': JSON.stringify({ name: 'broken-pkg', version: '1.0.0', types: './index.d.ts' }),
    'node_modules/broken-pkg/index.d.ts': 'export { Ok } from "./ok.js";\nexport { Bad } from "./syntax-bad.js";\n',
    'node_modules/broken-pkg/ok.d.ts': 'export interface Ok { n: number; }\n',
    'node_modules/broken-pkg/syntax-bad.d.ts': 'export interface Bad { x: ; }\n',
    'src/main.ts': 'import type { Ok } from "broken-pkg";\nexport const x: Ok = { n: 1 };\n',
  }, 2, ['TS1110']);

  // 3. Parallel Phase A2 pure ambient DAG + cycle + Phase A3 global rebinding (with and without --skipLibCheck).
  const ambientFiles = {
    'tsconfig.json': JSON.stringify({
      compilerOptions: {
        strict: true,
        target: 'esnext',
        module: 'nodenext',
        moduleResolution: 'nodenext',
        types: ['env'],
        noEmit: true,
      },
      include: ['src/**/*'],
    }),
    'node_modules/@types/env/index.d.ts': [
      '/// <reference path="./globals.d.ts" />',
      '/// <reference path="./base.d.ts" />',
      '/// <reference path="./mid.d.ts" />',
      '/// <reference path="./cyc-a.d.ts" />',
      '/// <reference path="./cyc-b.d.ts" />',
      '/// <reference path="./unused-amb.d.ts" />',
    ].join('\n') + '\n',
    'node_modules/@types/env/globals.d.ts': [
      'export {};',
      'declare global {',
      '  interface EnvHost {',
      '    loadMid(): typeof import("env:mid");',
      '    loadCyc(): typeof import("env:cyc-a");',
      '  }',
      '  var envHost: EnvHost;',
      '}',
    ].join('\n') + '\n',
    'node_modules/@types/env/base.d.ts': [
      'declare module "env:base" {',
      '  export interface Token { id: number; tag: string; }',
      '}',
      'declare module "base" {',
      '  export * from "env:base";',
      '}',
    ].join('\n') + '\n',
    'node_modules/@types/env/mid.d.ts': [
      'declare module "env:mid" {',
      '  import type { Token } from "env:base";',
      '  export function makeToken(tag: string): Token;',
      '}',
    ].join('\n') + '\n',
    'node_modules/@types/env/cyc-a.d.ts': [
      'declare module "env:cyc-a" {',
      '  import type { NodeB } from "env:cyc-b";',
      '  export interface NodeA { kind: "a"; next?: NodeB; }',
      '  export function startA(): NodeA;',
      '}',
    ].join('\n') + '\n',
    'node_modules/@types/env/cyc-b.d.ts': [
      'declare module "env:cyc-b" {',
      '  import type { NodeA } from "env:cyc-a";',
      '  export interface NodeB { kind: "b"; back?: NodeA; }',
      '}',
    ].join('\n') + '\n',
    'node_modules/@types/env/unused-amb.d.ts': [
      'declare module "env:unused" {',
      '  export const nope: number;',
      '}',
    ].join('\n') + '\n',
    'src/main.ts': [
      'import { makeToken } from "env:mid";',
      'import type { Token } from "base";',
      'const t1: Token = makeToken("x");',
      'const t2: Token = envHost.loadMid().makeToken("y");',
      'const tBad: number = t2.tag;',
      'const cyc = envHost.loadCyc().startA();',
      'const cycOk: "a" = cyc.kind;',
      'const cycBad: "b" = cyc.kind;',
      'export { t1, tBad, cycOk, cycBad };',
    ].join('\n') + '\n',
  };
  checkDifferential('ambient-parallel-skiplib', ambientFiles, 2, ['TS2322'], ['--skipLibCheck']);
  checkDifferential('ambient-parallel-full', ambientFiles, 2, ['TS2322'], []);

  console.log('Demand skipLibCheck and parallel ambient DAG tests passed');
} finally {
  rmSync(root, { recursive: true, force: true });
}
