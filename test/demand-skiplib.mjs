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

  // 4. Lazy pureUmd triggering: unreferenced UMD (even with substring in strings/comments and \u in comments) is skipped,
  // while identifier usage, \u-escaped identifier usage, and direct imports trigger it accurately.
  const umdBase = {
    'tsconfig.json': JSON.stringify({
      compilerOptions: {
        strict: true,
        target: 'esnext',
        module: 'nodenext',
        moduleResolution: 'nodenext',
        types: ['unused-umd', 'used-umd', 'escaped-umd'],
        skipLibCheck: true,
        noEmit: true,
      },
      include: ['src/**/*'],
    }),
    'node_modules/@types/unused-umd/index.d.ts': [
      'export as namespace UnusedUmd;',
      'export interface Broken { bad: DefinitelyMissing; }',
      'export const x: number;',
    ].join('\n') + '\n',
    'node_modules/@types/used-umd/index.d.ts': [
      'export as namespace UsedUmd;',
      'export interface Box { n: number; label: string; }',
      'export function make(): Box;',
    ].join('\n') + '\n',
    'node_modules/@types/escaped-umd/index.d.ts': [
      'export as namespace EscUmd;',
      'export interface Tag { kind: "esc"; }',
    ].join('\n') + '\n',
    'src/main.ts': [
      '// comment mentioning UnusedUmd and \\u0000 escape',
      'export const note = "UnusedUmd \\u0041";',
      'export const okBox: UsedUmd.Box = { n: 1, label: "hi" };',
      'export const badBox: UsedUmd.Box = { n: "nope", label: "hi" };',
      'export const okEsc: \\u0045scUmd.Tag = { kind: "esc" };',
      'export const badEsc: \\u0045scUmd.Tag = { kind: "other" };',
    ].join('\n') + '\n',
  };
  checkDifferential('lazy-umd-trigger', umdBase, 2, ['TS2322']);
  checkDifferential('lazy-umd-value-err', {
    ...umdBase,
    'src/main.ts': 'export const v = UsedUmd.make();\n',
  }, 2, ['TS2686']);
  checkDifferential('lazy-umd-allow-global', {
    ...umdBase,
    'src/main.ts': 'export const v: number = UsedUmd.make().label;\n',
  }, 2, ['TS2322'], ['--allowUmdGlobalAccess']);

  // 5. Qualified `import * as ns` narrowing (pruned path) and bare/re-export escalation (NeedAll path), plus clean const Var.
  const starBase = {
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
    'node_modules/big-lib/package.json': JSON.stringify({ name: 'big-lib', version: '1.0.0', types: './index.d.ts' }),
    'node_modules/big-lib/index.d.ts': [
      'export declare const USED_TAG = "ready";',
      'export interface UsedItem { tag: typeof USED_TAG; count: number; }',
      'export interface UnusedItem { broken: MissingType; }',
      'export declare const UNUSED_CONST = 123;',
    ].join('\n') + '\n',
    'node_modules/wrapper-lib/package.json': JSON.stringify({ name: 'wrapper-lib', version: '1.0.0', types: './index.d.ts' }),
    'node_modules/wrapper-lib/index.d.ts': [
      'import * as lib from "big-lib";',
      'export namespace Api {',
      '  export type Wrapped = { item: lib.UsedItem; tag: typeof lib.USED_TAG };',
      '}',
    ].join('\n') + '\n',
    'node_modules/bare-lib/package.json': JSON.stringify({ name: 'bare-lib', version: '1.0.0', types: './index.d.ts' }),
    'node_modules/bare-lib/index.d.ts': [
      'import * as lib from "big-lib";',
      'export type Whole = typeof lib;',
      'export { lib };',
    ].join('\n') + '\n',
  };
  checkDifferential('star-import-narrow-only', {
    ...starBase,
    'src/main.ts': [
      'import type { Api } from "wrapper-lib";',
      'export const good: Api.Wrapped = { item: { tag: "ready", count: 1 }, tag: "ready" };',
      'export const bad: Api.Wrapped = { item: { tag: "wrong", count: 1 }, tag: "ready" };',
    ].join('\n') + '\n',
  }, 2, ['TS2322']);
  checkDifferential('star-import-bare-fallback', {
    ...starBase,
    'src/main.ts': [
      'import type { Api } from "wrapper-lib";',
      'import { lib } from "bare-lib";',
      'export const good: Api.Wrapped = { item: { tag: "ready", count: 1 }, tag: "ready" };',
      'export const bad: Api.Wrapped = { item: { tag: "wrong", count: 1 }, tag: "ready" };',
      'export const cOk: "ready" = lib.USED_TAG;',
      'export const cBad: "nope" = lib.USED_TAG;',
      'export const uOk: 123 = lib.UNUSED_CONST;',
      'export const uBad: 456 = lib.UNUSED_CONST;',
    ].join('\n') + '\n',
  }, 2, ['TS2322']);

  // 6. Multi-level namespace re-export narrowing (`import { z } from "zod-like"` -> `z.core.Leaf`)
  // and bare escalation (`typeof z.core`), matching TS7.
  const nestedNsBase = {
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
    'node_modules/ns-pkg/package.json': JSON.stringify({ name: 'ns-pkg', version: '1.0.0', types: './index.d.ts' }),
    'node_modules/ns-pkg/index.d.ts': [
      'import * as z from "./external.js";',
      'export * from "./external.js";',
      'export { z, z as default };',
    ].join('\n') + '\n',
    'node_modules/ns-pkg/external.d.ts': [
      'export * as core from "./core.js";',
      'export interface Top { ok: boolean; }',
      'export interface UnusedTop { broken: MissingTop; }',
    ].join('\n') + '\n',
    'node_modules/ns-pkg/core.d.ts': [
      'export interface Leaf { value: number; }',
      'export interface ExtraCore { tag: "extra"; }',
      'export interface BrokenCore { bad: MissingCore; }',
    ].join('\n') + '\n',
  };
  checkDifferential('nested-ns-narrow', {
    ...nestedNsBase,
    'src/main.ts': [
      'import { z } from "ns-pkg";',
      'export const a: z.core.Leaf = { value: 42 };',
      'export const b: z.core.Leaf = { value: "bad" };',
      'export const c: z.Top = { ok: true };',
      'export const d: z.Top = { ok: 1 };',
    ].join('\n') + '\n',
  }, 2, ['TS2322']);
  checkDifferential('nested-ns-default-and-bare', {
    ...nestedNsBase,
    'src/main.ts': [
      'import z from "ns-pkg";',
      'export type CoreShape = typeof z.core;',
      'export const ok: z.core.ExtraCore = { tag: "extra" };',
      'export const bad: z.core.ExtraCore = { tag: "wrong" };',
    ].join('\n') + '\n',
  }, 2, ['TS2322']);

  // 7. Mixed `declare module` + nested `global { ... }` pruning with guarded inline `typeof import(...)`
  // methods: uncalled method still preserves `keyof`, calling it (dot or bracket) triggers lazy ambient,
  // and importing the alias module escalates both blocks.
  const mixedGlobalBase = {
    'tsconfig.json': JSON.stringify({
      compilerOptions: {
        strict: true,
        target: 'esnext',
        module: 'nodenext',
        moduleResolution: 'nodenext',
        types: ['mixedenv'],
        skipLibCheck: true,
        noEmit: true,
      },
      include: ['src/**/*'],
    }),
    'node_modules/@types/mixedenv/index.d.ts': [
      '/// <reference path="./host.d.ts" />',
      '/// <reference path="./lazy-mod.d.ts" />',
    ].join('\n') + '\n',
    'node_modules/@types/mixedenv/lazy-mod.d.ts': [
      'declare module "env:lazy" {',
      '  export function compute(x: number): string;',
      '}',
    ].join('\n') + '\n',
    'node_modules/@types/mixedenv/host.d.ts': [
      'declare module "host" {',
      '  interface Builtins {',
      '    "env:lazy": typeof import("env:lazy");',
      '  }',
      '  interface Info { id: number; }',
      '  export namespace Sub {',
      '    export interface Extra { code: number; }',
      '  }',
      '  export class Helper { label: string; }',
      '  export interface UnusedHeavy { bad: MissingHelper; }',
      '  import { Helper as _Helper } from "host";',
      '  global {',
      '    interface MixedHost {',
      '      info(): Info;',
      '      helper: typeof _Helper;',
      '      loadBuiltin<K extends keyof Builtins>(id: K): Builtins[K];',
      '    }',
      '    var mixedHost: MixedHost;',
      '  }',
      '}',
      'declare module "node:host" {',
      '  export * from "host";',
      '}',
    ].join('\n') + '\n',
  };
  checkDifferential('mixed-global-pruned', {
    ...mixedGlobalBase,
    'src/main.ts': [
      'export const okId: number = mixedHost.info().id;',
      'export const badId: string = mixedHost.info().id;',
      'export const okLabel: string = new mixedHost.helper().label;',
      'export const badLabel: number = new mixedHost.helper().label;',
      'export type HostKeys = keyof MixedHost;',
      'export const kOk: HostKeys = "info";',
      'export const kBad: HostKeys = "nope";',
    ].join('\n') + '\n',
  }, 2, ['TS2322']);
  checkDifferential('mixed-global-guarded-dot', {
    ...mixedGlobalBase,
    'src/main.ts': [
      'const mod = mixedHost.loadBuiltin("env:lazy");',
      'export const ok: string = mod.compute(1);',
      'export const bad: number = mod.compute(1);',
    ].join('\n') + '\n',
  }, 2, ['TS2322']);
  checkDifferential('mixed-global-guarded-bracket', {
    ...mixedGlobalBase,
    'src/main.ts': [
      'const fn = mixedHost["loadBuiltin"];',
      'export const ok: string = fn("env:lazy").compute(2);',
      'export const bad: number = fn("env:lazy").compute(2);',
    ].join('\n') + '\n',
  }, 2, ['TS2322']);
  checkDifferential('mixed-global-import-escalate', {
    ...mixedGlobalBase,
    'src/main.ts': [
      'import { Helper, Sub } from "node:host";',
      'export const ok: string = new Helper().label;',
      'export const bad: number = new Helper().label;',
      'export const exOk: Sub.Extra = { code: 1 };',
      'export const exBad: Sub.Extra = { code: "one" };',
    ].join('\n') + '\n',
  }, 2, ['TS2322']);

  // Symbol-level pruning inside pure ambient and mixed `declare module` blocks,
  // including `export * from`, narrowed namespace imports, class+namespace merging,
  // and `export =` fallback escalation.
  const ambientSymBase = {
    'tsconfig.json': JSON.stringify({
      compilerOptions: {
        target: 'ES2022',
        module: 'NodeNext',
        moduleResolution: 'NodeNext',
        strict: true,
        types: ['ambsym'],
        skipLibCheck: true,
        noEmit: true,
      },
      include: ['src/**/*'],
    }),
    'node_modules/@types/ambsym/index.d.ts': [
      '/// <reference path="./core.d.ts" />',
      '/// <reference path="./dep.d.ts" />',
      '/// <reference path="./legacy.d.ts" />',
    ].join('\n') + '\n',
    'node_modules/@types/ambsym/dep.d.ts': [
      'declare module "dep" {',
      '  export interface Keep { tag: string; }',
      '  export interface Heavy { missing: DoesNotExist; }',
      '}',
      'declare module "node:dep" {',
      '  export * from "dep";',
      '}',
    ].join('\n') + '\n',
    'node_modules/@types/ambsym/core.d.ts': [
      'declare module "core" {',
      '  import * as dep from "node:dep";',
      '  export interface Picked { item: dep.Keep; }',
      '  export interface Unused { broken: dep.Heavy; }',
      '  export class Widget { id: number; }',
      '  export namespace Widget {',
      '    export interface Options { flag: boolean; }',
      '  }',
      '  global {',
      '    interface AmbientGlobal { ok: number; }',
      '    var ambientGlobal: AmbientGlobal;',
      '  }',
      '}',
      'declare module "node:core" {',
      '  export * from "core";',
      '}',
    ].join('\n') + '\n',
    'node_modules/@types/ambsym/legacy.d.ts': [
      'declare module "legacy" {',
      '  class Legacy { run(): number; }',
      '  namespace Legacy {',
      '    interface Config { retries: number; }',
      '  }',
      '  export = Legacy;',
      '}',
      'declare module "node:legacy" {',
      '  import Legacy = require("legacy");',
      '  export = Legacy;',
      '}',
    ].join('\n') + '\n',
  };
  checkDifferential('ambient-symbol-pruned-forward', {
    ...ambientSymBase,
    'src/main.ts': [
      'import { Picked, Widget } from "node:core";',
      'export const gOk: number = ambientGlobal.ok;',
      'export const pOk: Picked = { item: { tag: "ok" } };',
      'export const pBad: Picked = { item: { tag: 123 } };',
      'export const wOk: Widget.Options = { flag: true };',
      'export const wBad: Widget.Options = { flag: "nope" };',
      'export const idOk: number = new Widget().id;',
    ].join('\n') + '\n',
  }, 2, ['TS2322']);
  checkDifferential('ambient-symbol-export-equals-fallback', {
    ...ambientSymBase,
    'src/main.ts': [
      'import Legacy = require("node:legacy");',
      'export const ok: number = new Legacy().run();',
      'export const bad: string = new Legacy().run();',
      'export const cfgOk: Legacy.Config = { retries: 3 };',
      'export const cfgBad: Legacy.Config = { retries: "three" };',
    ].join('\n') + '\n',
  }, 2, ['TS2322']);

  // 9. AST guard tracking + inline import("...") inside pruned external .d.ts files.
  const prunedGuardBase = {
    'tsconfig.json': JSON.stringify({
      compilerOptions: {
        strict: true,
        target: 'esnext',
        module: 'nodenext',
        moduleResolution: 'nodenext',
        types: ['guarded-env'],
        skipLibCheck: true,
        noEmit: true,
      },
      include: ['src/**/*'],
    }),
    'node_modules/@types/guarded-env/index.d.ts': [
      '/// <reference path="./host.d.ts" />',
      '/// <reference path="./secret.d.ts" />',
    ].join('\n') + '\n',
    'node_modules/@types/guarded-env/secret.d.ts': [
      'declare module "env:secret" {',
      '  export interface SecretPayload { token: string; level: number; }',
      '}',
    ].join('\n') + '\n',
    'node_modules/@types/guarded-env/host.d.ts': [
      'declare module "env:host" {',
      '  interface GuardedHelper { secret: typeof import("env:secret"); }',
      '  global {',
      '    interface HostGlobal {',
      '      plain: number;',
      '      getSecret: GuardedHelper;',
      '    }',
      '    var hostGlobal: HostGlobal;',
      '  }',
      '}',
    ].join('\n') + '\n',
    'node_modules/pruned-pkg/package.json': JSON.stringify({ name: 'pruned-pkg', version: '1.0.0', types: './index.d.ts' }),
    'node_modules/pruned-pkg/inline-dep.d.ts': [
      'export interface InlineBox { code: number; }',
    ].join('\n') + '\n',
    'node_modules/pruned-pkg/index.d.ts': [
      'export interface UsesIndexedGuard { s: HostGlobal["getSecret"]["secret"]["SecretPayload"]; }',
      'export interface UsesQueryGuard { q: typeof hostGlobal.getSecret; }',
      'export interface UsesInlineImport { box: import("./inline-dep.js").InlineBox; }',
      'export interface UnusedMentionsGuard { s: HostGlobal["getSecret"]; broken: MissingNeverChecked; }',
    ].join('\n') + '\n',
  };
  checkDifferential('pruned-ast-guard-indexed-and-inline-import', {
    ...prunedGuardBase,
    'src/main.ts': [
      'import type { UsesIndexedGuard, UsesInlineImport } from "pruned-pkg";',
      'export const ok1: UsesIndexedGuard = { s: { token: "abc", level: 1 } };',
      'export const bad1: UsesIndexedGuard = { s: { token: 123, level: 1 } };',
      'export const ok2: UsesInlineImport = { box: { code: 42 } };',
      'export const bad2: UsesInlineImport = { box: { code: "nope" } };',
    ].join('\n') + '\n',
  }, 2, ['TS2322']);
  checkDifferential('pruned-ast-guard-query', {
    ...prunedGuardBase,
    'src/main.ts': [
      'import type { UsesQueryGuard } from "pruned-pkg";',
      'declare const x: UsesQueryGuard;',
      'export const ok: number = x.q.secret.SecretPayload ? 1 : 0;',
    ].join('\n') + '\n',
  }, 2, ['TS2339']);

  // 10. Local-namespace symbol pruning in regular .d.ts modules (dcql-style):
  //     only demanded namespaces and their transitive local/imported dependencies
  //     are kept, including merged type+namespace exports and `import * as v`.
  const localNsPruneBase = {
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
    'node_modules/schema-dep/package.json': JSON.stringify({ name: 'schema-dep', version: '1.0.0', types: './index.d.ts' }),
    'node_modules/schema-dep/index.d.ts': [
      'export interface UsedAtom { kind: "atom"; value: number; }',
      'export interface UnusedAtom { bad: MissingSymbol; }',
    ].join('\n') + '\n',
    'node_modules/ns-bundle/package.json': JSON.stringify({ name: 'ns-bundle', version: '1.0.0', types: './index.d.ts' }),
    'node_modules/ns-bundle/index.d.ts': [
      'import * as v from "schema-dep";',
      'export declare namespace HelperNs {',
      '  export type Leaf = v.UsedAtom;',
      '}',
      'export type Query = { leaf: HelperNs.Leaf; id: string };',
      'export declare namespace Query {',
      '  export type Input = { raw: HelperNs.Leaf };',
      '  export function validate(input: Input): Query;',
      '}',
      'export declare namespace UnusedHeavyNs {',
      '  export type Broken = v.UnusedAtom;',
      '}',
    ].join('\n') + '\n',
  };
  checkDifferential('local-namespace-prune', {
    ...localNsPruneBase,
    'src/main.ts': [
      'import { Query } from "ns-bundle";',
      'const inp: Query.Input = { raw: { kind: "atom", value: 7 } };',
      'export const qOk: Query = Query.validate(inp);',
      'export const qBad: Query = { leaf: { kind: "atom", value: "nope" }, id: "x" };',
    ].join('\n') + '\n',
  }, 2, ['TS2322']);
  checkDifferential('local-namespace-no-skiplib', {
    ...localNsPruneBase,
    'tsconfig.json': JSON.stringify({
      compilerOptions: {
        strict: true,
        target: 'esnext',
        module: 'nodenext',
        moduleResolution: 'nodenext',
        skipLibCheck: false,
        noEmit: true,
      },
      include: ['src/**/*'],
    }),
    'src/main.ts': [
      'import type { Query } from "ns-bundle";',
      'export const qOk: Query = { leaf: { kind: "atom", value: 7 }, id: "x" };',
    ].join('\n') + '\n',
  }, 2, ['TS2304']);

  // 11. CJS `export =` narrowing: `import * as dep` narrowed when `export = tool`,
  //     and conservatively kept when `export = dep` or `export = dep.Sub`.
  checkDifferential('export-equals-narrow', {
    'tsconfig.json': JSON.stringify({
      compilerOptions: {
        strict: true,
        target: 'esnext',
        module: 'nodenext',
        moduleResolution: 'nodenext',
        types: ['cjs-env'],
        skipLibCheck: true,
        noEmit: true,
      },
      include: ['src/**/*'],
    }),
    'node_modules/@types/cjs-env/index.d.ts': [
      'declare module "amb-dep" {',
      '  export interface Used { size: number; label: string; }',
      '  export interface UnusedBroken { bad: DoesNotExistInDep; }',
      '}',
      'declare module "amb-reexp" {',
      '  export interface Direct { ok: boolean; }',
      '  export interface Extra { code: number; }',
      '}',
      'declare module "amb-dot" {',
      '  export namespace Sub {',
      '    export interface Item { id: string; }',
      '  }',
      '}',
    ].join('\n') + '\n',
    'node_modules/cjs-tool/package.json': JSON.stringify({ name: 'cjs-tool', version: '1.0.0', types: './index.d.ts' }),
    'node_modules/cjs-tool/index.d.ts': [
      '/// <reference types="cjs-env" />',
      'import * as dep from "amb-dep";',
      'declare function tool(x: dep.Used): tool.Result;',
      'declare namespace tool {',
      '  interface Result { used: dep.Used; }',
      '}',
      'export = tool;',
    ].join('\n') + '\n',
    'node_modules/cjs-reexp/package.json': JSON.stringify({ name: 'cjs-reexp', version: '1.0.0', types: './index.d.ts' }),
    'node_modules/cjs-reexp/index.d.ts': [
      '/// <reference types="cjs-env" />',
      'import * as dep from "amb-reexp";',
      'export = dep;',
    ].join('\n') + '\n',
    'node_modules/cjs-dot/package.json': JSON.stringify({ name: 'cjs-dot', version: '1.0.0', types: './index.d.ts' }),
    'node_modules/cjs-dot/index.d.ts': [
      '/// <reference types="cjs-env" />',
      'import * as dep from "amb-dot";',
      'export = dep.Sub;',
    ].join('\n') + '\n',
    'src/main.ts': [
      'import tool = require("cjs-tool");',
      'import reexp = require("cjs-reexp");',
      'import dot = require("cjs-dot");',
      'export const rOk = tool({ size: 10, label: "ok" });',
      'export const rBad = tool({ size: "bad", label: "no" });',
      'export const eOk: reexp.Extra = { code: 42 };',
      'export const eBad: reexp.Extra = { code: "nope" };',
      'export const dOk: dot.Item = { id: "abc" };',
      'export const dBad: dot.Item = { id: 123 };',
    ].join('\n') + '\n',
  }, 2, ['TS2322']);

  // Wave 4I: `export default Ident` with clean namespace member pruning, plus
  // `export =` forwarding wrappers and `export = Target` merged namespace member pruning.
  const wave4iBase = {
    'tsconfig.json': JSON.stringify({
      compilerOptions: {
        strict: true,
        target: 'es2022',
        module: 'nodenext',
        moduleResolution: 'nodenext',
        types: ['w4i-env'],
        skipLibCheck: true,
        noEmit: true,
      },
      include: ['src/**/*'],
    }),
    'node_modules/@types/w4i-env/index.d.ts': [
      '/// <reference path="./pipe.d.ts" />',
      '/// <reference path="./pipe-web.d.ts" />',
      '/// <reference path="./pipe-promises.d.ts" />',
    ].join('\n') + '\n',
    'node_modules/@types/w4i-env/pipe-web.d.ts': [
      'declare module "pipe/web" {',
      '  export interface WebReadable { locked: boolean; }',
      '  export interface WebUnused { bad: MissingWeb; }',
      '}',
      'declare module "node:pipe/web" {',
      '  export * from "pipe/web";',
      '}',
    ].join('\n') + '\n',
    'node_modules/@types/w4i-env/pipe-promises.d.ts': [
      'declare module "pipe/promises" {',
      '  export function finish(x: number): Promise<void>;',
      '}',
      'declare module "node:pipe/promises" {',
      '  export * from "pipe/promises";',
      '}',
    ].join('\n') + '\n',
    'node_modules/@types/w4i-env/pipe.d.ts': [
      'declare module "pipe" {',
      '  import * as pipePromises from "node:pipe/promises";',
      '  import * as pipeWeb from "node:pipe/web";',
      '  class Pipe { readonly tag: string; }',
      '  namespace Pipe {',
      '    export { Pipe, pipePromises as promises };',
      '  }',
      '  namespace Pipe {',
      '    interface Opts { size?: number; }',
      '    class Reader extends Pipe {',
      '      read(opts?: Opts): pipeWeb.WebReadable;',
      '    }',
      '    class Writer extends Pipe {',
      '      write(chunk: string): boolean;',
      '    }',
      '    namespace pipeline {',
      '      function run(n: number): number;',
      '    }',
      '  }',
      '  export = Pipe;',
      '}',
      'declare module "node:pipe" {',
      '  import pipe = require("pipe");',
      '  export = pipe;',
      '}',
    ].join('\n') + '\n',
    'node_modules/def-pkg/package.json': JSON.stringify({ name: 'def-pkg', version: '1.0.0', types: './index.d.ts' }),
    'node_modules/def-pkg/index.d.ts': [
      'import { Reader } from "node:pipe";',
      'import Errs from "./errs.js";',
      'export default Client;',
      'declare class Client {',
      '  source(): Reader;',
      '  fail(e: Errs.BaseErr): void;',
      '}',
    ].join('\n') + '\n',
    'node_modules/def-pkg/errs.d.ts': [
      'import Extra from "./extra.js";',
      'export default Errs;',
      'declare namespace Errs {',
      '  export class BaseErr { code: number; }',
      '  export class SubErr extends BaseErr { detail: string; }',
      '  export class ExtraErr extends BaseErr { extra: Extra.Info; }',
      '}',
    ].join('\n') + '\n',
    'node_modules/def-pkg/extra.d.ts': [
      'export default Extra;',
      'declare namespace Extra {',
      '  export interface Info { flag: boolean; }',
      '}',
    ].join('\n') + '\n',
  };
  checkDifferential('wave4i-default-and-export-assign-pruned', {
    ...wave4iBase,
    'src/main.ts': [
      'import Client from "def-pkg";',
      'import { Reader } from "node:pipe";',
      'declare const c: Client;',
      'const r: Reader = c.source();',
      'export const okLocked: boolean = r.read({ size: 8 }).locked;',
      'export const badLocked: number = r.read({ size: "bad" }).locked;',
      'c.fail({ code: 404 });',
      'c.fail({ code: "404" });',
    ].join('\n') + '\n',
  }, 2, ['TS2322']);
  checkDifferential('wave4i-export-assign-reexport-and-bare-ns', {
    ...wave4iBase,
    'src/main.ts': [
      'import { promises, pipeline } from "node:pipe";',
      'import Errs from "def-pkg/errs.js";',
      'export const pOk: Promise<void> = promises.finish(1);',
      'export const pBad: Promise<void> = promises.finish("x");',
      'export const nOk: number = pipeline.run(2);',
      'export const nBad: string = pipeline.run(2);',
      'const ee = new Errs.ExtraErr();',
      'export const fOk: boolean = ee.extra.flag;',
      'export const fBad: number = ee.extra.flag;',
    ].join('\n') + '\n',
  }, 2, ['TS2345', 'TS2322']);

  // 13. CJS `import x = require(...)` narrowing: qualified-only member accesses
  //     prune `export =` ambient blocks and named modules without escalating to
  //     unrelated cyclic siblings, while bare usage and re-exports escalate safely.
  const cjsRequireBase = {
    ...wave4iBase,
    'node_modules/cjs-consumer/package.json': JSON.stringify({ name: 'cjs-consumer', version: '1.0.0', types: './index.d.ts' }),
    'node_modules/cjs-consumer/index.d.ts': [
      'import pipe = require("pipe");',
      'declare function serve(req: pipe.Reader): serve.Result;',
      'declare namespace serve {',
      '  interface Result extends pipe.Pipe {',
      '    status: number;',
      '  }',
      '}',
      'export = serve;',
    ].join('\n') + '\n',
    'node_modules/cjs-bare/package.json': JSON.stringify({ name: 'cjs-bare', version: '1.0.0', types: './index.d.ts' }),
    'node_modules/cjs-bare/index.d.ts': [
      'import pipe = require("pipe");',
      'export declare const rawPipe: pipe;',
      'export declare const prom: typeof pipe.promises;',
    ].join('\n') + '\n',
    'node_modules/cjs-named/package.json': JSON.stringify({ name: 'cjs-named', version: '1.0.0', types: './index.d.ts' }),
    'node_modules/cjs-named/index.d.ts': [
      'export interface Keep { count: number; }',
      'export interface Unused { bad: NeverDefinedType; }',
    ].join('\n') + '\n',
    'node_modules/cjs-named-user/package.json': JSON.stringify({ name: 'cjs-named-user', version: '1.0.0', types: './index.d.ts' }),
    'node_modules/cjs-named-user/index.d.ts': [
      'import named = require("cjs-named");',
      'export declare function take(x: named.Keep): number;',
    ].join('\n') + '\n',
  };
  checkDifferential('cjs-import-require-qualified-pruned', {
    ...cjsRequireBase,
    'src/main.ts': [
      'import serve from "cjs-consumer";',
      'import { Reader } from "node:pipe";',
      'declare const r: Reader;',
      'const res = serve(r);',
      'export const okTag: string = res.tag;',
      'export const okStatus: number = res.status;',
      'export const badStatus: string = res.status;',
      'export const badArg = serve({ notReader: true });',
    ].join('\n') + '\n',
  }, 2, ['TS2322', 'TS2353']);
  checkDifferential('cjs-import-require-bare-escalates', {
    ...cjsRequireBase,
    'src/main.ts': [
      'import { rawPipe, prom } from "cjs-bare";',
      'export const okTag: string = rawPipe.tag;',
      'export const okProm: Promise<void> = prom.finish(1);',
      'export const badProm: Promise<void> = prom.finish("nope");',
    ].join('\n') + '\n',
  }, 2, ['TS2345']);
  checkDifferential('cjs-import-require-named-module-pruned', {
    ...cjsRequireBase,
    'src/main.ts': [
      'import { take } from "cjs-named-user";',
      'export const ok: number = take({ count: 7 });',
      'export const bad: number = take({ count: "seven" });',
    ].join('\n') + '\n',
  }, 2, ['TS2322']);

  // 14. Lazy .d.ts declaration indexing must still report hard syntax errors
  //     inside un-demanded declarations of external ES-module .d.ts files.
  const lazySyntaxCases = [
    ['lazy-syntax-type-alias', 'export interface Ok { n: number; }\nexport type Broken = ;\n', ['TS1110']],
    ['lazy-syntax-unclosed-generic', 'export interface Ok { n: number; }\nexport type Broken = Array<string;\n', ['TS1005']],
    ['lazy-syntax-bad-param', 'export interface Ok { n: number; }\nexport declare function broken(x: ): void;\n', ['TS1110']],
    ['lazy-syntax-class-member', 'export interface Ok { n: number; }\nexport declare class Broken { run(a: ): number; }\n', ['TS1110']],
    ['lazy-syntax-namespace-member', 'export interface Ok { n: number; }\nexport declare namespace Broken { export interface Inner { k: ; } }\n', ['TS1110']],
  ];
  for (const [caseName, dtsContent, expectedCodes] of lazySyntaxCases) {
    checkDifferential(caseName, {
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
      'node_modules/syn-pkg/package.json': JSON.stringify({ name: 'syn-pkg', version: '1.0.0', types: './index.d.ts' }),
      'node_modules/syn-pkg/index.d.ts': dtsContent,
      'src/main.ts': 'import type { Ok } from "syn-pkg";\nexport const x: Ok = { n: 1 };\n',
    }, 2, expectedCodes);
  }

  // 15. Lazy ambient declaration indexing (`declare module "spec" { ... }`):
  //     unused ambient modules must skip AST construction while still reporting
  //     hard syntax errors, and used ambient modules (including `import x = require(...)`)
  //     must resolve identically to TS7.
  const lazyAmbientBase = {
    'tsconfig.json': JSON.stringify({
      compilerOptions: {
        strict: true,
        target: 'esnext',
        module: 'nodenext',
        moduleResolution: 'nodenext',
        skipLibCheck: true,
        noEmit: true,
        types: ['fake-amb'],
      },
      include: ['src/**/*'],
    }),
    'node_modules/@types/fake-amb/package.json': JSON.stringify({ name: '@types/fake-amb', version: '1.0.0', types: './index.d.ts' }),
    'node_modules/@types/fake-amb/index.d.ts': [
      '/// <reference path="base.d.ts" />',
      '/// <reference path="used.d.ts" />',
      '/// <reference path="unused.d.ts" />',
    ].join('\n') + '\n',
    'node_modules/@types/fake-amb/base.d.ts': [
      'declare module "amb:base" {',
      '  class Emitter { emit(ev: string): boolean; }',
      '  namespace Emitter {',
      '    export interface BaseItem { id: number; }',
      '  }',
      '  export = Emitter;',
      '}',
    ].join('\n') + '\n',
    'node_modules/@types/fake-amb/used.d.ts': [
      'declare module "amb:used" {',
      '  import Emitter = require("amb:base");',
      '  export interface Service extends Emitter {',
      '    fetch(id: number): Emitter.BaseItem;',
      '  }',
      '  export function makeService(): Service;',
      '}',
    ].join('\n') + '\n',
    'node_modules/@types/fake-amb/unused.d.ts': [
      'declare module "amb:unused" {',
      '  import Emitter = require("amb:base");',
      '  export function neverCalled(x: Emitter.BaseItem): void;',
      '}',
    ].join('\n') + '\n',
  };
  checkDifferential('lazy-ambient-used-and-unused', {
    ...lazyAmbientBase,
    'src/main.ts': [
      'import { makeService } from "amb:used";',
      'const svc = makeService();',
      'export const okId: number = svc.fetch(1).id;',
      'export const okEmit: boolean = svc.emit("go");',
      'export const badId: string = svc.fetch(1).id;',
      'export const badArg = svc.fetch("nope");',
    ].join('\n') + '\n',
  }, 2, ['TS2322', 'TS2345']);
  checkDifferential('lazy-ambient-unused-syntax-error', {
    ...lazyAmbientBase,
    'node_modules/@types/fake-amb/unused.d.ts': [
      'declare module "amb:unused" {',
      '  export type Broken = ;',
      '}',
    ].join('\n') + '\n',
    'src/main.ts': 'import { makeService } from "amb:used";\nexport const n: number = makeService().fetch(1).id;\n',
  }, 2, ['TS1110']);

  // Lazy ambient modules containing global {} blocks + guarded inline import(...) edges
  // and clean top-level script declarations in external .d.ts packages.
  const lazyGlobalBase = {
    'tsconfig.json': JSON.stringify({
      compilerOptions: {
        strict: true,
        skipLibCheck: true,
        noEmit: true,
        module: 'NodeNext',
        moduleResolution: 'NodeNext',
        types: ['fake-glob'],
      },
      include: ['src/**/*.ts'],
    }, null, 2),
    'node_modules/@types/fake-glob/index.d.ts': [
      '/// <reference path="proc.d.ts" />',
      '/// <reference path="fs.d.ts" />',
      '/// <reference path="script.d.ts" />',
    ].join('\n') + '\n',
    'node_modules/@types/fake-glob/fs.d.ts': [
      'declare module "glob:fs" {',
      '  export function readText(path: string): string;',
      '}',
    ].join('\n') + '\n',
    'node_modules/@types/fake-glob/proc.d.ts': [
      'declare module "glob:proc" {',
      '  interface Builtins {',
      '    fs: typeof import("glob:fs");',
      '  }',
      '  interface FakeProc {',
      '    pid: number;',
      '    getBuiltin<K extends keyof Builtins>(name: K): Builtins[K];',
      '  }',
      '  global {',
      '    var fakeProc: FakeProc;',
      '  }',
      '  export const pid: number;',
      '}',
    ].join('\n') + '\n',
    'node_modules/@types/fake-glob/script.d.ts': [
      'declare var fakeEnv: { name: string; active: boolean; limit: number };',
      'interface FakeTag { kind: "ok" | "err"; code: number }',
    ].join('\n') + '\n',
  };
  checkDifferential('lazy-ambient-global-unguarded-use', {
    ...lazyGlobalBase,
    'src/main.ts': [
      'export const okPid: number = fakeProc.pid;',
      'export const okEnv: string = fakeEnv.name;',
      'export const okTag: FakeTag = { kind: "ok", code: 1 };',
      'export const badPid: string = fakeProc.pid;',
      'export const badFlag: number = fakeEnv.active;',
    ].join('\n') + '\n',
  }, 2, ['TS2322', 'TS2322']);
  checkDifferential('lazy-ambient-global-dynamic-guard-fires', {
    ...lazyGlobalBase,
    'src/main.ts': [
      'const fsMod = fakeProc.getBuiltin("fs");',
      'export const okText: string = fsMod.readText("a.txt");',
      'export const badText: number = fsMod.readText("a.txt");',
    ].join('\n') + '\n',
  }, 2, ['TS2322']);

  // Deferred post-nonG pure ambient module: `worker.d.ts` (extAmbientPost) imports
  // `helper-pkg` (non-contributor .d.ts in ambSkipPreSet) which imports `"core:buf"`
  // (extAmbientMain), while global scripts reference both `helper-pkg` and `"core:worker"`.
  const postAmbBase = {
    'tsconfig.json': JSON.stringify({
      compilerOptions: {
        strict: true,
        skipLibCheck: true,
        noEmit: true,
        module: 'NodeNext',
        moduleResolution: 'NodeNext',
        types: ['post-amb'],
      },
      include: ['src/**/*.ts'],
    }, null, 2),
    'node_modules/helper-pkg/package.json': JSON.stringify({ name: 'helper-pkg', version: '1.0.0', types: './index.d.ts' }),
    'node_modules/helper-pkg/index.d.ts': [
      'import { Buf } from "core:buf";',
      'export interface MsgEvent { payload: Buf; label: string; ok: boolean; count: number; }',
      'export interface FetchRes { status: number; body: Buf; }',
    ].join('\n') + '\n',
    'node_modules/@types/post-amb/index.d.ts': [
      '/// <reference path="buf.d.ts" />',
      '/// <reference path="worker.d.ts" />',
      '/// <reference path="globals-a.d.ts" />',
      '/// <reference path="globals-b.d.ts" />',
    ].join('\n') + '\n',
    'node_modules/@types/post-amb/buf.d.ts': [
      'declare module "core:buf" {',
      '  export interface Buf { byteLength: number; encoding: string; }',
      '}',
    ].join('\n') + '\n',
    'node_modules/@types/post-amb/worker.d.ts': [
      'declare module "core:worker" {',
      '  import { MsgEvent } from "helper-pkg";',
      '  export interface WorkerPort { last: MsgEvent; active: boolean; }',
      '}',
    ].join('\n') + '\n',
    'node_modules/@types/post-amb/globals-a.d.ts': [
      'import { FetchRes } from "helper-pkg";',
      'declare global {',
      '  var globalFetch: () => FetchRes;',
      '}',
      'export {};',
    ].join('\n') + '\n',
    'node_modules/@types/post-amb/globals-b.d.ts': [
      'import { WorkerPort } from "core:worker";',
      'declare global {',
      '  var globalPort: WorkerPort;',
      '}',
      'export {};',
    ].join('\n') + '\n',
  };
  checkDifferential('post-nong-deferred-ambient', {
    ...postAmbBase,
    'src/main.ts': [
      'import type { WorkerPort } from "core:worker";',
      'export const okLen: number = globalFetch().body.byteLength;',
      'export const okEnc: string = globalPort.last.payload.encoding;',
      'export const okFlag: boolean = globalPort.active && globalPort.last.ok;',
      'export const okPort: WorkerPort = globalPort;',
      'export const badLen: string = globalFetch().body.byteLength;',
      'export const badCount: boolean = globalPort.last.count;',
    ].join('\n') + '\n',
  }, 2, ['TS2322', 'TS2322']);

  console.log('Demand skipLibCheck and parallel ambient DAG tests passed');
} finally {
  rmSync(root, { recursive: true, force: true });
}
