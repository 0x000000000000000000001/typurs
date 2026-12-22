// Strictly out-of-sample PGO training workload for typurs.
// Uses ONLY upstream TypeScript corpus tests, upstream TypeScript multi-file
// projects, unit tests (demand-skiplib, conditional-cache, umd-augment,
// splitcheck, phase3-compatibility, phase4-declarations, tier1-compatibility),
// and a synthetic 220-file multi-package TypeScript workspace (barrels,
// export *, cyclic import-type SCCs, ambient/UMD modules, generic classes,
// mapped & conditional types, --skipLibCheck).
// ZERO overlap with Credo, Credo Web, npm-sources, 500-modules, or real-projects.
import { spawnSync } from 'node:child_process';
import { copyFileSync, mkdirSync, mkdtempSync, readdirSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { dirname, join, resolve } from 'node:path';
import { fileURLToPath } from 'node:url';
import { cases, standaloneFiles } from './corpus-inputs.mjs';
import { projectCases } from './corpus-projects.mjs';

const REPO_ROOT = resolve(fileURLToPath(new URL('..', import.meta.url)));
const BIN = resolve(process.env.PGO_BIN || join(tmpdir(), 'typurs-pgo-gen'));
const PROF_DIR = resolve(process.env.PGO_PROF_DIR || join(tmpdir(), 'typurs-pgo-prof'));
mkdirSync(PROF_DIR, { recursive: true });
const env = { ...process.env, LLVM_PROFILE_FILE: join(PROF_DIR, 'pgo-%4m.profraw') };

let timedOut = 0;
function run(args, cwd, expectOk = false) {
  const res = spawnSync(BIN, args, { cwd, env, stdio: 'pipe', encoding: 'utf8', timeout: 20000 });
  if (res.error) {
    if (res.error.code === 'ETIMEDOUT') timedOut++;
    throw new Error(`PGO training spawn error (${args.join(' ')}): ${res.error.message}`);
  }
  if (expectOk && res.status !== 0) {
    throw new Error(`PGO training expected exit 0 (${args.join(' ')}), got ${res.status}:\n${res.stdout}\n${res.stderr}`);
  }
}

const scratch = mkdtempSync(join(tmpdir(), 'typurs-pgo-train-'));
try {
  // 1. Strided sample of 250 upstream standalone TypeScript files (strict check + emit + declaration)
  const files = standaloneFiles();
  const stride1 = Math.max(1, Math.floor(files.length / 250));
  let nSingle = 0;
  for (let i = 0; i < files.length && nSingle < 250; i += stride1) {
    const cwd = join(scratch, `s-${nSingle}`);
    mkdirSync(cwd, { recursive: true });
    copyFileSync(join(cases, files[i]), join(cwd, 'case.ts'));
    const flags = nSingle % 3 === 0
      ? ['--pretty', 'false', '--strict', '--target', 'esnext', '--module', 'esnext', '--declaration', '--outDir', 'out', 'case.ts']
      : ['--pretty', 'false', '--strict', '--target', 'esnext', '--module', 'esnext', '--noEmit', 'case.ts'];
    run(flags, cwd, false);
    nSingle++;
  }
  console.log(`Trained on ${nSingle} upstream single-file TypeScript tests`);

  // 2. Strided sample of 150 upstream multi-file TypeScript projects
  const projects = [...projectCases().values()];
  const stride2 = Math.max(1, Math.floor(projects.length / 150));
  let nProj = 0;
  for (let i = 0; i < projects.length && nProj < 150; i += stride2) {
    const project = projects[i];
    const cwd = join(scratch, `p-${nProj}`);
    mkdirSync(cwd, { recursive: true });
    for (const { name, text } of project.units) {
      const f = join(cwd, name);
      mkdirSync(dirname(f), { recursive: true });
      writeFileSync(f, text);
    }
    writeFileSync(join(cwd, 'tsconfig.json'), project.config);
    run(['--pretty', 'false', '--noEmit', '-p', 'tsconfig.json'], cwd, false);
    nProj++;
  }
  console.log(`Trained on ${nProj} upstream multi-file TypeScript projects`);

  // 3. Large synthetic multi-package workspace (~220 .d.ts files, barrels, cyclic SCCs,
  //    ambient/UMD namespaces, generic classes, mapped/conditional types, skipLibCheck)
  const syn = join(scratch, 'synth-large');
  for (const d of [
    'node_modules/@synth/core/sub',
    'node_modules/@synth/cycle',
    'node_modules/@synth/ext',
    'node_modules/@synth/umd',
    'node_modules/@types/synth-env',
    'src/app',
  ]) {
    mkdirSync(join(syn, d), { recursive: true });
  }

  writeFileSync(join(syn, 'package.json'), JSON.stringify({ name: 'synth-large', type: 'module' }));
  writeFileSync(join(syn, 'node_modules/@synth/core/package.json'), JSON.stringify({
    name: '@synth/core', types: './index.d.ts',
  }));
  writeFileSync(join(syn, 'node_modules/@synth/cycle/package.json'), JSON.stringify({
    name: '@synth/cycle', types: './index.d.ts',
  }));
  writeFileSync(join(syn, 'node_modules/@synth/ext/package.json'), JSON.stringify({
    name: '@synth/ext', types: './index.d.ts',
  }));
  writeFileSync(join(syn, 'node_modules/@synth/umd/package.json'), JSON.stringify({
    name: '@synth/umd', types: './index.d.ts',
  }));
  writeFileSync(join(syn, 'node_modules/@types/synth-env/package.json'), JSON.stringify({
    name: '@types/synth-env', types: './index.d.ts',
  }));

  // 140 core .d.ts modules across two barrel layers (heavy Demand pruning + export *)
  const subExports = [];
  for (let i = 0; i < 140; i++) {
    const prev = i > 0 ? `import type { Item${i - 1}, Box${i - 1} } from './m${i - 1}.js';\n` : '';
    const refPrev = i > 0 ? `prev?: Item${i - 1}; box?: Box${i - 1}<string>;` : '';
    writeFileSync(join(syn, `node_modules/@synth/core/sub/m${i}.d.ts`), `${prev}
export interface Item${i} {
  readonly id: number;
  tag: "item-${i}";
  payload: Record<string, number | string | boolean>;
  ${refPrev}
}
export type Box${i}<T> = T extends string ? { kind: "s"; v: T; n: ${i} } : { kind: "o"; v: T };
export type Unused${i}<A, B> = { [K in keyof A]: K extends keyof B ? B[K] : A[K] };
export declare class Service${i}<T extends Item${i} = Item${i}> {
  readonly name: string;
  get<K extends keyof T>(key: K): T[K];
  map<U>(fn: (x: T) => U): Box${i}<U>;
}
`);
    subExports.push(`export * from './m${i}.js';`);
  }
  writeFileSync(join(syn, 'node_modules/@synth/core/sub/index.d.ts'), subExports.join('\n') + '\n');
  writeFileSync(join(syn, 'node_modules/@synth/core/index.d.ts'), `export * from './sub/index.js';\n`);

  // 30-module cyclic SCC in @synth/cycle (exercises Phase B cycle convergence)
  const cycExports = [];
  for (let i = 0; i < 30; i++) {
    const next = (i + 1) % 30;
    writeFileSync(join(syn, `node_modules/@synth/cycle/c${i}.d.ts`), `
import type { Node${next} } from './c${next}.js';
export interface Node${i}<T = string> {
  id: ${i};
  value: T;
  next?: Node${next}<T>;
}
export declare class Engine${i}<M extends Record<string, unknown>> {
  readonly modules: M;
  node: Node${i}<keyof M & string>;
  run<K extends keyof M>(key: K): Promise<M[K]>;
}
`);
    cycExports.push(`export * from './c${i}.js';`);
  }
  writeFileSync(join(syn, 'node_modules/@synth/cycle/index.d.ts'), cycExports.join('\n') + '\n');

  // Ambient + global augmentations + UMD namespace
  writeFileSync(join(syn, 'node_modules/@types/synth-env/index.d.ts'), `
declare global {
  interface SynthGlobal { version: number; env: Record<string, string | undefined>; }
  var synthRuntime: SynthGlobal;
}
declare module "synth:stream" {
  export interface Reader<T> { read(): Promise<T | null>; }
  export class Stream<T> implements Reader<T> { read(): Promise<T | null>; pipe<U>(fn: (x: T) => U): Stream<U>; }
}
declare module "synth:unused" {
  export interface NeverUsed { a: string; b: number; }
}
`);
  writeFileSync(join(syn, 'node_modules/@synth/umd/index.d.ts'), `
export as namespace SynthUmd;
export interface Codec<A> { encode(v: A): string; decode(s: string): A; }
export declare function makeCodec<A>(name: string): Codec<A>;
`);

  writeFileSync(join(syn, 'node_modules/@synth/ext/index.d.ts'), `
import type { Item139, Box139, Service139 } from '@synth/core';
import type { Engine0, Node0 } from '@synth/cycle';
import type { Stream } from 'synth:stream';
export type DeepReadonly<T> = T extends (...args: any[]) => any ? T : T extends object ? { readonly [K in keyof T]: DeepReadonly<T[K]> } : T;
export type KeysOfType<T, V> = { [K in keyof T]-?: T[K] extends V ? K : never }[keyof T];
export type ModuleMap<T extends Record<string, { api: unknown }>> = { [K in keyof T]: T[K]["api"] };
export interface Handler<T extends Item139, M extends Record<string, { api: unknown }>> {
  service: Service139<T>;
  engine: Engine0<ModuleMap<M>>;
  stream: Stream<Box139<T>>;
  handle(input: DeepReadonly<T>, node: Node0<string>): Promise<Box139<string>>;
}
export declare function createHandler<T extends Item139, M extends Record<string, { api: unknown }>>(
  svc: Service139<T>,
  eng: Engine0<ModuleMap<M>>,
): Handler<T, M>;
`);

  for (let r = 0; r < 12; r++) {
    const dep = r > 0 ? `import { baseHelper, type SharedMods } from './r0.js';\n` : '';
    const extra = r === 0
      ? `export type SharedMods = { alpha: { api: { ping(): Promise<string> } }; beta: { api: { count(n: number): number } } };
export function baseHelper<T extends { id: number }>(x: T): T & { ok: true } { return { ...x, ok: true }; }\n`
      : `const checked${r} = baseHelper({ id: ${r}, label: "r${r}" }); void checked${r};\n`;
    writeFileSync(join(syn, `src/app/r${r}.ts`), `${dep}
import { Service139, type Item139, type Box139 } from '@synth/core';
import { Engine0, type Node0 } from '@synth/cycle';
import { createHandler, type DeepReadonly, type KeysOfType, type ModuleMap } from '@synth/ext';
import { makeCodec } from '@synth/umd';
import type { Stream } from 'synth:stream';
${extra}
interface Local${r} extends Item139 {
  extra${r}: number;
  nested: { a: string; b: number; c: boolean };
}
type StrKeys${r} = KeysOfType<Local${r}, string>;
type Ro${r} = DeepReadonly<Local${r}>;
export async function run${r}(
  svc: Service139<Local${r}>,
  eng: Engine0<ModuleMap<SharedMods>>,
  s: Stream<Box139<Local${r}>>,
  node: Node0<string>,
): Promise<Box139<string>> {
  const h = createHandler<Local${r}, SharedMods>(svc, eng);
  const k: StrKeys${r} = "tag";
  const v = svc.get(k);
  const mapped = svc.map((x) => ({ ...x, seen: typeof v === "string" }));
  const alpha = await eng.run("alpha");
  const pong = await alpha.ping();
  const codec = makeCodec<string>(pong);
  void codec.encode(pong);
  void s.pipe((b) => b.kind);
  void mapped;
  const item: Ro${r} = { id: ${r}, tag: "item-139", payload: { n: ${r} }, extra${r}: ${r}, nested: { a: "x", b: 1, c: true } };
  return h.handle(item, node);
}
`);
  }
  writeFileSync(join(syn, 'tsconfig.json'), JSON.stringify({
    compilerOptions: {
      strict: true, target: 'es2022', module: 'nodenext', moduleResolution: 'nodenext',
      skipLibCheck: true, noEmit: true, types: ['synth-env'],
    },
    include: ['src/**/*.ts'],
  }));
  writeFileSync(join(syn, 'tsconfig.emit.json'), JSON.stringify({
    compilerOptions: {
      strict: true, target: 'es2022', module: 'nodenext', moduleResolution: 'nodenext',
      skipLibCheck: true, noEmit: false, declaration: true, outDir: 'dist', types: ['synth-env'],
    },
    include: ['src/**/*.ts'],
  }));
  // Run synthetic multi-package project 11 times (check + emit) to give all parallel phases strong weight
  for (let k = 0; k < 10; k++) {
    run(['-p', 'tsconfig.json', '--noEmit'], syn, true);
  }
  run(['-p', 'tsconfig.emit.json'], syn, true);
  console.log('Trained on synthetic 220-file multi-package TypeScript project (11x, verified exit 0)');

  // 4. Unit tests exercising demand-skiplib, conditional-cache, umd-augment, splitcheck, phase3, phase4, tier1
  const unitSuites = [
    'test/demand-skiplib.mjs',
    'test/conditional-cache.mjs',
    'test/umd-augment.mjs',
    'test/splitcheck.mjs',
    'test/phase3-compatibility.mjs',
    'test/phase4-declarations.mjs',
    'test/tier1-compatibility.mjs',
  ];
  for (const t of unitSuites) {
    const res = spawnSync('node', [t], {
      cwd: REPO_ROOT,
      env: { ...env, TYPURS: BIN },
      stdio: 'pipe',
      encoding: 'utf8',
      timeout: 45000,
    });
    if (res.status !== 0) {
      throw new Error(`Unit suite ${t} failed during PGO training (status=${res.status}):\n${res.stdout}\n${res.stderr}`);
    }
  }
  const profFiles = readdirSync(PROF_DIR).filter(f => f.endsWith('.profraw'));
  if (profFiles.length === 0) throw new Error('No .profraw files generated!');
  console.log(`Trained on ${unitSuites.length} unit suites; generated ${profFiles.length} .profraw files (timeouts=${timedOut})`);
} finally {
  rmSync(scratch, { recursive: true, force: true });
}
