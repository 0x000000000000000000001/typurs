import assert from 'node:assert/strict';
import { spawnSync } from 'node:child_process';
import { existsSync, mkdirSync, mkdtempSync, readFileSync, rmSync, symlinkSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { dirname, join, resolve } from 'node:path';
import { fileURLToPath } from 'node:url';

const cli = resolve(process.env.TYPURS || fileURLToPath(new URL('../bin/typurs', import.meta.url)));
const reference = process.argv[2] && resolve(process.argv[2]);
const cwd = mkdtempSync(join(tmpdir(), 'typurs-node-'));
const path = name => join(cwd, name);
function put(name, body) {
  mkdirSync(dirname(path(name)), { recursive: true });
  writeFileSync(path(name), typeof body === 'string' ? body : JSON.stringify(body));
}
const read = name => readFileSync(path(name), 'utf8');
function run(bin, args, expected = []) {
  const proc = spawnSync(bin, ['--pretty', 'false', ...args], { cwd, encoding: 'utf8', timeout: 15000 });
  assert.ifError(proc.error);
  assert.equal(proc.signal, null);
  const output = proc.stdout + proc.stderr;
  const diagnostics = [...output.matchAll(/(\(\d+,\d+\): )?error TS(\d+):/g)];
  assert.deepEqual(diagnostics.map(m => Number(m[2])), expected, output);
  assert.equal(proc.status === 0, !expected.length, output);
  if (!expected.length) assert.equal(output, '');
  return { output, positions: diagnostics.map(m => m[0]) };
}
function check(args, codes = []) {
  const flags = ['--noEmit', ...args];
  const result = run(cli, flags, codes);
  if (reference) assert.deepEqual(result.positions, run(reference, flags, codes).positions, args.join(' '));
  return result.output;
}
const file = (name, mode = 'nodenext') => ['--ignoreConfig', '--module', mode, name];

try {
  put('package.json', {
    name: '@example/self', type: 'module',
    exports: { '.': './dist/left.js' },
    imports: { '#lib/*': './dist/*.js', '#dep': 'dual', '#hidden': null },
  });
  put('base.json', { compilerOptions: {
    module: 'NodeNext', moduleResolution: 'nOdEnExT', strict: true, experimentalDecorators: true,
    rootDir: './src', outDir: './dist', declaration: true, target: 'ES2022', skipLibCheck: true,
  } });
  put('tsconfig.json', { extends: './base', files: ['src/main.ts'] });
  put('node_modules/dual/package.json', {
    type: 'module', exports: {
      node: {
        import: { types: './index.d.mts', default: './index.mjs' },
        require: { types: './index.d.cts', default: './index.cjs' },
      },
      default: './other.d.ts',
    },
  });
  put('node_modules/dual/index.d.mts', 'export const value: number; export type Kind = number;');
  put('node_modules/dual/index.d.cts', 'export const value: string; export type Kind = string;');
  put('node_modules/dual/other.d.ts', 'export const value: boolean;');
  put('node_modules/dual/index.mjs', 'export const value = 2;');
  // The same lookup string can have several answers in one compilation.
  put('both/app.mts', 'import {value} from "dual"; const n: number=value;');
  put('both/app.cts', 'import {value} from "dual"; const s: string=value;');
  put('nested/node_modules/dual/package.json', {types: './other.d.ts'});
  put('nested/node_modules/dual/other.d.ts', 'export const value: boolean;');
  put('nested/app.mts', 'import {value} from "dual"; const b: boolean=value;');
  const dual = ['both/app.mts','both/app.cts','nested/app.mts'];
  for (const order of [dual, [...dual].reverse()]) {
    check(['--ignoreConfig','--module','nodenext',...order]);
  }
  put('both/app.cts', 'import {value} from "dual"; const n: number=value;');
  check(['--ignoreConfig','--module','nodenext', ...dual], [2322]);
  put('src/left.ts', 'export const a = 10;');
  put('src/right.ts', 'export const b = 20;');
  put('src/add.mts', 'export function add(x: number, y: number): number { return x + y; }');
  put('src/main.ts', [
    'import {a} from "@example/self";',
    'import {b} from "#lib/right";',
    'import {value} from "#dep";',
    'import {add} from "./add.mjs";',
    'import type {Kind} from "dual" with { "resolution-mode": "require" };',
    'export type Common = Kind;',
    'export type {Kind as Esm} from "dual" with { "resolution-mode": "import" };',
    'const label: Kind = "@example";',
    'export const total = add(a, b) + value;',
  ].join('\n'));
  check(['-p', '.']);
  check(['-p', '.', '--module', 'NODE16']);
  // Both compilers start with a clean output directory. Package maps point
  // to JS which must first be mapped back to the project's TypeScript.
  for (const bin of [cli, reference].filter(Boolean)) {
    rmSync(path('dist'), { recursive: true, force: true });
    run(bin, ['-p', '.']);
    assert.ok(existsSync(path('dist/add.d.mts')));
    assert.match(read('dist/main.d.ts'), /"resolution-mode": "require"/);
    assert.match(read('dist/main.d.ts'), /"resolution-mode": "import"/);
    assert.doesNotMatch(read('dist/main.js'), /resolution-mode|\bKind\b|\brequire\(/);
    const runtime = runNode('import {total} from "./dist/main.js"; console.log(total);');
    assert.equal(runtime.trim(), '32');
    put('consume.mts', 'import type {Common, Esm} from "./dist/main.js"; const c:Common = "yes"; const e:Esm = 1;');
    check(file('consume.mts'));
  }

  put('src/check.ts', [
    'import {a} from "./left";',
    'import "./add";',
    'export {b} from "./right";',
    'import "./missing";',
    'import {a as c} from "./directory";',
    'import {a as d} from "./missing.js";',
    'import type {a as e} from "./left.ts";',
    'import {a as f} from "./left.ts";',
    'import "#hidden";',
  ].join('\n'));
  put('src/directory/index.ts', 'export const a = 1;');
  // Relative imports in a linked declaration are resolved beside the link.
  put('node_modules/linked/package.json', { type: 'module', types: './index.d.mts' });
  put('node_modules/linked/index.d.mts', 'export { linked } from "./nested/../entry.mjs";');
  mkdirSync(path('node_modules/linked/nested'));
  put('real/entry.d.mts', 'export { linked } from "./neighbor.mjs";');
  symlinkSync('../../real/entry.d.mts', path('node_modules/linked/entry.d.mts'));
  put('node_modules/linked/neighbor.d.mts', 'export declare const linked: 12;');
  put('real/neighbor.d.mts', 'export declare const linked: 99;');
  put('link.mts', 'import { linked } from "linked";\nconst correct: 12 = linked;\nconst wrong: 99 = linked;');
  assert.match(check(file('link.mts'), [2322]), /link\.mts\(3,7\)/);

  for (const mode of ['node16', 'nodenext']) {
    const errors = check(file('src/check.ts', mode), [2835, 2835, 2835, 2834, 2834, 2307, 5097, 2882]);
    assert.match(errors, /left\.js/);
    assert.match(errors, /add\.mjs/);
  }
  put('src/legacy/package.json', { type: 'commonjs' });
  put('src/legacy/ok.ts', 'import {value} from "dual"; import {a} from "../left"; const x:string = value;');
  check(file('src/legacy/ok.ts'));
  put('src/legacy/forced.mts', 'import {value} from "dual"; const n: number=value; import "../left";');
  check(file('src/legacy/forced.mts'), [2835]);
  put('src/legacy/cross.ts', 'import {a} from "../left.js"; import type {b} from "../right.js";');
  check(file('src/legacy/cross.ts', 'node16'), [1479, 1541]);
  check(file('src/legacy/cross.ts', 'nodenext'));
  put('src/forced.cts', 'import {value} from "dual"; const v:string = value;');
  check(file('src/forced.cts'));
  for (const name of ['src/legacy/ok.ts', 'src/forced.cts']) {
    assert.match(run(cli, [...file(name), '--outDir', 'unsupported'], [90001]).output, /CommonJS/);
  }
  assert.ok(!existsSync(path('unsupported/forced.cjs')));
  assert.ok(!existsSync(path('unsupported/ok.js')));
  put('src/private.ts', 'const hidden = 1;');
  run(cli, [...file('src/private.ts'), '-d', '--outDir', 'module']);
  assert.match(read('module/private.js'), /export\s*\{\}/);
  assert.doesNotMatch(read('module/private.d.ts'), /hidden/);

  put('src/lint.ts', 'import {value} from "dual" with {"resolution-mode": "require"};');
  check(file('src/lint.ts'), [1454]);
  put('src/lint.ts', 'import type {Kind} from "dual" with {"resolution-mode": "other"};');
  check(file('src/lint.ts'), [1453]);
  put('src/lint.ts', 'import {value} from "dual"; const x:boolean = value;');
  check([...file('src/lint.ts', 'ESNext'), '--moduleResolution', 'Bundler']);
  check(['--ignoreConfig', 'src/left.ts', '--moduleResolution', 'NodeNext'], [5110]);
  check([...file('src/left.ts'), '--moduleResolution', 'Bundler'], [5095, 5109]);

  put('src/api.d.ts', 'export const value: number; export const unused: Missing;');
  put('src/use.ts', 'import {value} from "./api.js"; const text: string = value;');
  put('tsconfig.json', { extends: './base', files: ['src/use.ts'] });
  check(['-p', '.'], [2322]);
  check(['-p', '.', '--skipLibCheck', 'false'], [2304, 2322]);
  put('src/api.d.ts', 'import type {Absent} from "unknown-package"; export const value: number;');
  check(['-p', '.'], [2322]);
  put('src/api.d.ts', 'export const value: ;');
  check([...file('src/api.d.ts'), '--skipLibCheck'], [1110]);
  // The binding pass must retain inherited, namespace and overloaded
  // declarations, inferred literal values and private type queries.
  put('src/dep.d.ts', `export interface Model { label: string; raw: Missing }
export declare function read(data: Model): number;
export declare function read(data: string): string;
export declare const constant = "ok";
export declare class Sub extends Parent { n: number; }
declare class Parent { ready: boolean; }
export declare namespace API { class Box<T> { value: T; } type Text = string; }
export declare const item: Model;
export type Copy = typeof item;
`);
  put('src/use.ts', `import {read, Model, Copy, API, constant, Sub} from "./dep.js";
declare const item: Copy;
const a: string = item.label;
const b: number = read(item);
const s: string = read("str");
const bad: string = read(item);
const v: "ok" = constant;
const w: "bad" = constant;
declare const sub: Sub;
const q: number = sub.ready;
declare const box: API.Box<API.Text>;
const fail: boolean = box.value;
`);
  check(['-p', '.'], [2322, 2322, 2322, 2322]);
  check(['-p', '.', '--skipLibCheck', 'false'], [2304, 2322, 2322, 2322, 2322]);
  put('src/syntax.ts', '@decorate class Example {}');
  assert.match(run(cli, [...file('src/syntax.ts'), '--noEmit', '--experimentalDecorators'], [90001]).output, /decorators/);
  // Relative imports through a symlink retain the lexical directory.
  // Importing the package itself by its bare name resolves the real entry.
  put('node_modules/through/package.json', { types: 'index.d.ts', type: 'module' });
  put('node_modules/through/index.d.ts', 'export { id } from "./walk/entry.js";');
  put('node_modules/through/target.d.ts', 'export declare const id: 12;');
  put('physical/inner/package.json', { types: 'entry.d.ts' });
  put('physical/inner/entry.d.ts', 'export { id } from "../target";');
  put('physical/target.d.ts', 'export declare const id: 99;');
  symlinkSync('../../physical/inner', path('node_modules/through/walk'), 'dir');
  symlinkSync('../physical/inner', path('node_modules/direct'), 'dir');
  put('through.ts', 'import { id } from "through"; const correct: 12 = id;');
  put('direct.ts', 'import { id } from "direct"; const correct: 99 = id;');
  check(file('through.ts', 'esnext'));
  check(file('direct.ts', 'esnext'));
  put('through.ts', 'import { id } from "through"; const wrong: 99 = id;');
  check(file('through.ts', 'esnext'), [2322]);
  put('physical/inner/package.json', { type: 'commonjs' });
  put('physical/inner/entry.d.ts', '/// <reference types="select" />\nexport declare const id: typeof selected;');
  put('node_modules/@types/select/package.json', { exports: { '.': { import: './esm.d.ts', require: './cjs.d.ts' } } });
  put('node_modules/@types/select/esm.d.ts', 'declare const selected: 12;');
  put('node_modules/@types/select/cjs.d.ts', 'declare const selected: 99;');
  put('mode.mts', 'import { id } from "through"; const correct: 99 = selected;');
  put('linked-mode.json', { compilerOptions: { module: 'nodenext', types: [], strict: true }, files: ['mode.mts'] });
  check(['--project', 'linked-mode.json']);
  rmSync(path('physical/inner/package.json'));
  put('physical/package.json', { type: 'commonjs' });
  put('mode.mts', 'import { id } from "through"; const correct: 12 = selected;');
  check(['--project', 'linked-mode.json']);
  console.log('Node16/NodeNext package scopes, resolution, ESM emit and declaration diagnostics passed');
} finally {
  rmSync(cwd, { recursive: true, force: true });
}

function runNode(script) {
  const proc = spawnSync(process.execPath, ['--input-type=module', '--eval', script], { cwd, encoding: 'utf8', timeout: 10000 });
  assert.ifError(proc.error);
  assert.equal(proc.status, 0, proc.stderr);
  return proc.stdout;
}
