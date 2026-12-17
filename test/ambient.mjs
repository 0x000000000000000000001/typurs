import assert from 'node:assert/strict';
import { spawnSync } from 'node:child_process';
import { readFileSync, mkdirSync, mkdtempSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { dirname, join, resolve } from 'node:path';
import { fileURLToPath } from 'node:url';
import { check } from '../tools/reference.mjs';

const cli = resolve(process.env.TYPURS || fileURLToPath(new URL('../bin/typurs', import.meta.url)));
const reference = process.argv[2] && resolve(process.argv[2]);
const cwd = mkdtempSync(join(tmpdir(), 'typurs-directives-'));
function put(name, source) {
  const file = join(cwd, name);
  mkdirSync(dirname(file), {recursive: true});
  writeFileSync(file, source);
}
function verify(files, codes = [], flags = []) {
  const args = ['--noEmit', '--pretty', 'false', '--strict', '--module', 'nodenext',
    '--target', 'esnext', ...flags, ...files.slice(0, -1)];
  const run = path => check({path, args}, cwd, files.at(-1)).result;
  const actual = run(cli);
  if (reference) assert.deepEqual(actual, run(reference), files.join(', '));
  assert.equal(actual.status, codes.length ? 2 : 0, JSON.stringify(actual));
  assert.deepEqual(actual.diagnostics.map(d => Number(d.split(' TS')[1])).sort(), codes.toSorted(), JSON.stringify(actual));
}

try {
  put("node_modules/@types/runner/package.json", JSON.stringify({types: "./index.d.ts"}));
  put("packages/runner/package.json", JSON.stringify({types: "./index.d.ts"}));
  put('node_modules/@types/runner/index.d.ts', `/// <reference path="metadata.d.ts" />
declare module "engine" {
  export interface Task { id: string }
  function launch(count: number): Task;
}
declare module "runtime:engine" { export * from "engine"; }
`);
  put('node_modules/@types/runner/metadata.d.ts', 'declare const runtime: { id: number };');
  const source = `import {launch, type Task} from "runtime:engine";
const info: number = runtime.id;
const result: Task = launch(10);
const id: string = result.id;
`;
  put('main.mts', '/* header */\r\n/// <reference types="runner" />\r\n' + source);
  verify(['main.mts']);
  put('wrong.mts', "/// <reference types='runner' />\n" + source + `
launch(false);
const bad: Task = {id: 42};
const name: boolean = runtime.id;`);
  verify(['wrong.mts'], [2345, 2322, 2322]);
  put('consumer.mts', source);
  verify(['consumer.mts'], [], ['--types', 'runner']);
  put('base/config.json', JSON.stringify({compilerOptions: {types: ['runner'], typeRoots: ['../packages']}}));
  put('packages/runner/index.d.ts', '/// <reference path="../../node_modules/@types/runner/index.d.ts" />');
  put('project.json', JSON.stringify({extends: './base/config.json', files: ['consumer.mts']}));
  verify(['--project','project.json']);
  put('isolated.mts', `/*
/// <reference types="runner"/>
*/
const info = runtime.id;
/// <reference types="runner" />
`);
  put('isolated.json', JSON.stringify({extends:'./project.json', compilerOptions: { types: [] }, files:['isolated.mts']}));
  verify(['--project','isolated.json'], [2304]);
  put('missing.mts', `/// <reference types="missing-runtime" />
/// <reference path="missing.d.ts" />
/// <reference path="missing.mts" />
const bad: number = "wrong";`);
  verify(['missing.mts'], [2688, 6053, 1006, 2322]);
  put('first.d.ts', '/// <reference path="second.d.ts" />\ndeclare const start: number;');
  put('second.d.ts', '/// <reference path="first.d.ts" />\ndeclare const finish: number;');
  put('cycle.mts', '/// <reference path="first.d.ts" />\nconst sum: number = start + finish;');
  verify(['cycle.mts']);

  put('models.d.ts', `declare module "model" { interface Point { x: number } }
declare module "chart" {
  import { Point } from "model";
  function draw(point: Point): string;
}
declare module "*.label" { export const title: string; }
`);
  put('imports.mts', `import {draw} from "chart";
import {title} from "./chart.label";
const text: string = draw({x: 2}) + title;
draw({x: false});
const secret: Point = { x: 2 };`);
  for (const files of [['models.d.ts','imports.mts'],['imports.mts','models.d.ts']]) verify(files, [2322, 2304]);

  // Emission must use bindings from the final environment and edits from
  // the original parse, even when the global declaration is a later root.
  put('late.d.ts', 'interface Label { value: string }');
  put('label.mts', 'const item: Label = {value: "ok"}; export const output = item.value;');
  const snapshots = [];
  for (const files of [['late.d.ts','label.mts'],['label.mts','late.d.ts']]) {
    verify(files, [], ['--skipLibCheck']);
    const dir = 'emit' + snapshots.length;
    const run = spawnSync(cli, ['--module', 'nodenext', '--sourceMap', '--declaration',
      '--skipLibCheck', '--outDir', dir, ...files], {cwd, encoding: 'utf8'});
    assert.equal(run.status, 0, run.stderr + run.stdout);
    const read = ext => readFileSync(join(cwd, dir, 'label.' + ext), 'utf8');
    assert.match(read('d.mts'), /output: string/);
    assert.doesNotMatch(read('mjs'), /Label/);
    snapshots.push(['d.mts','mjs','mjs.map'].map(read));
  }
  assert.deepEqual(...snapshots);
  // Type declarations reopened by a different file have to retain their
  // original generic parameters, including under skipLibCheck.
  put('base.d.ts', `declare namespace Env {
  interface Parent { platform: string }
  interface Dict<T> { [name: string]: T | undefined }
}
declare var env: Env.Runtime;`);
  put('extra.d.ts', `declare module "runtime" {
  global {
    namespace Env {
      interface Variables extends Dict<string> {}
      interface Runtime extends Parent { variables: Variables }
    }
  }
}`);
  put('env.mts', `const value: string | undefined = env.variables.KEY;
const bad: number = env.variables.KEY;
const host: boolean = env.platform;`);
  for (const files of [['base.d.ts','extra.d.ts','env.mts'],['env.mts','extra.d.ts','base.d.ts']])
    verify(files, [2322,2322], ['--skipLibCheck']);

  // Declaration merging extends the standard APIs. A reference local to
  // an augmentation must resolve to the final, merged interface too.
  put('custom.d.ts', `export {};
interface Base {year: number}
declare global {
  function request(): Promise<Response>;
  interface Response extends Base { custom: string }
  const reply: Response;
  interface Array<T> { nextItem(): T; }
  interface Detail { x: number }
}`);
  put('detail.d.ts', 'interface Detail { y: boolean }');
  put('merged.mts', `declare const direct: Response, items: Array<string>, detail: Detail;
const response = await request();
const custom: boolean = response.custom;
const status: string = response.status;
const code: string = direct.status;
const message: string = reply.status;
const date: string = response.year;
const values = items.map(s => s.length);
const element: string = items.nextItem();
const invalid: number = items.nextItem();
const yes: boolean = detail.y;
const x: number = detail.x;`);
  for (const files of [['detail.d.ts','custom.d.ts','merged.mts'], ['merged.mts','custom.d.ts','detail.d.ts']])
    verify(files, Array(6).fill(2322), ['--skipLibCheck']);
  // The host chooses the web branch of this conditional. RequestInit
  // should include both the built-in fields and the module augmentation.
  put('condition.d.ts', `export {};
interface Local { agent: string }
type Init = typeof globalThis extends { onmessage: any } ? {} : Local;
declare global {
  function request(settings?: RequestInit): Promise<Response>;
  interface RequestInit extends Init { counter?: number }
}`);
  put('global.mts', `const yes: typeof globalThis extends {onmessage: unknown} ? true : false = true;
const res = await request({ method: "POST", redirect: "follow", counter: 1 });
const fail = await request({ redirect: "bad" });
const key: number = globalThis.Math.PI;
const prefix: string = globalThis.parseInt("10", 10);`);
  verify(['global.mts','condition.d.ts'], [2322,2322], ['--skipLibCheck']);

  put('bad.d.ts', 'declare module "./missing" { function run(): void }');
  verify(['bad.d.ts'], [2436]);

  const parts = Array.from({length: 12}, (_, i) => {
    const file = 'part' + i + '.d.ts';
    put(file, 'interface Hidden { tag: ' + i + ' }\nexport {};\ndeclare global { interface Slot' + i + ' { item: Hidden } }');
    return file;
  });
  put('use.mts', 'const one: Slot1 = {item: {tag: 1}}; const mix: Slot11 = one;');
  verify(['use.mts', ...parts], [2322]);
  console.log('Ambient module imports, type roots, directive locations and global scope isolation passed');
} finally {
  rmSync(cwd, {recursive:true, force:true});
}
