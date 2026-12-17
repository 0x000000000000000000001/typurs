import assert from 'node:assert/strict';
import { spawnSync } from 'node:child_process';
import { mkdtempSync, readFileSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { basename, join, resolve } from 'node:path';
import { fileURLToPath } from 'node:url';

const cli = resolve(process.env.TYPURS || fileURLToPath(new URL('../bin/typurs', import.meta.url)));
const reference = process.argv[2] && resolve(process.argv[2]);
const options = ['--ignoreConfig', '--pretty', 'false', '--strict', '--module', 'esnext',
  '--moduleResolution', 'bundler', '--target', 'esnext', '--moduleDetection', 'legacy'];

function check(files, codes, { reverse = false, flags = [], emit = false } = {}) {
  const cwd = mkdtempSync(join(tmpdir(), 'typurs-project-bindings-'));
  try {
    for (const [file, text] of Object.entries(files)) writeFileSync(join(cwd, file), text);
    function run(bin, roots, expected, out) {
      const mode = out ? ['--declaration', '--outDir', out] : ['--noEmit'];
      const p = spawnSync(bin, [...options, ...flags, ...mode, ...roots],
        { cwd, encoding: 'utf8', timeout: 15000 });
      assert.ifError(p.error);
      assert.equal(p.signal, null);
      const output = p.stdout + p.stderr;
      const diagnostics = [...output.matchAll(/^(.+?)\((\d+),(\d+)\): error TS(\d+):/gm)]
        .map(([, file, line, col, code]) => [basename(file), Number(line), Number(col), Number(code)])
        .sort();
      assert.deepEqual(diagnostics.map(d => d[3]).sort(), [...expected].sort(), JSON.stringify(files) + '\n' + output);
      assert.equal(p.status, expected.length ? 2 : 0, output);
      return diagnostics;
    }
    const roots = Object.keys(files);
    for (const order of reverse ? [roots, [...roots].reverse()] : [roots]) {
      const diagnostics = run(cli, order, codes, emit && 'out');
      if (reference) assert.deepEqual(diagnostics, run(reference, order, codes, emit && 'ref'));
    }
    if (emit) {
      writeFileSync(join(cwd, 'package.json'), '{"type":"module"}');
      const js = readFileSync(join(cwd, 'out/main.js'), 'utf8');
      assert.doesNotMatch(js, /interface |declare |: string/);
      const p = spawnSync(process.execPath, ['out/main.js'], { cwd, encoding: 'utf8' });
      assert.equal(p.status, 0, p.stderr);
      assert.equal(p.stdout.trim(), 'hello');
      writeFileSync(join(cwd, 'read.ts'), 'import { message } from "./out/main.js"; const bad: number = message;');
      const diagnostics = run(cli, ['read.ts'], [2322]);
      if (reference) assert.deepEqual(diagnostics, run(reference, ['read.ts'], [2322]));
    }
  } finally {
    rmSync(cwd, { force: true, recursive: true });
  }
}

check({
  'types.ts': 'enum Status { Ready }\nconst enum Direction { Up }\nclass WorkerItem {}',
  'values.ts': 'function Status() {}\ninterface Direction {}\ndeclare class WorkerItem {}',
}, [2567, 2567, 2567, 2567, 2300, 2300], { reverse: true });
check({ 'merged.ts': 'interface Account {}\ndeclare class Account {}\ndeclare class Account {}' },
  [2300, 2300, 2300]);
check({ 'a.ts': 'interface Entity { id: string }', 'b.ts': 'class Entity { id = "ok" }' }, [], { reverse: true });
check({ 'a.ts': 'enum Shade { Red }', 'b.ts': 'const Shade = 1;' }, [2567, 2567]);
check({ 'a.ts': 'class Ticket {}', 'b.d.ts': 'declare class Ticket {}' }, [2300], { flags: ['--skipLibCheck'] });

const types = 'export interface Row { id: string } export enum Mode { On } export const label = "hello";';
check({ 'types.ts': types, 'use.ts': 'import { Row } from "./types"; export type Row = Row; declare const item: Row; item.missing;' },
  [2440, 2339]);
check({ 'types.ts': types, 'use.ts': 'import { Mode } from "./types"; export type Mode = Mode; const wrong: Mode = "no";' },
  [2440, 2322]);
check({ 'types.ts': types, 'use.ts': 'import { Row } from "./types"; type Row = Row;' }, [2440, 2456]);
check({ 'types.ts': types, 'use.ts': 'import { label } from "./types"; export type label = label;' }, [2456]);
check({ 'a.ts': 'class Plain {} import Broken = Plain; namespace Use { export import Alias = Broken; }' }, [2702]);

check({ 'lib.ts': 'export const x = 1;', 'main.ts': `namespace N {
  import inner = require("./lib");
  const x = inner.x;
}
const outside = inner.x;` }, [1147, 2307, 2304]);
check({ 'lib.d.ts': 'declare module "ambient-name" { export const count: number }',
  'main.ts': 'namespace N { import { count } from "ambient-name"; const wrong: string = count; }' }, [1147, 2322]);
check({ 'a.ts': 'namespace Test { import "./missing"; }' }, [1147]);

check({ 'rows.d.ts': 'declare module "rows" { interface Row { id: string } export = Row; }',
  'use.ts': 'import * as Row from "rows"; declare const r: Row; const bad: number = r.id; Row.id;' },
[2322, 2693]);

check({ 'a.ts': 'namespace Codes { export enum State { Idle, Ready } }',
  'b.ts': 'namespace Use { import Local = Codes; Local.State.Ready ? 1 : 0; }' }, [2845]);
check({ 'a.ts': 'enum State { Idle, Ready } const holder = { State }; holder.State.Idle ? 1 : 0;' }, []);

const unit = (file, value) => `import dep = require("./${file}");
namespace Group { export const token = ${value}; export const id = 1; }
export = Group;`;
check({ 'left.ts': unit('right', 'dep.token'), 'right.ts': unit('left', 'dep.token') },
  [1202, 1202, 1203, 1203, 7022, 7022], { reverse: true });
check({ 'left.ts': unit('right', 'dep.id'), 'right.ts': unit('left', 'dep.token') },
  [1202, 1202, 1203, 1203], { reverse: true });
check({ 'first.ts': 'import input = require("./middle"); const local = input; export = local;',
  'middle.ts': 'import input = require("./last"); export = input;',
  'last.ts': 'import input = require("./first"); export = input;' },
[1202, 1202, 1202, 1203, 1203, 1203, 7022, 7022]);

check({ 'a.ts': `import { * } from "./missing";
import named, from "./missing";
import , { x } from "./missing";
import { x }, from "./missing";` }, [1003, 1109, 1434, 1005, 1128, 1128, 1434, 1005, 1005]);
check({ 'a.ts': 'source.4n;' }, [1434, 1353]);
check({ 'a.ts': 'const g = globalThis; g.missing; function f(globalThis: {}) {globalThis.missing;}' }, [7017, 2339]);
check({ 'a.ts': 'class RecordValue { constructor(private id: number) {} read = () => id; }' }, [2663]);
check({ 'a.ts': 'function use() { var callback = undefined; callback(missing); }' }, [2722, 2304]);
check({ 'a.ts': 'const f = null; f();' }, [2721]);
check({ 'a.ts': 'function create() { var ctor = undefined; return new ctor(null); }' }, [18048]);
check({ 'a.ts': 'function create() { let ctor = undefined; ctor = class {}; return new ctor(); }' }, []);

// Only an actual read of the imported namespace closes this cycle.
// A parameter or a local variable can hide that namespace.
for (const [body, codes] of [
  ['(ns: {value:number}) {return ns.value;}', []],
  ['(arg: {value:number}) {const ns = arg; return ns.value;}', []],
  ['(arg: {value:number}) {{const ns = arg; return ns.value;}}', []],
  ['(arg: {value:number}) {for (const ns of [arg]) return ns.value; return 0;}', []],
  ['(arg: {value:number}) {const {ns} = {ns:arg}; return ns.value;}', []],
  ['({value: ns}: {value:any}) {return ns.value;}', []],
  ['(arg: {value:number}) {try {return 1;} catch(ns:any) {return ns.value;}}', []],
  ['(arg: {value:number}) {return ns.value;}', [7022, 7023]]
]) check({
  'a.ts': `import * as ns from "./b"; export function f${body}`,
  'b.ts': 'import { f } from "./a"; export const value = f({value: 1});'
}, codes, { reverse: true });

check({ 'types.ts': types, 'main.ts': `import { label, type Row } from "./types.js";
const row: Row = { id: label };
export const message: string = row.id;
console.log(message);` }, [], { emit: true });
console.log('Project binding, namespace, cycle and declaration checks passed');
