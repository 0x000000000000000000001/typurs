import assert from 'node:assert/strict';
import { mkdtempSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join, resolve } from 'node:path';
import { pathToFileURL, fileURLToPath } from 'node:url';
import { check } from '../tools/reference.mjs';

const cli = resolve(process.env.TYPURS || fileURLToPath(new URL('../bin/typurs', import.meta.url)));
const reference = process.argv[2] && resolve(process.argv[2]);
const cwd = mkdtempSync(join(tmpdir(), 'typurs-properties-'));
const put = (name, value) => writeFileSync(join(cwd, name), value);
const settings = {strict: true, module: 'esnext', moduleDetection: 'legacy',
  target: 'esnext', moduleResolution: 'bundler', types: [], skipLibCheck: true};

function project(files, errors = [], emit = false, skipLibCheck = true) {
  for (const [file, text] of Object.entries(files)) put(file, text);
  put('tsconfig.json', JSON.stringify({compilerOptions: {...settings, skipLibCheck}, files: Object.keys(files)}));
  const run = (path, dir) => {
    const flags = emit ? ['--declaration', '--outDir', dir] : ['--noEmit'];
    return check({path, args: ['--pretty', 'false', ...flags, '--project']}, cwd, 'tsconfig.json').result;
  };
  const actual = run(cli, 'out');
  if (reference) assert.deepEqual(actual, run(reference, 'expected'));
  assert.equal(actual.status, errors.length ? 2 : 0, JSON.stringify(actual));
  assert.deepEqual(actual.diagnostics.map(s => Number(s.split(' TS')[1])).sort(), errors.toSorted(), JSON.stringify(actual));
}

try {
  put('package.json', '{"type":"module"}');
  const app = {
    'model.ts': 'export class Ticket { price = 3; }',
    'store.ts': [
      'import { Ticket } from "./model.js";',
      'export default function make(n: number) { return n * 2; }',
      'make.Entry = Ticket;',
      'make.count = 5;',
      'export const label = (n: number) => n + 1;',
      'label["unit"] = "day";',
    ].join('\n'),
    'use.ts': [
      'import make, {label} from "./store.js";',
      'const price: number = new make.Entry().price;',
      'export const result = [make(price), make.count, label(1), label.unit];',
    ].join('\n'),
  };
  project(app, [], true);
  for (const dir of reference ? ['out', 'expected'] : ['out']) {
    const output = await import(pathToFileURL(join(cwd, dir, 'use.js')));
    assert.deepEqual(output.result, [6, 5, 2, 'day']);
    project({'consumer.ts': [
      `import make, {label} from "./${dir}/store";`,
      'const ok: number = new make.Entry().price;',
      'const unit: string = label.unit;',
      'const fail: boolean = make.count;',
      'const wrong: string = make(4);',
      'label.bad;',
    ].join('\n')}, [2322, 2322, 2339]);
  }
  project({'negative.ts': [
    'function run() {}',
    'run.fn = (s: string) => s;',
    'run.fn(1);',
    'const alias = run; alias.other = 1;',
    'function nested() { run.inClosure = 1; }',
    'run.missing;',
    'let editable = () => 1; editable.count = 1;',
    'const explicit: () => void = () => {}; explicit.count = 1;',
    'run.items = [];',
  ].join('\n')}, [2345, 2339, 2339, 2339, 2339, 2339, 7008]);
  const source = 'namespace Board { export interface Slot { size: number } export const Slot = 3; }';
  project({'a.ts': source + ' export default Board.Slot;',
    'b.ts': 'import S from "./a"; const ok:S = { size: S }; const bad:S = { size: false };'}, [2322]);
  project({'a.ts': source + ' export default (Board.Slot);',
    'b.ts': 'import S from "./a"; const invalid:S = { size: S };'}, [2749]);
  // Test the generated declarations in an independent compilation.
  // Import the file emitted by typurs in both compilers. The source
  // remains outside that project's root set.
  function roundTrip(body, checks, errors) {
    project({'board.ts': 'namespace Board { ' + body + ' } export default Board.Slot;'}, [], true);
    project({'consumer.ts': 'import S from "./out/board"; ' + checks}, errors, false, false);
  }
  roundTrip('export interface Slot { size: number }',
    'const ok: S = {size: 1}; const wrong: S = {size: ""}; S;', [2322, 2693]);
  roundTrip('export interface Slot { size: number } export const Slot = 3;',
    'const ok: S = {size: S}; const wrong: S = {size: ""}; const text: string = S;', [2322, 2322]);
  roundTrip('export namespace Slot { export type Id = string; export const id = "k"; }',
    'const ok: S.Id = S.id; const wrong: S.Id = 1;', [2322]);
  roundTrip('export class Slot { size = 1; }',
    'const ok: S = new S(); const wrong: string = ok.size;', [2322]);
  project({
    'slot.ts': 'export namespace Slot { export type Id = string; export const tag = "tag"; }',
    'board.ts': 'import * as Board from "./slot"; export default Board.Slot;',
  }, [], true);
  project({'consumer.ts': 'import S from "./out/board"; const ok: S.Id = S.tag; const bad: S.Id = 3;'},
    [2322], false, false);
  project({'lib.d.ts': [
    'declare namespace Cards.Inner { export interface Id { id: string } export const Id: string; }',
    'declare module "deck" { export default Cards.Inner; }',
  ].join('\n'), 'b.ts': 'import D from "deck"; const ok: D.Id = {id: D.Id}; const bad: number = D.Id;'}, [2322]);
  console.log('Function properties, qualified defaults and declaration consumers passed');
} finally {
  rmSync(cwd, {force: true, recursive: true});
}
