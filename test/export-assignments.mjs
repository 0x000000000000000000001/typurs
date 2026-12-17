import assert from 'node:assert/strict';
import { spawnSync } from 'node:child_process';
import { mkdtempSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join, resolve } from 'node:path';
import { fileURLToPath } from 'node:url';

const cli = resolve(process.env.TYPURS || fileURLToPath(new URL('../bin/typurs', import.meta.url)));
const reference = process.argv[2] && resolve(process.argv[2]);
const cwd = mkdtempSync(join(tmpdir(), 'typurs-export-assignment-'));
const put = (file, source) => writeFileSync(join(cwd, file), source + '\n');

function check(file, source, expected = [], mode = 'nodenext') {
  put(file, source);
  function run(bin) {
    const p = spawnSync(bin, ['--ignoreConfig', '--noEmit', '--pretty', 'false', '--strict',
      '--moduleDetection', 'legacy', '--module', mode, '--target', 'esnext', file],
      { cwd, encoding: 'utf8', timeout: 15000 });
    assert.ifError(p.error);
    assert.equal(p.signal, null);
    const text = p.stdout + p.stderr;
    const diagnostics = [...text.matchAll(/^(.+?)\((\d+),(\d+)\): error TS(\d+):/gm)]
      .map(([,name,line,col,code]) => [resolve(cwd, name), Number(line), Number(col), Number(code)]);
    assert.deepEqual(diagnostics.map(d => d[3]).sort(), expected.toSorted(), source + '\n' + text);
    assert.equal(p.status === 0, expected.length === 0, text);
    return diagnostics.sort();
  }
  const actual = run(cli);
  if (reference) assert.deepEqual(actual, run(reference), source);
}

try {
  // Direct declarations share a type space with the assigned value.
  // Both an import assignment and a forwarding module retain it.
  put('source.ts', `export type Label = { id: number };
export namespace Config { export interface Item { label: Label } }
namespace Library { export const ready = true; }
export = Library;`);
  put('relay.ts', 'import api = require("./source"); export = api;');
  for (const name of ['source', 'relay']) {
    check('read.ts', `import api = require("./${name}");
import { Label, Config } from "./${name}";
const ready: boolean = api.ready;
const label: api.Label = { id: 1 };
const entry: api.Config.Item = { label };
const same: Config.Item = entry;`);
    check('bad.ts', `import api = require("./${name}");
import { Label } from "./${name}";
const a: Label = { id: "x" };
const b: api.Label = { id: "y" };`, [2322, 2322]);
  }

  put('alias.ts', 'type Shape = { x: number }; export { Shape }; export = { x: 1 };');
  check('listed.ts', `import obj = require("./alias");
import { Shape } from "./alias";
const ok: Shape = obj;
type Missing = obj.Shape;`, [2503]);
  put('clash.ts', `export type Row = { id: number };
namespace Api { export type Row = { tag: string }; export let active = true; }
export = Api;`);
  check('choice.ts', `import api = require("./clash");
const row: api.Row = { id: 1 };`, [2309]);

  // A property can denote a type and a value at the same time.
  put('dual.ts', `class Table { static count: number }
namespace Table { export interface count { total: number } }
export = Table.count;`);
  check('dual-use.ts', `import total = require("./dual");
const valid: total = { total };
const invalid: string = total;`, [2322]);
  put('union.ts', `declare const value: { a: number; tag: string } | { b: boolean; tag: number };
export = value;`);
  check('union-use.ts', `import { a, b, tag, toString } from "./union";
const ok: string | number = tag;
const bad: string = tag;`, [2305, 2305, 2305, 2322]);

  put('spaces.d.ts', `declare namespace Source.Group {
  type Label = number;
  const Label: number;
  const hidden: string;
}
declare module "same" { export = Source.Group; }
declare module "shadow" {
  namespace Source.Group { type Label = string; const Label: string; }
  export = Source.Group;
}
declare module "alias" { import renamed = Source.Group; export = renamed; }`);
  check('spaces-use.ts', `/// <reference path="spaces.d.ts" />
import same = require("same");
import shadow = require("shadow");
import alias = require("alias");
const s: same.Label = same.Label;
const t: shadow.Label = shadow.Label;
const u: alias.Label = alias.Label;
const a: string = same.Label;
const b: number = shadow.Label;
const c: string = alias.Label;
shadow.hidden;`, [2322, 2322, 2322, 2339]);

  check('duplicates.ts', `const x = 1, y = 2;
export = x;
export = y;
export = 3;`, [1203, 1203, 1203, 2300, 2300, 2300], 'esnext');
  check('expressions.ts', 'export = { value: 1 }; export = { value: 2 };', [2300, 2300]);
  check('mixed.ts', 'export const x = 1; export = x; export = x;', [2309, 2300, 2300]);
} finally {
  rmSync(cwd, { recursive: true, force: true });
}
