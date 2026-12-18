import assert from 'node:assert/strict';
import { mkdtempSync, readFileSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join, resolve } from 'node:path';
import { fileURLToPath } from 'node:url';
import { check } from '../tools/reference.mjs';

const cli = resolve(process.env.TYPURS || fileURLToPath(new URL('../bin/typurs', import.meta.url)));
const reference = process.argv[2] && resolve(process.argv[2]);
const library = 'export as namespace Desk; export const tag: string; export const code: number; ' +
  'export interface Row { id: number }';
const imports = 'import * as api from "./desk";';
const global = 'declare global { namespace Desk { const busy: boolean; interface State { busy: boolean } } }';
const patch = 'declare module "./desk" { const count: number; interface Result { name: string } }';
const read = 'Desk.tag; Desk.busy; Desk.count; api.tag; api.busy; api.count;';
const joined = [imports, global, patch].join('\n');

function verify(use, codes = [], { libs = { 'desk.d.ts': library }, reverse = false,
    skipLibCheck = true, emit = false } = {}) {
  const cwd = mkdtempSync(join(tmpdir(), 'typurs-umd-patch-'));
  try {
    const sources = { ...libs, 'use.ts': use };
    const files = Object.keys(sources);
    const compilerOptions = { strict: true, module: 'esnext', moduleDetection: 'legacy',
      moduleResolution: 'bundler', target: 'esnext', types: [], skipLibCheck };
    for (const [file, text] of Object.entries(sources)) writeFileSync(join(cwd, file), text);
    writeFileSync(join(cwd, 'tsconfig.json'), JSON.stringify({ compilerOptions, files: reverse ? files.reverse() : files }));
    const run = (path, dir) => {
      const flags = emit ? ['--outDir', dir, '--noEmitOnError'] : ['--noEmit'];
      const args = ['--pretty', 'false', ...flags, '--project'];
      const actual = check({ path, args }, cwd, 'tsconfig.json').result;
      if (emit) {
        const js = readFileSync(join(cwd, dir, 'use.js'), 'utf8').replace(/\s+/g, ' ').trim();
        assert.equal(js, imports + ' ' + read);
      }
      return actual;
    };
    const result = run(cli, 'out');
    if (reference) assert.deepEqual(result, run(reference, 'expected'), use);
    assert.equal(result.status, codes.length ? 2 : 0, use);
    assert.deepEqual(result.diagnostics.map(d => Number(d.split(' TS')[1])).sort(), codes.toSorted(), use);
  } finally {
    rmSync(cwd, { force: true, recursive: true });
  }
}

for (const reverse of [false, true]) {
  verify(joined + '\n' + read, [], { reverse, emit: true });
  verify([imports, global, 'Desk.tag; api.busy;'].join('\n'), [], { reverse });
  verify([imports, read, 'api.absent; Desk.absent;'].join('\n'), [2339, 2339], {
    reverse, libs: { 'desk.d.ts': library, 'patch.ts': joined },
  });
}
verify(['import { tag, busy, count } from "./desk";', global, patch,
  'const name: string = tag; const state: boolean = busy; const total: number = count;'].join('\n'));
verify([joined, 'const one: Desk.Result = { name: false }; const two: api.State = { busy: 1 };',
  'const three: api.Result = {}; const four: Desk.State = {};'].join('\n'), [2322, 2322, 2741, 2741]);
verify(joined + '\nDesk.busy = true; api.busy = false; Desk.count = 1; api.count = 2;', [2540, 2540, 2540, 2540]);
verify([imports, 'declare global { namespace Desk { interface Row { name: string } } }',
  'const a: Desk.Row = {id: 1}; const b: api.Row = {name: "ok"};'].join('\n'), [2741, 2741]);

// The same conflict can be reached from both projections. Preserve each
// declaration site exactly once, including the owner when checked.
for (const skipLibCheck of [true, false]) {
  verify([imports, 'declare global { namespace Desk { const busy: boolean; const code: number } }',
    'declare module "./desk" { const count: number; const code: number }', read].join('\n'),
    skipLibCheck ? [2451, 2451] : [2451, 2451, 2451], { skipLibCheck });
}
verify([imports, 'declare global { namespace Desk { const key: number } }',
  'declare module "./desk" { const key: string }', 'const s: string = api.key;'].join('\n'), [2451, 2451, 2322]);

// Only a global reopening connects the UMD value to a script namespace.
verify([imports, patch, 'Desk.count; api.count;'].join('\n'), [2686]);
verify([imports, 'namespace Desk {export const busy = true}', patch,
  'Desk.tag; Desk.busy; api.busy; api.tag; api.count;'].join('\n'), [2339, 2339]);
verify([imports, 'Desk.tag; Desk.busy; api.busy; api.secret; Desk.secret;'].join('\n'), [2339, 2339], {
  libs: { 'desk.d.ts': library, 'script.ts': 'namespace Desk {export const busy = true; const secret = 2;}' },
});
verify([joined, 'import * as other from "./other";', 'other.busy; other.count;'].join('\n'), [2339, 2339], {
  libs: { 'desk.d.ts': library, 'other.d.ts': 'export const tag: string;' },
});
verify([imports, patch, 'const n: number = api.count; const r: api.Result = {name: false};'].join('\n'), [2322], {
  libs: { 'desk.ts': 'export const tag = "tag";' },
});
verify([imports, global, 'Desk(2); Desk.tag; Desk.busy; api.tag; api.busy;',
  'Desk.busy = true; api.busy = false; const r: api.State = {busy:"x"};'].join('\n'), [2540, 2540, 2322], {
  libs: { 'desk.d.ts': 'declare function Desk(n:number):void; declare namespace Desk {const tag:string} ' +
    'export = Desk; export as namespace Desk;' },
});
verify([imports, 'declare module "./desk" { namespace Items { const open:boolean; interface Row {name:string} } }',
  'const x: api.Items.Row = {name: 1}; const t: api.Items.Row = {}; const z: number = api.Items.open;'].join('\n'),
  [2322, 2741, 2322]);
verify([imports, 'declare module "./desk" { interface Entry {extra:number} }',
  'const a: api.Entry = {extra: 1}; api.internal.secret; api.internal.extra; a.secret;'].join('\n'), [2339, 2339], {
  libs: { 'desk.ts': 'interface Entry {secret:string} export const internal:Entry = {secret:"ok"};' },
});
verify([imports, global, 'declare module "./desk" { interface More<T> { c:T } function lookup(): More<string>; }',
  'const t: api.More<string> = {c:1}; const r:boolean = Desk.lookup().c;'].join('\n'), [2322, 2322]);
// Declaration consumers must see escaped, non-ASCII and locally shadowed
// names even when declaration diagnostics are disabled.
for (const skipLibCheck of [true, false]) {
  const libs = {
    'desk.d.ts': library,
    'unicode.d.ts': 'export as namespace Π; export interface Value { id: string }',
    'api.d.ts': 'export const data: \\u0044esk.Row;',
    'wide.d.ts': '/* 🦀 */ export const item: Π.Value;',
    'alias.d.ts': 'import * as Desk from "./unicode"; export const local: Desk.Value;',
  };
  verify('import { data } from "./api"; import { item } from "./wide"; import { local } from "./alias";\n' +
    'const n: number = data.id; const s: string = item.id; const t: string = local.id;\n' +
    'const a: string = data.id; const b: number = item.id; const c: number = local.id;',
    [2322, 2322, 2322], { libs, skipLibCheck });
}
console.log('UMD namespace and module augmentations OK');
