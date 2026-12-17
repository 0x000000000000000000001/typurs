import assert from 'node:assert/strict';
import { spawnSync } from 'node:child_process';
import { mkdtempSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { basename, join, resolve } from 'node:path';
import { fileURLToPath } from 'node:url';

const cli = resolve(process.env.TYPURS || fileURLToPath(new URL('../bin/typurs', import.meta.url)));
const reference = process.argv[2] && resolve(process.argv[2]);

// Each § marks the first character of one expected diagnostic.
function cycle(files, code) {
  const cwd = mkdtempSync(join(tmpdir(), 'typurs-alias-cycle-'));
  try {
    const expected = [];
    for (const [file, text] of Object.entries(files)) {
      const body = text.split('\n').map((line, i) => line.replaceAll('§', (_, col) => {
        const preceding = line.slice(0, col).replaceAll('§', '');
        expected.push(`${file}(${i + 1},${preceding.length + 1}) TS${code}`);
        return '';
      })).join('\n');
      writeFileSync(join(cwd, file), body);
    }
    expected.sort();
    assert.equal(expected.length === 0, code === undefined);
    const roots = Object.keys(files);
    for (const order of [roots, roots.toReversed()]) {
      for (const bin of [cli, reference].filter(Boolean)) {
        const args = ['--ignoreConfig', '--pretty', 'false', '--strict', '--module', 'esnext',
          '--target', 'esnext', '--noEmit', ...order];
        const p = spawnSync(bin, args, { cwd, encoding:'utf8', timeout:15000 });
        assert.ifError(p.error);
        assert.equal(p.signal, null);
        const output = p.stdout + p.stderr;
        const actual = [...output.matchAll(/^(.+?)\((\d+),(\d+)\): error TS(\d+):/gm)]
          .map(([,file,row,col,n]) => `${basename(file)}(${row},${col}) TS${n}`).sort();
        assert.deepEqual(actual, expected, `${bin} ${order.join(' ')}\n${output}`);
        assert.equal(p.status, expected.length ? 2 : 0, output);
      }
    }
  } finally {
    rmSync(cwd, { force:true, recursive:true });
  }
}

cycle({
  'units.ts': 'import type { Scale as Factor } from "./scale"; export type §Unit = Factor;',
  'scale.ts': 'import { Unit } from "./units"; export type §Scale = Unit | 1;',
}, 2456);
cycle({
  'left.ts': 'import type { §Token as Item } from "./right"; export type { §Item as Key };',
  'right.ts': 'import { §type Key } from "./left"; export { §type Key as Token };',
}, 2303);
cycle({
  'front.ts': 'import type { Back } from "./bridge"; export namespace Front { export namespace API { export type §Data = Back.Result } }',
  'bridge.ts': 'export type { Store as Back } from "./store";',
  'store.ts': 'import type * as lib from "./front"; export namespace Store { export type §Result = lib.Front.API.Data }',
}, 2456);
cycle({
  'routes.ts': 'export * from "./source";',
  'source.ts': 'import { End } from "./end"; export type §Start = End;',
  'end.ts': 'import { Start } from "./routes"; export type §End = Start;',
}, 2456);
cycle({ 'self.ts': 'export type { §Again } from "./self";' }, 2303);

cycle({
  'types.ts': 'export type §Unit = import("./schema").Catalog.Measure;',
  'schema.ts': 'import type { Unit } from "./types"; export namespace Catalog { export type §Measure = Unit }',
}, 2456);
cycle({
  'api.ts': 'import type { Rule } from "./store"; export type §Filter = Rule | null;',
  'store.ts': 'import { Filter } from "./api"; export type §Rule = keyof Filter;',
}, 2456);
cycle({
  'labels.ts': 'import { Item } from "./model"; type Key = Item; export const Key = 1;',
  'model.ts': 'import type { Key } from "./labels"; export type Item = typeof Key;',
});
cycle({
  'input.ts': 'import type { Entry } from "./barrel"; export type Input = Entry;',
  'barrel.ts': 'export type Entry = number; export * from "./model";',
  'model.ts': 'import type { Input } from "./input"; export type Entry = Input;',
});

// Re-entering through an object or array is legitimate recursive data.
cycle({
  'tree.ts': 'import type { Nodes } from "./list"; export type Tree = { children: Nodes };',
  'list.ts': 'import type { Tree } from "./tree"; export type Nodes = Tree[];',
});
cycle({
  'table.ts': 'import type { Key } from "./index"; export namespace Table { export type Row = Key; type Key = number; }',
  'index.ts': 'import type { Table } from "./table"; export type Key = Table.Row;',
});
cycle({
  'tag.ts': 'import type { Item } from "./item"; export type Tag<Item> = Item;',
  'item.ts': 'import type { Tag } from "./tag"; export type Item = Tag<string>;',
});
console.log('Alias cycles and legal recursive imports passed in both root orders');
