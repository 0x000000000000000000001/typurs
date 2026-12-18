import assert from 'node:assert/strict';
import { spawnSync } from 'node:child_process';
import { mkdtempSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { basename, join, resolve } from 'node:path';
import { fileURLToPath } from 'node:url';

const cli = resolve(process.env.TYPURS || fileURLToPath(new URL('../bin/typurs', import.meta.url)));
const reference = process.argv[2] && resolve(process.argv[2]);
const cwd = mkdtempSync(join(tmpdir(), 'typurs-namespace-demand-'));
const put = (file, source) => writeFileSync(join(cwd, file), source);

function check(bin, codes, skip) {
  const args = ['--project', 'tsconfig.json', '--pretty', 'false'];
  if (skip) args.push('--skipLibCheck');
  const run = spawnSync(bin, args, { cwd, encoding: 'utf8', timeout: 15000 });
  assert.ifError(run.error);
  assert.equal(run.signal, null);
  const output = run.stdout + run.stderr;
  const found = [...output.matchAll(/^(.+?)\((\d+),(\d+)\): error TS(\d+):/gm)];
  assert.deepEqual(found.map(m => Number(m[4])), codes, output);
  assert.equal(run.status === 0, codes.length === 0, output);
  return found.map(m => [basename(m[1]), ...m.slice(2)]);
}

function sample(declarations, consumer, invalid, codes) {
  put('facade.d.ts', declarations);
  for (const [source, expected] of [[consumer, []], [consumer + '\n' + invalid, codes]]) {
    put('use.ts', source);
    const all = check(cli, expected, false);
    assert.deepEqual(check(cli, expected, true), all, source);
    if (reference) assert.deepEqual(check(reference, expected, true), all, source);
  }
}

try {
  put('tsconfig.json', JSON.stringify({
    compilerOptions: { strict: true, noEmit: true, target: 'esnext', module: 'esnext', types: [] },
    files: ['use.ts'],
  }));
  put('library.d.ts', [
    'export namespace Model {',
    '  export interface Box<T> { value: T }',
    '  export namespace More { export type Tag = "ok"; }',
    '  export const version: number;',
    ...Array.from({ length: 64 }, (_, n) => '  export interface Entry' + n + ' { id: ' + n + ' }'),
    '}',
    'export declare class External<T> { row: T; static count: 8; }',
    'export type Id = string;',
    'export type Pair<L, R> = { left: L, right: R };',
  ].join('\n'));

  // The consumer shadows the local import and only sees the published types.
  sample(`
    import { Model as M } from "./library";
    export type Wrapped<T> = M.Box<T>;
    export interface Response { item: Wrapped<M.More.Tag>; last: M.Entry63 }
  `, `
    import type { Response } from "./facade";
    type M = boolean;
    declare const result: Response;
    const label: "ok" = result.item.value;
    const valid: 63 = result.last.id;
  `, 'const wrong: "no" = result.item.value;\nconst first: 0 = result.last.id;', [2322, 2322]);

  sample(`
    import type * as Library from "./library";
    export type Both = Library.Pair<Library.Id, Library.Id>;
  `, `
    import type { Both } from "./facade";
    declare const pair: Both;
    const valid: string = pair.right;
  `, 'const wrong: number = pair.left;', [2322]);

  // Count occurrences separately from distinct names. Just below, at
  // and above the namespace width, repeated references must all resolve.
  put('store.d.ts', [
    'export namespace Store {',
    ...Array.from({ length: 8 }, (_, i) => '  export type Code' + i + ' = ' + i + ';'),
    '}',
  ].join('\n'));
  for (const width of [7, 8, 9]) {
    const fields = Array.from({ length: width }, (_, i) => 'k' + i + ': Keys.Code' + (i % 3));
    sample(`
      import type { Store as Keys } from "./store";
      export interface Row { ${fields.join('; ')} }
    `, `
      import type { Row } from "./facade";
      declare const row: Row;
      const valid: ${(width - 1) % 3} = row.k${width - 1};
    `, 'const wrong: -1 = row.k0;\nconst last: -1 = row.k' + (width - 1) + ';', [2322, 2322]);
  }

  // A re-export keeps even the members never referenced by this file.
  sample(`
    import { Model as M } from "./library";
    export { M as Public };
  `, `
    import { Public } from "./facade";
    declare const other: Public.Entry27;
    const valid: 27 = other.id;
  `, 'const wrong: 28 = other.id;', [2322]);

  sample(`
    import { Model as M } from "./library";
    export type Version = typeof M.version;
    export type Metadata = M.Entry0;
  `, `
    import type { Version, Metadata } from "./facade";
    declare const current: Version, data: Metadata;
    const valid: number = current;
    const zero: 0 = data.id;
  `, 'const wrong: string = current;\nconst other: 1 = data.id;', [2322, 2322]);
  // Two aliases of the same namespace can have different consumers.
  // The local export must carry even the members absent from annotations.
  sample(`
    import { Model as M, Model as N, External } from "./library";
    declare class Child extends External<N.Entry7> { detail: N.Box<N.More.Tag> }
    declare function read(kind: "id"): N.Entry12;
    declare function read(kind: "label"): N.More.Tag;
    export { Child, read, M as All };
  `, `
    import { Child, read, All } from "./facade";
    declare const child: Child, other: All.Entry31;
    const valid: 7 = child.row.id;
    const count: 8 = Child.count;
    const label: "ok" = child.detail.value;
    const first: 12 = read("id").id;
    const second: "ok" = read("label");
    const id: 31 = other.id;
  `, 'const wrong: 8 = child.row.id;\nconst unseen: 32 = other.id;\nconst bad: 11 = read("id").id;', [2322, 2322, 2322]);

  // A local import assignment can hide an entire qualified path.
  sample(`
    import { Model as M } from "./library";
    import Local = M.More;
    export { Local as Visible };
  `, `
    import { Visible } from "./facade";
    declare const tag: Visible.Tag;
    const label: "ok" = tag;
  `, 'const wrong: "no" = tag;', [2322]);
  // A computed base still supplies both the static and instance side of
  // a class when the declaration file itself is exempt from diagnostics.
  put('bases.d.ts', `
    export namespace Parent {
      interface Point { tag: "p" }
      class Box<T> { value: T; static description: "box" }
      class Item extends Box<Point> {}
    }
    export declare function parent(): typeof Parent.Item;
    export declare const bases: { item: typeof Parent.Item };
  `);
  for (const expression of ['(Base.Item)', '((Base.Item))', 'parent()', 'bases["item"]']) {
    sample(`
      import { Parent as Base, parent, bases } from "./bases";
      export declare class Child extends ${expression} { own: Base.Point }
    `, `
      import { Child } from "./facade";
      declare const child: Child;
      const label: "p" = child.value.tag;
      const description: "box" = Child.description;
      const local: "p" = child.own.tag;
    `, 'const wrong: "no" = child.value.tag;\nconst bad: "circle" = Child.description;', [2322, 2322]);
  }
  console.log('Namespace imports preserve annotations, exports and type queries with and without library checking.');
} finally {
  rmSync(cwd, { recursive: true, force: true });
}
