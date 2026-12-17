import assert from 'node:assert/strict';
import { spawnSync } from 'node:child_process';
import { mkdtempSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join, resolve } from 'node:path';
import { fileURLToPath } from 'node:url';

const cli = resolve(process.env.TYPURS || fileURLToPath(new URL('../bin/typurs', import.meta.url)));
const reference = process.argv[2] && resolve(process.argv[2]);
const cwd = mkdtempSync(join(tmpdir(), 'typurs-binder-'));
const put = (file, value) => writeFileSync(join(cwd, file), value);
function check(tool, skip, errors) {
  const args = ['--ignoreConfig', '--noEmit', '--strict', '--module', 'esnext', '--target', 'esnext',
    '--pretty', 'false', '--skipLibCheck', String(skip), 'main.ts'];
  const run = spawnSync(tool, args, { cwd, encoding: 'utf8', timeout: 15000 });
  assert.ifError(run.error);
  const output = run.stdout + run.stderr;
  const observed = [...output.matchAll(/^(.+?)\((\d+),(\d+)\): error TS(\d+):/gm)].map(m => m.slice(1));
  assert.equal(run.status === 0, !errors.length, output);
  assert.deepEqual(observed.map(m => Number(m[3])).sort(), errors.toSorted(), output);
  assert.ok(observed.every(m => m[0] === 'main.ts'), output);
  return observed.sort();
}
function run(skip, errors = []) {
  const actual = check(cli, skip, errors);
  if (reference) assert.deepEqual(actual, check(reference, skip, errors));
}
try {
  const valid = `import { Model, Parent, Child } from "./api";
import { choose, Plain, make } from "./direct";
import { merge, End } from "./overloads";
const last: End = End;
const plain: Plain<string> = make("abc");
const fromQuery: "value" = choose("value");
const textValue: string = plain.value;
const fixed: "v2" = Plain.code;
const label: "outer" = make.label;
declare const item: Model.Item<number>;
const own: number = item.payload;
const origin: "local" = item.tag;
const text: string = item.decode(42);
const n: number = item.decode("ok");
const getter: number = item.size;
const code: "v1" = Model.Item.code;
const inherited: number = new Child().data;
const detail: string = Child.detail;
const asParent: Parent<number> = new Child();
const a: string = merge("a");
const b: number = merge("b");
`;
  const invalid = `const badTag: "outer" = item.tag;
const badValue: number = plain.value;
const badCode: "v1" = Plain.code;
const badLabel: "local" = make.label;
const badEnd: boolean = last.value;
const badChoice: number = choose("value");
const badResult: string = item.decode("s");
const badStatic: number = Child.detail;
const badParent: string = new Child().data;
const badOverload: boolean = merge("b");
`;
  // The direct list needs both facets of each class, parameter queries
  // and a callable interface with an inherited property. The overload
  // list shares names and the heritage case reads a later declaration.
  for (const width of [1, 64]) {
    const declarations = Array.from({ length: width }, (_, i) =>
      `export interface Row${i} { value: ${i} }`);
    put("base.d.ts", [...declarations, 'export type Label = "outer";',
      'export interface Results { a: string; b: number }'].join("\n"));
    const imports = Array.from({ length: width }, (_, i) => "Row" + i);
    put("direct.d.ts", `import type { Label, ${imports.join(", ")} } from "./base";
export declare class Plain<T> { value: T; static readonly code: "v2"; }
export declare function choose(value: "value"): typeof value;
interface Named { label: Label }
export interface Factory extends Named {
  <T>(value: T): Plain<T>;
}
export declare const make: Factory;
`);
    put("overloads.d.ts", `import type { Results, ${imports.join(", ")} } from "./base";
export declare function merge(input: "a"): Results["a"];
export declare function merge(input: "b"): Results["b"];
export type End = Row${width - 1};
export declare const End: End;
`);
    put("api.d.ts", `import type { Label, ${imports.join(", ")} } from "./base";
export declare namespace Model {
  const tag: "local";
  class Item<T> {
    static readonly code: "v1";
    payload: T;
    tag: "local";
    decode(input: string): number;
    decode(input: number): string;
    get size(): number;
    set size(value: number);
  }
  interface Factory {
    <T>(value: T): Item<T>;
  }
}
export declare class Child extends Parent<number> {}
export declare class Parent<T> { data: T; static detail: string; }
export type Outer = Label;
`);
    for (const skip of [true, false]) {
      put("main.ts", valid);
      run(skip);
      put("main.ts", valid + invalid);
      run(skip, Array(10).fill(2322));
    }
  }
  console.log("Declaration bindings, overloads and class ancestry verified");
} finally {
  rmSync(cwd, { force: true, recursive: true });
}
