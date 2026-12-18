import assert from 'node:assert/strict';
import { mkdtempSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join, resolve } from 'node:path';
import { fileURLToPath } from 'node:url';
import { check } from '../tools/reference.mjs';

const cli = resolve(process.env.TYPURS || fileURLToPath(new URL('../bin/typurs', import.meta.url)));
const reference = process.argv[2] && resolve(process.argv[2]);
const cwd = mkdtempSync(join(tmpdir(), 'typurs-contextual-factories-'));
const args = ['--ignoreConfig', '--pretty', 'false', '--strict', '--module', 'esnext',
  '--moduleDetection', 'force', '--skipLibCheck', '--target', 'esnext'];
function verify(text, codes = []) {
  writeFileSync(join(cwd, 'use.ts'), text);
  const modes = codes.length ? [['--noEmit']] :
    [['--noEmit'], ['--declaration', '--emitDeclarationOnly', '--noEmitOnError']];
  for (const flags of modes) {
    const run = path => check({ path, args: [...args, ...flags], timeout: 10000 }, cwd, 'use.ts').result;
    const actual = run(cli);
    if (reference) assert.deepEqual(actual, run(reference), text);
    assert.deepEqual(actual.diagnostics.map(v => Number(v.split(' TS')[1])).sort(), codes.toSorted(), JSON.stringify(actual));
    assert.equal(actual.status, codes.length ? 2 : 0);
  }
}
try {
  const box = `interface Box<T> { convert: (input: T) => T }
declare function make<T>(input?: T): Box<T>;
declare function maybe<T>(): Box<T> | null;
type Optional<T> = T | undefined;
declare function configure<T>(opts: { box?: Box<T> }): void;\n`;
  verify(box + `const direct: Box<string> | undefined = make();
const nullable: Box<string> | null = make();
const alias: Optional<Box<number>> = make();
const nested: { box?: Box<number> } = { box: make() };
const both: Box<number> | null | undefined = maybe();
configure<{ count: number }>({ box: make() });`);
  // The actual argument fixes T first. A nullable return still has to
  // be assignable, and two competing object alternatives are ambiguous.
  verify(box + `const wrong: Box<string> | null = make(1);
const missing: Box<number> | undefined = maybe();
const ambiguous: Box<number> | Box<string> = make();
configure<string>({ box: make(false) });`, [2322, 2322, 2322, 2322]);

  const keys = `declare function pair<T = { other: number }>(left: keyof T, right: keyof T): T;
declare function one<T>(key: keyof T): T;
declare function pick<T>(key: keyof T, owner: T): T;
interface Slot<T> { value: T }
declare function select<T>(keys: (keyof T)[]): Slot<T>;
declare function use<A extends object, B extends object>(row: [A, B], slot: Slot<A & B>): void;
declare const row: [{ name: string }, { size: number }];\n`;
  verify(keys + `const inferred = pair("left", "right");
const value: { left: string, right: number } = inferred;
declare const key: "left" | "right";
const union = one(key);
const both: typeof inferred = union;
declare const wildcard: string;
const dictionary = one(wildcard);
const member: {} = dictionary.anyName;
const many = select(["left", "right"]);
const combined: typeof inferred = many.value;
use(row, select(["size", "name"]));`);
  // An unrelated property must stay absent. Explicit owners, direct
  // arguments and contextual returns take precedence over key evidence.
  verify(keys + `const inferred = pair("left", "right");
inferred.other;
declare const key: "left" | "right";
one(key).other;
select(["left", "right"]).value.other;
one<{ name: string }>("size");
pick("size", { name: "file" });
const bad: { name: string } = one("size");
use(row, select(["size", "missing"]));`, [2339, 2339, 2339, 2345, 2345, 2345, 2322]);
  console.log('Contextual factory returns and keyof inference passed');
} finally { rmSync(cwd, { recursive: true, force: true }); }
