import assert from 'node:assert/strict';
import { spawnSync } from 'node:child_process';
import { mkdtempSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join, resolve } from 'node:path';
import { fileURLToPath } from 'node:url';

const cli = resolve(process.env.TYPURS || fileURLToPath(new URL('../bin/typurs', import.meta.url)));
const reference = process.argv[2] && resolve(process.argv[2]);
const cwd = mkdtempSync(join(tmpdir(), 'typurs-names-'));
const args = ['--ignoreConfig', '--pretty', 'false', '--strict', '--module', 'esnext', '--target', 'esnext',
  '--moduleDetection', 'force', '--skipLibCheck', '--noEmit', 'use.ts'];

function run(bin) {
  const proc = spawnSync(bin, args, { cwd, encoding: 'utf8', timeout: 10000 });
  assert.ifError(proc.error);
  const output = proc.stdout + proc.stderr;
  const rows = [...output.matchAll(/^use\.ts\((\d+),(\d+)\): error TS(\d+): (.*)$/gm)]
    .map(([, row, col, code, message]) => [Number(row), Number(col), Number(code), message.match(/Did you mean (.+)/)?.[1]])
    .sort(([x, a], [y, b]) => x - y || a - b);
  assert.equal(proc.status, rows.length ? 2 : 0, output);
  return rows;
}

function verify(source, codes) {
  writeFileSync(join(cwd, 'use.ts'), source);
  const actual = run(cli);
  if (reference) assert.deepEqual(actual, run(reference), source);
  if (codes) assert.deepEqual(actual.map(row => row[2]), codes, source);
  return actual;
}

try {
  // The lexical value and type namespaces have different candidates.
  verify(`type QueueResult<T> = T[];
type Wrong = QueueResul<number>;
interface ProcessResponse { count: number }
const unknown: Processresponse = {count: 1};
function generics<Value extends string>(v: Valu) {}
function f() { const target = 1; const other: targe = target; }
class BoxModel { }
const bad: BoxMode = 1;
namespace Parent { export interface NestedBox{} }
const missing: NestedBoxes = {};
const heldValue = 1;
const copy = heldVallue;`, [2552,2552,2552,2304,2552,2304,2552]);

  // A static member survives inheritance. A namespace export is
  // callable on the constructor without being a static class member.
  verify(`class Account<T> {
  static id = 1;
  static reset() {}
  static get valid() { return true; }
  log() { this.reset(); this.valid; }
}
namespace Account { export const title = "account"; }
class Client extends Account<number> {}
declare const client: Client;
client.id;
client["reset"];
client.title;
client.prototype;
Client.reset();
Account.title;
function access<T extends Client>(v: T){ v.id; }`, [2576,2576,2576,2576,2339,2339,2339]);

  verify(`class Hidden {
  private payload=0;
  #secret=0;
  check() { this.paylod; this.#secre; }
}
class Parent { protected property=1 }
class Child extends Parent { check(){ this.proprty; } }
declare const h:Hidden;
h.paylod;
h.payload;
enum Flags { BIT_0, BIT_1, BIT_2 }
Flags.bit_2;
Flags["missing"];`, [2551,2551,2551,2339,2341,2551,7015]);

  verify(`declare const saved: { version: string } | { version: number };
declare const other: { version: string } | { label: number };
saved.versions;
other.versions;
declare const record: { cache: number, tag: string };
record?.cahe;
record["cach"];
const key = "tAg";
record[key];
record["unrelated"];
const {cahe} = record;
[].lenght;
"abc".toUpperCse();`, [2551,2339,2551,2551,2551,7053,2339,2551,2551]);

  // A dynamic base contributes string keys only. Known members keep
  // their types and an unresolved class name must not suppress errors.
  verify(`declare const Dynamic:any;
class Model extends Dynamic {
  static id=5;
  level=3;
  private password=2;
}
class Child extends Model {}
const instance=new Child();
instance.future.name();
Model.future;
Child.future;
instance.level.toUpperCase();
Child.id.toUpperCase();
instance.id;
instance.password;
instance["x"];
const v: string=instance[1];
const key: keyof Child = "unknown";
const k: keyof typeof Model="foo";
class Missing extends Bad {} new Missing().nope;`, [2339,2339,2339,2341,2304,2339]);

  verify(`declare const sym: unique symbol;
declare const byName: { [key: string]: number };
declare const byIndex: { [index: number]: number };
declare const bySymbol: { [key: symbol]: number };
byName[sym];
byIndex[sym];
bySymbol[sym];`, [2538,7015]);

  // Positive lookups and ordinary type errors still take precedence
  // over a similar name in the built-in library.
  verify(`declare function save(db: Storage): void;
save(localStorage);
save(sessionStorage);
save(window.sessionStorage);
save(globalThis.localStorage);
const data: string | null = sessionStorage.getItem("value");
const first: string | null = localStorage.key(0);
const remove: void = sessionStorage.removeItem("key");
const length: number = localStorage.length;
localStorage.setItem("key", "value");
localStorage["other"] = 1;
let obj: Storage = new Storage();
obj.clear();
const invalid: string = localStorage.getItem("key");
sessionStorage.setItem("foo", 99);
window.localStorage.key("no");
localStorage.length = 5;`, [2322, 2345, 2345, 2540]);

  verify(`declare const c:HTMLCanvasElement;
declare const div: HTMLDivElement;
declare const span: HTMLSpanElement;
const nodes: HTMLElement[] = [c,span,div];
const text:string = div.align;
div.align = false;
c.width = c.height;
c.height = true;
c.toDataURL("image/png");
new HTMLCanvasElement().click();
new HTMLSpanElement().innerText = "ok";
span.align;`, [2322, 2322, 2339]);

  verify(`const locale: readonly string[] = ["en"];
const lower: string = "ABC".toLocaleLowerCase(locale);
const upper: string = lower.toLocaleUpperCase(["en"]);
const well: boolean = upper.isWellFormed();
const trimmed: string = upper.trimLeft().trimRight().toWellFormed();
const legacy = trimmed.anchor("html").bold().small().fontcolor("green").fontsize(2).fontsize("2");
const all: RegExpStringIterator<RegExpExecArray> = upper.matchAll(/foo/g);
const first: RegExpExecArray | undefined = all.next().value;
"".toLocaleLowerCase(1);
"".matchAll("not-regexp");
"".anchor(true);
"".fixed(0);`, [2769, 2345, 2345, 2554]);

  if (reference) {
    // Let TS7 choose both the cutoff and the best property for each
    // edit. Compare the suggested spelling as well as the diagnostic.
    const names = ['saveDocument', 'maybeValue', 'lastStage', 'customerCode', 'accountId', 'WidgetState'];
    const variants = new Set();
    for (const word of names) {
      const letters = Array.from(word);
      for (const [i, letter] of letters.entries()) {
        for (const replacement of ['', letter.repeat(2), 'z' + letter, 'X', letter.toUpperCase(), letter.toLowerCase()]) {
          const typo = letters.with(i, replacement).join('');
          if (!names.includes(typo)) variants.add(typo);
        }
      }
    }
    const fields = names.map(name => name + ': number').join(', ');
    const rows = verify([`declare const obj: { ${fields} };`, ...Array.from(variants, name => 'obj.' + name + ';')].join('\n'));
    assert.equal(rows.length, variants.size);
    console.log(`Matched ${rows.length} generated property diagnostics`);
  }
  console.log('Static members, inherited keys, type names and spelling suggestions passed');
} finally {
  rmSync(cwd, { force: true, recursive: true });
}
