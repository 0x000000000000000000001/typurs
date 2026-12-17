import assert from 'node:assert/strict';
import { spawnSync } from 'node:child_process';
import { mkdtempSync, readFileSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join, resolve } from 'node:path';
import { fileURLToPath, pathToFileURL } from 'node:url';

const cli = resolve(process.env.TYPURS || fileURLToPath(new URL('../bin/typurs', import.meta.url)));
const reference = process.argv[2] && resolve(process.argv[2]);
const cwd = mkdtempSync(join(tmpdir(), 'typurs-standard-api-'));
const put = (name, source) => writeFileSync(join(cwd, name), source);

function run(bin, args, expected = 0) {
  const options = ['--strict', '--ignoreConfig', '--target', 'esnext', '--module', 'esnext', '--pretty', 'false'];
  const proc = spawnSync(bin, [...options, ...args], { cwd, encoding: 'utf8', timeout: 10000 });
  assert.ifError(proc.error);
  const text = proc.stdout + proc.stderr;
  assert.equal(proc.status, expected, text);
  return [...text.matchAll(/\((\d+),(\d+)\): error TS(\d+):/g)].map(m => m.slice(1).map(Number));
}

function check(source, codes) {
  put('case.mts', source);
  const args = ['--noEmit', 'case.mts'];
  const actual = run(cli, args, codes.length ? 2 : 0);
  assert.deepEqual(actual.map(d => d[2]), codes, source);
  if (reference) assert.deepEqual(actual, run(reference, args, codes.length ? 2 : 0), source);
}

async function execute(bin, dir) {
  run(bin, ['--declaration', '--rootDir', '.', '--outDir', dir, 'api.mts']);
  const declaration = readFileSync(join(cwd, dir, 'api.d.mts'), 'utf8');
  assert.match(declaration, /deferred: PromiseWithResolvers<string>/);
  assert.match(declaration, /parts: \(?Intl\.DateTimeFormatPart\)?\[\]/);
  assert.doesNotMatch(declaration, /\bany\b/);
  put('client.mts', `import { deferred, date, price, parts, frozen, totals, bound, strings } from "./${dir}/api.mjs";
const finished: Promise<string> = deferred.promise;
deferred.resolve("ok");
const stamp: string = date.format(new Date());
const amount: string = price.format(12);
const label: string = parts[0].value;
const mode: "safe" = frozen.mode;
frozen.nested.n = 2;
const odds: number[] | undefined = totals.odd;
const suffix: string = bound("!");
const result: readonly string[] = strings([1, "a"]);
`);
  run(cli, ['--noEmit', 'client.mts']);
  if (reference) run(reference, ['--noEmit', 'client.mts']);
  if (!Promise.withResolvers || !Object.groupBy) return;
  const api = await import(pathToFileURL(join(cwd, dir, 'api.mjs')));
  api.deferred.resolve("ready");
  assert.equal(await api.deferred.promise, "ready");
  assert.equal(api.bound("!"), "~3!");
  assert.equal(api.byCall, "-4!");
  assert.equal(api.byApply, "+5!");
  assert.deepEqual(api.totals.odd, [1, 3]);
  assert.deepEqual(api.strings(["a", "b"]), ["a", "b"]);
  assert.deepEqual(api.strings(["a", 1]), []);
  assert.ok(Object.isFrozen(api.frozen));
  assert.ok(!Object.isFrozen(api.frozen.nested));
  assert.ok(api.parts.some(p => p.type === "fractionalSecond"));
}

try {
  put('api.mts', `export const deferred = Promise.withResolvers<string>();
export const date = new Intl.DateTimeFormat("en", {timeZone:"UTC",second:"numeric",fractionalSecondDigits:2});
export const price = new Intl.NumberFormat("fr", {style:"currency",currency:"EUR"});
export const parts = date.formatToParts(new Date());
export const frozen = Object.freeze({mode:"safe", count:1, nested: { n: 1 }});
export const readonlyNumbers = Object.freeze([1, 2]);
export const labeled = Object.defineProperty({ name: "Ann" }, "id", { value: 10 });
export const totals = Object.groupBy([1, 2, 3], n => n % 2 ? "odd" : "even");
export const show = function(this:{prefix:string}, count:number, suffix:string):string {
  return this.prefix + count + suffix;
};
export const bound = show.bind({prefix:"~"}, 3);
export const byCall = show.call({prefix:"-"}, 4,"!");
export const byApply = show.apply({prefix:"+"}, [5,"!"]);
export function strings(xs: readonly (string | number)[]): readonly string[] {
  return xs.every((x): x is string => typeof x === "string") ? xs : [];
}
`);
  await execute(cli, 'typurs');
  if (reference) await execute(reference, 'tsc');

  check(`const r = Promise.withResolvers<string>();
let a: PromiseWithResolvers<string> = r;
const done: Promise<string> = r.promise;
r.resolve("ok");
r.resolve(2);
r.resolve(Promise.resolve("yes"));
r.resolve(Promise.resolve(2));
r.reject();
r.reject("error");
Promise.withResolvers().resolve(2);
Promise.withResolvers<void>().resolve();
Promise.withResolvers<string>().resolve();
const p = Promise.withResolvers();
const bad: Promise<string> = p.promise;
const badR: PromiseWithResolvers<number | string> = r;
`, [2345, 2345, 2554, 2322, 2322]);

  check(`declare function foo(this:{id:number}, a:number,b:string): boolean;
const c=foo.call({id:1},2,"s");
const b=foo.bind({id:1},2);
const a=foo.apply({id:1},[2,"s"]);
const bc:boolean=b("x");
foo.call({},2,"s");
foo.bind({},2);
foo.apply({},[2,"s"]);
foo.call({id:1},2,3);
foo.bind({id:1},2,3);
foo.apply({id:1},[2,3]);
foo.apply({id:1},[2]);
foo.apply({id:1});
foo.apply({id:1},[2,"s",3]);
foo.bind({id:1},2,"s",3);
foo.bind({id:1},1)("a");
`, [2741, 2741, 2741, 2345, 2345, 2322, 2345, 2684, 2345, 2554]);

  check(`export const format = new Intl.DateTimeFormat("fr", { timeZone: "UTC", fractionalSecondDigits: 2 });
const stamp: string = format.format(new Date());
const d = format.formatToParts().find(p => p.type === "fractionalSecond");
const amount: Intl.NumberFormat = Intl.NumberFormat("fr", { style: "currency", currency: "EUR", roundingMode: "ceil" });
const locale: string = amount.resolvedOptions().locale;
const range: string = amount.formatRangeToParts(2, 4)[0].source;
const code: Intl.NumberFormatPartTypes = amount.formatToParts(3)[0].type;
const invalid: number = stamp;
new Uint16Array(4).toLocaleString("it", {style: "cash"});
const wrong: "anything" = format.formatToParts()[0].type;
`, [2322, 2322, 2322]);

  check(`declare class Packet extends Uint8Array {}
declare const b: Packet;
const grouped: string = b.toLocaleString("fr-FR", {useGrouping: true});
const bad: number = b.toLocaleString();
const invalid = b.toLocaleString(3);
const currency = b.toLocaleString(["en-US"], {style: "wrong"});
`, [2322, 2345, 2322]);

  check(`export const object = Object.freeze({ foo: 'foo', n: 1, bar: true, sub: { x: 42, arr: [1,2] } });
export const arr = Object.freeze([1, 2]);
export const f = Object.freeze((x: number) => x + 1);
export const primitive = Object.freeze("hello");
export const tag: "foo" = object.foo;
object.sub.x = -1;
object.n = 2;
arr[0] = 3;
const config = Object.freeze({ x: "yes", y: "no" });
let choice = config.x;
choice = config.y;
`, [2540, 2542, 2322]);

  check(`function assignment<T>(partial: Partial<T>, partialRo: Partial<Readonly<T>>, roPartial: Readonly<Partial<T>>, ro: Readonly<T>, req: Required<T>, t: T) {
 const a:T = partial;
 const b:T = ro;
 const c:T = req;
 const d:Readonly<T> = partial;
 const e:Readonly<T> = partialRo;
 const f:Readonly<T> = roPartial;
 const g:Required<T> = partial;
 const h:Required<T> = t;
 const i:Partial<T> = ro;
 const j:Partial<T> = req;
 const k:Readonly<T> = req;
 const l:Readonly<T> = t;
}
`, [2322, 2322, 2322, 2322, 2322, 2322]);

  check(`function project<T, K extends keyof T>(p: Partial<T>[K], a: Partial<T>[K] & {}, b: Partial<T>[K] & ({} | null),c:Partial<T>[K] & ({}|undefined), d:Partial<Readonly<T>>[K] & {}) {
  const x: T[K] = p;
  const y: T[K] = a;
  const z: T[K] = b;
  const t: T[K] = c;
  const u: T[K] = d;
}
`, [2322, 2322]);

  check(`function filter(xs: (string | number)[]) {
  if (xs.every((v): v is number => typeof v === "number")) {
    const nums: number[] = xs;
    const bad: string[] = xs;
  }
  if (xs.every(x => x !== 0)) {
    const notNarrowed: string[] = xs;
  }
}
function filterReadOnly(xs: readonly (string | number)[]) {
  if (xs.every((v): v is number => typeof v === "number")) {
    const nums: readonly number[] = xs;
    xs.push(3);
  }
}
`, [2322, 2322, 2339]);

  check(`function id<T>(x:T):T{return x}
const n:number=id.call(null,1);
const a:number=id.apply(null,[2]);
const b:number=id.bind(null,1)();
const c:number=id.bind(null)(1);
function constrained<T extends number>(x:T):T{return x}
const c1:1=constrained.call(null,1);
const c2:number=constrained.call(null,1);
const c3:1=constrained.apply(null,[1]);
const c4:1=constrained.bind(null,1)();
constrained.call(null,"str");
constrained.apply(null,["str"]);
constrained.bind(null,"str");
function explicit<T>(this: { t:T },x:T):T{return x}
const z1:number=explicit.call({t:1},1);
const z2:number=explicit.bind({t:1})(1);
const z3:number=explicit.bind({t:1},1)();
const z4:number=explicit.apply({t:1},[1]);
`, [2322, 2322, 2322, 2322, 2322, 2322, 2345, 2322, 2345, 2322, 2322, 2322, 2322]);

  check(`const grouped = Object.groupBy([1], n=>"a");
grouped.a.length;
grouped.b.length;
const nums:number[]=grouped.a;
Object.groupBy([1], n=>"a").a.length;
const dynamic = Object.groupBy(["b"], n=>n);
dynamic.a.length;
const dyn:number[]=dynamic["x"];
const d2:string[]=dynamic["x"];
const byNumber = Object.groupBy([1], n=>1);
const result:number[]=byNumber[1];
const byCondition = Object.groupBy([1,2], n=>n%2?"odd":"even");
byCondition.odd.length;
if(byCondition.odd) byCondition.odd.length;
const keys = <K extends PropertyKey, T>(xs:T[], cb:(x:T)=>K):K=>cb(xs[0]);
const selected:"a"=keys([1],n=>"a");
`, [18048, 2339, 2322, 2532, 18048, 2322, 2322, 2322, 18048]);

  console.log('Standard API declarations, calls and diagnostics passed');
} finally {
  rmSync(cwd, { recursive: true, force: true });
}
