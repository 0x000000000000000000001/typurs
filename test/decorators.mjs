import assert from 'node:assert/strict';
import { mkdtempSync, readFileSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join, resolve } from 'node:path';
import { fileURLToPath } from 'node:url';
import { check } from '../tools/reference.mjs';

const cli = resolve(process.env.TYPURS || fileURLToPath(new URL('../bin/typurs', import.meta.url)));
const reference = process.argv[2] && resolve(process.argv[2]);
const cwd = mkdtempSync(join(tmpdir(), 'typurs-decorators-'));
const flags = ['--ignoreConfig', '--pretty', 'false', '--strict', '--module', 'esnext', '--target', 'esnext'];
const run = (path, file, args = ['--noEmit']) => check({ path, args: [...flags, ...args] }, cwd, file).result;
const read = file => readFileSync(join(cwd, file), 'utf8');
const put = (file, text) => writeFileSync(join(cwd, file), text);
function verify(source, codes = []) {
  put('use.ts', source);
  const actual = run(cli, 'use.ts');
  if (reference) assert.deepEqual(actual, run(reference, 'use.ts'), source);
  assert.deepEqual(actual.diagnostics.map(d => Number(d.split(' TS')[1])).sort(), codes.toSorted(), source);
  assert.equal(actual.status, codes.length ? 2 : 0);
}

try {
  put('lib.ts', `export function dec<T extends abstract new (...args: any) => any>(
  value: T, context: ClassDecoratorContext<T>) { return value; }`);
  put('classes.ts', `import { dec } from "./lib.js";
@dec
export class Cat { name: string = 'foo'; }
export @dec abstract class Dog { id = 1; }`);
  const emit = dir => ['--outDir', dir, '--declaration', '--noEmitOnError'];
  assert.equal(run(cli, 'classes.ts', emit('out')).status, 0);
  const declarations = read('out/classes.d.ts');
  const js = read('out/classes.js');
  assert.match(js, /import \{ dec \}/);
  assert.match(js, /@dec\s+export class Cat/);
  assert.match(js, /export @dec\s+class Dog/);
  assert.doesNotMatch(js, /abstract|: string/);
  assert.doesNotMatch(declarations, /@dec|import/);
  assert.match(declarations, /export declare abstract class Dog/);
  if (reference) {
    assert.equal(run(reference, 'classes.ts', emit('ref')).status, 0);
    assert.equal(declarations.trim(), read('ref/classes.d.ts').trim());
    // Reprint ESNext syntax in TS7 so Node need not support decorators.
    for (const dir of ['ref', 'out']) {
      assert.equal(run(reference, dir + '/classes.js',
        ['--allowJs', '--noCheck', '--outDir', 'printed-' + dir]).status, 0);
    }
    assert.equal(read('printed-ref/classes.js'), read('printed-out/classes.js'));
  }
  verify(`import { Cat, Dog } from './out/classes.js';
const name: number = new Cat().name;
new Dog();`, [2322, 2511]);

  verify(`function label(name: string) { return function <T>(target: T) { return target; }; }
declare function overloaded(target: number): void;
declare function overloaded(target: Function): void;
interface Decoration { (x: Function): void; }
declare let typed: Decoration;
@label("test") @overloaded @typed
@((target, context) => {
  const x: 'class' = context.kind;
  const n: string | undefined = context.name;
  const count: number = target.k;
  context.addInitializer(function () { this.k += 1; });
})
export default class A { static k = 1; }
declare const obj: { decorator(c: Function): void }
@obj.decorator declare class B {}
const C = @typed class { n = 1; };`);
  verify(`@((target, context) => {
  const name: string = context.name;
  const count: number = target.k;
  context.kind = 'class';
  context.addInitializer(3);
})
class A { static k = true; }
declare function concrete<T extends new (...args: any) => any>(ctor: T): T;
@concrete abstract class B {}
declare function shape(target: { flag: boolean }): void;
@shape class C {}
@((x: number) => {}) class D {}
@((x: any, c: string) => {}) class E {}
const F = @missing class {};
declare function invalid(value: Function, context: ClassDecoratorContext<string>): void;`,
    [2322, 2322, 2540, 2345, 1238, 1238, 1238, 1238, 2304, 2344]);
  verify(`declare const n: number;
@n class B {}
function value() { return 1; }
@value class C {}
declare function extra(a: any, b: any, c: any): void;
@extra class D {}
declare function make(): void;
@make() class E {}
@(() => {}) class F {}
@(target => 1) class G {}`, [1238, 1329, 1238, 1238, 1238, 1270]);
  verify(`declare function d(x: any): void;
@d @d interface A {}
@d type B = string;
@d export const a = 1;
@d export function f() {}
@d enum D {}
@d namespace F {}
@d import lib = require("./lib.js");
@d export @d class G {}
export @d default class H {}`, [1206, 1206, 1206, 1206, 1206, 1206, 1206, 1202, 8038, 1206]);
  verify(`abstract @d class A {}
export abstract @d class B {}
export default abstract @d class C {}
@d
await 1;`, [1434, 1128, 1434, 1005, 1146]);

  put('use.ts', `declare function d(x: Function): void;
@d interface Opt {}
@d class C {}
@d export const value = 1;`);
  assert.equal(run(cli, 'use.ts', ['--noCheck', '--outDir', 'out']).status, 0);
  assert.equal(read('out/use.js').trim().replace(/\s+/g, ' '), '@d class C {} export const value = 1;');
  // Omitting --target also requires TypeScript's downlevel transform.
  assert.deepEqual(check({ path: cli, args: ['--ignoreConfig', '--noCheck'] }, cwd, 'use.ts').result.diagnostics,
    ['use.ts(3,1) TS90001']);

  verify(`declare const d: any;
function f() { @d export class J {} }
function g() { export @d class K {} }
namespace N { @d export default class L {} }
namespace O { export default @d class M {} }
namespace P { @d export class A {} }
namespace Q { export @d class B {} }
export @d interface Opt {}
export @d type Text = string;`, [1184, 1184, 1319, 1319, 1206, 1206]);
  const unchecked = () => {
    assert.equal(run(cli, 'use.ts', ['--noCheck', '--outDir', 'out']).status, 0);
    return read('out/use.js').trim().replace(/\s+/g, ' ');
  };
  const local = unchecked();
  assert.match(local, /function f\(\) \{ @d class J/);
  assert.match(local, /function g\(\) \{ @d class K/);
  assert.match(local, /N\.L = L;/);
  assert.match(local, /O\.M = M;/);
  assert.match(local, /P\.A = A;/);
  assert.match(local, /Q\.B = B;/);
  assert.equal(local.match(/\bexport\b/g)?.length, 1);
  assert.match(local, /export \{\};$/);
  verify(`declare const d: any;
@d?.e class A {}
@d?.() class B {}
@new d() class C {}
@d()() class D {}
@d().f class E {}
@d().f() class F {}
@(d().f()) class G {}
@d.f() class H {}
@(d).f() class I {}`, [1497, 1497, 1497, 1497, 1497, 1497, 1497]);
  const grouped = unchecked();
  assert.ok(grouped.includes('@(d?.e) class A'));
  assert.ok(grouped.includes('@(new d()) class C'));
  assert.ok(grouped.includes('@(d()()) class D'));
  assert.ok(grouped.includes('@(d().f()) class G'));
  assert.ok(grouped.includes('@d.f() class H'));
  verify('declare const d: any;\n@d abstract\nclass A {}', [1146]);

  verify(`declare const d: any;
class A {
  @d constructor() {}
  @d static {}
  @d [i: number]: string;
  @d declare model: string;
  @d read(a: string): void;
  @d read(a: unknown) {}
}
abstract class B {
  @d abstract run(): void;
  @d abstract value: number;
  @d abstract get id(): string;
}
declare class C {
  @d method(): void;
  @d field: number;
}`, [1206, 1206, 1206, 1206, 1249, 1249, 1206, 1206, 1249]);
  const recovered = unchecked();
  assert.match(recovered, /constructor\(\) \{\s*\}/);
  assert.match(recovered, /@d read\(a\)/);
  assert.equal(recovered.match(/@d/g)?.length, 1);
  verify(`declare const d: any;
class A {
  public @d field = 1;
  static @d method() {}
  readonly @d id = 2;
}`, [1436, 1436, 1436]);
  verify('declare const d: any; class C { @d }', [1146]);
  verify(`declare const d: any;
class A {
  @d?.x value = 1;
  @d()() method() {}
  @(d().f) get x() { return 1; }
}`, [1497, 1497]);
  const members = unchecked();
  assert.ok(members.includes('@(d?.x) value'));
  assert.ok(members.includes('@(d()()) method'));

  // Parameter decorators require legacy semantics. Without experimentalDecorators
  // they are rejected with TS1206, matching TypeScript. Standard decorators can be
  // checked at older targets when no JavaScript is requested.
  verify('declare const d: any;\nclass A { handler(@d x: number) {} }', [1206]);
  put('use.ts', 'declare const d: any;\nexport class A { @d handler() {} }');
  for (const args of [['--experimentalDecorators'], ['--noCheck', '--target', 'es2024']]) {
    assert.deepEqual(run(cli, 'use.ts', args).diagnostics, ['use.ts(2,18) TS90001']);
  }
  assert.equal(run(cli, 'use.ts', ['--noEmit', '--experimentalDecorators']).status, 0);
  assert.equal(run(cli, 'use.ts', ['--noEmit', '--target', 'es2024']).status, 0);
  assert.equal(run(cli, 'use.ts', ['--target', 'es2024', '--declaration', '--emitDeclarationOnly', '--outDir', 'types']).status, 0);
  assert.doesNotMatch(read('types/use.d.ts'), /@d/);
  put('use.ts', 'declare function d(x: Function): void;\n@d class A {}');
  for (const args of [['--experimentalDecorators'], ['--noCheck', '--target', 'es2024']]) {
    assert.deepEqual(run(cli, 'use.ts', args).diagnostics, ['use.ts(2,1) TS90001']);
  }
  assert.equal(run(cli, 'use.ts', ['--noEmit', '--experimentalDecorators']).status, 0);
  assert.equal(run(cli, 'use.ts', ['--noEmit', '--target', 'es2024']).status, 0);
  // Legacy class, method, property, and parameter decorator validation vs TS7.
  put('legacy.ts', `
declare function classDec(ctor: Function): void;
declare function classDecBad(x: number): void;
declare function classDecRet(ctor: Function): number;
declare function propDec(target: Object, key: string | symbol): void;
declare function propDecRet(target: Object, key: string): number;
declare function methDec(target: any, key: string, desc: PropertyDescriptor): void;
declare function methDec2(target: any, key: string): void;
declare function methDecBad(target: any, key: number, desc: PropertyDescriptor): void;
declare function paramDec(target: Function, key: string | undefined, index: number): void;
declare function paramDecMeth(target: Object, key: string | symbol | undefined, index: number): void;
declare function paramDecBad(target: any, key: any, index: string): void;

@classDec
class Ok {
  @propDec
  x: number = 1;
  constructor(@paramDec readonly a: number) {}
  @methDec
  @methDec2
  m(@paramDecMeth p: string) {}
}

@classDecBad
@classDecRet
class Bad {
  @propDecRet
  y: number = 1;
  constructor(@paramDecBad a: number) {}
  @methDecBad
  m() {}
}
`);
  const legacyArgs = ['--noEmit', '--strict', '--experimentalDecorators'];
  const legacyTypurs = run(cli, 'legacy.ts', legacyArgs);
  if (reference) assert.deepEqual(legacyTypurs, run(reference, 'legacy.ts', legacyArgs));
  assert.deepEqual(legacyTypurs.diagnostics.map(d => Number(d.split(' TS')[1])).sort((a, b) => a - b), [1238, 1239, 1241, 1270, 1271]);
  put('base.json', JSON.stringify({ compilerOptions: { experimentalDecorators: true, target: 'ES2023' } }));
  put('tsconfig.json', JSON.stringify({ extends: './base.json', files: ['use.ts'] }));
  const project = args => check({ path: cli, args: [...args, '-p'] }, cwd, '.').result;
  assert.equal(project(['--noEmit']).status, 0);
  assert.deepEqual(project([]).diagnostics, ['use.ts(2,1) TS90001']);
  assert.deepEqual(project(['--experimentalDecorators', 'false']).diagnostics, ['use.ts(2,1) TS90001']);
  assert.equal(project(['--experimentalDecorators', 'false', '--target', 'esnext']).status, 0);
  console.log('ESNext class decorator checks passed.');
} finally {
  rmSync(cwd, { recursive: true, force: true });
}
