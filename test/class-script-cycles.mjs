import assert from 'node:assert/strict';
import { spawnSync } from 'node:child_process';
import { mkdtempSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { basename, join, resolve } from 'node:path';
import { fileURLToPath } from 'node:url';

const cli = resolve(process.env.TYPURS || fileURLToPath(new URL('../bin/typurs', import.meta.url)));
const reference = process.argv[2] && resolve(process.argv[2]);
const options = ['--ignoreConfig', '--pretty', 'false', '--strict', '--module', 'esnext',
  '--moduleResolution', 'bundler', '--target', 'esnext', '--moduleDetection', 'legacy', '--noEmit'];

function check(files, expected, flags = []) {
  const cwd = mkdtempSync(join(tmpdir(), 'typurs-class-cycles-'));
  try {
    for (const [file, text] of Object.entries(files)) writeFileSync(join(cwd, file), text);
    const roots = Object.keys(files);
    for (const order of [roots, [...roots].reverse()]) {
      for (const bin of [reference, cli].filter(Boolean)) {
        const p = spawnSync(bin, [...options, ...flags, ...order], { cwd, encoding: 'utf8', timeout: 10000 });
        assert.ifError(p.error);
        assert.equal(p.signal, null);
        const output = p.stdout + p.stderr;
        const diagnostics = [...output.matchAll(/^(.+?)\((\d+),(\d+)\): error TS(\d+):/gm)]
          .map(([, file, line, col, code]) => [basename(file), Number(line), Number(col), Number(code)]);
        assert.deepEqual(diagnostics.sort(), expected.slice().sort(), bin + '\n' + output);
        assert.equal(p.status, expected.length ? 2 : 0, output);
      }
    }
  } finally {
    rmSync(cwd, { recursive: true, force: true });
  }
}

const loop = {
  'a.ts': 'class A extends B {foo:string;}',
  'b.ts': 'class B extends A {bar:string;}',
  'tail.ts': 'class Tail extends A {}',
};
check(loop, [['a.ts', 1, 7, 2506], ['a.ts', 1, 20, 2564], ['b.ts', 1, 7, 2506], ['b.ts', 1, 20, 2564]]);
check(loop, [], ['--noCheck']);
check({
  'a.ts': 'class A extends B {}\nclass B extends C {}',
  'b.ts': 'class C extends A { constructor(){ super(); } }',
}, [['a.ts', 1, 7, 2506], ['a.ts', 1, 17, 2449], ['a.ts', 2, 7, 2506], ['b.ts', 1, 7, 2506]]);
check({
  'red.ts': 'class Red<T> extends Blue<T> {}',
  'green.ts': '\n  class Green<T> extends Red<T> {}',
  'blue.ts': 'class Blue<T> extends Green<T> {}',
}, [['red.ts', 1, 7, 2506], ['green.ts', 2, 9, 2506], ['blue.ts', 1, 7, 2506]]);
check({
  'parent.ts': 'class Parent { value = 1; }',
  'child.ts': 'class Child extends Parent { value!: number; }',
}, [['child.ts', 1, 30, 2612]]);
check({
  'parent.ts': 'class Parent { value = 1; }',
  'child.ts': 'class Child extends Parent { read(): number { return this.value; } }',
  'module.ts': 'export class Parent extends Child {}',
}, []);
console.log('Script class cycles passed');
