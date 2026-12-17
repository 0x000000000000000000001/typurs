import assert from 'node:assert/strict';
import { spawnSync } from 'node:child_process';
import { mkdtempSync, readFileSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join, resolve } from 'node:path';
import { fileURLToPath, pathToFileURL } from 'node:url';

const cli = resolve(process.env.TYPURS || fileURLToPath(new URL('../bin/typurs', import.meta.url)));
const reference = process.argv[2] && resolve(process.argv[2]);
const cwd = mkdtempSync(join(tmpdir(), 'typurs-type-functions-'));
const put = (name, source) => writeFileSync(join(cwd, name), source);

function run(bin, args, expected = 0) {
  const options = ['--strict', '--ignoreConfig', '--target', 'es2022', '--module', 'esnext', '--pretty', 'false'];
  const proc = spawnSync(bin, [...options, ...args], { cwd, encoding: 'utf8', timeout: 10000 });
  assert.ifError(proc.error);
  const text = proc.stdout + proc.stderr;
  assert.equal(proc.status, expected, text);
  if (bin === cli) assert.doesNotMatch(text, /#(?:\/|[A-Za-z]:[\\/])[^\n]*#/, 'internal module name in diagnostics');
  const diagnostics = [...text.matchAll(/([\w.-]+)\((\d+),(\d+)\): error TS(\d+):/g)];
  assert.equal(diagnostics.length, (text.match(/error TS/g) || []).length, text);
  return diagnostics.map(m => [m[1], ...m.slice(2).map(Number)]);
}

try {
  put('core.mts', `interface Entry { click: number; drag: string; }
export type Signals<T = Entry> = { readonly [K in keyof T as K extends string ? \`on\${Capitalize<K>}\` : never]-?: T[K] };
export type Name<T> = T extends \`\${infer Key}:\${string}\` ? Key : never;
export type Last<T> = T extends [...infer First, infer End] ? End : never;
export type Pair = [label: string, value: number, active?: boolean];
export declare const token: unique symbol;
export interface Row { readonly [token]: string; text: string; }
export const signal: Signals = {onClick: 12, onDrag: "move"};
export function join(pair: Pair): string { return pair[0] + ":" + pair[1]; }
`);
  put('consumer.mts', `import {Name, Last, signal, Signals, Pair, join, token, Row} from "./out/core.mjs";
const prefix: Name<"cat:a" | "dog:b"> = "cat";
const end: Last<[1,2,"done"]> = "done";
const click: number = signal.onClick;
const green: Signals<{red?: string}> = {onRed: "red"};
const pair: Pair = ["g", 2];
const text: string = join(pair);
declare const row: Row;
const id: string = row[token];
`);
  put('negative.mts', `import {Name, Last, signal, Signals, Pair, join, token, Row} from "./out/core.mjs";
const prefix: Name<"cat:a" | "dog:b"> = "bat";
const end: Last<[1,2,"done"]> = "other";
const click: string = signal.onClick;
const green: Signals<{red?: string}> = {};
const pair: Pair = ["g", "2"];
signal.onDrag = "down";
declare const row: Row;
row[token] = "oops";
const id: boolean = row[token];
`);
  const compilers = [cli, reference].filter(Boolean);
  for (const producer of compilers) {
    // Always use a new directory so stale declarations cannot mask missing output.
    rmSync(join(cwd, 'out'), { recursive: true, force: true });
    run(producer, ['--declaration', '--outDir', 'out', 'core.mts']);
    const declarations = readFileSync(join(cwd, 'out/core.d.mts'), 'utf8');
    assert.match(declarations, /interface Entry/);
    assert.match(declarations, /readonly \[token\]/);
    const url = pathToFileURL(join(cwd, 'out/core.mjs'));
    url.searchParams.set('producer', producer);
    const mod = await import(url);
    assert.equal(mod.join(['work', 7]), 'work:7');
    assert.equal(mod.signal.onClick, 12);
    for (const consumer of compilers) {
      run(consumer, ['--noEmit', 'consumer.mts']);
      assert.deepEqual(run(consumer, ['--noEmit', 'negative.mts'], 2), [
        [2, 7, 2322], [3, 7, 2322], [4, 7, 2322], [5, 7, 2741], [6, 26, 2322],
        [7, 8, 2540], [9, 5, 2540], [10, 7, 2322],
      ].map(d => ['negative.mts', ...d]), producer + ' -> ' + consumer);
    }
  }
  // Check method and property syntax against both declaration writers.
  // Importing the JS also checks erasure of the ambient declaration list.
  put('protocol.mts', `declare const unused: number, message: string, ready: boolean;
export const tag = Symbol("tag");
export const tagged = { [tag]: "alpha" } as const;
export const searcher = { [Symbol.search](text: string) { return text.indexOf("a"); } };
export const position = "cat".search(searcher);
`);
  put('keys.mts', `import { tag, tagged, searcher } from "./out/protocol.mjs";
const name: "alpha" = tagged[tag];
const offset: number = "tape".search(searcher);
const direct: number = searcher[Symbol.search]("beta");
`);
  put('bad-keys.mts', `import { tag, tagged, searcher } from "./out/protocol.mjs";
const name: number = tagged[tag];
const offset: boolean = "tape".search(searcher);
`);
  for (const producer of compilers) {
    rmSync(join(cwd, 'out'), { recursive: true, force: true });
    run(producer, ['--declaration', '--outDir', 'out', 'protocol.mts']);
    const url = pathToFileURL(join(cwd, 'out/protocol.mjs'));
    url.searchParams.set('producer', producer);
    const mod = await import(url);
    assert.equal(mod.tagged[mod.tag], 'alpha');
    assert.equal(mod.position, 1);
    for (const consumer of compilers) {
      run(consumer, ['--noEmit', 'keys.mts']);
      assert.deepEqual(run(consumer, ['--noEmit', 'bad-keys.mts'], 2), [
        ['bad-keys.mts', 2, 7, 2322], ['bad-keys.mts', 3, 7, 2322],
      ]);
    }
  }
  // Tags receive a stable template object at each source site. Raw
  // chunks retain escapes while the ordinary entries are cooked by JS.
  put('records.mts', readFileSync(new URL('./fixtures/template-objects.mts', import.meta.url), 'utf8'));
  put('tag-consumer.mts', [
    'import { capture, cooked, built } from "./records/records.mjs";',
    'const n: number = cooked + built;',
    'const ok: string = capture`got ${"text"}`;',
    'capture`bad ${123}`;',
  ].join('\n'));
  for (const producer of compilers) {
    rmSync(join(cwd, 'records'), { recursive: true, force: true });
    run(producer, ['--declaration', '--sourceMap', '--outDir', 'records', 'records.mts']);
    const url = pathToFileURL(join(cwd, 'records/records.mjs'));
    url.searchParams.set('producer', producer);
    const { first, second, escaped, cooked, built } = await import(url);
    assert.deepEqual([first, second, escaped, cooked, built], [
      'row\\n:row\n:20:false', 'row\\n:row\n:22:true', 'a\\n3b', 42, 42,
    ]);
    for (const consumer of compilers) {
      assert.deepEqual(run(consumer, ['--noEmit', 'tag-consumer.mts'], 2), [['tag-consumer.mts', 4, 15, 2345]]);
    }
  }
  // Nested generic objects can share the same child shape many times.
  // Change the order and separate equal siblings with a scalar property.
  // A distinct final sibling must still be checked in both directions.
  const levels = Array.from({ length: 20 }, (_, i) =>
    `interface Branch${i + 1}<T> { left: Branch${i}<T>; size: number; right: Branch${i}<T> }`);
  put('tree.mts', [
    'interface Branch0<T> { value: T }',
    ...levels,
    'declare const tree: Branch20<"leaf">;',
    'const ordinary: Branch20<string> = tree;',
    'const reverse: { right: Branch19<string>; left: Branch19<string> } = tree;',
    'const bad: { left: Branch19<string>; right: Branch19<number> } = tree;',
    'declare const mixed: { left: Branch19<"ok">; size: number; right: Branch19<0> };',
    'const invalid: Branch20<string> = mixed;',
  ].join('\n'));
  for (const compiler of compilers) {
    assert.deepEqual(run(compiler, ['--noEmit', 'tree.mts'], 2), [
      ['tree.mts', 25, 7, 2322], ['tree.mts', 27, 7, 2322],
    ]);
  }
  // Check the public example using only emitted declarations and JS.
  const example = name => readFileSync(new URL('../examples/events/' + name, import.meta.url), 'utf8');
  for (const file of ['main.mts', 'handlers.mts']) put(file, example(file));
  for (const producer of compilers) {
    rmSync(join(cwd, 'parcels'), { recursive: true, force: true });
    run(producer, ['-d', '--outDir', 'parcels', 'main.mts']);
    const url = pathToFileURL(join(cwd, 'parcels/main.mjs'));
    url.searchParams.set('producer', producer);
    const { timeline } = await import(url);
    assert.deepEqual(timeline, ['PKG-42 → Lyon', 'PKG-42 signed by Camille']);
    put('parcels/wrong.mts', example('wrong.mts'));
    for (const consumer of compilers) {
      assert.deepEqual(run(consumer, ['--noEmit', 'parcels/wrong.mts'], 2), [
        ['wrong.mts', 3, 7, 2322], ['wrong.mts', 4, 39, 2353], ['wrong.mts', 5, 10, 2339],
      ]);
    }
  }
  console.log('Conditional, mapped, tuple, template and symbol types passed declaration and runtime checks');
} finally {
  rmSync(cwd, { force: true, recursive: true });
}
