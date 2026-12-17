import assert from 'node:assert/strict';
import { mkdtempSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join, resolve } from 'node:path';
import { fileURLToPath } from 'node:url';
import { check } from '../tools/reference.mjs';

const cli = resolve(process.env.TYPURS || fileURLToPath(new URL('../bin/typurs', import.meta.url)));
const reference = process.argv[2] && resolve(process.argv[2]);
const cwd = mkdtempSync(join(tmpdir(), 'typurs-reverse-mapped-'));
const put = (name, text) => writeFileSync(join(cwd, name), text);
function verify(text, codes = []) {
  put('use.ts', text);
  const args = ['--ignoreConfig', '--pretty', 'false', '--strict', '--module', 'esnext', '--target', 'esnext',
    '--skipLibCheck', '--moduleDetection', 'legacy', '--noEmit'];
  const run = path => check({ path, args }, cwd, 'use.ts').result;
  const actual = run(cli);
  if (reference) assert.deepEqual(actual, run(reference));
  assert.deepEqual(actual.diagnostics.map(d => Number(d.split(' TS')[1])).sort(), codes.toSorted(), JSON.stringify(actual));
  assert.equal(actual.status, codes.length ? 2 : 0);
}
try {
  const values = `type Parcel<T> = { [K in keyof T]: { item: T[K] } };
declare function read<T extends { 0: unknown }>(xs: Parcel<T>): T;
declare function decode<T extends readonly unknown[]>(...xs: Parcel<T>): T;
declare function fixed<const T extends readonly unknown[]>(...xs: { [K in keyof T]: T[K] }): T;
declare function filterKeys<C, P>(source:C, fields:{[K in keyof P]: K extends keyof C ? P[K] : never}): P;
const mixed = read([{item:"abc"}, {item:4}]);
const correct: [string,number] = mixed;
const args = decode({item:1},{item:"done"});
const pair: [number,string] = args;
const empty: [] = decode();
const frozen = fixed({mode:"safe"},7);
const exact: readonly [{readonly mode:"safe"},7] = frozen;
const converted = filterKeys({port: 80}, {port:"open"});
const word: string = converted.port;
declare const many: Array<{item: number}>;
declare function unfold<T extends unknown[]>(input: Parcel<T>): T;
const numbers: number[] = unfold(many);
declare const named: [left:{item:string},right:{item:number}];
const namedValues: [string,number] = unfold(named);
const first: { 0: string, extra?: boolean } = mixed;
declare const maybeMore: [name:{item:string},count?:{item:number}];
declare const rows: [title:{item:string},...scores:{item:number}[]];
const optionalEntry: [string,number?] = unfold(maybeMore);
const allEntries: [string,...number[]] = unfold(rows);
`;
  verify(values);
  verify(values + `const wrong: [number,string] = mixed;
const incorrect: boolean = args[1];
const bad: number = converted.port;
filterKeys({port:80}, {port:"open", extra:true});
decode({typo:"abc"});
fixed<[string, number]>("one", false);
fixed<[string, number]>("one");
const incompatible: {1?:string} = mixed;
const mutable: [unknown,number] = frozen;
`, [2322, 2322, 2322, 2322, 2353, 2345, 2554, 2322, 4104]);

  verify(values + `const wrongRest: string = unfold(rows)[1];
const requiredCount: number = unfold(maybeMore)[1];
`, [2322, 2322]);

  const listeners = `type Listeners<T> = { [K in keyof T]: (arg:T[K]) => void };
const listen: Listeners<[string,...number[]]> = [
  text => text.toUpperCase(),
  count => count.toFixed(),
  more => more.toFixed()
];
`;
  verify(listeners);
  verify(listeners.replace('more.toFixed()', 'more.toUpperCase()'), [2339]);

  const channels = `type Inputs<T> = { [P in keyof T]: { input:T[P], start:(x:T[P])=>void } };
type Outputs<U> = { [P in keyof U]: { output:U[P], stop:(x:U[P])=>void } };
declare function batch<T extends {0:unknown}, U extends {0:unknown}>(items: Inputs<T> & Outputs<U>): [T,U];
const channels = batch([
  {input:1, start:v=>v.toFixed(), output:"OK", stop:v=>v.toUpperCase()},
  {input:"A", start:v=>v.toUpperCase(), output:2, stop:v=>v.toFixed()}
]);
const shape: [[number,string],[string,number]] = channels;
`;
  verify(channels);
  verify(channels.replaceAll('v.toFixed()', 'v.toUpperCase()'), [2339, 2339]);
  console.log('Reverse mapped inference retains tuple positions and contextual callback types.');
} finally {
  rmSync(cwd, { force: true, recursive: true });
}
