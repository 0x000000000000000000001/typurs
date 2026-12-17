import assert from 'node:assert/strict';
import { spawnSync } from 'node:child_process';
import { mkdtempSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join, resolve } from 'node:path';
import { fileURLToPath } from 'node:url';

const cli = resolve(process.env.TYPURS || fileURLToPath(new URL('../bin/typurs', import.meta.url)));
const reference = process.argv[2] && resolve(process.argv[2]);
const cwd = mkdtempSync(join(tmpdir(), 'typurs-import-conflicts-'));
const put = (file, source) => writeFileSync(join(cwd, file), source);
function check(source, codes) {
  put('use.ts', source);
  function run(bin) {
    const p = spawnSync(bin, ['--ignoreConfig', '--pretty', 'false', '--strict',
      '--module', 'esnext', '--target', 'esnext', '--noEmit', 'use.ts'], { cwd, encoding:'utf8', timeout:15000 });
    assert.ifError(p.error);
    assert.equal(p.signal, null);
    const output = p.stdout + p.stderr;
    const diagnostics = [...output.matchAll(/^.+?\((\d+),(\d+)\): error TS(\d+):/gm)];
    assert.deepEqual(diagnostics.map(m => Number(m[3])), codes, source + '\n' + output);
    assert.equal(p.status === 0, codes.length === 0, output);
    return diagnostics.map(m => m.slice(1));
  }
  const actual = run(cli);
  if (reference) assert.deepEqual(actual, run(reference), source);
}
try {
  put('store.ts', `export interface Slot { id: string }
export function open() {}
export class Store {}
export default Store;
export enum Mode { Read, Write }
export namespace State { export type Key = string }`);
  // Imports with disjoint meanings keep both sides of the binding.
  check(`import { Slot, open } from "./store";
const Slot = 1;
interface open { label: string }
open();
const record: Slot = { id: "ok" };
const state: open = { label: "ok" };
const id: number = Slot;`, []);
  check(`import * as db from "./store"; interface db {}; db.open();`, []);
  check(`import { Slot as Token } from "./store"; type Token = string;`, [2440]);
  check(`import { open as reset } from "./store"; export function reset() {}`, [2440]);
  check(`import { type Store } from "./store"; const Store = true;`, [2440]);
  check(`import type Manager from "./store"; class Manager {}`, [2440]);
  check(`import { State } from "./store"; namespace State { export type Index = number }`, [2440]);
  check(`import { Slot as Local } from "./store"; export const Local = 1;`, [2395, 2395]);
  check(`import { open as act } from "./store";
namespace act { export const name = "run" }
act();
act.name;`, [2440, 2349]);
  check(`import { Mode } from "./store";
import ReadMode = Mode.Read;
export interface ReadMode { bytes: number }`, [2440, 2395, 2395]);
  check(`import { open as act } from "./store"; import { Store as act } from "./store";`, [2300, 2300]);
  check(`import { missing as act } from "./store"; const act = 1;`, [2614]);
} finally {
  rmSync(cwd, { recursive:true, force:true });
}
