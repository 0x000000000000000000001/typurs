interface Array<T> {
  length: number;
  [n: number]: T;
  pop(): T | undefined;
  shift(): T | undefined;
  slice(start?: number, end?: number): T[];
  join(separator?: string): string;
  includes(value: T): boolean;
  indexOf(value: T): number;
  findIndex(test: (value: T) => unknown): number;
  some(test: (value: T) => unknown): boolean;
  every(test: (value: T) => unknown): boolean;
}
interface Boolean {}
interface CallableFunction {}
interface Function {}
interface IArguments {}
interface NewableFunction {}
interface Number {}
interface Object {}
interface RegExp { test(s: string): boolean; }
interface RegExpMatchArray extends Array<string> { index?: number; input?: string; }
interface String {
  length: number;
  [n: number]: string;
  split(separator: string, limit?: number): string[];
  match(re: RegExp): RegExpMatchArray | null;
  replace(re: RegExp, replacement: string): string;
  trim(): string;
  includes(search: string): boolean;
}
declare function parseInt(input: string, radix?: number): number;
declare function isNaN(n: number): boolean;
declare function String(value?: unknown): string;
declare const Error: { new(message?: string): Error };
declare const TypeError: { new(message?: string): Error };
interface Error { name: string; message: string; }
declare const Object: { keys(value: object): string[] };
declare const Math: { max(...values: number[]): number; imul(a: number, b: number): number };
declare const Number: { isInteger(n: unknown): boolean; MAX_SAFE_INTEGER: number; isSafeInteger(n: unknown): boolean };
interface Uint8Array { buffer: ArrayBuffer; byteOffset: number; byteLength: number; length: number; [n: number]: number; }
declare const Uint8Array: { new(length: number): Uint8Array };
interface ArrayBuffer { byteLength: number; }
interface DataView {
  getFloat32(offset: number, littleEndian?: boolean): number;
  getFloat64(offset: number, littleEndian?: boolean): number;
  setFloat32(offset: number, value: number, littleEndian?: boolean): void;
  setFloat64(offset: number, value: number, littleEndian?: boolean): void;
}
declare const DataView: { new(buffer: ArrayBuffer, offset?: number, length?: number): DataView };
