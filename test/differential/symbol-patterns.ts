declare const matcher: { [Symbol.match](s: string): null; };
const value = 'a'.match(matcher);
const n: number = value![0];
const pos: number = value!.index;
declare const find: { [Symbol.search](s: string): number; };
const found: string = 'abc'.search(find);
const bad = 'abc'.match(1);
declare const invalidFind: { [Symbol.search](s: string): string; }; const alsoBad = "abc".search(invalidFind);
