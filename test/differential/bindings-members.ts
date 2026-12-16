class Conflicts {
  value = 1;
  value = 2;
  static nameTag = 1;
  static nameTag: string;
  a() {}
  a() {}
  0.0 = 1;
  '0' = 2;
  0b11 = 1;
  3 = 2;
  constructor() {}
  constructor() {}
}
declare class Signatures {
  convert(raw: number): string;
  convert(raw: string): number;
  key: number;
  key: string;
}
const record = { a: 1, "a": 2, a: 3, 0x10: 1, 16: 2, "0.0": 1, 0: 2 };
