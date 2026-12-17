type Shape = { kind: "disk"; size: "s" | "m"; label: string }
  | { kind: "square"; size: "m" | "l"; label: string };
declare function keep<S extends Shape>(value: { shape: S }): S;
const square = keep({ shape: { kind: "square", size: "l", label: "left", extra: 1 } });
const exact: "l" = square.size;
const extra: number = square.extra;
const wrongSize: "s" = square.size;
const widened: "left" = square.label;
const invalid = keep({ shape: { kind: "disk", size: "l", label: "right" } });
declare function remember<C extends { list: { id: string }[] }>(value: C): C;
const preserved = remember({ list: [{ id: "x", rank: 1 }] });
const rank: number = preserved.list[0]!.rank;
const badRank: string = preserved.list[0]!.rank;
