export const record = {
  status: "ready",
  nested: { threshold: -2 },
  pair: [7, "blue"],
  flag: true
} as const;
const mode: "ready" = record.status;
const score: -2 = record.nested.threshold;
const flag: true = record.flag;
const [first, second] = record.pair;
const count: 2 = record.pair.length;
const number: 7 = first;
const color: "blue" = second;
function describe(n: number, tag: string) { return tag + n; }
export const label = describe(...record.pair);
const values: readonly (string | number)[] = record.pair;
const tuple: readonly [number, string] = record.pair;
const copied = { ...record };
copied.status = "ready";
const mutable = { x: 1 };
const wrap = { mutable } as const;
wrap.mutable.x = 2;
const direct: number[] = [1, 2] as const;
const asserted = <const>{ code: 201 };
const code: 201 = asserted.code;
const getCode = () => 202 as const;
const result: 202 = getCode();
export const all = [0, ...record.pair, true] as const;
const last: true = all[3];
