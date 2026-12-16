function identify<const T>(v: T): T { return v; }
const result = identify({ kind: "hello", steps: [1,2] });
const ok: "hello" = result.kind;
const fail: "bad" = result.kind;
result.kind = "world";
const tuple: readonly [1,2] = result.steps;
function collect<const T extends readonly unknown[]>(input: T): T { return input; }
const r: readonly ["alpha", 1] = collect(["alpha",1]);
const other: readonly ["beta", 1] = collect(["alpha",1]);
