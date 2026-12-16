type A = { tag: "ready"; count: number };
type B = { tag: "stale"; old: string };
type C = { ok: boolean };
const a: A | B = { tag: "ready", old: "wrong" };
const b: A | B = { tag: "stale", count: 100 };
const c: A | C = { tag: "bad", count: 3 };
const d: A | B = { tag: "stale", old: "yes" };
