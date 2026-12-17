function choose(x: boolean) { if (x) return "a"; return "b"; }
function maybe(x: boolean) { if (x) return "ok"; }
function repeated(x: boolean) { if (x) return 1; return 1; }
function compare(n: number) { if (n < 0) return -1; if (n) return 1; return 0; }
function mixed(x: boolean) { if (x) return 1; return "two"; }
function combine(x: boolean, n: number) { if (x) return 1; return n; }
function directions(x: boolean) { if (x) return 1; return -1 as const; }
const a: "a" | "b" = choose(true);
const b: "ok" | undefined = maybe(false);
const c: 1 = repeated(true);
const d: -1 | 0 | 1 = compare(42);
const e: 1 | "two" = mixed(true);
const f: 1 = combine(false, 42);
const g: 1 | -1 = directions(true);
