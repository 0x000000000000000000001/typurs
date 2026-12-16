declare const rest: string[];
declare const nums: number[];
declare const args: readonly [number, string];
declare const pair: [boolean, string];
declare const leads: readonly [number, ...string[]];
const a: [number, ...string[]] = [1, ...rest];
const b: [number, ...string[], boolean] = [1, ...rest, true];
const c: [number, ...string[]] = [1, ...rest, "hi"];
const d: [number, ...string[]] = [...args, ...rest];
const e: [number, ...string[]] = [...leads];
const f: [number, string, string] = [...args, "x"];
const g: [number, ...string[]] = [1, ...nums];
const h: [number, ...string[]] = [1, ...rest, 2];
const i: [number, ...string[]] = [...nums, "bad"];
const j: [number, ...string[]] = [...pair];
const k: [number, ...string[], boolean] = [1, ...rest, "wrong"];
const l: [number, ...string[], boolean] = [1, ...rest];
const m: [number, string] = [1, ...rest];
const n: [string, ...string[]] = [...rest];
type Call = {done: false, value: string} | {done: true, reason: number};
const choose = (x: boolean): Call => x ? {done: true, reason: 3} : { done: false, value: "hi" };
const wrong = (x: boolean): Call => x ? {done: true, reason: "bad"} : { done: false, value: "hi" };
function append<M extends object>(record: M): M { return { ...record, ok: 1 }; }
function extra<M extends object>(record: M) { return { ...record, ok: 1 }; }
const more = extra({item:"hi"}); const tag: string = more.item; const size: boolean = more.ok;
