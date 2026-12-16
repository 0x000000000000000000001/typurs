interface Points { known: number; [name: string]: number }
declare const points: Points;
declare const name: string;
declare const names: string[];
declare const mixed: "known" | "other";
const a: number = points[name];
const b: number = points.undeclared;
const c: number = points.known;
const d: number = points["known"];
const e: number = points[mixed];
const f: string = names[0];
const g: number = names.length;
const h: string = name[0];
const i: string = names["1"];
points[name] = undefined;
names[2] = undefined;
const j: Points[string] = undefined;
const k: string = names[2]!;
function read<T extends object, K extends keyof T>(obj:T,key:K):T[K] { return obj[key] }
const l: number = read(points, "unwritten");
