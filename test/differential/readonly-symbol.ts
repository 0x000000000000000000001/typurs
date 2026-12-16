declare const id: unique symbol;
declare const id2: unique symbol;
interface Obj { readonly [id]: string; [id2]: number; }
declare let obj: Obj;
obj[id]="a";
obj[id2]=true;
type Tail<T extends unknown[]> = T extends [infer Head, ...infer R] ? R : never;
let ok: Tail<[1,2,3]> = [2,3];
let bad: Tail<[1,2,3]> = [1,3];
