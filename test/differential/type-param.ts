declare function scope<T>(p: T): typeof p;
const a: number = scope("ok");
declare function inner(x: {v:number}): { prop: typeof x.v };
const b: string = inner({v:1}).prop;
function derived<T>(p:T): typeof p { return p; }
const c: number = derived("no");
type Check = ReturnType<typeof derived>;
const v: Check = true;
const obj = {a:1};
type A = typeof obj;
function shadow() {
  const obj = {a:"x"};
  const q: A = obj;
}
