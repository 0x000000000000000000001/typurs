const table = { item: {tag: "ok"} };
const res = (table as any).item;
const add = (a: number) => (a + 2 as number) * 3;
const obj = () => ({ value: 42 } as {value: number});
const obj2 = () => ((<{ mark: number }>({ mark: 9 })));
const self = { value: 4, get() { return this.value; } };
const call = (self.get as any)();
const text = (21 as number).toString();
const lines = () => { return (
  res.tag as string
); };
const adjacent = () => { return(res.tag as string); };
const check = () => (("item" as string)in table);
const broken = (m: any) => (m?.x as any).y;
let threw = false;
try { broken(null); } catch { threw = true; }
const callbacks = { cb() { return "ok"; } };
const nested = (callbacks.cb() as string);
export const result = [add(1), obj().value, obj2().mark, call, text, lines(), adjacent(), check(), threw, nested];
