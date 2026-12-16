type Test<I, O extends I, C> = (this: C, item: I) => item is O;
declare function select<I, O extends I, C>(data: I[], pred: Test<I,O,C>, ctx: C): O[];
const data: (string|number)[] = [1,2,"three"];
const selected = select(data, function(x): x is number {
  const b: string = this.label;
  return typeof x === "number";
}, {label: "ok"});
const valid: number[] = selected;
const invalid: string[] = selected;
type Read = (this: { id: string }, value: number) => string;
const read: Read = function(n) { return this.id + n; };
const fail: Read = function(n) { const id:number = this.id; return n.toFixed(2); };
