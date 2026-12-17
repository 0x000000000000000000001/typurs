const empty = new Array<string>();
const size = new Array<number>(10);
const words = Array("one", "two");
const words2 = Array.of("one", "two");
const values = Array.of(1,2);
const mapped: string[] = Array.from(values, (v, i) => (v + i).toFixed());
const copy: number[] = Array.from(values);
const chars: string[] = Array.from("abc");
const length: number = Array.from({ 0: 42, length: 1 })[0];
function count(x: unknown) {
  return Array.isArray(x) ? x.length : 0;
}
const count1: number = count(values);
empty.push("ok");
size.fill(3);
const local = size.toLocaleString("en-US", { style: "currency" });
