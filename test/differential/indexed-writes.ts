function fill<T extends Record<string, number>>(item: T, key: string, value: number) {
  item[key] = value;
  const n: number = item[key];
  item["field"] = value;
  item.field = value;
  item[key]++;
}
function list<T extends number[]>(item: T, i: number) {
  item[i] = 4;
  item[1] = 4;
}
function blend<T extends number[] & { [key: string]: number }>(item: T, key: string | number) {
  item[key] = 5;
  item[1] = 3;
}
function fixed<T extends { n: number; [k: string]: number }>(item: T) {
  item["n"] = 2;
  item["x"] = 2;
  item.n = 3;
}
function set<T, K extends keyof T>(item: T, key: K, value: T[K]) {
  item[key] = value;
}
type Bag = Record<string, number>;
function write<T extends Bag, K extends keyof T>(
  item: T,
  key: K,
  value: T[K],
  fixed: "n" | "m",
  text: string,
  key2: keyof T,
) {
  item[key] = value;
  item[key2] = value;
  item[fixed] = 1;
  item["x"] = "str";
  item.x = "str";
  item[text] = "str";
}
function call<T extends { [k: number]: number }>(list: T, i: number) {
  list[0] = 1;
  list[i] = 1;
}
function set1<T extends { x: number; y: number; [k: string]: number }>(x: T, key: "x" | "y") {
  x[key] = 3;
}
function generic<T extends { [p: string]: number }, K extends string>(x: T, k: K) {
  x[k] = 2;
}
function write1<T extends { [key: string]: number }>(x: T, k: string, i: number) {
  x[k] = 1;
  x[i] = 1;
  x[0] = 1;
  x["a"] = 1;
  x.a = 1;
}
function write2<T extends { [key: number]: number; [key: string]: number }>(x: T, k: string, i: number) {
  x[k] = 1;
  x[i] = 1;
  x[0] = 1;
  x["a"] = 1;
  x.a = 1;
}
function write3<T extends Record<number, number>>(x: T, i: number) {
  x[i] = 1;
  x[0] = 1;
}
