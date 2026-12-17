type Shape = { [name: string]: { marker: boolean; data: { value: unknown } } };
type Selected<T extends Shape> = {
  [K in keyof T as T[K] extends { marker: true } ? K : never]: T[K]["data"]["value"]
};
type Remap<T extends Shape> = {
  -readonly [K in keyof T as T[K]["marker"] extends false ? K : never]?: T[K]["data"]
};
type Sample = {
  readonly name: { marker: true; data: { value: string } };
  count: { marker: false; data: { value: number } };
};
const a: Selected<Sample> = { name: "item" };
const b: Remap<Sample> = { count: { value: 42 } };
b.count = { value: 0 };
const n: number = b.count.value;
const text: string = a.name;
type Extracted<T> = {
  [K in keyof T as T[K] extends { field: infer V } ? V extends string ? K : never : never]: T[K]
};
type Renamed = Extracted<{ n: {field: 1}; text: {field: "hi"} }>;
const row: Renamed = { text: { field: "hi" } };
