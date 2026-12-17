type Selected<T> = {
  [P in keyof T as T[P] extends { enabled: true } ? P : never]: T[P]
};
type Field = { readonly fixed: { enabled: true; x: number }; hidden: { enabled: false } };
declare const obj: Selected<Field>;
obj.fixed = { enabled: true, x: 8 };
const broken: string = obj.fixed.x;
const missing = obj.hidden;
type PickValue<T extends { [key: string]: { value: string } }> = {
  [P in keyof T]: T[P]["value"]
};
const wrong: PickValue<{ name: {value: "test"} }> = { name: "other" };
