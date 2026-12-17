export {};
type NoInfer<T> = T[];
declare function member<T>(values: NoInfer<T>): T;
const first = member([42]);
const numberValue: number = first;
const badValue: string = first;
member(1);

function inner<NoInfer>(input: NoInfer) {
  const value: NoInfer = input;
  const bad: NoInfer<number> = input;
}
