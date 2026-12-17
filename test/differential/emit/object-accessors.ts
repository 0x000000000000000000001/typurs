let calls = 0;
function key<T extends string>(value: T): T {
  calls++;
  return value;
}
const slot = Symbol();
const object = {
  current: 1,
  get [slot](): number { return this.current; },
  set [slot](next: number) { this.current = next; },
  [key("identity")]<T>(value: T): T { return value; },
  [1 + 1]: 4,
  get doubled() { return this.current * 2; }
};
object[slot] = object.identity(3);
export const values = [calls, object[slot], object.doubled, object[2]];
