export const id = Symbol();
export const controls = {
  get count(): number { return 1; },
  set count(value: string) {},
  set [id](value: boolean) {},
  get [id](): number { return 3; },
  set input(value: string) {},
  change() { this.count = "42"; }
};
controls.count = "ok";
controls.count += "1";
controls[id] = false;
const current: number = controls.count;
const previous: number = controls[id];
const text: string = controls.input;
export const copy = { ...controls };
const absent: undefined = copy.input;
type Channel<T> = { set value(n: T | string); get value(): T };
declare const channel: Channel<number>;
channel.value = "42";
const n: number = channel.value;
export function channelFor<T>(item: T) {
  return { get current(): T { return item; }, set current(value: T | string) {} };
}
const box = channelFor(1);
box.current = "one";
