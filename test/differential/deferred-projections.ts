type Restrict<T, K> = T extends K ? T : never;
type Excluding<T, K> = T extends K ? never : T;
type Bit = 0 | 1;
type Couple<A extends Bit, B extends Bit> = [A, B];
type Flip<A extends Bit> = Couple<A extends 1 ? 0 : 1, A>;
type Flag<T extends boolean> = { flag: T };
type IsNum<T> = Flag<T extends number ? true : false>;
function id<T>(left: Restrict<T, T>, right: Excluding<T, never>): T {
  const value: T = left;
  const other: Extract<T, T> = right;
  const copy: Exclude<T, never> = value;
  return other;
}
type Box<A> = { left: A, right: A };
function narrow<K extends keyof Box<unknown>, A extends B, B>(value: Box<A>[K]) {
  const whole: Box<B>[K] = value;
  return whole;
}
