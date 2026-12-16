class Codec<T> {
  value: T;
  constructor(v: T) { this.value = v; }
  static make<A>(ctor: typeof Codec, cb: () => A): Codec<A> { return new Codec(cb()); }
  static wrap<B>(ctor: typeof Codec, value: B): Codec<B> { return new Codec(value); }
}
const a: Codec<number> = Codec.make(Codec, () => 1);
const b: Codec<number> = Codec.wrap(Codec, "bad");
const yes: string = Codec.wrap(Codec, "hello").value;
