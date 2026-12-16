declare class Translator {
  static produce<A>(ctor: typeof Translator, cb: () => A): A;
  static read(ctor: typeof Translator, input: string): number;
  static read(ctor: typeof Translator, input: number): string;
}
const a: number = Translator.produce(Translator, () => 1);
const b: string = Translator.produce(Translator, () => 2);
const fn = Translator.produce;
const fail: boolean = fn(Translator, () => "x");
