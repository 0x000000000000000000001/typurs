class Box {
  #value = 1;
  static get #key() { return "private"; }
  get #size() { return 1; }
  #method() {}
  read(other: Box) {
    const { ...rest } = other;
    rest.#value;
    ({ ...other }).#value;
    this.#size = 2;
    this.#method = () => {};
    class Nested {
      #value = 2;
      read() { return other.#value; }
    }
  }
}
class Child extends Box {
  readBase() { return this.#value; }
}
new Box().#value;
Box.#key;
Child.#key;
interface Illegal { #value: number; }
type AlsoIllegal = { readonly #name: string };
declare const outside: any;
outside.#x;
