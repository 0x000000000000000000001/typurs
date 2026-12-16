class Ledger {
  #balance = 1;
  "#balance" = "public";
  static #count = 0;
  static read(other: Ledger) {
    class Reader {
      get() { return other.#balance; }
    }
    Ledger.#count++;
    return new Reader().get();
  }
}
class Child extends Ledger {
  #balance = true;
  readOwn() { return this.#balance; }
}
const child = new Child();
const own: boolean = child.readOwn();
const base: number = Ledger.read(child);
const text: string = { ...child }["#balance"];
