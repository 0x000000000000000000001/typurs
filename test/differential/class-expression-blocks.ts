let ready: number;
class Initialize {
  static { ready = 1; }
  static { const value: number = this.later; }
  static later = 1;
}
const n: number = ready;
const Factory = class Internal<T> {
  static label = "ready";
  static { Internal.label = Internal.label.toUpperCase(); }
  constructor(readonly value: T) {}
  read() { return this.value; }
};
const text: string = new Factory("value").read();
const invalid: number = new Factory("value").read();
new Internal("no");
const usesNested: string = new class extends class { x = 1 } {}().x;
class InvalidBlock {
  static { await 1; return; }
}
