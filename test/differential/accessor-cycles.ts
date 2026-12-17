const direct = { get field() { return this.field; } };
const indexed = { get field() { return this["field"]; } };
const outer = { get field() { return outer.field; } };
const mutual = {
  get passthrough() { return this.left; },
  get left() { return this.right; },
  get right() { return this.left; }
};
const shared = {
  get one() { return [this.two, this.three]; },
  get two() { return this.one; },
  get three() { return this.two; }
};
const indirect = {
  get value() { const n = this.read(); return n; },
  read() { return this.value; }
};
const slot = Symbol();
const keyed = { get [slot]() { return this[slot]; } };
const immediate = { get value() { return (() => this.value)(); } };
const delayed = { get f() { return () => this.f(); } };
const delayedPair = {
  get x() { return () => this.y(); },
  get y() { return () => this.x(); }
};
class Item {
  static get x() { return Item.x; }
  get x() { return this.y; }
  get y() { return this.x; }
}
