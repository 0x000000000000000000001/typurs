class HistoryBase { value = 0; }
class HistoryEntry extends HistoryBase {
  previous = this.value;
  value = 1;
  other = this.ready;
  ready = "ready";
  late = this.written;
  written: number;
  constructor() {
    super();
    this.written = 2;
  }
}
const wrong: number = new HistoryEntry().other;

class Fields {
  #first = this.#second;
  #second = this.#first;
  ["#quoted"] = this["#quoted"];
  static before = Fields.after;
  static after = 1;
  earlier = this?.final;
  final = 2;
  later = () => this.deferred;
  deferred = "late";
}
class Conditional {
  item: number;
  constructor(flag: boolean) {
    if (flag) this.item = 1;
    this.item;
    this.item = 3;
    this.item;
  }
}
