class Counter {
  static readonly start = 40;
  private n = Counter.start;
  protected step = 1;
  get value(): number { return this.n; }
  set value(next: number) { this.n = next; }
  public tick() { this.n += this.step; }
}
class Child extends Counter {
  run() { this.tick(); this.value += this.step; }
}
const c = new Child();
c.run();
export const result = c.value;
