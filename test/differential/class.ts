interface Measured { size(): number }
class Bucket<T> implements Measured {
  values: T[];
  constructor(values: T[]) { this.values = values; }
  size(): number { return this.values.length; }
  first(): T { return this.values[0]; }
}
const samples = new Bucket<number>([2, 3]);
const head: number = samples.first();
const count: number = samples.size();
