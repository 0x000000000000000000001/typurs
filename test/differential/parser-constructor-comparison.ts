declare const boundary: any;
const earlier = new Date < boundary;
const label = new Date < boundary ? "early" : "late";

class Wrapper<T> {
  constructor(public value: T) {}
}
const box = new Wrapper<number>(1);
const result: number = box.value;
