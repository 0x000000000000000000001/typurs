interface Left<T> { value: T }
interface Right { value: number }
interface Combined extends Left<string> {}
interface Combined extends Right { name: string }
class One implements Combined { name = ""; value = ""; }
class Two implements Combined { name = ""; value = 42; }
class Three implements Combined { name = ""; value = true; }
declare const item: Combined;
const a: string = item.value; const b: number = item.value;
type Intersection = Left<string> & Right;
class Both implements Intersection { value = ""; }
