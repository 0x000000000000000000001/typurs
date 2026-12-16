declare function read(input: string): number;
declare function read(input: number): string;
const a: string = read(3);
const b: number = read("3");
const c: number = read(3);

function nested(v: string): number {
  const size: number = v.length;
  {
    const before: number = size;
    const size: string = "inner";
    const copy: number = size;
  }
  return size;
}

function shared(v: number): number {
  var v: number;
  var n: number = v;
  {
    var n: number;
    const value: boolean = n;
  }
  return n;
}

const visible: boolean = true;
const visible: boolean = false;
const after: string = visible;
