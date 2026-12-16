class Reader {
 private get limited(): number { return 0; }
 public set limited(n:number) {}
 get only() {}
 get another(): number {}
 public get restricted() { return 1;}
 private set restricted(n:number) {}
 set optional(v?: any) {}
 get bad(n: number) { return n; }
 set wrong(n: string, c: boolean) {}
 set typed(n: number): void {}
 set returned(n: number) {return 1;}
 get throws() { throw 1; }
}
class Parent {
 private read() { return 1; }
 private static value = 1;
 protected id = 1;
 public color = "blue";
}
class Shadow extends Parent {
 private read() {return 2;}
 private static value = 2;
}
class Conflict extends Parent { private color = ""; }
class Narrow extends Parent { protected color = ""; }
interface Public { color: string }
class Local implements Public {private color = "";}
interface Copy extends Parent {read():number;}
class Legal extends Parent {public id = 3;}
class New {private constructor() {}}
class Child extends New {}
declare class Twin { protected id: number; }
interface Twin {id: number;}
class Container { static count=1; }
class Other extends Container {static count="x";}

class Factory { static create(ctor: typeof Product) {} }
class Product extends Factory { static create(ctor: typeof Product) {} }
