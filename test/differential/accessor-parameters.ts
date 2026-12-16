class A {
 get a(){ return; }
 get b(){ return undefined; }
 get c(){ if(true) return; }
 get d(){ throw new Error(); }
 set x(...args: number[]) {}
 get foo<T>() { return 1;}
 set bar<T>(n: T) {}
 get y() {return 1;}
 set y(n) {}
 set z(n) {}
}
class Base { protected n = 1; private static x=1; }
class Derived extends Base { private n = 1; }
class Bad extends Base { private static x=2; }
class S extends Base { static x=3; }
class Good extends Base { protected n=4; }
class C {private x = 1;}
class D extends C { private x="foo"; }
