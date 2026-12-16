class A {
 get "constructor"() { return 1;}
 static set "constructor"(v: number) {}
}
class Mixed {
 get bar() { return 0; }
 set bar(n: number|string) {}
 get str():number {return 1;}
 set str(n:string){}
 set other(n:unknown) {}
 get other() {return 4;}
}
declare const b:Mixed;
const n: number = b.bar;
const m: number = b.other;
const k: number = b.str;
class C {
 get foo() { throw 1; }
 set foo(n:string) {}
 get bar() {}
 set bar(x:string) {}
}
