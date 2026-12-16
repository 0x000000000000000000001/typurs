class A {
 get constructor() { return }
 set constructor(value) { }
}
class B {
 get bar() { return 0; }
 set bar(n:string) {}
 get str():number {return 1;}
 set str(n:string){}
 set other(n:string) {}
 get other() {return 4;}
 get prop() {return "text";}
 set prop(x: number) {}
}
class C {
 static get constructor() {return 123;}
 static set constructor(x:number) {}
}
