declare class A {
 readonly x = 1;
 static readonly a = "msg";
 readonly negative = -11;
 readonly typed: number = 1;
 readonly err = 1 + 1;
 id = 1;
}
const a: 2 = new A().x;
const c: "wrong" = A.a;
