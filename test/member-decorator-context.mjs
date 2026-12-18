import { withDiagnostics } from './check-diagnostics.mjs';

withDiagnostics('member-decorator-context', verify => {
  // Contextual types follow member kind, visibility and the receiver.
  verify(`class Paint {
  id = 1;
  static n = "value";
  @((value, ctx) => {
    const s: "method" = ctx.kind;
    const k: "name" = ctx.name;
    const byId: false = ctx.private;
    const res: string = value(5);
    ctx.addInitializer(function () { const ok: number = this.id; });
    const check = (p: Paint) => ctx.access.get(p)(2);
    return value;
  })
  name(id: number) { return "paint" + id; }

  @((v,c) => {
    const a: undefined = v;
    const b: "field" = c.kind;
    const z: "#flag" = c.name;
    const st: true = c.static, p: true = c.private;
    c.addInitializer(function () { const n: string = this.n; });
    const set = (p: typeof Paint) => c.access.set(p, 1);
    return (n: number) => n + 1;
  }) static #flag = 1;

  @((fn,c) => {const a: "getter" = c.kind; const v:number = fn(); return fn;})
  get count() { return this.id; }
  @((fn,c) => {const a: "setter" = c.kind; fn(3); return fn;})
  set count(n) { this.id = n; }
  @((t,c) => {
    const k: "accessor" = c.kind;
    const f: (this: Paint) => string = t.get;
    return { init(s:string) { return s; } };
  }) accessor label = "";
}`);

  // An accessor exposes only the operations supported by its kind.
  verify(`class Device {
  @((v,c) => {
    const p: "other" = c.name;
    const k: "accessor" = c.kind;
    const pv: true = c.private;
    const st: true = c.static;
    const r: number = v(1);
    c.access.set;
    c.kind = "method";
    c.addInitializer(3);
  }) name(n: number) { return "one"; }
  @((v,c) => {
    const v2: number = v;
    const f = (d:Device) => c.access.set(d, "bad");
    const g = (d:Device) => { const s: string = c.access.get(d); };
  }) id = 2;
  @((v,c) => {c.access.set;}) get size(){return this.id}
  @((v,c) => {c.access.get;v("s");}) set size(n:number){}
}`,
    [2322, 2322, 2322, 2322, 2322, 2339, 2540, 2345, 2322, 2345, 2322, 2339, 2339, 2345]);

  // Infer a replacement signature from the target and the context.
  verify(`declare function method<T, V extends (this: T, ...args: any) => any>(v: V, ctx: ClassMethodDecoratorContext<T, V>): V;
declare function getter<R,V>(fn: () => V, ctx: ClassGetterDecoratorContext<R,V>): () => V;
declare function field<R,V>(v: undefined, ctx: ClassFieldDecoratorContext<R,V>): (v: V) => V;
declare function accessor<R,V>(v: ClassAccessorDecoratorTarget<R,V>, c: ClassAccessorDecoratorContext<R,V>): ClassAccessorDecoratorResult<R,V>;
declare function general(v: unknown, ctx: DecoratorContext): void;
class B {
 @method @general m(n: number) { return n; }
 @getter get n() {return 1}
 @field x = "str";
 @accessor accessor y = 2;
}`);

  // Wrong parameter types and wrong return types have distinct diagnostics.
  verify(`declare function wrong(t: number): void;
declare function bad(t:any): number;
declare function init(t:undefined): (v: string) => string;
declare function withClass(t:any, c: ClassDecoratorContext): void;
declare function combined(t:any,c:ClassMethodDecoratorContext): void;
class A {
 @wrong f(){}
 @wrong g = 1;
 @wrong accessor x = "";
 @wrong get a(){return 1}
 @wrong set b(v:number){}
 @bad h(){}
 @bad i = 1;
 @bad accessor y = 2;
 @bad get j() {return 1}
 @bad set k(v: number) {}
 @init v=1;
 @withClass q(){}
 @combined qq(){}
 @combined rr=1;
 @missing a2=2;
}`,
    [1241, 1240, 1240, 1241, 1241, 1270, 1270, 1270, 1270, 1270, 1270, 1241, 1240, 2304]);

  // The instance shape constrains the receiver, including class expressions.
  verify(`declare function named(fn: (x: number) => string, c: ClassMethodDecoratorContext<{ id:number },(x:number)=>string>): void;
declare function badInit(v: undefined, c: ClassFieldDecoratorContext<{key: number},string>): void;
declare function general(v: unknown,c:DecoratorContext):void;
declare function shape(t:any, c:ClassMemberDecoratorContext): void;
@shape
class D {
 id = 1;
 @named f(x:number){return "";}
 @named g(x:string){return "";}
 @badInit x = "str";
 @shape @general action(): void {}
 @((t,c)=>{const a:string=c.name; const e:true=c.private;}) private p=1;
}
const E = class { @named g(x:number){return "";} };
declare const invalid: ClassMethodDecoratorContext<D,string>;
declare const noArgs: ClassAccessorDecoratorTarget;`,
    [1238, 1241, 1240, 2322, 1241, 2344, 2314]);

  // An initializer runs inside the declaring class, even before a private field declaration.
  verify(`class Secret {
  #n = 1;
  static #m = "v";
  private x = true;
  @((_, ctx) => {
    ctx.addInitializer(function () {
      this.#n++;
      const x: boolean = this.x;
      const str: string = this.#n;
      const what: string = Secret.#m;
    });
  })
  m() {}
  @((_, ctx) => {
    ctx.addInitializer(function () {
      const exact: string = this.#m;
      const n: number = this.#m;
    });
  })
  static method() {}
}
const C = class {
  @((_,ctx)=> {ctx.addInitializer(function () { this.#x++; });})
  run(){}
  #x = 0;
};`, [2322, 2322]);

  // Nested classes keep lexical this in the decorator and bind this for the initializer.
  verify(`class Secret {
  #n = 1;
  @((_, ctx) => {
    ctx.addInitializer(function () {
      const bad: string = this.#n;
      const p: string = this.notHere;
    });
  }) foo(){}
}
const reveal = (s: Secret)=>s.#n;
class Holder {
  id = "";
  build() {
    return class Item {
      @((v,c) => {
        const owner: string = this.id;
        c.addInitializer(function () { const name: boolean = this.ok; });
      }) f() {}
      ok = true;
    };
  }
}`, [2322, 2339, 18013]);

  // Explicit type arguments specialize the decorator before its signature is checked.
  verify(`declare function d<T>(fn: (v:T)=>void): void;
declare function value<T extends string>(x: any): void;
declare function simple(fn:any):void;
class C {
 @d<string>
 m(x:number){}
 @d<number>
 n(x:number){}
 @d<Missing>
 o(x:number){}
 @value<number>
 p(x:number){}
 @d<number,string>
 q(x:number){}
 @simple<string>
 r(x:number){}
}`, [1241, 2304, 2344, 1241, 2635, 1241, 2635]);

  // A generator star ends the decorator expression even without a newline.
  verify(`declare function d<T>(fn: (value: T) => void): void;
class Sequence {
  @d<number> *items(n: number) { yield n; }
  @d<string> *wrong(n: number) { yield n; }
  @d<Missing> *unknown(n: number) { yield n; }
}`, [1241, 2304]);

  verify(`declare function d<T>(x: any): void;
class Bad { @d<string> *field = 1; }`, [1005]);
  verify(`declare function d<T>(x: any): void;
class Broken {
  @d<number> *items(): Generator<number>;
}
class Implemented {
  @d<string> *items(): Generator<string>;
  *items() { yield "ok"; }
}
declare class Ambient {
  @d<number> *items(): Generator<number>;
}
class Optional {
  @d<number> *items?(): Generator<number>;
  next() {}
}`, [1249, 2391, 1249, 1249, 1249]);

  verify(`declare function d<T>(x: any): void;
class Nested { @d<string> *constructor() {} }
class Invalid { *constructor(): void; }
class Incompatible {
  @d<number> *read(x: number): Generator<number>;
  *read(x: string) { yield 1; }
}`, [1368, 1222, 2391, 1249, 2394]);
  verify(String.raw`class Escaped { c\u006fnstructor() {} }`, [1260]);
});
