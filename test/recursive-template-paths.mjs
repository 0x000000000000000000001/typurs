import { withDiagnostics } from './check-diagnostics.mjs';

withDiagnostics('recursive-template-paths', verify => {
  verify([
    'type Split<S extends string,D extends string> = S extends `${infer A}${D}${infer B}` ? [A,B]:never;',
    'const x: Split<"first--second--third","--"> = ["first", "second--third"];',
    'const y: Split<"first--second--third","--"> = ["first--second", "third"];',
    'const z: Split<"first--second--third","::"> = ["first", "second--third"];',
    'type Consume<S extends string,D extends string> = S extends `${infer A}${D}${infer B}` ? A | Consume<B,D>:S;',
    'const good1: Consume<"first--second--third","--"> = \'first\';',
    'const good2: Consume<"first--second--third","--"> = \'second\';',
    'const good3: Consume<"first--second--third","--"> = \'third\';',
    'const bad: Consume<"first--second--third","--"> = \'fourth\';',
    'type Split2<S extends string,D extends string> = S extends `${D}${infer A}${D}` ? A:never;',
    'const p:Split2<"::str::","::"> = "str";',
    'const q:Split2<"::str::","::"> = "wrong";',
  ].join('\n'), [2322, 2322, 2322, 2322, 2322]);

  verify([
    'type Split<S extends string,D extends string> = S extends `${infer A}${D}${infer B}` ? [A,B]:never;',
    'type Sep = "--";',
    'const x: Split<"first--second--third",Sep> = ["first", "second--third"];',
    'type SplitWithAlias<S extends string> = S extends `${infer A}${Sep}${infer B}` ? [A,B]:never;',
    'const y: SplitWithAlias<"first--second--third"> = ["first", "second--third"];',
  ].join('\n'));

  verify([
    'type Combine<H, R, D extends string> = H extends string ? R extends string ? `${H}${D}${R}` : never : never;',
    'type Paths<V extends string, D extends string> = V extends `${infer H}${D}${infer R}` ? H | Combine<H, Paths<R,D>, D> : V;',
    'type Selection = Paths<"books::writer::address::town","::">;',
    'const x:Selection = "books::writer";',
    'const y:Selection = "books::writer::address";',
    'const z:Selection = "books::writer::address::town";',
    'const a:Selection = "books::writer::village";',
    'const b:Selection = "books::gardener";',
    'const c:Selection = "books::writer::address::town::next";',
    'type Echo<V extends string> = V extends string ? V : never;',
    'type NodeText<V extends string> = Echo<Echo<V>>;',
    'const ok:NodeText<"alpha">="alpha";',
    'const bad:NodeText<"alpha">="beta";',
  ].join('\n'), [2322, 2322, 2322, 2820]);

  verify(`type Tree<T> = (T extends unknown[] ? {} : { [K in keyof T]?: Tree<T[K]> })
    | ["tag", ...Tree<T>[]];
  declare function fold<T>(xs:Tree<T>[]): Tree<T>;
  function accept<T>(x:Tree<T>, xs:Tree<T>[]) {
    const direct: Tree<T> | null = x;
    const inferred: Tree<T> | undefined = fold(xs);
  }
  type Variant<T> = { value:T } | { children:Variant<T>[] };
  function reject<T,U>(x:Variant<T>) {
    const same:Variant<T> | null=x;
    const other:Variant<U> | null=x;
  }`, [2322]);

  verify(
    `type Mk<T> = ()=>T;
     type F<T> = (Mk<T>|null) extends (()=>number)|null ? 1:2;
     function bad<T>(): F<T>{return 2}`, [2322]);

  verify(
    `type Wrap<T> = {x:T};
     type A<T> = (Wrap<T> | {x:string}) extends {x:string}?1:2;
     function bad<T>():A<T>{return 2;}
     function read<T>(x:A<T>){const y:2=x}
     const x:1=bad<string>();`, [2322, 2322]);

  console.log('Recursive template paths, literal delimiters and generic union members passed');
});
