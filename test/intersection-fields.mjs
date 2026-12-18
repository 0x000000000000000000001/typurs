import { withDiagnostics } from './check-diagnostics.mjs';

// Exercise both orders, with enough fields to use the name index and
// with small shapes that use direct search. Only the tag is common
// when the second set of fields uses a different prefix.
withDiagnostics('intersection-fields', verify => {
  for (const width of [3, 16, 57]) {
    const indices = Array.from({ length: width }, (_, i) => i);
    const fields = (prefix, order) => order.map(i => prefix + i + ': number;').join(' ');
    const left = fields('a', indices);
    const right = fields('b', indices.toReversed());
    const shared = fields('a', indices.toReversed());
    const prelude = `type Keep<T> = T extends { payload: string } ? 1 : 0;
      type First = { ${left} payload: string; tag: 'open' };
      type Last = { ${right} readonly tag: 'closed' };
      type Alias = Last;
      type Same = { ${shared} tag: 'open' };
    `;
    verify(prelude + `
      const valid: Keep<First & Same> = 1;
      const validReverse: Keep<Same & First> = 1;
      const invalid: Keep<First & Alias> = 1;
      const invalidReverse: Keep<Alias & First> = 1;
      const nested: Keep<Same & (First & Last)> = 1;
      declare const choice: (First & Last) | Same;
      const flag: "open" = choice.tag;
    `, [2322, 2322, 2322]);

    verify(prelude + `
      type Optional = { ${right} tag?: 'closed' };
      type Other = { ${left} payload: string; tag?: 'open' };
      type None = { ${left} payload: string; tag: undefined };
      const a: Keep<First & Optional> = 1;
      const b: Keep<Optional & First> = 1;
      const c: Keep<Other & Optional> = 1;
      const d: Keep<None & Optional> = 1;
      const e: Keep<Optional & None> = 1;
    `, [2322, 2322]);

    verify(prelude + `
      declare const marker: unique symbol;
      interface Left { ${left} [marker]: number; payload: string; run(x:number):1; run(x:string):2 }
      interface Right { ${right} [marker]: number; run(x:string):2; run(x:number):1 }
      const ok: Keep<Left & Right> = 1;
      const bad: Keep<Right & Left> = 0;
      declare const p: Left & Right;
      const n: number = p[marker];
      const numeric: 1 = p.run(1);
      const text: 2 = p.run("x");
    `, [2322]);

    verify(prelude + `
      class A { ${left.replaceAll(': number', '!: number')} payload!: string; #tag: 'open' = 'open'; }
      class B { ${right.replaceAll(': number', '!: number')} #tag: 'closed' = 'closed'; }
      const both: Keep<A & B> = 1;
      const reversed: Keep<B & A> = 1;
    `);

    verify(prelude + `
      type Key = 'closed';
      type Item = { ${right} get tag(): Key };
      const bad: Keep<First & Item> = 1;
      const alsoBad: Keep<Item & First> = 1;
    `, [2322, 2322]);
  }
  console.log('Intersection tags, accessors, optional fields and overloads passed');
});
