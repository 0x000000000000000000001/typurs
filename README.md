<p align="center">
  <img src="assets/typurs-logo-badge.svg" alt="typurs" width="111" height="80" />
</p>

<h1 align="center">typurs</h1>

<p align="center">
  <strong>Building the fastest TypeScript compiler.</strong>
</p>

<p align="center">
  <a href="https://github.com/purescript/purescript"><strong>PureScript</strong></a> for maintainability.
  <strong>Rust</strong> for speed.
  Compiled by <a href="https://github.com/0x000000000000000000001/purust"><strong>purust</strong></a>.
</p>

---

**typurs** is an experimental rewrite of the TypeScript 7 compiler. We write the scanner, parser, type checker and JavaScript emitter in PureScript. [purust](https://github.com/0x000000000000000000001/purust) turns that code into Rust and builds a standalone native executable.

## Why PureScript?

Should this import survive in the JavaScript output?

```ts
import { tax } from "./rates.js";
export const getTax = (tax?: number) => tax;
```

No. Even when you call `getTax()` without an argument, `tax` refers to the parameter. Both typurs and TypeScript 7 drop the import. Remove the parameter and both keep it.

In `Typurs.References`, ordinary functions and arrow functions use the same helper to remove shadowed names from the set of visible imports.

```purescript
withoutParameters :: forall r. Names -> Array { name :: String | r } -> Names
withoutParameters = foldl (\acc p -> Set.delete p.name acc)
```

**Try to read `p.optional` here and the code won't compile.** Every parameter in typurs has that field. But `{ name :: String | r }` with `forall r` means the helper must work with *any* record that has a string `name`. That's **row polymorphism**.

A Rust helper taking `&[Param]` can read every public field. You can restrict it with a trait or pass just the names via `params.iter().map(|p| p.name.as_str())`. In PureScript, callers pass the original records directly, and any new field the helper needs must show up in its signature.

## Where we are

The prototype checks a subset of TypeScript and emits modern JavaScript. We're testing it against TypeScript 7 one case at a time. The goal is to beat it on real projects while keeping the rules this easy to read.
