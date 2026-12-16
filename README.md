<p align="center">
  <img src="assets/typurs-logo-badge.svg" alt="typurs" width="111" height="80" />
</p>

<h1 align="center">🏛️<br>typurs (WIP)</h1>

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

### Which `tax` does the function return?

Suppose `rates.js` defines `tax = 20`. We import it, then give a function parameter the same name.

```ts
import { tax } from "./rates.js";

export function getTax(tax?: number) {
  return tax;
}
```

The `?` means you can leave the argument out. Inside the function, the parameter **hides** the imported `tax`, even when you pass nothing.

| Call | Result | Why |
| --- | --- | --- |
| `getTax(5)` | `5` | The parameter holds the value you passed. |
| `getTax()` | `undefined` | The parameter still hides the imported `20`. |

Both typurs and TypeScript 7 drop the unused import. **Omitting an argument is different from removing a parameter.** Delete `tax?: number` from the declaration and `return tax` now reads the import. Both compilers keep it and `getTax()` returns `20`.

### How PureScript protects that rule

For each parameter, typurs stores its name, type, position and whether it's optional. **Only the name matters for this decision.** Here's the helper from `Typurs.References`.

```purescript
withoutParameters :: forall r. Names -> Array { name :: String | r } -> Names
withoutParameters = foldl (\acc p -> Set.delete p.name acc)
```

The second line removes each parameter's name from the set of visible imports. Here we start with `{ "tax" }`, remove `"tax"` and end up with an empty set.

The first line is the safeguard. In `{ name :: String | r }`, `name` is a required string field and `r` stands for the remaining fields. The words `forall r` mean the helper must work with **any combination of extra fields**, including none at all.

Imagine someone tries to skip optional parameters. That would wrongly keep the import in our example. **PureScript rejects the attempt to read `p.optional`** because only `p.name` is guaranteed to exist. Depending on another field requires a visible change to the signature.

Rust can enforce the same restriction with a trait or by passing just the names. PureScript's **row polymorphism** lets callers pass the full records while the signature controls which fields the helper can read.

## Where we are

The prototype checks a subset of TypeScript and emits modern JavaScript. We're testing it against TypeScript 7 one case at a time. The goal is to beat it on real projects while keeping the rules this easy to read.
