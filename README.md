<p align="center">
  <img src="assets/typurs-logo-badge.svg" alt="typurs" width="160" />
</p>

<h1 align="center">🏛️<br>typurs (WIP)</h1>

<p align="center">
  Building the <strong>fastest</strong>, <strong>most stable</strong>, and <strong>most future-proof</strong> TypeScript compiler.
</p>

<p align="center">
  Written in <a href="https://github.com/purescript/purescript">PureScript</a> for <strong>maintainability</strong>.<br>
  Compiled into Rust or Go? Let the <strong>benchmarks</strong> decide.<br>
  The freedom to change your mind <strong>without rewriting your compiler</strong>.
</p>

---

**typurs** is an experimental rewrite of the TypeScript 7 compiler in PureScript. It checks your TypeScript files and generates JavaScript.

The next time you see a project being rewritten in Rust, ask yourself **“Could we write it in PureScript and let the compiler write the Rust?”**

With typurs, we're testing whether a PureScript rewrite can be just as practical as writing Rust by hand, and when it might even be preferable.

Suppose AI could rewrite the entire compiler in a new language overnight. **Could your team confidently review a bug fix in that language the next morning?**

Learning a language's idioms and debugging tools takes time. We'd like the people who understand the type checker today to be able to fix it tomorrow, even if we change the language we compile it to.

## Which programming language will be the fastest in ten years?

**We can afford to find out in ten years.**

Today, [purust](https://github.com/0x000000000000000000001/purust) translates our PureScript source into Rust. The Rust compiler builds a standalone `typurs` executable. **That's what turns your `.ts` files into `.js` files.**

To try a Go build with [gopurs](https://github.com/0x000000000000000000001/gopurs), we'd first port four native modules that handle tasks like reading files and running work in parallel.

Now imagine a revolutionary programming language called **Foo** takes the world by storm.

Given a PureScript-to-Foo compiler called `purfoo` and the necessary libraries, we'd write a few `.foo` files for the native bindings (FFI). Then `purfoo` would translate our existing parser, type checker and JavaScript emitter into Foo.

Would that executable compile your projects faster? We'd compare diagnostics and JavaScript output first, then benchmark the builds that agree.

**Same compiler. Same type checker. Same codebase.**

## The lead changes. The camera keeps pace.

![An imaginary race. Rust led yesterday, Go leads today and Foo could lead tomorrow. The PureScript camera travels alongside Go.](assets/purescript-race.png)

In this imaginary race, Rust led yesterday, Go leads today and Foo could take the lead tomorrow. **PureScript is the camera.** It keeps pace with whoever is out in front.

**And the best part? We get to root for everyone.**

An advance in Rust, Go, C, Zig, Blood or a language nobody has invented yet could give the same PureScript code a faster, leaner or more portable way to run.

---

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

### A pure function, a simple equation

What if the next function in the file needs the imported `tax`? Hiding it inside `getTax` must leave it available to its neighbor.

The helper computes a **set difference**. The symbol `∖` means “remove these names.”

```text
visible names = imported names ∖ parameter names
              = { tax, fee } ∖ { tax }
              = { fee }
```

The helper is **pure**. It always gives the same result for the same inputs and has no observable side effects. Both functions can start from the same set of imports, in either order.

PureScript makes that distinction visible in the types. Reading a file returns an `Effect`. Our helper returns plain `Names`. A developer can't slip a file read into this calculation using the ordinary file API.

The equation also gives us a test for free. Removing `tax` twice should give the same result as removing it once.

### How much code does it take?

The PureScript helper above takes **two lines**, including its type signature. We wrote Go and Rust versions that also leave the input set untouched.

| Implementation | Lines of code | Relative to PureScript |
| --- | ---: | ---: |
| PureScript · typurs | 2 | 1× |
| Rust | 3 | 1.5× |
| Go | 7 | 3.5× |

<details>
<summary>See the Go and Rust code and how we tested all three versions</summary>

**Rust** uses a `BTreeSet<String>` for `Names`.

```rust
fn without_parameters(names: &Names, params: &[Param]) -> Names {
    names - &params.iter().map(|p| p.name.clone()).collect()
}
```

**Go** uses a `map[string]struct{}` for `Names`.

```go
func withoutParameters(names Names, params []Param) Names {
	visible := maps.Clone(names)
	for _, p := range params {
		delete(visible, p.Name)
	}
	return visible
}
```

We tested all 8 subsets of `{ tax, fee, net }` against all 13 parameter lists of length 0, 1 or 2, including repeats. All three implementations returned the expected set, preserved the input and gave the same result on a second application.

We counted nonblank lines from signature to end of function after formatting with `purs-tidy`, `rustfmt` and `gofmt`. Imports, type definitions and tests are excluded. The ratios describe this helper alone. Formatting matters here. Rust and PureScript have almost the same number of non-whitespace characters (112 and 113 respectively).

</details>

## Where we are

The prototype checks a subset of TypeScript and emits modern JavaScript. We're testing it against TypeScript 7 one case at a time. The goal is to beat it on real projects while keeping the rules this easy to read.

[Build and run the demo](BUILDING.md) · [Compatibility and benchmark results](bench/RESULTS.md)
