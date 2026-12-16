<p align="center">
  <img src="assets/typurs-logo-badge.svg" alt="typurs" width="160" />
</p>

<h1 align="center">🏛️<br>typurs (WIP)</h1>

<p align="center">
  Building the <strong>fastest</strong>, <strong>most stable</strong>, and <strong>most future-proof</strong> TypeScript compiler.
</p>

<p align="center">
  Written in <a href="https://github.com/purescript/purescript">PureScript</a> for <strong>maintainability</strong>.<br>
  Compiled in Rust... or Go... or anything faster tomorrow:<br>We let the <strong>benchmarks</strong> decide.
</p>

---

**typurs** is an experimental rewrite of the TypeScript 7 compiler. The native prototype checks a subset of TypeScript and generates JavaScript.

Think compiling PureScript to Rust has to be slower than hand-written, optimized Rust? **Think twice**, and [check the benchmarks](https://github.com/0x000000000000000000001/altbak.pub#rust).

## Performance

The [purust](https://github.com/0x000000000000000000001/purust) build of typurs already beats TypeScript 7 on several multi-module benchmarks.

<picture>
  <source media="(prefers-color-scheme: dark)" srcset="docs/assets/bench-multimodule-dark.svg?v=bfad1966">
  <source media="(prefers-color-scheme: light)" srcset="docs/assets/bench-multimodule-light.svg?v=6a8ec4b9">
  <img alt="Multi-module workloads total elapsed time: typurs (PureScript to Rust) vs TypeScript 7 (Go) across 5 workloads (lower is better)" src="docs/assets/bench-multimodule-light.svg?v=6a8ec4b9">
</picture>

<picture>
  <source media="(prefers-color-scheme: dark)" srcset="docs/assets/bench-ratio-ts7-dark.svg?v=6c4932cb">
  <source media="(prefers-color-scheme: light)" srcset="docs/assets/bench-ratio-ts7-light.svg?v=f9be1ebd">
  <img alt="Elapsed time ratio vs TypeScript 7 across 8 workloads: typurs vs 1x TypeScript 7 baseline (lower is better)" src="docs/assets/bench-ratio-ts7-light.svg?v=f9be1ebd">
</picture>

<sub>Full tables, repeat series, and upstream compatibility progress in [bench/RESULTS.md](bench/RESULTS.md) · [Methodology & reproduction](bench/README.md).</sub>

## Why PureScript?

PureScript is concise and mathematically pure. It keeps software decoupled from **hardware contingencies** (memory management, diverse or specialized compute architectures, low-level machine details) and lets **deterministic compilers** handle the translation to specific targets. For example, [purwgsl](https://github.com/0x000000000000000000001/purwgsl) goes all the way to GPUs by compiling PureScript straight into WGSL shaders.

The next time you see a project being rewritten in Rust, ask yourself: **“Could we write it in PureScript and let the compiler write the Rust?”**

That is how typurs works today: [purust](https://github.com/0x000000000000000000001/purust) translates our PureScript code into Rust, and the Rust compiler builds a standalone `typurs` binary that turns `.ts` files into `.js`.

We're testing whether a PureScript rewrite can be just as practical as writing Rust by hand, and when it is even better. Consider the hidden cost of switching languages again.

Suppose AI could rewrite the entire compiler in a new language overnight. **Could your team confidently review a bug fix in that language the next morning?** Learning a language and its tools takes time.

With typurs, we can **change targets without rewriting the compiler**. The people who understand the codebase today can keep fixing it tomorrow in PureScript.

## Which language will be fastest in ten years?

**We can afford to find out in ten years.**

![Go led yesterday, Rust leads today and Foo could lead tomorrow. In the fourth lane the PureScript camera tracks Rust.](assets/purescript-race.png)

**The lead changes. The camera keeps pace.** In this imaginary race, Go led yesterday, Rust leads today, and Foo could take the lead tomorrow. **PureScript is the camera.**

**And the best part? We get to root for everyone.** Any breakthrough in Rust, Go, C, Zig, Blood, or a language nobody has invented yet can make the exact same PureScript codebase faster, leaner, or more portable.

### What would it take to switch?

- **To try Go**, we only need to port four small native modules for low-level tasks like reading files and running work in parallel. [gopurs](https://github.com/0x000000000000000000001/gopurs) then compiles the rest of our PureScript codebase to Go.
- **To target a future language called Foo**, once a PureScript-to-Foo compiler (`purfoo`) exists, we write a few `.foo` files for those same low-level bindings, and `purfoo` translates everything else automatically.

**Same parser. Same type checker. Same JavaScript emitter.**

We run each build on the same projects, verify that they report the exact same errors and produce the same JavaScript, and let the benchmarks decide.

## Inside the compiler

One rule stays the same across all those targets. When typurs generates JavaScript, it needs to know which imports the program actually uses.

### Can we drop this import?

Suppose `rates.js` exports `tax = 20`. We import it, then give a function parameter the same name.

```ts
import { tax } from "./rates.js";

export function getTax(tax?: number) {
  return tax;
}
```

The `?` makes the argument optional. What happens when we leave it out?

- `getTax(5)` returns `5`.
- `getTax()` returns **`undefined`**. The parameter still hides the imported `20`.

Both typurs and TypeScript 7 drop the unused import. Remove the parameter from the function declaration and `getTax()` returns `20`. Now both compilers keep the import.

### A safeguard in the type signature

For each parameter, typurs knows its name, type, position and whether it's optional. **Only the name matters here.**

Here's the helper from [`Typurs.References`](src/Typurs/References.purs).

```purescript
withoutParameters
  :: forall r
   . Names
  -> Array { name :: String | r }
  -> Names
withoutParameters = foldl (\acc p ->
  Set.delete p.name acc)
```

`Set.delete` removes each parameter's name from the set of imports visible inside the function.

The signature limits what the helper can read. In `{ name :: String | r }`, the `name` field is guaranteed. The `r` stands for any other fields the caller supplies.

If a contributor tries to skip optional parameters by reading `p.optional`, **PureScript rejects the change**. The `forall r` means the helper must work even for records that have only a name. This is called **row polymorphism**.

### What about the next function?

Another function in the same file might need the imported `tax`. It must see the original set of names.

The helper is **pure**. It leaves its input untouched and always returns the same result for the same inputs. Its entire calculation is a set difference, where `∖` means “remove these names.”

```text
{ tax, fee } ∖ { tax } = { fee }
```

That gives us a test. Removing `tax` twice should give the same result as removing it once.

PureScript also makes side effects visible in the types. Reading a file requires an `Effect`. This helper returns plain `Names`, so the compiler would reject a file read through the ordinary file API.

In the source file, this rule fits on **two lines of PureScript**, including the signature. We've wrapped it above for smaller screens.

<details>
<summary><strong>Compare PureScript, Rust and Go</strong></summary>

All three versions preserve their input. The counts apply to this helper alone.

| Language | Lines | Relative to PureScript |
| --- | ---: | ---: |
| PureScript | 2 | 1× |
| Rust | 3 | 1.5× |
| Go | 7 | 3.5× |

**PureScript** uses a `Set String` for `Names`.

```purescript
withoutParameters :: forall r. Names -> Array { name :: String | r } -> Names
withoutParameters = foldl (\acc p -> Set.delete p.name acc)
```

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

Rust can also restrict the helper to names by using a trait or passing just the names. The PureScript signature lets callers pass full records while limiting which fields the helper can read.

**Tests.** We tried all 8 subsets of `{ tax, fee, net }` against all 13 parameter lists of length 0, 1 or 2, including repeats. All three versions returned the expected set, preserved the input and gave the same result on a second application.

**Counting lines.** We counted nonblank lines from signature to end of function after formatting with `purs-tidy`, `rustfmt` and `gofmt`. We excluded imports, type definitions and tests. Formatting matters. Rust and PureScript have almost the same number of non-whitespace characters (112 and 113 respectively).

</details>

## Try the prototype

The [build guide](BUILDING.md) walks you through compiling a [two-module TypeScript project](examples/invoice) and running the resulting JavaScript. The expected output is `42 EUR`.

We're testing typurs against TypeScript 7 one case at a time. See the [compatibility checks and benchmarks](bench/RESULTS.md) for what works, where typurs is faster and where it still falls behind.
