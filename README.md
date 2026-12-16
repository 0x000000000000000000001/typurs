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

## Performance

Early prototype measurements against [TypeScript 7](https://github.com/microsoft/TypeScript/tree/4ba2fafe7b605c38d963d3697128e34b9e9c7618) (`7.1.0-dev`, Go) on Apple M4 Pro (macOS arm64, 14 CPUs, median of 10 fresh processes, identical inputs with `--noLib`). Lower is better.

On multi-module workloads, `typurs` (compiled to Rust via [purust](https://github.com/0x000000000000000000001/purust)) currently runs **9% to 42% faster** than TypeScript 7, including **33% faster** on 35 real enum modules from TypeScript's own source tree. On large single-file inputs it still trails (**+42% to +58%**), and general project-wide coverage is still in progress (**33.5%** exact diagnostic match across 4,923 upstream corpus files).

<picture>
  <source media="(prefers-color-scheme: dark)" srcset="docs/assets/bench-multimodule-dark.svg?v=0b441cda">
  <source media="(prefers-color-scheme: light)" srcset="docs/assets/bench-multimodule-light.svg?v=21caf2a8">
  <img alt="Multi-module workloads total elapsed time: typurs (Rust) vs TypeScript 7 (Go) across 5 workloads (lower is better)" src="docs/assets/bench-multimodule-light.svg?v=21caf2a8">
</picture>

<picture>
  <source media="(prefers-color-scheme: dark)" srcset="docs/assets/bench-ratio-ts7-dark.svg?v=badb9978">
  <source media="(prefers-color-scheme: light)" srcset="docs/assets/bench-ratio-ts7-light.svg?v=e6cb0863">
  <img alt="Elapsed time ratio vs TypeScript 7 across 8 workloads: typurs vs 1x TypeScript 7 baseline (lower is better)" src="docs/assets/bench-ratio-ts7-light.svg?v=e6cb0863">
</picture>

| Workload | `typurs` | TypeScript 7 | vs TS 7 |
| --- | ---: | ---: | :---: |
| [35 upstream enum modules (check + emit)](bench/RESULTS.md#repeated-measurements) | `11.47 ms` | `17.18 ms` | **0.67×** (−33.2%) |
| [500 synthetic modules (check + emit JS)](bench/RESULTS.md#repeated-measurements) | `67.98 ms` | `86.55 ms` | **0.79×** (−21.5%) |
| [35 linked modules (32 interfaces each)](bench/RESULTS.md#repeated-measurements) | `13.24 ms` | `14.49 ms` | **0.91×** (−8.7%) |
| [One file, 20,000 points (single-file scaling)](bench/RESULTS.md#repeated-measurements) | `187.09 ms` | `118.61 ms` | **1.58×** (+57.7%) |

<sub>Full benchmark tables, repeat series, and compatibility corpus in [bench/RESULTS.md](bench/RESULTS.md) · [Methodology & reproduction](bench/README.md).</sub>

## Performance

Early prototype measurements against [TypeScript 7](https://github.com/microsoft/TypeScript/tree/4ba2fafe7b605c38d963d3697128e34b9e9c7618) (`7.1.0-dev`, Go) on Apple M4 Pro (macOS arm64, 14 CPUs, median of 10 fresh processes, identical inputs with `--noLib`). Lower is better.

On multi-module workloads, `typurs` (compiled to Rust via [purust](https://github.com/0x000000000000000000001/purust)) currently runs **9% to 42% faster** than TypeScript 7, including **33% faster** on 35 real enum modules from TypeScript's own source tree. On large single-file inputs it still trails (**+42% to +58%**), and general project-wide coverage is still in progress (**33.5%** exact diagnostic match across 4,923 upstream corpus files).

<picture>
  <source media="(prefers-color-scheme: dark)" srcset="docs/assets/bench-multimodule-dark.svg">
  <source media="(prefers-color-scheme: light)" srcset="docs/assets/bench-multimodule-light.svg">
  <img alt="Multi-module workloads total elapsed time: typurs (Rust) vs TypeScript 7 (Go) across 5 workloads (lower is better)" src="docs/assets/bench-multimodule-light.svg">
</picture>

<picture>
  <source media="(prefers-color-scheme: dark)" srcset="docs/assets/bench-ratio-ts7-dark.svg">
  <source media="(prefers-color-scheme: light)" srcset="docs/assets/bench-ratio-ts7-light.svg">
  <img alt="Elapsed time ratio vs TypeScript 7 across 8 workloads: typurs vs 1x TypeScript 7 baseline (lower is better)" src="docs/assets/bench-ratio-ts7-light.svg">
</picture>

| Workload | `typurs` | TypeScript 7 | vs TS 7 |
| --- | ---: | ---: | :---: |
| [35 upstream enum modules (check + emit)](bench/RESULTS.md#repeated-measurements) | `11.47 ms` | `17.18 ms` | **0.67×** (−33.2%) |
| [500 synthetic modules (check + emit JS)](bench/RESULTS.md#repeated-measurements) | `67.98 ms` | `86.55 ms` | **0.79×** (−21.5%) |
| [35 linked modules (32 interfaces each)](bench/RESULTS.md#repeated-measurements) | `13.24 ms` | `14.49 ms` | **0.91×** (−8.7%) |
| [One file, 20,000 points (single-file scaling)](bench/RESULTS.md#repeated-measurements) | `187.09 ms` | `118.61 ms` | **1.58×** (+57.7%) |

<sub>Full benchmark tables, repeat series, and compatibility corpus in [bench/RESULTS.md](bench/RESULTS.md) · [Methodology & reproduction](bench/README.md).</sub>

## Why PureScript?

PureScript is concise and mathematically pure. It keeps software decoupled from **hardware contingencies** (memory management, diverse or specialized compute architectures, low-level machine details) and lets **deterministic compilers** handle the translation to specific targets. (E.g., This goes all the way to GPUs: [purwgsl](https://github.com/0x000000000000000000001/purwgsl) compiles PureScript straight into WGSL shaders.)

The next time you see a project being rewritten in Rust, ask yourself **“Could we write it in PureScript and let the compiler write the Rust?”**

That's how we build typurs today. [purust](https://github.com/0x000000000000000000001/purust) translates our PureScript source into Rust. The Rust compiler builds a standalone `typurs` executable that turns your `.ts` files into `.js`.

We're testing whether a PureScript rewrite can be as practical as writing Rust by hand. To see why a team might prefer it, consider the cost of switching languages again.

Suppose AI could rewrite the entire compiler in a new language overnight. **Could your team confidently review a bug fix in that language the next morning?**

With typurs, we can **change targets without rewriting the compiler**. The people who know the type checker can keep working on it in PureScript.

## Which language will be fastest in ten years?

**We can afford to find out in ten years.**

![Rust led yesterday, Go leads today and Foo could lead tomorrow. In the fourth lane the PureScript camera tracks Go.](assets/purescript-race.png)

**The lead changes. The camera keeps pace.** In this imaginary race, PureScript is the camera.

We get to **root for everyone**. A breakthrough in Rust, Go, C, Zig, Blood or a language nobody has invented yet could make the same PureScript code faster or more portable.

### What would it take to switch?

**To try Go**, we'd port four native modules that handle tasks like reading files and running work in parallel. [gopurs](https://github.com/0x000000000000000000001/gopurs) would translate our PureScript code into Go.

Now imagine a new language called **Foo** takes the world by storm. With a PureScript-to-Foo compiler called `purfoo` and the right libraries, we'd write a few `.foo` files for the native bindings (FFI). `purfoo` would translate the rest.

**Same parser. Same type checker. Same JavaScript emitter.**

We'd run each build on the same projects, compare diagnostics and JavaScript output, then benchmark the builds that agree.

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
