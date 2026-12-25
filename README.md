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

<p align="center">
  <strong><a href="https://0x000000000000000000001.github.io/typurs/">Try the interactive browser Playground &rarr;</a></strong>
</p>

---

**typurs** is an experimental rewrite of the TypeScript 7 compiler. The native prototype checks a subset of TypeScript and generates JavaScript.

Curious how compiling PureScript to Rust compares with hand-written C? The numbers are worth a look: check [these benchmarks](https://github.com/0x000000000000000000001/polypurs#rust).

<a name="performance-wip"></a>

## Performance (young WIP)

<picture>
  <source media="(prefers-color-scheme: dark)" srcset="docs/assets/bench-gains-dark.svg?v=ae11cf31">
  <source media="(prefers-color-scheme: light)" srcset="docs/assets/bench-gains-light.svg?v=8971932c">
  <img alt="With minimal libraries, typurs finished sooner in both recorded series on 2,500 mapped properties, @stablelib/int, 500 independent modules, and 512 filtered fields." src="docs/assets/bench-gains-light.svg?v=8971932c">
</picture>

### Real-world TypeScript repositories (`< 1.00×` vs TypeScript 7, exact diagnostic parity)

Completed non-WIP repositories from the [real-world harness](bench/real-projects.mjs) currently faster than TypeScript 7 (`--noEmit --incremental false --pretty false`, 5 measured runs after 1 warm-up, build `2d0d67b4`):

| Repository | Tier | Exact diagnostics | typurs | TypeScript 7 | Ratio | Instructions |
| --- | --- | ---: | ---: | ---: | ---: | ---: |
| [`hono-core`](https://github.com/honojs/hono) (`dfacf896`) | Tier 1 | `3 / 3` | **43.57 ms** | 100.19 ms | **0.43×** (`-56.5%`) | 1.55B vs 3.75B |
| [`drizzle-orm`](https://github.com/drizzle-team/drizzle-orm) (`15454dbe`, 1,523 files) | Tier 2 | `32 / 32` | **766.91 ms** | 793.56 ms | **0.97×** (`-3.4%`) | 36.09B vs 44.78B |

Other completed Tier 1 repositories on `2d0d67b4` (`date-fns-core` at `1.02×` and `zod-src` at `1.07×`, both `0 / 0` exact parity) appear in the side-by-side comparison below and in [bench/RESULTS.md](bench/RESULTS.md#tier-1--tier-2-real-world-pure-typescript-projects).

**[Full results](bench/RESULTS.md)** · [All series](bench/RESULTS.md#variation-across-runs) · [Latest build](bench/PROGRESS.md) · [Reproduce](bench/README.md)

<details>
<summary>Compare timings side by side, including workloads where TypeScript 7 is faster (for now... it's a <strong>young WIP</strong>)</summary>

<picture>
  <source media="(prefers-color-scheme: dark)" srcset="docs/assets/bench-ratio-ts7-dark.svg?v=b266a690">
  <source media="(prefers-color-scheme: light)" srcset="docs/assets/bench-ratio-ts7-light.svg?v=791f63b1">
  <img alt="Median times for typurs and TypeScript 7 across synthetic benchmarks, npm packages, Credo projects, and real-world TypeScript repositories. Ratios below one favor typurs." src="docs/assets/bench-ratio-ts7-light.svg?v=791f63b1">
</picture>

</details>

## Why PureScript?

Bartosz Milewski opened *Category Theory for Programmers* with this warning:

![Bartosz Milewski quote from Category Theory for Programmers over the interior of Beauvais Gothic Cathedral: Just like the builders of Europe's great gothic cathedrals we've been honing our craft to the limits of material and structure. There is an unfinished gothic cathedral in Beauvais, France, that stands witness to this deeply human struggle with limitations. It was intended to beat all previous records of height and lightness, but it suffered a series of collapses. Ad hoc measures like iron rods and wooden supports keep it from disintegrating, but obviously a lot of things went wrong. I hope future generations will be as admiring of the programming skills we've been displaying in building complex operating systems, web servers, and the internet infrastructure. And, frankly, they should, because we've done all this based on very flimsy theoretical foundations. We have to fix those foundations if we want to move forward.](assets/beauvais-foundations.png?v=84058be6)

In 1989, Richard Gabriel framed this exact tension as a duel between **"The Right Thing"** (building on sound, consistent, principled foundations) and **"Worse is Better"** (shipping whatever is quick, pragmatic, and good enough to spread fast, then patching the cracks forever). For decades, the industry treated "Worse is Better" as an inevitable law of nature, an overriding imperative to reach critical mass just to be viable, even though Gabriel himself later came back to write *Worse Is Better Is Worse*.

`typurs` is a bet that those days are ending. PureScript is **no longer confined to JavaScript**: compiled natively, it can implement TypeScript itself in a fraction of the code (~4× smaller than Microsoft's Go compiler core, and ~7× to 9× smaller than the Rust ports) while competing in the same performance tier. Handing the TypeScript community a fast, capable tool written in PureScript might look counterproductive for PureScript at first glance (like strengthening a rival on the JS-compilation turf); we believe the exact opposite. PureScript is **leaving the JS-only arena behind**, along with an unequal visibility battle (an open-source language built by passionate contributors in their spare time, with no corporate backing or financial foundation). Building `typurs` is the best gateway we could offer: a **drawbridge** (`TypeScript -> PureScript`) lowered right in front of TypeScript to open **Act II** for PureScript and give The Right Thing its chance to shine and win hearts.

- **A third way (an industry first for high-level pure FP):** Rewriting TypeScript's type checker is notoriously hard. Credible native rewrites are rare, and every single one so far has reached for a low-level imperative systems language, overwhelmingly Rust (`tsrs`, `ts-rust`, `tsz`), alongside Microsoft's Go port (`tsgo`) and C++ (`tspp`). To date, **no other competitive native TypeScript compiler** has been written in a high-level, purely functional, immutable language. `typurs` opens a third way: you do not have to give up purity, algebraic clarity, or maintainability to compete in the native systems league. You can **marry the best of both worlds**: the raw speed of low-level native code, with the conciseness and simplicity of a high-level language (see the [chart](#codebase-size-compared-with-other-native-typescript-rewrites) below).
- **The idiomaticity rule:** Contorting PureScript into imperative `Effect`/`ST` with pervasive mutable refs would defeat the whole purpose of the experiment. If the codebase does not stay clean, immutable, mathematically elegant, and enjoyable to maintain, we consider `typurs` a failure. The whole point is to let PureScript developers write declarative code and let deterministic native compilers ([purust](https://github.com/0x000000000000000000001/purust), [gopurs](https://github.com/0x000000000000000000001/gopurs)) keep real-world compositions fast. The current state of affairs gives us reasonable grounds to believe that things are looking particularly good, and that the code remains idiomatic and efficient.

## Why TypeScript?

We love the beauty of theory, but also **value empiricism**, and are running the experiment in the open on one of the toughest real-world stress tests in the industry:

- **Real native baselines:** Comparing idiomatic PureScript (via `purust` or `gopurs`) directly against **hand-written Go** (Microsoft's `tsgo`) and **native Rust ports**, rather than only benchmarking PureScript against itself.
- **No home-field advantage:** TypeScript's structural type system, massive real-world `node_modules` dependency graphs, and huge conformance test suite push PureScript far outside its usual Hindley-Milner comfort zone. **If idiomatic PureScript holds up here, it proves it can hold up anywhere** (embedded SQL engines like SQLite, Python type checkers like `ty`/`pyrefly`, CSS layout engines, SAT solvers, or incremental document compilers like Typst could all be explored next).
- **An ecosystem multiplier (`purust` grew right alongside `typurs`):** Building `typurs` has already been a major driver in the growth of [purust](https://github.com/0x000000000000000000001/purust) itself. Real-world type checking exposed composition bottlenecks (nested folds, fusion, unboxing, loop optimizations, concurrency) that isolated microbenchmarks rarely reveal. Every general compiler pass added to solve them lives in `purust` (and `gopurs`), **directly accelerating every PureScript project** targeting those backends.

![Ecosystem flywheel: typurs stress-tests 1,860+ real TypeScript files to expose bottlenecks, driving general compiler passes in purust and gopurs that accelerate every PureScript app without target-specific hacks.](docs/assets/ecosystem-flywheel.svg?v=4fa55ae5)

## Why AI & humans move faster in PureScript than in hand-written Rust

An unexpected lesson from building typurs is **iteration speed**. When refactoring a compiler, whether by hand or with AI agents, PureScript removes an entire class of mechanical friction:

- **Zero borrow-checker tax on architectural refactors:** PureScript is pure, immutable, and strongly typed (`~64k` lines, `0` `unsafeCoerce`). Restructuring a whole pass (demand analysis, parallel DAG scheduling, cross-phase overlap) **takes minutes**, with no lifetime plumbing, aliasing bugs, or data races to debug.
- **A 10-second verification loop with 100% native parity:** every algorithmic change is compiled and tested on Node in seconds before paying a single Rust/LTO build, with **byte-for-byte identical output** once compiled by `purust`.
- **A much smaller context surface:** keeping the compiler clean and declarative means **far less boilerplate** for both human reviewers and LLMs to hold in working memory than a massive imperative port.
- **Separation of concerns:** low-level memory and codegen optimizations **live once in `purust`**, accelerating every module of typurs without cluttering the compiler logic.

**Try it yourself:** point your own AI at this repository's `git log` and `bench/results/` and ask how fast the high-performance core took shape (even accounting for the narrower WIP scope, strict ESNext without JSX or LSP yet, and `purust` evolving alongside it). The timeline speaks for itself.

### Codebase size compared with other native TypeScript rewrites

![Core compiler non-test LOC comparison: typurs (74,499 LOC, 1.0x), TypeScript 7 (244,211 LOC, 3.3x), tsrs (459,748 LOC, 6.2x), and ts-rust (545,538 LOC, 7.3x).](docs/assets/loc-comparison.svg?v=044de4a3)

<details>
<summary>Compare LOC numbers side by side</summary>

Non-test source lines of code (LOC), separating the core compiler from language server (LSP), linter, and Effect-plugin code:

| Project | Language | Core compiler LOC | Ratio vs typurs (core) | Total non-test LOC |
| --- | --- | ---: | ---: | ---: |
| [**typurs**](src/) | PureScript (+ 5.4k Rust runtime FFI) | **69,093** *(74,499 incl. `.rs`)* | **1.0×** | 74,499 *(69,483 on Node)* |
| [**TypeScript 7 (`tsgo`)**](https://github.com/microsoft/TypeScript) | Go | 244,211 | **~3.3×** *(~3.5× vs `.purs`)* | 316,251 |
| [**tsrs**](https://github.com/oxc-project/tsrs) (Cloudflare / Oxc) | Rust | 459,748 | **~6.2×** *(~6.7× vs `.purs`)* | 567,417 |
| [**ts-rust**](https://github.com/pingdotgg/ts-rust) (`tsc-rs`) | Rust | 545,538 | **~7.3×** *(~7.9× vs `.purs`)* | 740,557 |

</details>

## Which language will be fastest in ten years?

**We can afford to find out in ten years.**

![Go led yesterday, Rust leads today and Foo could lead tomorrow. In the fourth lane the PureScript camera tracks Rust.](assets/purescript-race.png)

**The lead changes. The camera keeps pace.** In this imaginary race, for **our given need** (performance here, but that could be 99.99% reliability, portability... or anything else in another context): Go led yesterday, Rust leads today, and Foo could take the lead tomorrow. **PureScript is the camera**, and it can focus on the winner every year.

**And the best part? We get to root for everyone.** Any breakthrough in Rust, Go, C, Zig, Blood, or a language nobody has invented yet can make the exact same PureScript codebase faster, leaner, or more portable.

- **`N` projects in PureScript, `1` compiler per new target (`!= N` big rewrites):** PureScript is concise and mathematically pure. It keeps software decoupled from **hardware contingencies** (memory management, diverse or specialized compute architectures, low-level machine details) and lets **deterministic compilers** handle the translation to specific targets. Today, [purust](https://github.com/0x000000000000000000001/purust) translates `typurs` into Rust so `rustc` builds a standalone binary that turns `.ts` files into `.js`. Elsewhere, [gopurs](https://github.com/0x000000000000000000001/gopurs) targets Go, and [purwgsl](https://github.com/0x000000000000000000001/purwgsl) goes all the way to GPUs by compiling PureScript straight into WGSL shaders.
- **The hidden cost of rewriting:** The next time you see a project being rewritten in Rust, ask yourself: **“Could we write it in PureScript and let the compiler write the Rust?”** We are testing whether a PureScript rewrite can be just as practical as writing Rust by hand, and when it is even better. Suppose AI could rewrite the entire compiler in a new language overnight: **could your team confidently review a bug fix in that language the next morning?** Learning a language and its tools takes time. With `typurs`, we can **change targets without rewriting the compiler**, so the people who understand the codebase today can keep fixing it tomorrow in PureScript.

### What would it take to switch?

To try Go with [gopurs](https://github.com/0x000000000000000000001/gopurs), we would port the host bindings and check the result against the existing builds. A future backend could follow the same approach.

**Same parser. Same type checker. Same JavaScript emitter.**

![The shared PureScript scanner, parser, type checker and emitter can target different hosts through native bindings.](assets/typurs-architecture.png)

The prototype runs today on Rust and [Node](BUILDING.md#run-the-same-purescript-on-node). We compare their diagnostics and [output files byte for byte](bench/PROGRESS.md#reproduce).

## Inside the compiler

The scanner, parser, type checker and emitter are written in PureScript. The four bindings shown above handle [files](src/Typurs/Project.rs), [process I/O](src/Typurs/System.rs), [token storage](src/Typurs/Scanner.rs) and [workers and caches](src/Typurs/Parallel.rs).

A fifth binding stores name offsets in a [Rust hash table](src/Typurs/NameIndex.rs) or a [JavaScript Map](src/Typurs/NameIndex.js). [PureScript](src/Typurs/Modules/Qualification.purs) decides which declaration each name refers to.

**Recursive types, zero memory plumbing** ([`Typurs.Syntax`](src/Typurs/Syntax.purs)):

```purescript
data Type
  = TInfer | TAny | TUnknown | TNever
  | TString | TNumber | TBoolean
  | TArray Type
  | TKeyOf Type
  | TConditional String Type Type Type Type
  | TMapped Mapped
  | TUnion (Array Type)
  | TIntersection (Array Type)
  | TObject (Array Field)
  | TFunction (Array TypeParam) (Array Param) Type
  -- ...
```

No `Box<Type>`, no lifetimes, no arena pointers, and no dynamic interfaces. Just the algebra of TypeScript types, leaving memory layout to the backend compiler.

**Pure, exhaustive passes** ([`Typurs.References`](src/Typurs/References.purs)):

```purescript
expr :: Names -> Names -> Expr -> Names
expr locals used e =
  let walk = expr locals
      call fn args = foldl walk (walk used fn) args
  in case e of
    Identifier _ name -> reference locals used name
    Call _ fn _ args -> call fn args
    Member _ obj _ -> walk used obj
    Conditional _ cond yes no -> walk (walk (walk used cond) yes) no
    Arrow _ _ ps _ _ body -> functionBody locals used ps body
    -- ...
```

Add a new AST node and PureScript flags every pass that needs updating. Because `expr` returns plain `Names` rather than `Effect`, no hidden mutation or file I/O can slip into the analysis.

## Try the prototype

The [build guide](BUILDING.md) walks you through compiling a [two-module TypeScript project](examples/invoice) and running the resulting JavaScript. The expected output is `42 EUR`.

See the [latest compatibility checks](bench/PROGRESS.md#compatibility) and [full benchmarks](bench/RESULTS.md).
