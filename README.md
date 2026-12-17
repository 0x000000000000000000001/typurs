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

Curious how compiling PureScript to Rust compares with hand-written, optimized Rust? The numbers are worth a look: check [these benchmarks](https://github.com/0x000000000000000000001/altbak.pub#rust).

<a name="performance-wip"></a>

## Performance (young WIP)

Built from PureScript with [purust](https://github.com/0x000000000000000000001/purust), typurs (already) beats TypeScript 7 on selected workloads with minimal libraries.

<picture>
  <source media="(prefers-color-scheme: dark)" srcset="docs/assets/bench-gains-dark.svg?v=879c8a5b">
  <source media="(prefers-color-scheme: light)" srcset="docs/assets/bench-gains-light.svg?v=bb7a17fe">
  <img alt="Median time saved against TypeScript 7 on workloads where typurs finished sooner in both series with minimal libraries" src="docs/assets/bench-gains-light.svg?v=bb7a17fe">
</picture>

**[Full results](bench/RESULTS.md)** · [Projects with dependencies](bench/RESULTS.md#credo-web-with-dependencies) · [Reproduce the benchmarks](bench/README.md)

<details>
<summary>Compare timings side by side, including workloads where TypeScript 7 is faster (for now... it's a <strong>young WIP</strong>)</summary>

<picture>
  <source media="(prefers-color-scheme: dark)" srcset="docs/assets/bench-ratio-ts7-dark.svg?v=e869dc68">
  <source media="(prefers-color-scheme: light)" srcset="docs/assets/bench-ratio-ts7-light.svg?v=dd999c81">
  <img alt="Median times for typurs and TypeScript 7 across synthetic benchmarks, npm packages and Credo projects. Ratios below one favor typurs." src="docs/assets/bench-ratio-ts7-light.svg?v=dd999c81">
</picture>

</details>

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

**The lead changes. The camera keeps pace.** In this imaginary race, for **our given need** (performance here, but that could be 99.99% reliability, portability... or anything else in another context...): Go led yesterday, Rust leads today, and Foo could take the lead tomorrow. **PureScript is the camera**, and it can focus on the winner every year.

**And the best part? We get to root for everyone.** Any breakthrough in Rust, Go, C, Zig, Blood, or a language nobody has invented yet can make the exact same PureScript codebase faster, leaner, or more portable.

### What would it take to switch?

- **To try Go**, we only need to port four small native modules for low-level tasks like reading files and running work in parallel. [gopurs](https://github.com/0x000000000000000000001/gopurs) then compiles the rest of our PureScript codebase to Go.
- **To target a future language called Foo**, once a PureScript-to-Foo compiler (`purfoo`) exists, we write a few `.foo` files for those same low-level bindings, and `purfoo` translates everything else automatically.

**Same parser. Same type checker. Same JavaScript emitter.**

![typurs two-layer architecture: 100% shared PureScript core over 4 small native modules targeting Go via gopurs, Rust via purust, or a future language Foo](assets/typurs-architecture.png)

We run each build on the same projects, verify that they report the exact same errors and produce the same JavaScript, and let the benchmarks decide.

## Inside the compiler

Today, **over 65 PureScript modules** implement the scanner, parser, type checker, and JavaScript emitter on top of just **4 small Rust FFI files** ([`Parallel.rs`](src/Typurs/Parallel.rs), [`Project.rs`](src/Typurs/Project.rs), [`Scanner.rs`](src/Typurs/Scanner.rs), [`System.rs`](src/Typurs/System.rs)).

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

We're testing typurs against TypeScript 7 one case at a time. See the [compatibility checks and benchmarks](bench/RESULTS.md) for what works, where typurs is faster and where it still falls behind.
