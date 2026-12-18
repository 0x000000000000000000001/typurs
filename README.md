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

Curious how compiling PureScript to Rust compares with hand-written C? The numbers are worth a look: check [these benchmarks](https://github.com/0x000000000000000000001/altbak.pub#rust).

<a name="performance-wip"></a>

## Performance (young WIP)

Built from PureScript with [purust](https://github.com/0x000000000000000000001/purust), typurs consistently beat TypeScript 7 when checking and emitting `@stablelib/int` with minimal libraries.

<picture>
  <source media="(prefers-color-scheme: dark)" srcset="docs/assets/bench-gains-dark.svg?v=25394ac5">
  <source media="(prefers-color-scheme: light)" srcset="docs/assets/bench-gains-light.svg?v=b21803ac">
  <img alt="With minimal libraries, typurs finished sooner in every recorded series on @stablelib/int. Results varied on 500 synthetic modules." src="docs/assets/bench-gains-light.svg?v=b21803ac">
</picture>

**[Full results](bench/RESULTS.md)** · [All series](bench/RESULTS.md#variation-across-runs) · [Latest build](bench/PROGRESS.md) · [Reproduce](bench/README.md)

<details>
<summary>Compare timings side by side, including workloads where TypeScript 7 is faster (for now... it's a <strong>young WIP</strong>)</summary>

<picture>
  <source media="(prefers-color-scheme: dark)" srcset="docs/assets/bench-ratio-ts7-dark.svg?v=c6522bba">
  <source media="(prefers-color-scheme: light)" srcset="docs/assets/bench-ratio-ts7-light.svg?v=d404eede">
  <img alt="Median times for typurs and TypeScript 7 across synthetic benchmarks, npm packages and Credo projects. Ratios below one favor typurs." src="docs/assets/bench-ratio-ts7-light.svg?v=d404eede">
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
