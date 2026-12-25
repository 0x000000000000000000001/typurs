# Step 7.1: Tier 2 real-world parity (`drizzle-orm`), all Tier 1 <= 1.00x, and -13 MiB Credo RSS

Build `a982ce04` (matched Fat LTO + out-of-sample PGO, `--no-auto-par`) adds **Tier 2** pure TypeScript real-world parity on **`drizzle-orm`** (`15454dbe`, `exactDiagnosticParity: true` with `32` vs `32` exact diagnostics at `4,074.98 ms` and `2,198.1 MiB` RSS vs `737.36 ms` / `1,151.0 MiB` on TS7, an 11.8x speedup and -48.5% peak RSS reduction from the initial `47.90 s` / `4,265 MiB` baseline), pushes **`hono-core`** to `51.22 ms` vs `89.90 ms` (`0.57x`, `-43.0%`), keeps **`date-fns-core`** (`128.47 ms` vs `129.49 ms`, `0.99x`) and **`zod-src`** (`81.29 ms` vs `81.40 ms`, `1.00x`) under `1.00x`, improves **Credo Web** to `21.78 ms` / `21.02 ms` vs `28.79 ms` / `28.30 ms` (`0.76x` / `0.74x`, and `78.7 MiB` RSS vs `79.5 MiB` on TS7), cuts **Full Credo** peak memory by another `-13.2 MiB` (`326.5 -> 313.3 MiB` in the paired comparison against `c5866496`, `313.1 MiB` in `credo-rss`), halves `96 records, indexed payloads` (`30.68 -> 17.95 ms`), advances standalone corpus parity to **`4,851 / 4,923`** (`98.5%`, `+1` new match on `compiler/reactReduxLikeDeferredInferenceAllowsAssignment.ts`, `0` regressions) and standalone declaration rejection parity to `333 / 352` (`+1`), keeps Rust FFI at `5,409 / 5,450` LOC (`0` internal `purust` leaks), and preserves `742 / 742` (`100.0%`) multi-file projects, `4 / 4` real projects with `exactDiagnosticParity: true`, and `6,002 / 6,002` byte-for-byte Node/Rust parity.

Key general improvements in idiomatic PureScript (`src/Typurs/`):

- **Tier 2 type-system completeness and scaling (`drizzle-orm`, `test/tier2-compatibility.mjs`)**: TS7-aligned variance probing (`Structural.purs`: only probe deferred conditional type aliases, resolving concrete instantiations directly; `Required`/`Partial`/`Readonly` variance; `void` return covariance), erased generic method overload checks (`ClassOverloads.purs`), two-pass union type-predicate narrowing matching TS7 `getNarrowedTypeWorker` (`Scope.purs`), `Extract<K, string>` preservation for `for...in` over generic mapped types (`Iteration.purs` + `Types.purs`), active-pair cycle guard in `Conditional.inferPattern`, targeted module augmentation tracking active stack entries (`Compiler.purs`), and structural signature weight scheduling for deferred method bodies (`Classes.purs`).
- **Tier 1 & Tier 2 pure TypeScript exact diagnostic parity (`bench/results/real-projects-tier1.json`, `bench/results/real-projects-tier2.json`)**: `hono-core` (`3` vs `3`, `51.22 ms` vs `89.90 ms`, `0.57x`), `date-fns-core` (`0` vs `0`, `128.47 ms` vs `129.49 ms`, `0.99x`), `zod-src` (`0` vs `0`, `81.29 ms` vs `81.40 ms`, `1.00x`), and `drizzle-orm` (`32` vs `32`, `4,074.98 ms` vs `737.36 ms`, `2,198.1 MiB` vs `1,151.0 MiB`), all in 100% deterministic default mode.

[Full benchmark suite for `a982ce04`](RESULTS.md) · [Run the comparisons](README.md)

## Repeated measurements

With minimal libraries, typurs finished ahead of TypeScript 7 in both series on `2,500 mapped properties` (`-40.2%` / `-39.7%`), `35 upstream enum modules` (`-32.5%` / `-33.3%`), `@stablelib/int` (`-23.8%` / `-27.3%`), `500 modules · minimal` (`-22.4%` / `-22.2%`), `512 filtered fields` (`-21.1%` / `-20.0%`), and `@stablelib/binary` (`-8.7%` / `-16.8%`). With installed dependencies and default libraries, **Credo Web** finished `24%` to `26%` faster than TypeScript 7 (`21.78 ms` / `21.02 ms` vs `28.79 ms` / `28.30 ms`, with lower peak RSS at `78.7 MiB` vs `79.5 MiB`), and **Full Credo** ran at `95.82 ms` / `97.89 ms` vs `87.14 ms` / `85.54 ms` (`313.1 MiB` RSS).

Times are medians in milliseconds. Bold marks the lower median where the compilers used the same minimal libraries. Each series uses ten fresh processes per compiler, or five for Credo.

| Workload | typurs A | TS7 A | typurs B | TS7 B |
| --- | ---: | ---: | ---: | ---: |
| @stablelib/int | **5.45** | 7.15 | **5.12** | 7.04 |
| 500 modules · minimal | **69.92** | 90.16 | **70.02** | 90.00 |
| @stablelib/binary | **8.48** | 9.29 | **8.82** | 10.60 |
| compare-versions | 8.90 | **8.71** | **8.90** | 8.92 |
| 500 modules · default | 68.65 | 95.93 | 70.00 | 99.17 |
| Credo · default | 95.82 | 87.14 | 97.89 | 85.54 |

See the samples and controls for npm [A](results/npm-sources.json) and [B](results/npm-sources-repeat.json), synthetic modules [A](results/current/emit-500.json) and [B](results/current/emit-500-repeat.json), Credo Web [A](results/credo-web.json) and [B](results/credo-web-repeat.json), Credo [A](results/credo-check.json) and [B](results/credo-check-repeat.json), Tier 1 real-world projects ([`real-projects-tier1.json`](results/real-projects-tier1.json)), and Tier 2 real-world projects ([`real-projects-tier2.json`](results/real-projects-tier2.json)). The compilers use different built-in libraries in the default configuration. See the [Credo coverage limits](RESULTS.md#full-credo-project).

A [paired comparison](results/credo-pair.json) alternates build `c5866496` and build `a982ce04` on Credo with mimalloc peak memory stats. Each series starts with a different build.

| Build | A (ms) | B (ms) | A peak (MiB) | B peak (MiB) |
| --- | ---: | ---: | ---: | ---: |
| `c5866496` | 118.84 | 118.89 | 326.5 | 326.6 |
| `a982ce04` | 126.31 | 126.24 | 313.3 | 313.5 |

## Compatibility

The compilers agree on which inputs to accept (0 false acceptances, 0 false rejections). On rejected inputs we compare exit status, TS codes, and UTF-16 positions. The [comparison against `c5866496`](results/recent-progress.json) records 1 newly matching file (`compiler/reactReduxLikeDeferredInferenceAllowsAssignment.ts`) and 0 regressions across all 4,923 files, and the [comparison against `6954a9af`](results/progress.json) records 314 newly matching files and zero regressions.

| Strict ESNext | Tested | Accepted | Matching rejections | Total matches | Different diagnostics |
| --- | ---: | ---: | ---: | ---: | ---: |
| Files | 4,923 | 1,851 | 3,000 | 4,851 (98.5%) | 72 |
| Projects | 742 | 267 | 475 | 742 (100.0%) | 0 |

The [standalone](results/current/corpus.json) and [project](results/projects-current.json) JavaScript comparisons preserve 100% normalized match on every shared success (0 `different`, 0 `invalidJs`).

### Declarations

TypeScript could import both declaration files on every shared emission in the standalone sample (`0` `invalidDeclaration`) and on 208 of 209 shared emissions in the explicit sample (`0` `invalidDeclaration`, `1` `invalidReference` on `compiler/fakeInfinity2.ts` where TS7 emits invalid `Infinity`). Empty pairs contain only the module marker. The last column counts differences that survive reprinting.

| Declaration sample | Tested | Both rejected | Only typurs rejected | Imported pairs | Empty pairs | Different |
| --- | ---: | ---: | ---: | ---: | ---: | ---: |
| Standalone exports | 578 | 352 | 0 | 226 | 103 | 13 |
| Explicit request | 355 | 144 | 2 | 208 | 157 | 9 |

The [standalone](results/declarations.json), [explicit](results/explicit-declarations.json), and [project](results/project-declarations.json) declaration reports are verified in [RESULTS.md](RESULTS.md#declaration-files).

### Why the receiver matters

In [this test](../test/receiver-inference.mjs) a base class and a subclass share a generic function created by a factory. When the property type is inferred, the pinned TypeScript compiler can use the first receiver for both calls. With an explicit signature both compilers agree.

| Inferred result | Base first | Child first |
| --- | --- | --- |
| typurs, in the order `base.f`, `child.f` | `Base`, `Child` | `Base`, `Child` |
| TypeScript 7, in the same order | `Base`, `Base` | `Child`, `Child` |

Typurs keeps each receiver distinct. In the upstream mapped type example this makes `outer.log(100)` assignable to `typeof b` in a client of the typurs declarations. Both readers report TS2322 against the TypeScript declarations.

## Reproduce

The [run record](results/reruns.json) identifies the native executable (`a982ce04`), the sorted source manifest SHA-256 across `src/`, and the TypeScript 7.1.0-dev reference. The same PureScript code on Node produced identical diagnostics, JavaScript, source maps, and declarations on the [two-host check](RESULTS.md#the-same-compiler-on-two-hosts) across 6,002 inputs and 2,182 emitted programs.

```sh
node tools/showcase.mjs --recorded
node bench/verify.mjs --local --upstream --npm-sources
node tools/gen-readme-charts.mjs --check
node --stack_size=7168 tools/compare-hosts.mjs --emit
node tools/npm-sources.mjs --bench 10
node bench/check.mjs 20 10 500 --emit
node tools/credo-project.mjs --bench 5
node tools/credo-pair.mjs bin/typurs-c5866496
node bench/real-projects.mjs bench --projects date-fns-core,hono-core,zod-src --runs 5 --warmup 1
node bench/real-projects.mjs bench --projects drizzle-orm --runs 5 --warmup 1
```
