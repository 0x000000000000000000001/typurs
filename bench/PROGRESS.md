# Step 6.7: All Tier 1 projects & Credo Web under 1.00x vs TS7, Full Credo at 1.01x

Build `c5866496` (matched Fat LTO + out-of-sample PGO, `--no-auto-par`) brings all three Tier 1 real-world pure TypeScript projects decisively ahead of TypeScript 7 with `exactDiagnosticParity: true` (`hono-core` `60.73 ms` vs `89.29 ms`, `0.68x`, `-32.0%`; `zod-src` `70.25 ms` vs `78.96 ms`, `0.89x`, `-11.0%`; `date-fns-core` `120.25 ms` vs `129.97 ms`, `0.93x`, `-7.5%`), extends **Credo Web** to `-27%` ahead of TypeScript 7 (`21.33 ms` / `20.31 ms` vs `29.06 ms` / `27.92 ms`, `0.73x`), brings **Full Credo** to `89.51 ms` / `84.68 ms` vs `87.95 ms` / `83.62 ms` (`1.01x`–`1.02x`, cutting mimalloc peak memory by `-13.3 MiB` from `339.6 MiB` to `326.3 MiB` in the paired comparison against `289b5b2a`), speeds `500 modules · minimal` to `64.08 ms` / `64.85 ms` (`0.72x`–`0.73x`, `-27%`), reduces Rust FFI further to `5,409 / 5,450` LOC (`0` internal `purust` leaks), and preserves `4,850 / 4,923` (`98.5%`) standalone compatibility, `742 / 742` (`100.0%`) multi-file projects, `3 / 3` Tier 1 exact diagnostic parity, and `6,002 / 6,002` byte-for-byte Node/Rust parity.

Key general improvements in idiomatic PureScript (`src/Typurs/`) and build configuration:

- **Tier 1 algorithmic & checker speedups (`hono-core` `449 -> 61 ms`, `zod-src` `1021 -> 70 ms`, `date-fns-core` `183 -> 120 ms`)**: parallel dependency-wave seeding of cacheable `typeof`-queried `const` initializers (`CheckForkSeeds` in `Checker.purs`/`Compiler.purs`), sink-file deferral of unreferenced arrows and functions (`deferSink`), un-capped `bodyWeight` with largest-processing-time-first (`LPT`) side-task scheduling in `parDagFork`, and general structural/type-checking memoization and scope improvements.
- **Discovery, demand, and cyclic SCC parallelism (`Compiler.purs`, `Demand.purs`, `Graph.purs`, `Cycles.purs`)**: chunked parallel resolution of `/// <reference>` directives (`ExploreRefChunk`) and `LazyAmbient` `importedSpecs` during `discoverReachable`, dynamic lazy ambient guard scanning, deferred post-nonG pure ambient loading (`extAmbientPost`), fixed `preCombined` Phase B+C DAG prediction (`HIT` across all 378 nodes on Full Credo), `ST`-backed `Graph.feedbackOrder` with forward-DAG Round 1 & minimal Round 2 convergence for large cyclic SCCs, single-pass `Cycles.diffSurface`, and `--no-auto-par` to avoid redundant thread-pool contention alongside `typurs-pool`.
- **Tier 1 pure TypeScript exact diagnostic parity (`bench/results/real-projects-tier1.json`)**: `hono-core` (`3` vs `3` exact diagnostics, `60.73 ms` vs `89.29 ms`, `0.68x`), `zod-src` (`0` vs `0` diagnostics, `70.25 ms` vs `78.96 ms`, `0.89x`), and `date-fns-core` (`0` vs `0` diagnostics, `120.25 ms` vs `129.97 ms`, `0.93x`), all in 100% deterministic default mode.

[Full benchmark suite for `c5866496`](RESULTS.md) · [Run the comparisons](README.md)

## Repeated measurements

With minimal libraries, typurs finished ahead of TypeScript 7 in both series on `2,500 mapped properties` (`-39.0%`), `35 upstream enum modules` (`-34.5%` / `-35.2%`), `500 modules · minimal` (`-27.9%` / `-27.0%`), `@stablelib/int` (`-24.9%` / `-22.3%`), `512 filtered fields` (`-20.7%` / `-18.6%`), and `@stablelib/binary` (`-8.5%` / `-7.3%`). With installed dependencies and default libraries, **Credo Web** finished `27%` faster than TypeScript 7 (`21.33 ms` / `20.31 ms` vs `29.06 ms` / `27.92 ms`), and **Full Credo** reached `89.51 ms` / `84.68 ms` vs `87.95 ms` / `83.62 ms` (`1.01x`–`1.02x`).

Times are medians in milliseconds. Bold marks the lower median where the compilers used the same minimal libraries. Each series uses ten fresh processes per compiler, or five for Credo.

| Workload | typurs A | TS7 A | typurs B | TS7 B |
| --- | ---: | ---: | ---: | ---: |
| 500 modules · minimal | **64.08** | 88.89 | **64.85** | 88.84 |
| @stablelib/int | **5.88** | 7.83 | **5.83** | 7.51 |
| @stablelib/binary | **9.14** | 9.99 | **8.52** | 9.19 |
| compare-versions | 10.21 | **9.69** | 10.62 | **10.05** |
| 500 modules · default | 64.63 | 100.50 | 64.18 | 98.33 |
| Credo · default | 89.51 | 87.95 | 84.68 | 83.62 |

See the samples and controls for npm [A](results/npm-sources.json) and [B](results/npm-sources-repeat.json), synthetic modules [A](results/current/emit-500.json) and [B](results/current/emit-500-repeat.json), Credo Web [A](results/credo-web.json) and [B](results/credo-web-repeat.json), Credo [A](results/credo-check.json) and [B](results/credo-check-repeat.json), and Tier 1 real-world projects ([`real-projects-tier1.json`](results/real-projects-tier1.json)). The compilers use different built-in libraries in the default configuration. See the [Credo coverage limits](RESULTS.md#full-credo-project).

A [paired comparison](results/credo-pair.json) alternates build `289b5b2a` and build `c5866496` on Credo with mimalloc peak memory stats. Each series starts with a different build.

| Build | A (ms) | B (ms) | A peak (MiB) | B peak (MiB) |
| --- | ---: | ---: | ---: | ---: |
| `289b5b2a` | 134.77 | 125.04 | 339.6 | 339.9 |
| `c5866496` | 120.97 | 118.05 | 326.3 | 326.2 |

## Compatibility

The compilers agree on which inputs to accept (0 false acceptances, 0 false rejections). On rejected inputs we compare exit status, TS codes, and UTF-16 positions. The [comparison against `289b5b2a`](results/recent-progress.json) confirms 0 regressions across all 4,923 files, and the [comparison against `6954a9af`](results/progress.json) records 313 newly matching files and zero regressions.

| Strict ESNext | Tested | Accepted | Matching rejections | Total matches | Different diagnostics |
| --- | ---: | ---: | ---: | ---: | ---: |
| Files | 4,923 | 1,851 | 2,999 | 4,850 (98.5%) | 73 |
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

The [run record](results/reruns.json) identifies the native executable (`c5866496`), the sorted source manifest SHA-256 across `src/`, and the TypeScript 7.1.0-dev reference. The same PureScript code on Node produced identical diagnostics, JavaScript, source maps, and declarations on the [two-host check](RESULTS.md#the-same-compiler-on-two-hosts) across 6,002 inputs and 2,182 emitted programs.

```sh
node tools/showcase.mjs --recorded
node bench/verify.mjs --local --upstream --npm-sources
node tools/gen-readme-charts.mjs --check
node --stack_size=7168 tools/compare-hosts.mjs --emit
node tools/npm-sources.mjs --bench 10
node bench/check.mjs 20 10 500 --emit
node tools/credo-project.mjs --bench 5
node tools/credo-pair.mjs bin/typurs-289b5b2a
node bench/real-projects.mjs bench --projects date-fns-core,hono-core,zod-src --runs 5 --warmup 1
```
