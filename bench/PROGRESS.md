# Step 7.1 closed: `drizzle-orm` faster than TypeScript 7 (`0.97x`, `5.31x` vs `a982ce04`), `hono-core` `0.43x`, and `-826 MiB` RSS

Build `2d0d67b4` (matched Fat LTO + out-of-sample PGO, `--no-auto-par`) closes Step `7.1` by driving **`drizzle-orm`** (`15454dbe`, 1,523 files, `exactDiagnosticParity: true` with `32` vs `32` exact diagnostics) ahead of TypeScript 7 at **`766.91 ms`** median wall time (samples down to `726.40 ms`) vs `793.56 ms` on TS7 (**`0.97x`**, `-3.4%`, and `36.09B` vs `44.78B` instructions retired, `-19.4%`), a **5.31x** speedup and **`-825.8 MiB`** default peak RSS reduction (`2,198.1 -> 1,372.3 MiB`; `~720 MiB` with `PURUST_PHASE_ARENA_MAX_MB=32`, below TS7's `1,141.6 MiB`) compared to `a982ce04`, and **62.5x** faster than the initial `47.90 s` baseline. On Tier 1, **`hono-core`** reaches **`43.57 ms`** vs `100.19 ms` (**`0.43x`**, `-56.5%`), **`date-fns-core`** runs at `148.56 ms` vs `145.78 ms` (`1.02x`; `129.60 ms` vs `130.39 ms` / `0.99x` on the lower-contention pass), and **`zod-src`** runs at `96.75 ms` vs `90.49 ms` (`1.07x`). **Credo Web** finishes 17% to 22% ahead of TypeScript 7 (`26.19 ms` / `26.41 ms` vs `33.70 ms` / `32.01 ms`), and **Full Credo** matches `a982ce04` in paired runs (`158.32 / 141.81 ms` vs `160.54 / 140.23 ms` under host background load; `115.11 ms` vs `117.87 ms` internal time, `4.25B` vs `5.65B` instructions, `319.8 MiB` RSS). Standalone corpus parity stays at **`4,851 / 4,923`** (`98.5%`, `0` regressions), multi-file projects stay at **`742 / 742`** (`100.0%`), real projects stay at **`4 / 4`** `exactDiagnosticParity: true`, Rust FFI drops to **`5,406 / 5,450`** LOC (`0` internal `purust` leaks), and Node/Rust parity stays at **`6,002 / 6,002`** byte-for-byte.

Key general improvements in idiomatic PureScript (`src/Typurs/`):

- **Large cyclic SCC architecture (`Compiler.purs`, `CyclicSeed.purs`, `Checker.purs`, `Classes.purs`, `Namespaces.purs`)**: Parallel cyclic DAG convergence with lightweight `CyclicSeed` pre-seeding, selective dirty-file rechecking (`d1`/`d2` split + `@base#` spine check), `inferOnly` Phase-1 deferral for unannotated factory methods returning annotated or overloaded closures, namespace-merged `Class`/`Function` deferral (`sql/sql.ts` `44.5 ms -> 4.6 ms`) and preliminary runtime-namespace child deferral, cyclic SCC `pendingChecks` forking through `parDagFork` (overlapping all downstream driver files with cyclic pending body checks), `LEAF_PRIO_BASE` scheduling in `Parallel.rs`, and parallel multi-file `pendingFin` finalization.
- **Persistent value seeds, ambient caching, and structural memoization (`Scope.purs`, `Umd.purs`, `Ambient.purs`, `TypeModel.purs`, `Structural.purs`, `Memo.rs`)**: Persistent `Scope.ValueSeed` shared across module files (`-257 MiB` RSS and `-70 ms` on `drizzle-orm`), generalized UMD key pruning, variant-by-variant `Ambient.sameSlot` + cross-thread memoized `Ambient.lookup`, parallel Phase A rebind diff/dirty filtering, `mayReferTo` compound memoization, and `mentionsThis` type flag.
- **Tier 1 & Tier 2 pure TypeScript exact diagnostic parity (`bench/results/real-projects-tier1.json`, `bench/results/real-projects-tier2.json`)**: `drizzle-orm` (`32` vs `32`, `766.91 ms` vs `793.56 ms`, `0.97x`, `1,372.3 MiB` vs `1,141.6 MiB`), `hono-core` (`3` vs `3`, `43.57 ms` vs `100.19 ms`, `0.43x`), `date-fns-core` (`0` vs `0`, `148.56 ms` vs `145.78 ms`, `1.02x`), and `zod-src` (`0` vs `0`, `96.75 ms` vs `90.49 ms`, `1.07x`), all in 100% deterministic default mode.

[Full benchmark suite for `2d0d67b4`](RESULTS.md) · [Run the comparisons](README.md)

## Repeated measurements

With minimal libraries, typurs finished ahead of TypeScript 7 in both series on `2,500 mapped properties` (`-39.2%` / `-35.6%`), `35 upstream enum modules` (`-32.4%` / `-20.5%`), `@stablelib/int` (`-21.8%` / `-28.1%`), `512 filtered fields` (`-18.0%` / `-17.8%`), `500 modules · minimal` (`-17.8%` / `-12.4%`), and `@stablelib/binary` (`-12.7%` / `-4.7%`). With installed dependencies and default libraries, **Credo Web** finished `17%` to `22%` faster than TypeScript 7 (`26.19 ms` / `26.41 ms` vs `33.70 ms` / `32.01 ms`, `87.1 MiB` RSS), and **Full Credo** ran at `121.21 ms` / `115.42 ms` vs `102.70 ms` / `94.68 ms` (`319.8 MiB` RSS).

Times are medians in milliseconds. Bold marks the lower median where the compilers used the same minimal libraries. Each series uses ten fresh processes per compiler, or five for Credo.

| Workload | typurs A | TS7 A | typurs B | TS7 B |
| --- | ---: | ---: | ---: | ---: |
| @stablelib/int | **8.76** | 11.20 | **7.49** | 10.42 |
| 500 modules · minimal | **75.12** | 91.44 | **88.60** | 101.18 |
| @stablelib/binary | **13.67** | 15.66 | **11.44** | 12.00 |
| compare-versions | 10.57 | **9.93** | **13.31** | 13.46 |
| 500 modules · default | 95.16 | 119.73 | 79.52 | 105.95 |
| Credo · default | 121.21 | 102.70 | 115.42 | 94.68 |

See the samples and controls for npm [A](results/npm-sources.json) and [B](results/npm-sources-repeat.json), synthetic modules [A](results/current/emit-500.json) and [B](results/current/emit-500-repeat.json), Credo Web [A](results/credo-web.json) and [B](results/credo-web-repeat.json), Credo [A](results/credo-check.json) and [B](results/credo-check-repeat.json), Tier 1 real-world projects ([`real-projects-tier1.json`](results/real-projects-tier1.json)), and Tier 2 real-world projects ([`real-projects-tier2.json`](results/real-projects-tier2.json)). The compilers use different built-in libraries in the default configuration. See the [Credo coverage limits](RESULTS.md#full-credo-project).

A [paired comparison](results/credo-pair.json) alternates build `a982ce04` and build `2d0d67b4` on Credo with mimalloc peak memory stats. Each series starts with a different build.

| Build | A (ms) | B (ms) | A peak (MiB) | B peak (MiB) |
| --- | ---: | ---: | ---: | ---: |
| `a982ce04` | 160.54 | 140.23 | 313.3 | 313.6 |
| `2d0d67b4` | 158.32 | 141.81 | 320.6 | 319.8 |

## Compatibility

The compilers agree on which inputs to accept (0 false acceptances, 0 false rejections). On rejected inputs we compare exit status, TS codes, and UTF-16 positions. The [comparison against `a982ce04`](results/recent-progress.json) records 0 regressions across all 4,923 files, and the [comparison against `6954a9af`](results/progress.json) records 314 newly matching files and zero regressions.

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

The [run record](results/reruns.json) identifies the native executable (`2d0d67b4`), the sorted source manifest SHA-256 across `src/`, and the TypeScript 7.1.0-dev reference. The same PureScript code on Node produced identical diagnostics, JavaScript, source maps, and declarations on the [two-host check](RESULTS.md#the-same-compiler-on-two-hosts) across 6,002 inputs and 2,182 emitted programs.

```sh
node tools/showcase.mjs --recorded
node bench/verify.mjs --local --upstream --npm-sources
node tools/gen-readme-charts.mjs --check
node --stack_size=7168 tools/compare-hosts.mjs --emit
node tools/npm-sources.mjs --bench 10
node bench/check.mjs 20 10 500 --emit
node tools/credo-project.mjs --bench 5
node tools/credo-pair.mjs bin/typurs-a982ce04
node bench/real-projects.mjs bench --projects date-fns-core,hono-core,zod-src --runs 5 --warmup 1
node bench/real-projects.mjs bench --projects drizzle-orm --runs 5 --warmup 1
```
