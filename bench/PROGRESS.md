# Milestone 4: Credo Web 25% faster than TS7, Full Credo at 86.7 ms, Phase 4 `.d.ts` parity, and Tier 1 pure TS projects

Build `ae6a9766` (Milestone 4, matched Fat LTO + out-of-sample PGO) cuts Full Credo check time almost in half from `162.92 ms` (`daa48db5`) to **`89.39 ms` / `86.71 ms`** (`1.06x` / `1.03x` vs TypeScript 7 `84.04 ms` / `84.44 ms`, **15.5x faster** than `054299c0` at `1,342 ms`, retiring 25% fewer instructions than TS7), pushes **Credo Web** past TypeScript 7 at **`19.96 ms` / `19.91 ms`** vs `26.56 ms` / `26.95 ms` (**`-24.9%` / `-26.1%`** faster than TS7, `86.8 MiB` RSS), puts **all three npm packages** and **500 modules** ahead of TS7 in every series (`10/10` on both `@stablelib/int` and `500 modules`), reaches **`4,850 / 4,923` (`98.5%`)** standalone compatibility with **0 regressions**, cuts explicit `.d.ts` unilateral rejections from **`36` to `2`**, and achieves **`exactDiagnosticParity: true`** on all three Tier 1 modern strict ESNext pure TypeScript repositories (`date-fns-core`, `hono-core`, `zod-src`).

Key improvements in PureScript and `purust`:

- **General `purust` runtime, arena, and codegen passes (`htdocs/purust`)**: default `PhaseArena` record allocation under `--threaded`, `PerceusPtr` arrays, `BatchStrInsert`, `CellLock` TTAS, short-circuit let sinking (`sinkShortCircuitLets`), and reproducible matched Fat LTO + out-of-sample PGO builds (`tools/build-pgo.sh`, `tools/train-pgo.mjs`).
- **Phase 4 `.d.ts` parity (`src/Typurs/Declarations.purs`)**: reduced unilateral rejections on explicit declarations from `36` to `2` (`0` on standalone exports, `0` on 742 projects, `0` `invalidDeclaration` across all three suites; 1 reference failure on `compiler/fakeInfinity2.ts` where TS7 emits invalid `Infinity` while typurs emits valid `1e999`), and cut project declaration differences from `29` to `20` (`+10` newly matching trees).
- **Tier 1 pure TypeScript exact diagnostic parity (`bench/results/real-projects-tier1.json`)**: `date-fns-core` (`0` vs `0` diagnostics, `215.92 ms` vs `128.01 ms`), `hono-core` (`3` vs `3` exact diagnostics, `467.48 ms` vs `86.50 ms`), and `zod-src` (`0` vs `0` diagnostics, `984.93 ms` vs `77.77 ms`), all in 100% deterministic default mode with zero corpus regressions and `6,002 / 6,002` byte-for-byte Node/Rust parity.

[Full benchmark suite for `ae6a9766`](RESULTS.md) · [Run the comparisons](README.md)

## Repeated measurements

With minimal libraries, typurs finished ahead of TypeScript 7 in both series on all three npm packages (`@stablelib/int` `-24.5%` / `-25.7%`, `@stablelib/binary` `-12.3%` / `-12.5%`, `compare-versions` `-3.3%` / `-3.3%`), `2,500 mapped properties` (`-39.6%` / `-41.2%`), `512 filtered fields` (`-22.7%` / `-26.6%`), `35 upstream enum modules` (`-24.9%` / `-23.0%`), `500 modules · minimal` (`-14.1%` / `-14.3%`, faster in `10/10` series), and `35 linked modules` (`-6.9%` / `-5.8%`). With installed dependencies and default libraries, **Credo Web** finished `24.9%` / `26.1%` faster than TypeScript 7 (`19.96 ms` / `19.91 ms` vs `26.56 ms` / `26.95 ms`), and **Full Credo** reached `89.39 ms` / `86.71 ms` vs `84.04 ms` / `84.44 ms`.

Times are medians in milliseconds. Bold marks the lower median where the compilers used the same minimal libraries. Each series uses ten fresh processes per compiler, or five for Credo.

| Workload | typurs A | TS7 A | typurs B | TS7 B |
| --- | ---: | ---: | ---: | ---: |
| @stablelib/int | **4.82** | 6.38 | **5.37** | 7.23 |
| 500 modules · minimal | **76.77** | 89.33 | **75.58** | 88.14 |
| @stablelib/binary | **7.57** | 8.63 | **7.32** | 8.37 |
| compare-versions | **8.60** | 8.89 | **8.11** | 8.39 |
| 500 modules · default | 44.49 | 100.92 | 47.19 | 96.47 |
| Credo · default | 89.39 | 84.04 | 86.71 | 84.44 |

See the samples and controls for npm [A](results/npm-sources.json) and [B](results/npm-sources-repeat.json), synthetic modules [A](results/current/emit-500.json) and [B](results/current/emit-500-repeat.json), Credo Web [A](results/credo-web.json) and [B](results/credo-web-repeat.json), Credo [A](results/credo-check.json) and [B](results/credo-check-repeat.json), and Tier 1 real-world projects ([`real-projects-tier1.json`](results/real-projects-tier1.json)). The compilers use different built-in libraries in the default configuration. See the [Credo coverage limits](RESULTS.md#full-credo-project).

A [paired comparison](results/credo-pair.json) alternates build `daa48db5` and build `ae6a9766` on Credo with mimalloc peak memory stats. Each series starts with a different build. Build `ae6a9766` cuts instrumented Credo runtime by ~40% over `daa48db5` in both series (and >11x over `054299c0`).

| Build | A (ms) | B (ms) | A peak (MiB) | B peak (MiB) |
| --- | ---: | ---: | ---: | ---: |
| `daa48db5` | 191.69 | 195.42 | 254.8 | 255.5 |
| `ae6a9766` | 117.59 | 116.19 | 320.6 | 320.5 |

## Compatibility

The compilers agree on which inputs to accept (0 false acceptances, 0 false rejections). On rejected inputs we compare exit status, TS codes, and UTF-16 positions. The [comparison against `daa48db5`](results/recent-progress.json) records 3 newly matching files and zero regressions, and the [comparison against `6954a9af`](results/progress.json) records 313 newly matching files and zero regressions.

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
| --- | ---: | ---: |
| typurs, in the order `base.f`, `child.f` | `Base`, `Child` | `Base`, `Child` |
| TypeScript 7, in the same order | `Base`, `Base` | `Child`, `Child` |

Typurs keeps each receiver distinct. In the upstream mapped type example this makes `outer.log(100)` assignable to `typeof b` in a client of the typurs declarations. Both readers report TS2322 against the TypeScript declarations.

## Reproduce

The [run record](results/reruns.json) identifies the native executable (`ae6a9766`), the sorted source manifest SHA-256 across `src/`, and the TypeScript 7.1.0-dev reference. The same PureScript code on Node produced identical diagnostics, JavaScript, source maps, and declarations on the [two-host check](RESULTS.md#the-same-compiler-on-two-hosts) across 6,002 inputs and 2,182 emitted programs.

```sh
node tools/showcase.mjs --recorded
node bench/verify.mjs --local --upstream --npm-sources
node tools/gen-readme-charts.mjs --check
node --stack_size=7168 tools/compare-hosts.mjs --emit
node tools/npm-sources.mjs --bench 10
node bench/check.mjs 20 10 500 --emit
node tools/credo-project.mjs --bench 5
node tools/credo-pair.mjs bin/typurs-daa48db5
node bench/real-projects.mjs bench --projects date-fns-core,hono-core,zod-src --runs 5 --warmup 1
```
