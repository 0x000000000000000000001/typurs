# Step 7.2 closed: `microsoft/vscode` (`371/371` exact parity, `1.03x` wall, `-1,930 MiB` RSS), `drizzle-orm` `0.62x`, `date-fns-core` `0.66x`, `hono-core` `0.43x`, `zod-src` `0.80x`

Build `96a54668` (matched Fat LTO + out-of-sample PGO, `--no-auto-par`) closes Step `7.2` by bringing Tier 3 pure TypeScript flagship **`microsoft/vscode`** (`9cf0128b`, 5,519 files, ~1.9M LOC) to **`exactDiagnosticParity: true`** (**`371` vs `371`** exact diagnostics, codes, files, and UTF-16 positions) at **`5,272.26 ms`** median wall time (best sample `5,049.13 ms`) vs `5,126.41 ms` on TS7 (**`1.03x`**) while cutting peak RSS by **`-1,929.9 MiB` (`-27.2%`, `0.73x`)** (`5,163.5 MiB` vs `7,093.4 MiB` on TS7). The same general compiler passes in `typurs` and `purust` (`06674a5`) also dramatically accelerate every Tier 1 and Tier 2 real-world repository (all `5 / 5` `exactDiagnosticParity: true` in 100% deterministic default mode): **`hono-core`** at **`41.23 ms`** vs `96.02 ms` (**`0.43x`**, `-57.1%`), **`drizzle-orm`** at **`457.88 ms`** vs `738.44 ms` (**`0.62x`**, `-38.0%`, and `943.3 MiB` vs `1,161.1 MiB` RSS, `-18.8%` below TS7), **`date-fns-core`** at **`84.01 ms`** vs `127.75 ms` (**`0.66x`**, `-34.2%`), and **`zod-src`** at **`68.24 ms`** vs `85.35 ms` (**`0.80x`**, `-20.0%`). **Credo Web** runs 14% faster than TypeScript 7 (`25.33 ms` / `25.69 ms` vs `29.62 ms` / `29.99 ms`, `0.86x`), and **Full Credo** speeds up by **24% to 26%** vs `2d0d67b4` in paired runs (`107.24 / 98.47 ms` vs `145.10 / 130.12 ms`). Standalone corpus parity improves by **+5** agreements to **`4,856 / 4,923`** (`98.6%`, `0` lost, `0` newly missing; missing `248 -> 235`, extra `234 -> 179`), multi-file projects remain **`742 / 742`** (`100.0%`), Rust FFI drops further to **`5,345 / 5,450`** LOC across 6 files (`0` internal `purust` leaks), and Node/Rust two-host parity holds at **`6,002 / 6,002`** byte-for-byte (`2,183` emitting programs).

Key general improvements in idiomatic PureScript (`src/Typurs/`) and `purust` (`06674a5`):

- **Tier 3 scale & VSCode exact diagnostic parity (`Checker.purs`, `Calls.purs`, `Classes.purs`, `Operators.purs`, `Qualification.purs`, `Declarations.purs`, `Compiler.purs`, `Ambient.purs`)**: Complete `exactDiagnosticParity: true` (`371/371`) on `microsoft/vscode` (`9cf0128b`), alongside +5 newly agreeing upstream corpus files (`4,856 / 4,923`), zero declaration regressions across all three `.d.ts` suites, and portable DAG sharing/memoization (`Types.purs`, `Conditional.purs`, `Validation.purs`) eliminating exponential JS-host re-walks.
- **Pipeline, memoization, and runtime speedups (`Compiler.purs`, `Memo.rs`, `Parallel.rs`, `NameIndex.rs`, `purust` `06674a5`)**: Reusable ambient `globalNames`, zero-alloc dotted `lookupType`, direct `DefProbe` lookup, `DAG_PUB_GEN` negative cache, 64B `DefPayload`, unrolled `hash_str_bytes`, zero-copy `Arc` `Obs`, hybrid worker scaling, and `purust` borrowed `GetCtorField`/closed-record field passing at `__vborrow` calls.
- **All 5 real-world pure TypeScript repositories (`real-projects-tier1.json`, `real-projects-tier2.json`, `real-projects-tier3.json`)**: `hono-core` (`3` vs `3`, `41.23 ms` vs `96.02 ms`, `0.43x`), `drizzle-orm` (`32` vs `32`, `457.88 ms` vs `738.44 ms`, `0.62x`, `943.3 MiB` vs `1,161.1 MiB` RSS), `date-fns-core` (`0` vs `0`, `84.01 ms` vs `127.75 ms`, `0.66x`), `zod-src` (`0` vs `0`, `68.24 ms` vs `85.35 ms`, `0.80x`), and `vscode` (`371` vs `371`, `5,272.26 ms` vs `5,126.41 ms`, `1.03x`, `5,163.5 MiB` vs `7,093.4 MiB` RSS).

[Full benchmark suite for `96a54668`](RESULTS.md) · [Run the comparisons](README.md)

## Repeated measurements

With minimal libraries, typurs finished ahead of TypeScript 7 in both series on `35 upstream enum modules` (`-30.7%` / `-30.5%`), `500 modules · minimal` (`-30.8%` / `-28.9%`, faster in `10 / 10` series), `2,500 mapped properties` (`-26.6%` / `-27.1%`), `512 filtered fields` (`-18.4%` / `-18.8%`), `@stablelib/int` (`-15.3%` / `-16.8%`, faster in `10 / 10` series), and `@stablelib/binary` (`-11.7%` / `-13.3%`). With installed dependencies and default libraries, **Credo Web** finished `14%` faster than TypeScript 7 (`25.33 ms` / `25.69 ms` vs `29.62 ms` / `29.99 ms`, `0.86x`), and **Full Credo** ran at `101.72 ms` / `101.03 ms` vs `91.89 ms` / `87.73 ms` (`1.11x` / `1.15x`).

Times are medians in milliseconds. Bold marks the lower median where the compilers used the same minimal libraries. Each series uses ten fresh processes per compiler, or five for Credo.

| Workload | typurs A | TS7 A | typurs B | TS7 B |
| --- | ---: | ---: | ---: | ---: |
| 500 modules · minimal | **60.94** | 88.00 | **61.45** | 86.46 |
| @stablelib/int | **6.11** | 7.21 | **6.53** | 7.85 |
| @stablelib/binary | **8.07** | 9.13 | **8.32** | 9.59 |
| compare-versions | **9.28** | 9.29 | 9.84 | **9.05** |
| 500 modules · default | 63.05 | 98.35 | 60.12 | 99.40 |
| Credo · default | 101.72 | 91.89 | 101.03 | 87.73 |

See the samples and controls for npm [A](results/npm-sources.json) and [B](results/npm-sources-repeat.json), synthetic modules [A](results/current/emit-500.json) and [B](results/current/emit-500-repeat.json), Credo Web [A](results/credo-web.json) and [B](results/credo-web-repeat.json), Credo [A](results/credo-check.json) and [B](results/credo-check-repeat.json), Tier 1 real-world projects ([`real-projects-tier1.json`](results/real-projects-tier1.json)), Tier 2 real-world projects ([`real-projects-tier2.json`](results/real-projects-tier2.json)), and Tier 3 real-world projects ([`real-projects-tier3.json`](results/real-projects-tier3.json)). The compilers use different built-in libraries in the default configuration. See the [Credo coverage limits](RESULTS.md#full-credo-project).

A [paired comparison](results/credo-pair.json) alternates build `2d0d67b4` and build `96a54668` on Credo with mimalloc peak memory stats. Each series starts with a different build.

| Build | A (ms) | B (ms) | A peak (MiB) | B peak (MiB) |
| --- | ---: | ---: | ---: | ---: |
| `2d0d67b4` | 145.10 | 130.12 | 319.8 | 319.8 |
| `96a54668` | 107.24 | 98.47 | 365.8 | 364.9 |

## Compatibility

The compilers agree on which inputs to accept (0 false acceptances, 0 false rejections). On rejected inputs we compare exit status, TS codes, and UTF-16 positions. The [comparison against `2d0d67b4`](results/recent-progress.json) records **5 newly matching files**, 0 regressions, and 0 newly missing diagnostics across all 4,923 files (missing diagnostics `248 -> 235`, extra `234 -> 179`), and the [full comparison](results/progress.json) records the same verified progression from `2d0d67b4`.

| Strict ESNext | Tested | Accepted | Matching rejections | Total matches | Different diagnostics |
| --- | ---: | ---: | ---: | ---: | ---: |
| Files | 4,923 | 1,851 | 3,005 | 4,856 (98.6%) | 67 |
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

The [run record](results/reruns.json) identifies the native executable (`96a54668`), the sorted source manifest SHA-256 across `src/`, and the TypeScript 7.1.0-dev reference. The same PureScript code on Node produced identical diagnostics, JavaScript, source maps, and declarations on the [two-host check](RESULTS.md#the-same-compiler-on-two-hosts) across 6,002 inputs and 2,183 emitted programs.

```sh
node tools/showcase.mjs --recorded
node bench/verify.mjs --local --upstream --npm-sources
node tools/gen-readme-charts.mjs --check
node --stack_size=7168 tools/compare-hosts.mjs --emit
node tools/npm-sources.mjs --bench 10
node bench/check.mjs 20 10 500 --emit
node tools/credo-project.mjs --bench 5
node tools/credo-pair.mjs bin/typurs-2d0d67b4
node bench/real-projects.mjs bench --projects date-fns-core,hono-core,zod-src --runs 5 --warmup 1
node bench/real-projects.mjs bench --projects drizzle-orm --runs 5 --warmup 1
node bench/real-projects.mjs bench --projects vscode --runs 5 --warmup 1 --timeout 180
```
