# Step 6.6: Zero purust leaks, -26.7% Rust FFI, and purust edge-router merge

Build `289b5b2a` (matched Fat LTO + out-of-sample PGO on merged `purust` `edge`) cuts Rust FFI by 26.7% (`7,429 -> 5,447` LOC, 0 internal `purust_core` / `perceus_ptr` / `Purs_*` / `Record_*` leaks, mechanically enforced by `tools/check-conventions.mjs`), improves `date-fns-core` by 15.2% (`183.17 ms` vs `215.92 ms`) and `hono-core` by 3.9% (`449.40 ms` vs `467.48 ms`), pushes `500 modules · minimal` down to `73.72 ms` / `72.91 ms` (`0.83x` vs TS7), keeps **Credo Web** 23% faster than TypeScript 7 (`21.17 ms` / `21.14 ms` vs `27.45 ms` / `27.32 ms`), keeps **Full Credo** at `89.73 ms` / `89.06 ms`, and preserves `4,850 / 4,923` (`98.5%`) standalone compatibility, `742 / 742` (`100.0%`) multi-file projects, `3 / 3` Tier 1 exact diagnostic parity, and `6,002 / 6,002` byte-for-byte Node/Rust parity.

Key improvements in PureScript and `purust`:

- **Merged `purust` `edge-router` + general fixes (`htdocs/purust`)**: combined `Value = 24B`, `FlatRecords`, `AutoPar`, `AutoGpu`, `PrivateArcAdts`, and `PhaseArena` records; restricted `FlatRecords` array storage to `isFlatArrayRecord` (all-Copy records <= 64B) and excluded short-circuiting `&&`/`||` from `ForkJoinRec`; generalized `Purust.Ffi` for generic `Result<S, Vec<u16>>` and zero-copy `PursString` sub-slice returns; added work-stealing `SyncParBatch` fast-path in `purust-aff`.
- **Idiomatic PureScript & zero-leak FFI cleanup (`src/Typurs/`)**: eliminated all 262 internal `purust` leaks across the 7 leaf `.rs` files, moved structural type hashing into pure PureScript (`Memo.purs`), replaced heap-allocating memo wrappers with inline `InlineAny` storage (`Memo.rs`), enabled zero-copy source storage and sub-slicing (`Scanner.rs`), and enforced all invariants via `tools/check-conventions.mjs` in `make test` and `bench/verify.mjs`.
- **Tier 1 pure TypeScript exact diagnostic parity (`bench/results/real-projects-tier1.json`)**: `date-fns-core` (`0` vs `0` diagnostics, `183.17 ms` vs `121.61 ms`), `hono-core` (`3` vs `3` exact diagnostics, `449.40 ms` vs `86.52 ms`), and `zod-src` (`0` vs `0` diagnostics, `1020.54 ms` vs `77.70 ms`), all in 100% deterministic default mode.

[Full benchmark suite for `289b5b2a`](RESULTS.md) · [Run the comparisons](README.md)

## Repeated measurements

With minimal libraries, typurs finished ahead of TypeScript 7 in both series on `2,500 mapped properties`, `35 upstream enum modules`, `@stablelib/int`, `500 modules · minimal`, `512 filtered fields`, `@stablelib/binary`, and `35 linked modules`. With installed dependencies and default libraries, **Credo Web** finished ~23% faster than TypeScript 7 (`21.17 ms` / `21.14 ms` vs `27.45 ms` / `27.32 ms`), and **Full Credo** reached `89.73 ms` / `89.06 ms` vs `81.30 ms` / `81.19 ms`.

Times are medians in milliseconds. Bold marks the lower median where the compilers used the same minimal libraries. Each series uses ten fresh processes per compiler, or five for Credo.

| Workload | typurs A | TS7 A | typurs B | TS7 B |
| --- | ---: | ---: | ---: | ---: |
| @stablelib/int | **4.88** | 6.33 | **4.68** | 6.27 |
| 500 modules · minimal | **73.72** | 88.49 | **72.91** | 87.34 |
| @stablelib/binary | **8.17** | 8.88 | **7.64** | 8.50 |
| compare-versions | 8.62 | **8.35** | 8.41 | **8.33** |
| 500 modules · default | 41.67 | 97.00 | 41.44 | 98.61 |
| Credo · default | 89.73 | 81.30 | 89.06 | 81.19 |

See the samples and controls for npm [A](results/npm-sources.json) and [B](results/npm-sources-repeat.json), synthetic modules [A](results/current/emit-500.json) and [B](results/current/emit-500-repeat.json), Credo Web [A](results/credo-web.json) and [B](results/credo-web-repeat.json), Credo [A](results/credo-check.json) and [B](results/credo-check-repeat.json), and Tier 1 real-world projects ([`real-projects-tier1.json`](results/real-projects-tier1.json)). The compilers use different built-in libraries in the default configuration. See the [Credo coverage limits](RESULTS.md#full-credo-project).

A [paired comparison](results/credo-pair.json) alternates build `ae6a9766` and build `289b5b2a` on Credo with mimalloc peak memory stats. Each series starts with a different build.

| Build | A (ms) | B (ms) | A peak (MiB) | B peak (MiB) |
| --- | ---: | ---: | ---: | ---: |
| `ae6a9766` | 116.86 | 117.17 | 320.6 | 320.6 |
| `289b5b2a` | 120.59 | 120.59 | 339.4 | 339.3 |

## Compatibility

The compilers agree on which inputs to accept (0 false acceptances, 0 false rejections). On rejected inputs we compare exit status, TS codes, and UTF-16 positions. The [comparison against `ae6a9766`](results/recent-progress.json) confirms 0 regressions across all 4,923 files, and the [comparison against `6954a9af`](results/progress.json) records 313 newly matching files and zero regressions.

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

The [run record](results/reruns.json) identifies the native executable (`289b5b2a`), the sorted source manifest SHA-256 across `src/`, and the TypeScript 7.1.0-dev reference. The same PureScript code on Node produced identical diagnostics, JavaScript, source maps, and declarations on the [two-host check](RESULTS.md#the-same-compiler-on-two-hosts) across 6,002 inputs and 2,182 emitted programs.

```sh
node tools/showcase.mjs --recorded
node bench/verify.mjs --local --upstream --npm-sources
node tools/gen-readme-charts.mjs --check
node --stack_size=7168 tools/compare-hosts.mjs --emit
node tools/npm-sources.mjs --bench 10
node bench/check.mjs 20 10 500 --emit
node tools/credo-project.mjs --bench 5
node tools/credo-pair.mjs bin/typurs-ae6a9766
node bench/real-projects.mjs bench --projects date-fns-core,hono-core,zod-src --runs 5 --warmup 1
```
