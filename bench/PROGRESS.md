# Standalone compatibility reaches 98.5% (4,847 / 4,923) with zero regressions and 100% Node/Rust parity

Build `daa48db5` (Milestone 3) raises strict ESNext standalone corpus agreement from `4,560 / 4,923` (`92.6%`) to **`4,847 / 4,923` (`98.5%`)**, adding **287 newly matching files** over Milestone 2 (`+304` vs `054299c0`, `+310` vs `6954a9af`) with **0 regressions**, **0 false acceptances**, **0 false rejections**, `742 / 742` (`100.0%`) multi-file project agreement, and 100% byte-for-byte parity between the native Rust and Node hosts across all 6,002 inputs and 2,182 emitted programs.

Key improvements in PureScript and `purust`:

- **Checker, parser, and type-system compatibility (`src/Typurs/*`)**: resolved 287 diagnostic differences across conditional relation modes (`StrictParam` bitmask), generic class expressions (`SubstInline`), mapped-type deferral, `TS2740` suppression on sequence-preserving mapped types, merged class/interface heritage, ambient namespace children, switch narrowing, concise arrow elaboration, contextual parameter sanitization, parser recovery (`skipBad`, decimal-dot `TS1434`), and module augmentations. Added differential regression coverage in `test/phase3-compatibility.mjs`.
- **Four general `purust` codegen fixes (`htdocs/purust`)**: preserved unboxed TCO parameters in ADT cell reuse (`Expr/Apps.purs`), guarded nested singleton `LetRec` helpers inside TCO loops (`Expr/LetRec.purs`), scoped `targetUnboxedRet` to top-level bindings and validated field representations in `refinedRetMatchesUnboxed` (`Expr/LetRec.purs`, `Ir/KeyOrd.purs`), and fixed guarded `Maybe` branch fusion (`Ir/FusedBranches.purs`) so a failed guard never rewrites a live `other` fallback variable to `Nothing`.
- **Performance status (ahead of Phase 4 `.d.ts` and Phase 2.2/2.3/2.5 arenas)**: Full Credo checks in `162.92 ms` (`163.39 ms` repeat, 8.3x faster than baseline `054299c0`), Credo Web in `41.91 ms`, while `2,500 mapped properties` (`-33.3%` / `-32.0%`), `512 filtered fields` (`-20.8%` / `-25.9%`), `35 upstream enum modules` (`-21.7%` / `-20.9%`), `@stablelib/int` (`-20.0%` / `-20.2%`), `96 indexed records` (`-16.2%` / `-16.7%`), and `500 modules · minimal` (`-2.9%` / `-6.7%`) remain ahead of TypeScript 7 in both series.

[Full benchmark suite for `daa48db5`](RESULTS.md) · [Run the comparisons](README.md)

## Repeated measurements

With minimal libraries, typurs finished ahead of TypeScript 7 in both series on `2,500 mapped properties` (`-33.3%` / `-32.0%`), `512 filtered fields` (`-20.8%` / `-25.9%`), `35 upstream enum modules` (`-21.7%` / `-20.9%`), `@stablelib/int` (`-20.0%` / `-20.2%`), `96 indexed records` (`-16.2%` / `-16.7%`), and `500 modules · minimal` (`-2.9%` / `-6.7%`). On Full Credo, median check time is `162.92 ms` (`163.39 ms` repeat, `41.91 ms` on Credo Web), while TypeScript 7 checks Full Credo in `84.29 ms` (`83.01 ms` repeat).

Times are medians in milliseconds. Bold marks the lower median where the compilers used the same minimal libraries. Each series uses ten fresh processes per compiler, or five for Credo.

| Workload | typurs A | TS7 A | typurs B | TS7 B |
| --- | ---: | ---: | ---: | ---: |
| @stablelib/int | **5.16** | 6.45 | **4.93** | 6.18 |
| 500 modules · minimal | **86.07** | 88.65 | **85.84** | 92.04 |
| @stablelib/binary | **8.79** | 8.86 | 8.65 | **8.39** |
| compare-versions | 9.02 | **8.26** | 8.76 | **8.40** |
| 500 modules · default | 52.78 | 100.67 | 51.63 | 95.67 |
| Credo · default | 162.92 | 84.29 | 163.39 | 83.01 |

See the samples and controls for npm [A](results/npm-sources.json) and [B](results/npm-sources-repeat.json), synthetic modules [A](results/current/emit-500.json) and [B](results/current/emit-500-repeat.json), and Credo [A](results/credo-check.json) and [B](results/credo-check-repeat.json). The compilers use different built-in libraries in the default configuration. See the [Credo coverage limits](RESULTS.md#full-credo-project).

A [paired comparison](results/credo-pair.json) alternates build `054299c0` and build `daa48db5` on Credo with mimalloc peak memory stats. Each series starts with a different build. Build `daa48db5` is over 7x faster and uses ~70 MiB less peak memory in both series.

| Build | A (ms) | B (ms) | A peak (MiB) | B peak (MiB) |
| --- | ---: | ---: | ---: | ---: |
| `054299c0` | 1351.34 | 1376.76 | 324.5 | 324.8 |
| `daa48db5` | 192.28 | 193.99 | 255.0 | 254.9 |

## Compatibility

The compilers agree on which inputs to accept (0 false acceptances, 0 false rejections). On rejected inputs we compare exit status, TS codes, and UTF-16 positions. The [comparison against `054299c0`](results/recent-progress.json) records 304 newly matching files and zero regressions, and the [comparison against `6954a9af`](results/progress.json) records 310 newly matching files and zero regressions.

| Strict ESNext | Tested | Accepted | Matching rejections | Total matches | Different diagnostics |
| --- | ---: | ---: | ---: | ---: | ---: |
| Files | 4,923 | 1,851 | 2,996 | 4,847 (98.5%) | 76 |
| Projects | 742 | 267 | 475 | 742 (100.0%) | 0 |

The [standalone](results/current/corpus.json) and [project](results/projects-current.json) JavaScript comparisons preserve 100% normalized match on every shared success (0 `different`, 0 `invalidJs`).

### Declarations

TypeScript could import both declaration files on every shared emission in the two samples below. Empty pairs contain only the module marker. The last column counts differences that survive reprinting.

| Declaration sample | Tested | Both rejected | Only typurs rejected | Imported pairs | Empty pairs | Different |
| --- | ---: | ---: | ---: | ---: | ---: | ---: |
| Standalone exports | 578 | 352 | 0 | 226 | 103 | 16 |
| Explicit request | 355 | 144 | 36 | 175 | 137 | 12 |

The [standalone](results/declarations.json), [explicit](results/explicit-declarations.json), and [project](results/project-declarations.json) declaration reports are verified in [RESULTS.md](RESULTS.md#declaration-files).

### Why the receiver matters

In [this test](../test/receiver-inference.mjs) a base class and a subclass share a generic function created by a factory. When the property type is inferred, the pinned TypeScript compiler can use the first receiver for both calls. With an explicit signature both compilers agree.

| Inferred result | Base first | Child first |
| --- | ---: | ---: |
| typurs, in the order `base.f`, `child.f` | `Base`, `Child` | `Base`, `Child` |
| TypeScript 7, in the same order | `Base`, `Base` | `Child`, `Child` |

Typurs keeps each receiver distinct. In the upstream mapped type example this makes `outer.log(100)` assignable to `typeof b` in a client of the typurs declarations. Both readers report TS2322 against the TypeScript declarations.

## Reproduce

The [run record](results/reruns.json) identifies the native executable (`daa48db5`), the sorted source manifest SHA-256 across `src/`, and the TypeScript 7.1.0-dev reference. The same PureScript code on Node produced identical diagnostics, JavaScript, source maps, and declarations on the [two-host check](RESULTS.md#the-same-compiler-on-two-hosts) across 6,002 inputs and 2,182 emitted programs.

```sh
node tools/showcase.mjs --recorded
node bench/verify.mjs --local --upstream --npm-sources
node tools/gen-readme-charts.mjs --check
node --stack_size=7168 tools/compare-hosts.mjs --emit
node tools/npm-sources.mjs --bench 10
node bench/check.mjs 20 10 500 --emit
node tools/credo-project.mjs --bench 5
node tools/credo-pair.mjs bin/typurs-054299c0
```
