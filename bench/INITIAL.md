# Initial Typurs measurements

This archive covers the initial build with hash prefix `0d7c8435`. See
[the current results](RESULTS.md) for updated measurements and compatibility.

Measured on 16 December 2026 on an Apple M4 Pro, Darwin arm64, with 14 logical
CPUs available. The comparison uses the native Microsoft compiler at
[4ba2fafe](https://github.com/microsoft/TypeScript/tree/4ba2fafe7b605c38d963d3697128e34b9e9c7618),
which reports 7.1.0-dev. Each linked JSON file includes binary hashes.

**On a generated 500-module workload, Typurs used 26–28% less elapsed time to
check and emit JavaScript.** On a single large file, checking took 13–16%
longer. Both results concern a limited language subset. Three real project
configurations still fail before checking begins.

## Repeated measurements

Each cell gives the median of ten fresh processes in milliseconds. One warm-up
per executable precedes each series. The order alternates. The two rows marked
as repeats use the same binaries and source hashes as the first series.
The workstation was shared with other development tasks. Individual samples
and command-line options are in the linked reports.

| Input and operation | Typurs (ms) | TypeScript 7 (ms) | Change in elapsed time |
| --- | ---: | ---: | ---: |
| [100 reports × 20 rows, check](results/modules-100.json) | 8.77 | 17.32 | −49.3% |
| [500 reports × 20 rows, check](results/modules-500.json) | 23.52 | 41.34 | −43.1% |
| [500 reports × 20 rows, check and emit](results/emit-500.json) | 68.15 | 91.84 | −25.8% |
| [Check and emit, repeat](results/emit-500-repeat.json) | 61.96 | 86.04 | −28.0% |
| [One file, 1,000 points, check](results/single-1000.json) | 10.07 | 14.43 | −30.2% |
| [One file, 5,000 points, check](results/single-5000.json) | 37.04 | 35.77 | +3.6% |
| [One file, 20,000 points, check](results/single-20000.json) | 141.27 | 121.70 | +16.1% |
| [20,000 points, repeat](results/single-20000-repeat.json) | 145.18 | 128.88 | +12.6% |

The table uses the **minimal** scenario. Both compilers receive the same
source, including ten empty global interfaces. TypeScript runs with
`--noLib`. This removes the cost of loading its much larger standard library.
Typurs has only a partial built-in model. The JSON reports keep a second
series with the default TypeScript libraries so that difference is visible.

The 500 reports import a shared model. An entry module and the global
declarations bring the minimal project to 503 emitted files. The runner
requires both compilers to find TS2345 at the same location in a deliberately
broken version before timing the valid project. After emission it checks the
output tree and executes all 10,000 exported results under Node. Different
algorithms and coverage still prevent conclusions about equivalent work
on arbitrary TypeScript projects.

The local `altbak.pub/README.md` tracks PureScript compilation and runtime
benchmarks. Its b8x build measures 2,711 PureScript modules. It has no
TypeScript compilation baseline, so the reference here is the pinned native
TypeScript executable run alongside Typurs.

## Compatibility

The release passes `make test compare demo`, including 182 checker cases,
35 targeted diagnostic comparisons, three execution comparisons and an
end-to-end project. The project tests also use TypeScript to consume generated
declarations. The source map test checks the first remapped stack frame.

The [upstream probe](results/corpus.json) is a separate, deliberately broad
measurement. It applies the same strict ESNext settings to all 4,923 eligible
standalone inputs from the compiler and conformance directories. Exit status,
diagnostic numbers and source positions agree on **951 inputs (19.3%)**.
The original upstream harness has more inputs and a wider configuration
matrix. Diagnostic wording is excluded.

| Outcome | Inputs |
| --- | ---: |
| Both accepted | 522 |
| Both rejected with the same codes and positions | 429 |
| Typurs accepted an input that TypeScript rejected | 119 |
| Typurs rejected an input that TypeScript accepted | 1,329 |
| Both rejected with different diagnostics | 2,524 |
| Failed runs or timeouts | 0 |

Checking the local projects with `--noEmit --project` exposed unsupported
settings in `TypeScript/packages/typescript` (`module: node16`),
`purescript-credo` (`noUncheckedIndexedAccess`) and
`Fable/src/fable-library-ts` (`target: es2020`). No speedup is claimed for
those projects. The [build guide](../BUILDING.md) lists further limits.

## Historical commands

The commands below used the initial build. Rebuilding now compiles the
current source. See the [benchmark method](README.md) for details.

```sh
make test compare demo
node bench/check.mjs 20 10 100
node bench/check.mjs 20 10 500
node bench/check.mjs 20 10 500 --emit
node bench/check.mjs 1000 10
node bench/check.mjs 5000 10
node bench/check.mjs 20000 10
node tools/corpus.mjs 4923 4 > tools/.cache/corpus.json
```

The final command writes every mismatch and returns status 1 when differences
remain. Only the aggregate is included in this repository.
