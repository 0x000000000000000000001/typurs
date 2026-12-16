# Earlier Typurs measurements

Archived build `fe22a1bd`. See [the current results](RESULTS.md) for updated measurements.

Measured on 16 December 2026 on an Apple M4 Pro, Darwin arm64, with 14 logical
CPUs available. The [TypeScript revision](https://github.com/microsoft/TypeScript/tree/4ba2fafe7b605c38d963d3697128e34b9e9c7618)
reports 7.1.0-dev. Each linked JSON report includes both executable hashes.
The [initial measurements](INITIAL.md) cover the earlier prototype.

## Compatibility

This release passes `make test compare demo`, including 182 checker cases,
65 targeted diagnostic comparisons and three runtime comparisons. The
suite checks package lookup, declarations, project mode, source maps and
execution of the two-module invoice example.

The [upstream probe](results/structural/corpus.json) runs all 4,923 eligible
standalone files from the pinned compiler and conformance directories in
a single strict ESNext configuration. Exit status, diagnostic codes and
UTF-16 positions match on **1,340 inputs (27.2%)**, up from 951 (19.3%).
This excludes diagnostic wording, projects with dependencies and many
test-specific options. It measures agreement on this selected corpus.

| Outcome | [Initial](results/corpus.json) | Current |
| --- | ---: | ---: |
| Both accepted | 522 | 651 |
| Both rejected with the same codes and positions | 429 | 689 |
| Typurs accepted an input that TypeScript rejected | 119 | 54 |
| Typurs rejected an input that TypeScript accepted | 1,329 | 1,200 |
| Both rejected with different diagnostics | 2,524 | 2,329 |
| Failed runs or timeouts | 0 | 0 |

A file-by-file comparison found 393 new agreements and four lost agreements.
Both compilers still reject all four. Typurs adds TS2367 for comparisons
in three files and TS2322 in one callback inference case. Nine previously
rejected invalid files now pass Typurs. They are included in the 54 false
acceptances above.

Three local `--noEmit --project` probes still stop during configuration.
`TypeScript/packages/typescript` requests Node16 modules,
`purescript-credo` requests NodeNext modules and `Fable/src/fable-library-ts`
targets ES2020. These projects have no performance numbers. The [build
guide](../BUILDING.md) lists more limits.

## Repeated measurements

Typurs took **34.6–36.1% less time** to check and emit TypeScript's 35
generated enum modules in two series. It took **27.9–34.6% less time** on
the 500 synthetic reports with JavaScript output and **28.8–38.5% more time**
on the single file with 20,000 points. Project-wide performance on general
TypeScript code remains unproven.

Values are milliseconds, measured as the median of ten fresh processes
per compiler after one warm-up per compiler. The order alternates.
The operating system caches files between runs. The workstation was shared
with other development tasks. These small workloads include startup costs.

| Input and operation | Typurs (ms) | TypeScript 7 (ms) | Change in elapsed time |
| --- | ---: | ---: | ---: |
| [35 enum modules, check and emit JS and declarations](results/structural/upstream-enums.json) | 12.11 | 18.51 | −34.6% |
| [35 enum modules, repeat](results/structural/upstream-enums-repeat.json) | 11.40 | 17.84 | −36.1% |
| [100 reports × 20 rows, check](results/structural/modules-100.json) | 9.69 | 17.58 | −44.9% |
| [500 reports × 20 rows, check](results/structural/modules-500.json) | 25.91 | 43.07 | −39.8% |
| [500 reports × 20 rows, check and emit JS](results/structural/emit-500.json) | 64.99 | 90.14 | −27.9% |
| [500 reports, check and emit JS, repeat](results/structural/emit-500-repeat.json) | 71.29 | 108.99 | −34.6% |
| [One file, 1,000 points, check](results/structural/single-1000.json) | 11.93 | 14.81 | −19.4% |
| [One file, 5,000 points, check](results/structural/single-5000.json) | 46.07 | 37.25 | +23.7% |
| [One file, 20,000 points, check](results/structural/single-20000.json) | 173.51 | 125.29 | +38.5% |
| [20,000 points, repeat](results/structural/single-20000-repeat.json) | 190.82 | 148.19 | +28.8% |

### What each comparison checks

- The **35 enum modules** are real generated files from TypeScript's public
  API source tree. Every process reads them, checks them and writes 35
  JavaScript and 35 declaration files. The harness verifies deterministic
  outputs and compares all 1,090 members and reverse mappings at runtime.
  Both compilers consume both sets of declarations with positive assertions
  and 35 invalid assignments. This is a narrow workload with independent
  modules.
- The **500 synthetic reports** each import a model. With the entry module
  and global declarations this produces 503 JavaScript files. The runner
  checks all 10,000 exported results under Node. It requires a deliberately
  broken variant to report TS2345 at the same position in both compilers.
- The **single synthetic file** repeats declarations and typed calls. It
  tests scaling within a file and shares the TS2345 negative control.

The table uses identical input bytes and minimal global declarations
for both tools. TypeScript receives `--noLib`. The built-in APIs available
in Typurs differ from the TypeScript standard library. The synthetic reports
also include timings with TypeScript's default libraries. The [method](README.md)
explains the workloads and their limits.

The local `altbak.pub/README.md` tracks PureScript compilation and runtime
benchmarks. Its b8x build measures 2,711 PureScript modules. It has no
TypeScript compilation baseline, so the comparison uses the pinned native
TypeScript executable alongside Typurs.

## Reproduce

Run these commands from the repository root. Repeat a timing command for
a second series. `make showcase` runs the example, comparisons and live
timings on the three input shapes.

```sh
make test compare demo
node tools/upstream-enums.mjs --bench 10
node bench/check.mjs 20 10 100
node bench/check.mjs 20 10 500
node bench/check.mjs 20 10 500 --emit
node bench/check.mjs 1000 10
node bench/check.mjs 5000 10
node bench/check.mjs 20000 10
node tools/corpus.mjs 4923 4 > tools/.cache/corpus.json
```

The last command records each mismatch and returns status 1 when differences
remain. Only the aggregate is included in this repository.
