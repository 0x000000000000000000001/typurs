# typurs 0.1.0-dev compared with TypeScript 7

Measured on 16 December 2026 on an Apple M4 Pro, Darwin arm64, with 14 logical
CPUs available. The [TypeScript revision](https://github.com/microsoft/TypeScript/tree/4ba2fafe7b605c38d963d3697128e34b9e9c7618)
reports 7.1.0-dev. Each linked JSON report includes both executable hashes.
The [initial measurements](INITIAL.md) and [previous build](STRUCTURAL.md)
use the same reference compiler.

## Compatibility

Build `6eecb02d` passes `make test compare demo`, including 182 checker
cases, 101 targeted diagnostic comparisons and five runtime comparisons.
The suite checks package lookup, declarations, project mode, source maps
and execution of the two-module invoice example.

The [upstream probe](results/nodenext/corpus.json) runs all 4,923 eligible
standalone files from the pinned compiler and conformance directories in
a single strict ESNext configuration. Exit status, diagnostic codes and
UTF-16 positions match on **1,647 inputs (33.5%)**, up from 1,340 (27.2%).
This excludes diagnostic wording, projects with dependencies and many
test-specific options. It measures agreement on this selected corpus.

| Outcome | [Initial](results/corpus.json) | [Previous](results/structural/corpus.json) | Current |
| --- | ---: | ---: | ---: |
| Both accepted | 522 | 651 | 779 |
| Both rejected with the same codes and positions | 429 | 689 | 868 |
| typurs accepted an input that TypeScript rejected | 119 | 54 | 49 |
| typurs rejected an input that TypeScript accepted | 1,329 | 1,200 | 1,072 |
| Both rejected with different diagnostics | 2,524 | 2,329 | 2,155 |
| Failed runs or timeouts | 0 | 0 | 0 |

The [file-by-file comparison](results/nodenext/progress.json) found 307 new agreements.
All 1,340 previous agreements held. typurs now reports the expected errors
on 13 files it previously accepted. It also accepts eight invalid files that
it previously rejected with different diagnostics. They are included in the
49 false acceptances above.

### Project checks

Both compilers checked two unmodified web modules from `purescript-credo`
and emitted JavaScript and declarations in strict NodeNext mode. Both
accepted a valid consumer and detected all five intentional errors with
either set of declarations. The outputs produced identical QR images and
passed five HTTP scenarios using a local mock.

The [full ten-file project](results/nodenext/credo.json) passes TypeScript 7.
typurs reads its NodeNext configuration but reports 306 diagnostics,
including 280 in dependencies and 26 in project sources. Unsupported
declaration syntax accounts for many failures. The local TypeScript API
package requests `isolatedDeclarations` and Fable's TypeScript library
targets ES2020. typurs still stops at those options. The reference compiler
also failed on both local checkouts. The TypeScript package lacks Node types
and Fable requests the removed Node10 resolution mode. These projects have
no timings. The [build guide](../BUILDING.md) lists more limits.

## Repeated measurements

Across two series, typurs took **33.2–33.8% less time** to check and
emit 35 generated enum modules from TypeScript. On synthetic inputs it took
**21.5–24.2% less time** to check and emit 500 reports,
**7.7–8.7% less time** to check 35 linked modules and
**57.7–60.0% more time** to check one file with 20,000 points.
Project-wide performance on general TypeScript code remains unproven.

Values are milliseconds, measured as the median of ten fresh processes
per compiler after one warm-up per compiler. The order alternates.
The operating system caches files between runs. The workstation was shared
with other development tasks. These small workloads include startup costs.

| Input and operation | typurs (ms) | TypeScript 7 (ms) | Change in elapsed time |
| --- | ---: | ---: | ---: |
| [35 enum modules, check and emit JS and declarations](results/nodenext/upstream-enums.json) | 11.47 | 17.18 | −33.2% |
| [35 enum modules, repeat](results/nodenext/upstream-enums-repeat.json) | 11.41 | 17.24 | −33.8% |
| [100 reports × 20 rows, check](results/nodenext/modules-100.json) | 9.46 | 16.34 | −42.1% |
| [500 reports × 20 rows, check](results/nodenext/modules-500.json) | 26.80 | 39.64 | −32.4% |
| [500 reports × 20 rows, check and emit JS](results/nodenext/emit-500.json) | 67.98 | 86.55 | −21.5% |
| [500 reports, check and emit JS, repeat](results/nodenext/emit-500-repeat.json) | 66.58 | 87.84 | −24.2% |
| [35 linked modules × 32 interfaces, check](results/nodenext/chain-35.json) | 13.24 | 14.49 | −8.7% |
| [35 linked modules, repeat](results/nodenext/chain-35-repeat.json) | 12.77 | 13.83 | −7.7% |
| [One file, 1,000 points, check](results/nodenext/single-1000.json) | 12.60 | 13.45 | −6.3% |
| [One file, 5,000 points, check](results/nodenext/single-5000.json) | 48.38 | 34.17 | +41.6% |
| [One file, 20,000 points, check](results/nodenext/single-20000.json) | 187.09 | 118.61 | +57.7% |
| [20,000 points, repeat](results/nodenext/single-20000-repeat.json) | 188.74 | 117.99 | +60.0% |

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
- The **35 linked modules** export 32 interfaces each. A single entry
  module follows private aliases through all 35 layers. Only the bottom
  layer has the string and number fields required at the call sites.
  The negative control swaps the final call's expected primitive type.
- The **single synthetic file** repeats declarations and typed calls. It
  tests scaling within a file and shares the TS2345 negative control.

The table uses identical input bytes and minimal global declarations
for both tools. TypeScript receives `--noLib`. The built-in APIs available
in typurs differ from the TypeScript standard library. The synthetic reports
also include timings with TypeScript's default libraries. The [method](README.md)
explains the workloads and their limits.

The local `altbak.pub/README.md` tracks PureScript compilation and runtime
benchmarks. Its b8x build measures 2,711 PureScript modules. It has no
TypeScript compilation baseline, so the comparison uses the pinned native
TypeScript executable alongside typurs.

## Reproduce

Run these commands from the repository root. Repeat a timing command for
a second series. `make showcase` runs the example, comparisons and live
timings on the four input shapes. Run `node bench/verify.mjs` to check the
published table against the raw samples and generated inputs.

```sh
make test compare demo
node tools/upstream-enums.mjs --bench 10
node bench/check.mjs 20 10 100
node bench/check.mjs 20 10 500
node bench/check.mjs 20 10 500 --emit
node bench/check.mjs 32 10 35 --chain
node bench/check.mjs 1000 10
node bench/check.mjs 5000 10
node bench/check.mjs 20000 10
node tools/corpus.mjs 4923 4 > tools/.cache/corpus.json
```

The last command records each mismatch and returns status 1 when differences
remain. The repository includes aggregate counts and the changes
since the previous build. Keep the full JSON to compare future runs with
`node tools/compare-corpus.mjs previous.json current.json`.

With the neighboring `purescript-credo` checkout and its installed packages,
run `node tools/credo-web.mjs` to exercise the two web modules. Run
`node tools/credo-project.mjs` for the separate full-project check.
It returns status 1 when diagnostics differ.
