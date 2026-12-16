# typurs 0.1.0-dev compared with TypeScript 7

Measured on 16 December 2026 on an Apple M4 Pro, Darwin arm64, with 14 logical
CPUs available. The [TypeScript revision](https://github.com/microsoft/TypeScript/tree/4ba2fafe7b605c38d963d3697128e34b9e9c7618)
reports 7.1.0-dev. Each linked JSON report includes both executable hashes.
The [initial measurements](INITIAL.md) and [previous build](NODENEXT.md)
use the same reference compiler.

## Compatibility

Build `703d3d19` passes `make test compare demo`, including 182 checker
cases, 142 targeted diagnostic comparisons and five runtime comparisons.
The suite checks package lookup, declarations, project mode, source maps
and execution of the invoice and [parcel tracking](../examples/events/main.mts)
examples. Both compilers also detect three intentional mistakes in a
[parcel consumer](../examples/events/wrong.mts) against either set of
declarations. A second API exercises conditional, template, mapped,
tuple and unique symbol types. Both compilers detected all eight invalid
uses of this API with either set of declarations. Separate
probes cover abstract classes, iterator protocols and global augmentations.

The [upstream probe](results/type-functions/corpus.json) runs all 4,923 eligible
standalone files from the pinned compiler and conformance directories in
a single strict ESNext configuration. Exit status, diagnostic codes and
UTF-16 positions match on **2,024 inputs (41.1%)**, up from 1,647 (33.5%).
This excludes diagnostic wording, projects with dependencies and many
test-specific options. It measures agreement on this selected corpus.

| Outcome | [Initial](results/corpus.json) | [Previous](results/nodenext/corpus.json) | Current |
| --- | ---: | ---: | ---: |
| Both accepted | 522 | 779 | 954 |
| Both rejected with the same codes and positions | 429 | 868 | 1,070 |
| Typurs accepted an input that TypeScript rejected | 119 | 49 | 69 |
| Typurs rejected an input that TypeScript accepted | 1,329 | 1,072 | 897 |
| Both rejected with different diagnostics | 2,524 | 2,155 | 1,933 |
| Failed runs or timeouts | 0 | 0 | 0 |

The [file-by-file comparison](results/type-functions/progress.json) found 377 new agreements
and retained all 1,647 previous agreements. Typurs now accepts 21 invalid
files it previously rejected with different diagnostics. It fixed one
previous false acceptance, bringing the total from 49 to 69. The comparison
lists all 21 newly accepted invalid files.

### Project checks

Both compilers checked two unmodified web modules from `purescript-credo`
and emitted JavaScript and declarations in strict NodeNext mode. Both
accepted a valid consumer and detected all five intentional errors with
either set of declarations. The outputs produced identical QR images and
passed five HTTP scenarios using a local mock.

The [full ten-file project](results/type-functions/credo.json) passes TypeScript 7.
Typurs reports **24 diagnostics**, down from
[306](results/nodenext/credo.json) on the same checkout. Diagnostics in
the project's own files fell from 26 to 24. Diagnostics in dependencies
fell from 280 to zero. The project enables `skipLibCheck`. Typurs parses
declarations and binds their symbols but skips semantic checks inside
these files. Remaining differences include
Node globals and built-in modules, contextual typing of callbacks and
generic protocol types. This project has no timing comparison.

The local TypeScript API package requests `isolatedDeclarations` and
Fable's TypeScript library
targets ES2020. Typurs still stops at those options. Neither local checkout
passed the reference configuration check either. The TypeScript package
lacks Node types and Fable requests removed Node10 resolution. These
projects have no timings. The [build guide](../BUILDING.md) lists more limits.

## Repeated measurements

Across two series, Typurs took **32.4–35.2% less time** to check and
emit 35 generated enum modules from TypeScript. On synthetic inputs it took
**25.6–28.5% less time** to check and emit 500 reports,
**0.3–0.9% more time** to check 35 linked modules and
**43.8–45.5% more time** to check one file with 20,000 points.
Project-wide performance on general TypeScript code remains unproven.
The [previous build](NODENEXT.md) recorded 187.09 and 188.74 ms on the
20,000-point file. This build avoids retaining an old symbol table during
insertion and cuts repeated type expansion for primitive comparisons.

Values are milliseconds, measured as the median of ten fresh processes
per compiler after one warm-up per compiler. The order alternates.
The operating system caches files between runs. The workstation was shared
with other development tasks. These small workloads include startup costs.

| Input and operation | Typurs (ms) | TypeScript 7 (ms) | Change in elapsed time |
| --- | ---: | ---: | ---: |
| [35 enum modules, check and emit JS and declarations](results/type-functions/upstream-enums.json) | 11.58 | 17.89 | −35.2% |
| [35 enum modules, repeat](results/type-functions/upstream-enums-repeat.json) | 11.63 | 17.20 | −32.4% |
| [100 reports × 20 rows, check](results/type-functions/modules-100.json) | 9.87 | 16.20 | −39.1% |
| [500 reports × 20 rows, check](results/type-functions/modules-500.json) | 27.70 | 43.17 | −35.8% |
| [500 reports × 20 rows, check and emit JS](results/type-functions/emit-500.json) | 64.85 | 90.70 | −28.5% |
| [500 reports, check and emit JS, repeat](results/type-functions/emit-500-repeat.json) | 64.57 | 86.77 | −25.6% |
| [35 linked modules × 32 interfaces, check](results/type-functions/chain-35.json) | 14.81 | 14.69 | +0.9% |
| [35 linked modules, repeat](results/type-functions/chain-35-repeat.json) | 14.70 | 14.65 | +0.3% |
| [One file, 1,000 points, check](results/type-functions/single-1000.json) | 12.46 | 14.22 | −12.4% |
| [One file, 5,000 points, check](results/type-functions/single-5000.json) | 45.35 | 35.63 | +27.3% |
| [One file, 20,000 points, check](results/type-functions/single-20000.json) | 170.98 | 117.50 | +45.5% |
| [20,000 points, repeat](results/type-functions/single-20000-repeat.json) | 172.12 | 119.69 | +43.8% |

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
