# typurs 0.1.0-dev compared with TypeScript 7

Measured on 16 December 2026 on an Apple M4 Pro, Darwin arm64, with 14 logical
CPUs available. The [TypeScript revision](https://github.com/microsoft/TypeScript/tree/4ba2fafe7b605c38d963d3697128e34b9e9c7618)
reports 7.1.0-dev. Each linked JSON report includes both executable hashes.
The [initial measurements](INITIAL.md) and [previous build](TYPE-FUNCTIONS.md)
use the same reference compiler.

## Compatibility

Build `bc265858` passes `make test compare demo`, including 182 checker
cases, 175 targeted diagnostic comparisons and five runtime comparisons.
The suite checks package lookup, declarations, project mode, source maps
and execution of the invoice and [parcel tracking](../examples/events/main.mts)
examples. Both compilers also detect three intentional mistakes in a
[parcel consumer](../examples/events/wrong.mts) against either set of
declarations. A second API exercises conditional, template, mapped,
tuple and unique symbol types. Both compilers detected all eight invalid
uses of that API. Separate probes cover triple-slash references, package
type roots, ambient modules, global augmentations and method variance.

The [upstream probe](results/ambient/corpus.json) runs all 4,923 eligible
standalone files from the pinned compiler and conformance directories in
a single strict ESNext configuration. Exit status, diagnostic codes and
UTF-16 positions match on **2,212 inputs (44.9%)**, up from 2,024 (41.1%).
This excludes diagnostic wording, projects with dependencies and many
test-specific options. It measures agreement on this selected corpus.

| Outcome | [Initial](results/corpus.json) | [Previous](results/type-functions/corpus.json) | Current |
| --- | ---: | ---: | ---: |
| Both accepted | 522 | 954 | 999 |
| Both rejected with the same codes and positions | 429 | 1,070 | 1,213 |
| Typurs accepted an input that TypeScript rejected | 119 | 69 | 31 |
| Typurs rejected an input that TypeScript accepted | 1,329 | 897 | 852 |
| Both rejected with different diagnostics | 2,524 | 1,933 | 1,828 |
| Failed runs or timeouts | 0 | 0 | 0 |

Typurs [matched 188 more files](results/ambient/progress.json) and retained all
previous matches. No new invalid files were accepted.

### Project checks

Both compilers checked two unmodified web modules from `purescript-credo`
and emitted JavaScript and declarations in strict NodeNext mode. Both
accepted a valid consumer and detected all five intentional errors with
either set of declarations. The outputs produced identical QR images and
passed five HTTP scenarios using a local mock.

The [full ten-file project](results/ambient/credo.json) passes TypeScript 7.
Typurs reports **7 diagnostics**, down from
[24](results/type-functions/credo.json) on the same checkout.
These diagnostics all differ from the previous run in location or code.
The project enables `skipLibCheck`. Typurs loads referenced Node declarations,
binds their symbols and skips semantic checks inside those files. Remaining differences
include generic registry types and mapped protocol options. Since the
compilers disagree, this project has no timing comparison.

The local TypeScript API package requests `isolatedDeclarations` and Fable's TypeScript library
targets ES2020. Typurs still stops at those options. Neither local checkout
passed the reference configuration check either. The TypeScript package
lacks Node types and Fable requests removed Node10 resolution. These
projects have no timings. The [build guide](../BUILDING.md) lists more limits.

## Repeated measurements

Typurs finishes sooner on independent modules. TypeScript 7 finishes
sooner on the large single file and on Credo Web with installed packages.
On the linked modules the two compilers are close. These workloads
do not establish a speed advantage on general TypeScript projects.

Values are milliseconds, measured as the median of ten fresh processes
per compiler after one warm-up per compiler. The order alternates.
The operating system caches files between runs. The workstation was shared
with other development tasks. All measurements include process startup.

### Credo Web with dependencies

The two web modules use strict NodeNext checking, `skipLibCheck` and
the installed packages. Each compiler uses its default library support.
Both warm-ups must pass the runtime and declaration checks above.
Each timed build runs in a fresh output directory and must reproduce
its own four verified files byte for byte.

| Input and operation | Typurs (ms) | TypeScript 7 (ms) | Change in elapsed time |
| --- | ---: | ---: | ---: |
| [Credo Web, check and emit JS and declarations](results/ambient/credo-web.json) | 399.52 | 28.86 | +1284.3% |
| [Credo Web, repeat](results/ambient/credo-web-repeat.json) | 400.71 | 28.48 | +1306.9% |

### Minimal global declarations

| Input and operation | Typurs (ms) | TypeScript 7 (ms) | Change in elapsed time |
| --- | ---: | ---: | ---: |
| [35 enum modules, check and emit JS and declarations](results/ambient/upstream-enums.json) | 15.73 | 17.72 | −11.2% |
| [35 enum modules, repeat](results/ambient/upstream-enums-repeat.json) | 15.86 | 17.78 | −10.8% |
| [100 reports × 20 rows, check](results/ambient/modules-100.json) | 10.14 | 16.29 | −37.8% |
| [500 reports × 20 rows, check](results/ambient/modules-500.json) | 26.92 | 39.19 | −31.3% |
| [500 reports × 20 rows, check and emit JS](results/ambient/emit-500.json) | 65.72 | 90.25 | −27.2% |
| [500 reports, check and emit JS, repeat](results/ambient/emit-500-repeat.json) | 65.44 | 90.32 | −27.5% |
| [35 linked modules × 32 interfaces, check](results/ambient/chain-35.json) | 14.28 | 14.20 | +0.5% |
| [35 linked modules, repeat](results/ambient/chain-35-repeat.json) | 14.35 | 14.39 | −0.3% |
| [One file, 1,000 points, check](results/ambient/single-1000.json) | 12.40 | 13.36 | −7.2% |
| [One file, 5,000 points, check](results/ambient/single-5000.json) | 45.31 | 33.97 | +33.4% |
| [One file, 20,000 points, check](results/ambient/single-20000.json) | 175.58 | 117.23 | +49.8% |
| [20,000 points, repeat](results/ambient/single-20000-repeat.json) | 171.74 | 114.07 | +50.6% |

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

The minimal-library table uses identical input bytes and minimal global declarations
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
`node tools/credo-web.mjs --bench 10` twice to repeat the timings. Use
`node tools/credo-project.mjs` for the separate full-project check.
It returns status 1 when diagnostics differ.
