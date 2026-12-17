# typurs 0.1.0-dev compared with TypeScript 7

Measured on 17 December 2026 on an Apple M4 Pro, Darwin arm64, with 14 logical
CPUs available. The [TypeScript revision](https://github.com/microsoft/TypeScript/tree/4ba2fafe7b605c38d963d3697128e34b9e9c7618)
reports 7.1.0-dev. Each linked JSON report includes both executable hashes.
The [initial measurements](INITIAL.md) and [previous build](AMBIENT.md)
use the same reference compiler.

## Compatibility

Build `768b9a8a` passes `make test compare demo`, including 182 checker
cases, 185 targeted diagnostic comparisons and five runtime comparisons.
The suite checks package lookup, declarations, project mode, source maps
and execution of the invoice and [parcel tracking](../examples/events/main.mts)
examples. Both compilers also detect three intentional mistakes in a
[parcel consumer](../examples/events/wrong.mts) against either set of
declarations. A second API exercises conditional, template, mapped,
tuple and unique symbol types. Both compilers detected all eight invalid
uses of that API. Separate probes cover triple-slash references, package
type roots, ambient modules, global augmentations and method variance.
The suite also covers [runtime namespaces](../test/namespaces.mjs),
[cyclic imports](../test/modules.mjs), [generators and default parameters](../test/generators.mjs)
and [repeated generic comparisons](../test/differential/sibling-applications.ts).

The [upstream probe](results/modules/corpus.json) runs all 4,923 eligible
standalone files from the pinned compiler and conformance directories in
a single strict ESNext configuration. Exit status, diagnostic codes and
UTF-16 positions match on **2,670 inputs (54.2%)**, up from 2,212 (44.9%).
This excludes diagnostic wording, projects with dependencies and many
test-specific options. It measures agreement on this selected corpus.

| Outcome | [Initial](results/corpus.json) | [Previous](results/ambient/corpus.json) | Current |
| --- | ---: | ---: | ---: |
| Both accepted | 522 | 999 | 1,189 |
| Both rejected with the same codes and positions | 429 | 1,213 | 1,481 |
| Typurs accepted an input that TypeScript rejected | 119 | 31 | 30 |
| Typurs rejected an input that TypeScript accepted | 1,329 | 852 | 662 |
| Both rejected with different diagnostics | 2,524 | 1,828 | 1,561 |
| Failed runs or timeouts | 0 | 0 | 0 |

The [file-by-file comparison](results/modules/progress.json) records **458 new agreements**.
All previous matches still agree, and no additional invalid input slipped
through. The report lists the expected diagnostics for every invalid input
accepted by this build.

### Project checks

Both compilers checked two unmodified web modules from `purescript-credo`
and emitted JavaScript and declarations in strict NodeNext mode. Both
accepted a valid consumer and detected all five intentional errors with
either set of declarations. The outputs produced identical QR images and
passed five HTTP scenarios using a local mock.

Both compilers accept the [full ten-file project](results/modules/credo.json)
using its original configuration. The [previous build](results/ambient/credo.json)
reported seven errors. Both compilers detect all six intentional errors
in a [separate probe](results/modules/credo-types.json) using the installed
packages, with matching codes and locations. These checks cover protocol
payloads, registry methods and literal inference in the key conversion API.
The [JavaScript comparison](results/modules/credo-emit.json) also checks the ten
output paths, the module imports and 41 named exports. Node links the
project modules with inert stubs for external packages. Only the two web
modules have separate execution tests.

The project enables `skipLibCheck`. Typurs binds exported signatures
from declaration files without validating every library type.

The local TypeScript API package requests `isolatedDeclarations`
and Fable's TypeScript library
targets ES2020. Typurs still stops at those options. Neither local checkout
passed the reference configuration check either. The TypeScript package
lacks Node types and Fable requests removed Node10 resolution. These
projects have no timings. The [build guide](../BUILDING.md) lists more limits.

## Repeated measurements

Typurs checked and emitted the independent reports and TypeScript's
enum modules faster in both series. TypeScript 7 finished sooner on
the linked modules, the large single file and both Credo workloads.
These measurements do not establish a speed advantage on general
TypeScript projects.

Each median covers ten fresh processes per compiler, or five for
the full Credo project. Both tools have one warm-up run. The order alternates.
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
| [Credo Web, check and emit JS and declarations](results/modules/credo-web.json) | 240.97 | 29.29 | +722.7% |
| [Credo Web, repeat](results/modules/credo-web-repeat.json) | 239.05 | 28.93 | +726.4% |

The [previous build](AMBIENT.md#credo-web-with-dependencies) checked and
emitted the same web files in about 400 ms. The current build caches module lookups
and reuses parsed declarations during rebinding. It uses more memory.
A [separate memory probe](results/modules/credo-memory.json) compared the same
inputs and verified the four output files after every run. Each entry
is the median of six peak resident set sizes reported by macOS.

| Credo Web | Peak RSS (MiB) |
| --- | ---: |
| Previous typurs | 95.1 |
| Current typurs | 111.6 |
| TypeScript 7 | 79.4 |

### Full Credo project

The project check includes installed dependencies and uses the original
NodeNext configuration with `--noEmit`. Every run must exit cleanly with
no diagnostics. The two compilers provide different built-in libraries.

| Input and operation | Typurs (ms) | TypeScript 7 (ms) | Change in elapsed time |
| --- | ---: | ---: | ---: |
| [Credo, check all ten files](results/modules/credo-check.json) | 4216.56 | 100.46 | +4097.4% |
| [Credo, repeat](results/modules/credo-check-repeat.json) | 4550.08 | 95.58 | +4660.5% |

### Minimal global declarations

| Input and operation | Typurs (ms) | TypeScript 7 (ms) | Change in elapsed time |
| --- | ---: | ---: | ---: |
| [35 enum modules, check and emit JS and declarations](results/modules/upstream-enums.json) | 15.55 | 17.22 | −9.7% |
| [35 enum modules, repeat](results/modules/upstream-enums-repeat.json) | 15.92 | 17.06 | −6.7% |
| [100 reports × 20 rows, check](results/modules/modules-100.json) | 9.83 | 16.47 | −40.3% |
| [500 reports × 20 rows, check](results/modules/modules-500.json) | 23.80 | 38.42 | −38.0% |
| [500 reports × 20 rows, check and emit JS](results/modules/emit-500.json) | 58.52 | 89.84 | −34.9% |
| [500 reports, check and emit JS, repeat](results/modules/emit-500-repeat.json) | 57.45 | 88.43 | −35.0% |
| [35 linked modules × 32 interfaces, check](results/modules/chain-35.json) | 14.32 | 13.83 | +3.5% |
| [35 linked modules, repeat](results/modules/chain-35-repeat.json) | 14.21 | 13.54 | +4.9% |
| [One file, 1,000 points, check](results/modules/single-1000.json) | 12.57 | 13.42 | −6.3% |
| [One file, 5,000 points, check](results/modules/single-5000.json) | 47.01 | 34.80 | +35.1% |
| [One file, 20,000 points, check](results/modules/single-20000.json) | 179.34 | 115.97 | +54.6% |
| [20,000 points, repeat](results/modules/single-20000-repeat.json) | 178.83 | 115.24 | +55.2% |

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
`node tools/credo-project.mjs` for the full check and
`node tools/credo-types.mjs` for the negative controls. Use
`node --experimental-vm-modules tools/credo-emit.mjs` to compare JavaScript
modules. Run `node tools/credo-project.mjs --bench 5` twice to reproduce
the project timings. See the [method](README.md) for the macOS memory probe.
