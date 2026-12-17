# typurs 0.1.0-dev compared with TypeScript 7

Measured on 17 December 2026 on an Apple M4 Pro, Darwin arm64, with 14 logical
CPUs available. The [TypeScript revision](https://github.com/microsoft/TypeScript/tree/4ba2fafe7b605c38d963d3697128e34b9e9c7618)
reports 7.1.0-dev. Each linked JSON report includes both executable hashes.
The [initial measurements](INITIAL.md) and [previous build](MODULES.md)
use the same reference compiler.

The timed executable was built with a local native purust host. The
[pinned setup](../BUILDING.md#try-it-locally) uses purust's bundled
JavaScript host. An isolated build passed the same test suite. On this
machine the two executables had identical machine code in the Mach-O
`__TEXT.__text` section. Their file hashes differ, and the embedded build
date and time differ.

## Compatibility

Build `6398d4b6` passes `make test compare demo`, including 182 checker
cases, 209 targeted diagnostic comparisons and five runtime comparisons.
The suite checks package lookup, declarations, project mode, source maps
and execution of the invoice and [parcel tracking](../examples/events/main.mts)
examples. Both compilers also detect three intentional mistakes in a
[parcel consumer](../examples/events/wrong.mts) against either set of
declarations. A second API exercises conditional, template, mapped,
tuple and unique symbol types. Both compilers detected all eight invalid
uses of that API. Separate probes cover triple-slash references, package
type roots, ambient modules, global augmentations and method variance.
The suite also covers [runtime namespaces](../test/namespaces.mjs),
[cyclic imports](../test/modules.mjs), [generators and default parameters](../test/generators.mjs),
[class construction](../test/class-construction.mjs),
[overloads](../test/overloads.mjs), [iteration](../test/differential/iteration-sort.ts)
and [repeated generic comparisons](../test/differential/sibling-applications.ts).

The [upstream probe](results/functions/corpus.json) runs all 4,923 eligible
standalone files from the pinned compiler and conformance directories in
a single strict ESNext configuration. Exit status, diagnostic codes and
UTF-16 positions match on **3,209 inputs (65.2%)**, up from 2,670 (54.2%).
This excludes diagnostic wording, projects with dependencies and many
test-specific options. It measures agreement on this selected corpus.

| Outcome | [Initial](results/corpus.json) | [Previous](results/modules/corpus.json) | Current |
| --- | ---: | ---: | ---: |
| Both accepted | 522 | 1,189 | 1,398 |
| Both rejected with the same codes and positions | 429 | 1,481 | 1,811 |
| Typurs accepted an input that TypeScript rejected | 119 | 30 | 16 |
| Typurs rejected an input that TypeScript accepted | 1,329 | 662 | 453 |
| Both rejected with different diagnostics | 2,524 | 1,561 | 1,245 |
| Failed runs or timeouts | 0 | 0 | 0 |

The [file-by-file comparison](results/functions/progress.json) records **539 new agreements**.
All previous matches still agree, and no additional invalid input slipped
through. The report lists the expected diagnostics for every invalid input
accepted by this build.

### JavaScript on accepted inputs

Both tools compiled all 1,398 shared positive cases again with checking
enabled. Node v24.8.0 parsed the output as ES modules without executing
them. TypeScript reprinted differing sources without comments before a
second byte comparison. See the [method](README.md#comparing-emitted-javascript-on-the-corpus)
and [individual differences](results/functions/corpus.json).

| Result | Files | Meaning |
| --- | ---: | --- |
| `identical` | 0 | Same bytes before reprinting |
| `normalized` | 1,246 | Same bytes after reprinting |
| `different` | 152 | Different after reprinting |
| `unparsedReference` | 0 | Node could not parse the TypeScript output |
| `invalidJs` | 0 | Only the typurs output failed to parse in Node |
| `failedEmit` | 0 | Emission or comparison failed |

The differing outputs include extra parentheses, constructor assignments
and generated parameter names inside namespaces. Some of these differences
can preserve behavior. This probe does not run the upstream programs.

### Project checks

Both compilers checked two unmodified web modules from `purescript-credo`
and emitted JavaScript and declarations in strict NodeNext mode. Both
accepted a valid consumer and detected all five intentional errors with
either set of declarations. The outputs produced identical QR images and
passed five HTTP scenarios using a local mock.

Both compilers accept the [full ten-file project](results/functions/credo.json)
using its original configuration. Both detect all six intentional errors
in a [separate probe](results/functions/credo-types.json) using the installed
packages, with matching codes and locations. These checks cover protocol
payloads, registry methods and literal inference in the key conversion API.
The [JavaScript comparison](results/functions/credo-emit.json) also checks the ten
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

With minimal libraries, typurs finished sooner in both series on the
independent synthetic reports, the enum modules, `compare-versions` and
`@stablelib/int`. TypeScript 7 finished sooner on `@stablelib/binary`, the
large single file and both Credo workloads. The linked-module timings were
within 1% in both series. Process startup matters especially for the small
packages. These timings do not establish a general speed advantage.

Compared with the [previous build](MODULES.md#repeated-measurements),
typurs checked the full Credo project faster in both series. Checking
the large single file and compiling Credo Web took longer. Credo Web
also used slightly more memory.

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
| [Credo Web, check and emit JS and declarations](results/functions/credo-web.json) | 257.53 | 29.46 | +774.2% |
| [Credo Web, repeat](results/functions/credo-web-repeat.json) | 252.87 | 29.55 | +755.8% |

A [separate memory probe](results/functions/credo-memory.json) compared the same
inputs and verified the four output files after every run. Each entry
is the median of six peak resident set sizes reported by macOS.

| Credo Web | Peak RSS (MiB) |
| --- | ---: |
| Previous typurs | 111.6 |
| Current typurs | 113.0 |
| TypeScript 7 | 79.4 |

### Full Credo project

The project check includes installed dependencies and uses the original
NodeNext configuration with `--noEmit`. Every run must exit cleanly with
no diagnostics. The two compilers provide different built-in libraries.

This build avoids repeated checks on cyclic imports. It also skips
collecting inference candidates in parts of conditional types that
contain no `infer` variables. The final type comparison still checks
all members.

| Input and operation | Typurs (ms) | TypeScript 7 (ms) | Change in elapsed time |
| --- | ---: | ---: | ---: |
| [Credo, check all ten files](results/functions/credo-check.json) | 3431.67 | 101.17 | +3292.1% |
| [Credo, repeat](results/functions/credo-check-repeat.json) | 3694.38 | 105.41 | +3404.9% |

### npm package sources

Each process checks a package entry and emits JavaScript and declarations.
The eight original TypeScript files use a common strict ES2022 configuration.
The runner also checks each package with default libraries. The table shows
only the runs with [minimal declarations](npm-globals.d.ts).

| Package | Typurs (ms) | TypeScript 7 (ms) | Change in elapsed time |
| --- | ---: | ---: | ---: |
| [compare-versions 6.1.1](results/functions/npm-sources.json) | 8.85 | 10.30 | −14.2% |
| [@stablelib/int 2.0.1](results/functions/npm-sources.json) | 5.09 | 8.36 | −39.1% |
| [@stablelib/binary 2.0.1](results/functions/npm-sources.json) | 11.38 | 10.18 | +11.7% |
| [compare-versions 6.1.1, repeat](results/functions/npm-sources-repeat.json) | 8.54 | 9.70 | −11.9% |
| [@stablelib/int 2.0.1, repeat](results/functions/npm-sources-repeat.json) | 5.08 | 8.19 | −37.9% |
| [@stablelib/binary 2.0.1, repeat](results/functions/npm-sources-repeat.json) | 10.67 | 9.24 | +15.4% |

Both compilers accepted valid consumers of each other's declarations and
flagged the same ten incorrect uses. Node parsed every emitted module and
the normalized JavaScript matched. These [checks](README.md#compiling-published-package-sources)
do not execute the packages. Typurs retains its built-in types while
TypeScript uses `--noLib`.

### Minimal global declarations

| Input and operation | Typurs (ms) | TypeScript 7 (ms) | Change in elapsed time |
| --- | ---: | ---: | ---: |
| [35 enum modules, check and emit JS and declarations](results/functions/upstream-enums.json) | 15.28 | 17.62 | −13.3% |
| [35 enum modules, repeat](results/functions/upstream-enums-repeat.json) | 16.40 | 17.59 | −6.8% |
| [100 reports × 20 rows, check](results/functions/modules-100.json) | 10.20 | 16.48 | −38.2% |
| [500 reports × 20 rows, check](results/functions/modules-500.json) | 24.84 | 41.47 | −40.1% |
| [500 reports × 20 rows, check and emit JS](results/functions/emit-500.json) | 63.24 | 90.13 | −29.8% |
| [500 reports, check and emit JS, repeat](results/functions/emit-500-repeat.json) | 61.99 | 86.87 | −28.6% |
| [35 linked modules × 32 interfaces, check](results/functions/chain-35.json) | 14.11 | 14.18 | −0.5% |
| [35 linked modules, repeat](results/functions/chain-35-repeat.json) | 14.85 | 14.84 | +0.1% |
| [One file, 1,000 points, check](results/functions/single-1000.json) | 13.71 | 13.70 | +0.1% |
| [One file, 5,000 points, check](results/functions/single-5000.json) | 52.13 | 36.44 | +43.1% |
| [One file, 20,000 points, check](results/functions/single-20000.json) | 198.90 | 117.28 | +69.6% |
| [20,000 points, repeat](results/functions/single-20000-repeat.json) | 198.48 | 120.04 | +65.3% |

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
timings on the four input shapes. Run `node tools/showcase.mjs --recorded`
to check the tables against the raw samples and view both series offline.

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
node --experimental-vm-modules tools/corpus.mjs 4923 4 --emit > tools/.cache/corpus.json
```

The last command records each mismatch and returns status 1 when differences
remain. The repository includes aggregate counts and the changes
since the previous build. Keep the full JSON to compare future runs with
`node tools/compare-corpus.mjs previous.json current.json`.

With the neighboring `purescript-credo` checkout and its installed packages,
run `node tools/npm-sources.mjs --bench 10` twice for the package results.
Run `node tools/credo-web.mjs` to exercise the two web modules. Run
`node tools/credo-web.mjs --bench 10` twice to repeat the timings. Use
`node tools/credo-project.mjs` for the full check and
`node tools/credo-types.mjs` for the negative controls. Use
`node --experimental-vm-modules tools/credo-emit.mjs` to compare JavaScript
modules. Run `node tools/credo-project.mjs --bench 5` twice to reproduce
the project timings. See the [method](README.md) for the macOS memory probe.
