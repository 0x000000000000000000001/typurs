# typurs 0.1.0-dev compared with TypeScript 7

Measured on 17 December 2026 on an Apple M4 Pro, Darwin arm64, with 14 logical
CPUs available. The [TypeScript revision](https://github.com/microsoft/TypeScript/tree/4ba2fafe7b605c38d963d3697128e34b9e9c7618)
reports 7.1.0-dev. Each linked JSON report includes both executable hashes.
The [initial measurements](INITIAL.md) and [previous build](FUNCTIONS.md)
use the same reference compiler.

The timed executable is native. The [pinned purust host](../BUILDING.md#try-it-locally)
compiled the PureScript sources to Rust. The compiler runs without Node.

## Compatibility

Build `c36e2690` passes `make test compare demo`, including 186 checker
cases, 237 targeted diagnostic comparisons and five runtime comparisons.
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
[overloads](../test/overloads.mjs), [iteration](../test/differential/iteration-sort.ts),
[repeated generic comparisons](../test/differential/sibling-applications.ts),
[closure writes](../test/differential/flow-write-scopes.ts), [tuple
cycles](../test/differential/tuple-mapped-cycles.ts) and [union size
limits](../test/differential/distributed-relations.ts).

The [upstream probe](results/relations/corpus.json) runs all 4,923 eligible
standalone files from the pinned compiler and conformance directories in
a single strict ESNext configuration. Exit status, diagnostic codes and
UTF-16 positions match on **3,270 inputs (66.4%)**, up from 3,209 (65.2%).
This excludes diagnostic wording, projects with dependencies and many
test-specific options. It measures agreement on this selected corpus.

| Outcome | [Initial](results/corpus.json) | [Previous](results/functions/corpus.json) | Current |
| --- | ---: | ---: | ---: |
| Both accepted | 522 | 1,398 | 1,420 |
| Both rejected with the same codes and positions | 429 | 1,811 | 1,850 |
| Typurs accepted an input that TypeScript rejected | 119 | 16 | 0 |
| Typurs rejected an input that TypeScript accepted | 1,329 | 453 | 431 |
| Both rejected with different diagnostics | 2,524 | 1,245 | 1,222 |
| Failed runs or timeouts | 0 | 0 | 0 |

Both tools now receive `--moduleDetection force`. The previous typurs
build used its default file classification. The reference compiler and
the input files are unchanged.

The [file-by-file comparison](results/relations/progress.json) records **61 new agreements**.
All previous matches still agree. Typurs also rejected every file that
TypeScript rejected in this run. Individual diagnostics can still be
missing or differ in code or position.

### JavaScript on accepted inputs

Both tools compiled all 1,420 shared positive cases again with checking
enabled. Node v24.8.0 parsed the output as ES modules without executing
them. TypeScript reprinted differing sources without comments before a
second text comparison. See the [method](README.md#comparing-emitted-javascript-on-the-corpus)
and [individual differences](results/relations/corpus.json).

| Result | Files | Meaning |
| --- | ---: | --- |
| `identical` | 40 | Same text before reprinting |
| `normalized` | 1,351 | Same text after reprinting |
| `different` | 29 | Different after reprinting |
| `unparsedReference` | 0 | Node could not parse the TypeScript output |
| `invalidJs` | 0 | Only the typurs output failed to parse in Node |
| `failedEmit` | 0 | Emission or comparison failed |

On files both builds emitted, 123 earlier differences now match and no
previous match was lost. The emitter reuses namespace names when safe
and places parameter property assignments after direct calls to `super()`.
[Namespace tests](../test/namespaces.mjs) also verify that reopened enums
keep the original object, that erased classes leave a runtime namespace
binding, and that uninitialized exports do not invoke getters.
Differences remain, including extra parentheses and generated names.
This probe does not run the upstream programs.

### Declaration files

The [declaration probe](results/relations/declarations.json) selects 578 standalone inputs
containing the word `export`. Both compilers use `--moduleDetection force`
and `--emitDeclarationOnly`. TypeScript 7 checks each generated declaration
through a separate namespace import with library checking enabled for
the generated files.

| Declaration outcome | Files |
| --- | ---: |
| Both rejected the source | 352 |
| Only TypeScript rejected the source | 0 |
| Only typurs rejected the source | 66 |
| Reference declarations failed to import | 0 |
| Only typurs declarations failed to import | 0 |
| Both emitted only an empty module marker | 87 |
| Same original text | 10 |
| Same text after reprinting | 28 |
| Extra empty export after reprinting | 7 |
| Other differences after reprinting | 28 |
| Probe failures | 0 |

TypeScript could import both sets of declarations for **160 of 160 files**.
Of these, 87 pairs contained only an empty module marker. Among the
remaining 73 pairs, 38 had matching text before or after reprinting.
The [import check](README.md#checking-declaration-files) can miss
differences in the types of individual exports.

### Project checks

Both compilers checked two unmodified web modules from `purescript-credo`
and emitted JavaScript and declarations in strict NodeNext mode. Both
accepted a valid consumer and detected all five intentional errors with
either set of declarations. The outputs produced identical QR images and
passed five HTTP scenarios using a local mock.

Both compilers accept the [full ten-file project](results/relations/credo.json)
using its original configuration. Both detect all six intentional errors
in a [separate probe](results/relations/credo-types.json) using the installed
packages, with matching codes and locations. These checks cover protocol
payloads, registry methods and literal inference in the key conversion API.
The [JavaScript comparison](results/relations/credo-emit.json) also checks the ten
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

With minimal libraries, typurs was faster in both series on the 500
independent reports, the enum modules and the linked modules. It also
compiled `compare-versions` and `@stablelib/int` faster. TypeScript 7
finished sooner on `@stablelib/binary`, the large single file and both
Credo workloads. Process startup matters especially for small packages.
These timings do not establish a general speed advantage.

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
| [Credo Web, check and emit JS and declarations](results/relations/credo-web.json) | 240.08 | 28.23 | +750.4% |
| [Credo Web, repeat](results/relations/credo-web-repeat.json) | 239.46 | 27.81 | +761.2% |

A [separate memory probe](results/relations/credo-memory.json) compared the same
inputs and verified the four output files after every run. Each entry
is the median of six peak resident set sizes reported by macOS.

| Credo Web | Peak RSS (MiB) |
| --- | ---: |
| Previous typurs | 113.0 |
| Current typurs | 100.4 |
| TypeScript 7 | 79.3 |

### Full Credo project

The project check includes installed dependencies and uses the original
NodeNext configuration with `--noEmit`. Every run must exit cleanly with
no diagnostics. The two compilers provide different built-in libraries.

[Imported types](../src/Typurs/Modules.purs) keep the names assigned in
their declaring module. This avoids traversing their definitions again
when another module re-exports them. Local aliases in the importing
module can no longer capture their references.

| Input and operation | Typurs (ms) | TypeScript 7 (ms) | Change in elapsed time |
| --- | ---: | ---: | ---: |
| [Credo, check all ten files](results/relations/credo-check.json) | 3079.75 | 82.68 | +3624.8% |
| [Credo, repeat](results/relations/credo-check-repeat.json) | 3107.66 | 82.82 | +3652.5% |

A [separate memory probe](results/relations/credo-rss.json) repeats this check on
the same files and installed dependencies. Each compiler ran six times
after warm-up, once in each possible order. The table shows median peak
resident memory. Compared with the [previous build](FUNCTIONS.md),
typurs used about 42% less peak memory on this project. It still used
nearly twice as much as TypeScript 7.

| Full Credo project | Peak RSS (MiB) |
| --- | ---: |
| Previous typurs | 737.5 |
| Current typurs | 428.4 |
| TypeScript 7 | 216.1 |

A [separate regression test](../test/retention.mjs) measures live
allocator pages at process exit for classes, unions and loops. It caught
a recursive closure retaining the symbol table. The [build notes](README.md#checking-retained-memory)
describe the fix in PureScript and how to reproduce the test.

### npm package sources

Each process checks a package entry and emits JavaScript and declarations.
The eight original TypeScript files use a common strict ES2022 configuration.
The runner also checks each package with default libraries. The table shows
only the runs with [minimal declarations](npm-globals.d.ts).

| Package | Typurs (ms) | TypeScript 7 (ms) | Change in elapsed time |
| --- | ---: | ---: | ---: |
| [compare-versions 6.1.1](results/relations/npm-sources.json) | 7.25 | 8.41 | −13.8% |
| [@stablelib/int 2.0.1](results/relations/npm-sources.json) | 4.01 | 6.49 | −38.2% |
| [@stablelib/binary 2.0.1](results/relations/npm-sources.json) | 10.36 | 8.62 | +20.1% |
| [compare-versions 6.1.1, repeat](results/relations/npm-sources-repeat.json) | 7.32 | 8.28 | −11.6% |
| [@stablelib/int 2.0.1, repeat](results/relations/npm-sources-repeat.json) | 4.01 | 6.54 | −38.7% |
| [@stablelib/binary 2.0.1, repeat](results/relations/npm-sources-repeat.json) | 10.47 | 8.75 | +19.6% |

Both compilers accepted valid consumers of each other's declarations and
flagged the same ten incorrect uses. Node parsed every emitted module and
the normalized JavaScript matched. These [checks](README.md#compiling-published-package-sources)
do not execute the packages. Typurs retains its built-in types while
TypeScript uses `--noLib`.

### Minimal global declarations

| Input and operation | Typurs (ms) | TypeScript 7 (ms) | Change in elapsed time |
| --- | ---: | ---: | ---: |
| [35 enum modules, check and emit JS and declarations](results/relations/upstream-enums.json) | 15.49 | 17.08 | −9.3% |
| [35 enum modules, repeat](results/relations/upstream-enums-repeat.json) | 15.19 | 15.91 | −4.5% |
| [100 reports × 20 rows, check](results/relations/modules-100.json) | 9.58 | 15.85 | −39.5% |
| [500 reports × 20 rows, check](results/relations/modules-500.json) | 26.13 | 37.59 | −30.5% |
| [500 reports × 20 rows, check and emit JS](results/relations/emit-500.json) | 59.35 | 91.08 | −34.8% |
| [500 reports, check and emit JS, repeat](results/relations/emit-500-repeat.json) | 59.95 | 89.12 | −32.7% |
| [35 linked modules × 32 interfaces, check](results/relations/chain-35.json) | 11.95 | 12.67 | −5.6% |
| [35 linked modules, repeat](results/relations/chain-35-repeat.json) | 12.05 | 12.70 | −5.1% |
| [One file, 1,000 points, check](results/relations/single-1000.json) | 13.33 | 12.06 | +10.6% |
| [One file, 5,000 points, check](results/relations/single-5000.json) | 53.67 | 32.69 | +64.2% |
| [One file, 20,000 points, check](results/relations/single-20000.json) | 211.46 | 109.08 | +93.9% |
| [20,000 points, repeat](results/relations/single-20000-repeat.json) | 210.63 | 109.59 | +92.2% |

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
node tools/corpus-declarations.mjs > tools/.cache/declarations.json
node --experimental-vm-modules tools/corpus.mjs 4923 4 --emit > tools/.cache/corpus.json
```

The last two commands record mismatches and return status 1 when differences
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
the project timings. See the [method](README.md) for the macOS memory probes.
