# typurs 0.1.0-dev compared with TypeScript 7

Measured on 17 December 2026 on an Apple M4 Pro, Darwin arm64, with 14 logical
CPUs available. The [TypeScript revision](https://github.com/microsoft/TypeScript/tree/4ba2fafe7b605c38d963d3697128e34b9e9c7618)
reports 7.1.0-dev. Each linked JSON report includes both executable hashes.
The [initial measurements](INITIAL.md) and [previous build](MAPPED.md)
use the same reference compiler.

The timed executable is native. The [pinned purust host](../BUILDING.md#try-it-locally)
compiled the PureScript sources to Rust. The compiler runs without Node.

## Compatibility

Build `b440474b` passes `make test compare demo`, including 186 checker
cases, 268 targeted diagnostic comparisons and seven runtime comparisons.
The suite checks package lookup, declarations, project mode, source maps
and execution of the invoice and [parcel tracking](../examples/events/main.mts)
examples. Both compilers also detect three intentional mistakes in a
[parcel consumer](../examples/events/wrong.mts) against either set of
declarations. A second API exercises conditional, template, mapped,
tuple and unique symbol types. Both compilers detected all eight invalid
uses of that API. Separate probes cover triple-slash references, package
type roots, ambient modules, global augmentations and method variance.
Additional tests check [overloaded methods](../test/overloads.mjs),
[computed keys](../test/differential/object-expression-keys.ts), [getter and setter types](../test/differential/accessor-read-write.ts),
[private imports](../test/import-visibility.mjs), [namespace aliases](../test/qualified-imports.mjs),
[block-scoped enums](../test/enum.mjs), [separate type and value exports](../test/export-facets.mjs),
[callback inference](../test/differential/callback-bound-inference.ts) and
[guarded reads](../test/differential/guard-definite-assignment.ts).
[Mapped type tests](../test/mapped-projections.mjs) cover collisions,
modifiers and diagnostic order at different object widths.
Additional checks exercise [config-relative path mappings](../test/paths.mjs),
[merged enums](../test/differential/enum-merge.ts) and
[renamed generic exports](../test/generics.mjs) in source and declaration files.

The [upstream probe](results/generics/corpus.json) runs all 4,923 eligible
standalone files from the pinned compiler and conformance directories in
a single strict ESNext configuration. Exit status, diagnostic codes and
UTF-16 positions match on **3,409 inputs (69.2%)**, up from 3,384 (68.7%).
This excludes diagnostic wording, projects with dependencies and many
test-specific options. It measures agreement on this selected corpus.

| Outcome | [Initial](results/corpus.json) | [Previous](results/mapped/corpus.json) | Current |
| --- | ---: | ---: | ---: |
| Both accepted | 522 | 1,476 | 1,493 |
| Both rejected with the same codes and positions | 429 | 1,908 | 1,916 |
| Typurs accepted an input that TypeScript rejected | 119 | 0 | 0 |
| Typurs rejected an input that TypeScript accepted | 1,329 | 375 | 358 |
| Both rejected with different diagnostics | 2,524 | 1,164 | 1,156 |
| Failed runs or timeouts | 0 | 0 | 0 |

The [file-by-file comparison](results/generics/progress.json) records **25 new agreements**.
All previous matches still agree. Both builds used the same reference
compiler, input files and module detection settings. Both rejected every
invalid source in this sample. Individual errors can still be missed.

### JavaScript on accepted inputs

Both tools compiled all 1,493 shared positive cases again with checking
enabled. Node v24.8.0 parsed the output as ES modules without executing
them. TypeScript reprinted differing sources without comments before a
second text comparison. See the [method](README.md#comparing-emitted-javascript-on-the-corpus)
and [individual differences](results/generics/corpus.json).

| Result | Files | Meaning |
| --- | ---: | --- |
| `identical` | 41 | Same text before reprinting |
| `normalized` | 1,450 | Same text after reprinting |
| `different` | 2 | Different after reprinting |
| `unparsedReference` | 0 | Node could not parse the TypeScript output |
| `invalidJs` | 0 | Only the typurs output failed to parse in Node |
| `failedEmit` | 0 | Emission or comparison failed |

The [output comparison](results/generics/progress.json) records 20 additional matches
after reprinting on files that both builds emitted. All previous matches
still agree. The remaining differences concern a preserved comment
and the grouping of a function expression. This probe does not run
upstream programs. Separate tests execute locally written
[assertions](../test/differential/emit/assertion-groups.ts),
[namespaces](../test/namespaces.mjs) and [enums](../test/enum.mjs)
after compilation with both tools.

### Declaration files

The [declaration probe](results/generics/declarations.json) selects 578 standalone inputs
containing the word `export`. Both compilers use `--moduleDetection force`
and `--emitDeclarationOnly`. TypeScript 7 checks each generated declaration
through a separate namespace import with library checking enabled for
the generated files.

| Declaration outcome | Files |
| --- | ---: |
| Both rejected the source | 352 |
| Only TypeScript rejected the source | 0 |
| Only typurs rejected the source | 60 |
| Reference declarations failed to import | 0 |
| Only typurs declarations failed to import | 0 |
| Both emitted only an empty module marker | 87 |
| Same original text | 10 |
| Same text after reprinting | 35 |
| Extra empty export after reprinting | 7 |
| Other differences after reprinting | 27 |
| Probe failures | 0 |

TypeScript could import both sets of declarations for **166 of 166 files**.
Of these, 87 pairs contained only an empty module marker. Among the
remaining 79 pairs, 45 had matching text before or after reprinting.
The [import check](README.md#checking-declaration-files) can miss
differences in the types of individual exports.

### Project checks

Both compilers checked two unmodified web modules from `purescript-credo`
and emitted JavaScript and declarations in strict NodeNext mode. Both
accepted a valid consumer and detected all five intentional errors with
either set of declarations. The outputs produced identical QR images and
passed five HTTP scenarios using a local mock.

Both compilers accept the [full ten-file project](results/generics/credo.json)
using its original configuration. Both detect all six intentional errors
in a [separate probe](results/generics/credo-types.json) using the installed
packages, with matching codes and locations. These checks cover protocol
payloads, registry methods and literal inference in the key conversion API.
The [JavaScript comparison](results/generics/credo-emit.json) also checks the ten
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

With minimal libraries, typurs finished sooner in both series on
independent modules and mapped properties. TypeScript 7 finished sooner
on the large single file and both Credo workloads. Process startup matters
especially for small packages. These timings do not establish a general
speed advantage.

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
| [Credo Web, check and emit JS and declarations](results/generics/credo-web.json) | 231.75 | 27.76 | +734.8% |
| [Credo Web, repeat](results/generics/credo-web-repeat.json) | 231.79 | 26.78 | +765.6% |

A [separate memory probe](results/generics/credo-memory.json) compared the same
inputs and verified the four output files after every run. Each entry
is the median of six peak resident set sizes reported by macOS.

| Credo Web | Peak RSS (MiB) |
| --- | ---: |
| Previous typurs | 84.7 |
| Current typurs | 83.8 |
| TypeScript 7 | 79.3 |

### Full Credo project

The project check includes installed dependencies and uses the original
NodeNext configuration with `--noEmit`. Every run must exit cleanly with
no diagnostics. The two compilers provide different built-in libraries.

The compiler now [keeps a reference to the original declaration](../src/Typurs/Modules.purs)
when a module re-exports a generic object type. The checker can recognize
matching instantiations reached through different imports before expanding
their properties. The
[regression test](../test/generics.mjs) includes renamed exports,
dependent defaults and a type alias that swaps its arguments.

| Input and operation | Typurs (ms) | TypeScript 7 (ms) | Change in elapsed time |
| --- | ---: | ---: | ---: |
| [Credo, check all ten files](results/generics/credo-check.json) | 1872.21 | 81.52 | +2196.7% |
| [Credo, repeat](results/generics/credo-check-repeat.json) | 1882.22 | 82.56 | +2179.7% |

A [separate memory probe](results/generics/credo-rss.json) repeats this check on
the same files and installed dependencies. Each compiler ran six times
after warm-up, once in each possible order. The table pairs median peak
resident memory with the two sets of median times from each build's
separate timing runs. Both builds checked the same sources and dependencies.
The current build took about 29% less time than the previous typurs build
in both series. TypeScript 7 remains substantially faster on this project.

| Full Credo project | Peak RSS (MiB) | Series A (ms) | Series B (ms) |
| --- | ---: | ---: | ---: |
| Previous typurs | 358.1 | [2636.90](results/mapped/credo-check.json) | [2632.68](results/mapped/credo-check-repeat.json) |
| Current typurs | 338.4 | [1872.21](results/generics/credo-check.json) | [1882.22](results/generics/credo-check-repeat.json) |
| TypeScript 7 | 216.3 | [81.52](results/generics/credo-check.json) | [82.56](results/generics/credo-check-repeat.json) |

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
| [compare-versions 6.1.1](results/generics/npm-sources.json) | 7.53 | 8.49 | −11.3% |
| [@stablelib/int 2.0.1](results/generics/npm-sources.json) | 4.10 | 6.45 | −36.4% |
| [@stablelib/binary 2.0.1](results/generics/npm-sources.json) | 11.43 | 8.56 | +33.5% |
| [compare-versions 6.1.1, repeat](results/generics/npm-sources-repeat.json) | 7.35 | 8.35 | −11.9% |
| [@stablelib/int 2.0.1, repeat](results/generics/npm-sources-repeat.json) | 4.14 | 6.51 | −36.4% |
| [@stablelib/binary 2.0.1, repeat](results/generics/npm-sources-repeat.json) | 11.50 | 8.42 | +36.7% |

Both compilers accepted valid consumers of each other's declarations and
flagged the same ten incorrect uses. Node parsed every emitted module and
the normalized JavaScript matched. These [checks](README.md#compiling-published-package-sources)
do not execute the packages. Typurs retains its built-in types while
TypeScript uses `--noLib`.

### Minimal global declarations

| Input and operation | Typurs (ms) | TypeScript 7 (ms) | Change in elapsed time |
| --- | ---: | ---: | ---: |
| [35 enum modules, check and emit JS and declarations](results/generics/upstream-enums.json) | 14.82 | 16.30 | −9.1% |
| [35 enum modules, repeat](results/generics/upstream-enums-repeat.json) | 15.92 | 16.23 | −2.0% |
| [100 reports × 20 rows, check](results/generics/modules-100.json) | 9.95 | 15.17 | −34.4% |
| [500 reports × 20 rows, check](results/generics/modules-500.json) | 28.37 | 36.46 | −22.2% |
| [500 reports × 20 rows, check and emit JS](results/generics/emit-500.json) | 60.69 | 88.90 | −31.7% |
| [500 reports, check and emit JS, repeat](results/generics/emit-500-repeat.json) | 61.27 | 86.82 | −29.4% |
| [35 linked modules × 32 interfaces, check](results/generics/chain-35.json) | 12.96 | 12.59 | +2.9% |
| [35 linked modules, repeat](results/generics/chain-35-repeat.json) | 12.67 | 12.52 | +1.2% |
| [2,500 mapped properties, check](results/generics/mapped-2500.json) | 8.74 | 11.00 | −20.6% |
| [2,500 mapped properties, repeat](results/generics/mapped-2500-repeat.json) | 8.58 | 10.87 | −21.0% |
| [One file, 1,000 points, check](results/generics/single-1000.json) | 13.58 | 11.64 | +16.6% |
| [One file, 5,000 points, check](results/generics/single-5000.json) | 56.18 | 32.44 | +73.2% |
| [One file, 20,000 points, check](results/generics/single-20000.json) | 222.26 | 108.79 | +104.3% |
| [20,000 points, repeat](results/generics/single-20000-repeat.json) | 222.48 | 109.10 | +103.9% |

### Mapped properties across builds

The [mapped type checker](../src/Typurs/Check/Mapped.purs) processes
distinct public properties in source order. It retains the original
declaration for projected generic arguments. Overloads, symbols and
index signatures still require separate lookup rules.

The [previous build](MAPPED.md) and current build use the same generated input,
minimal globals, ten measured processes per series and the same last-property
check. Each link includes a TypeScript 7 measurement alongside typurs.

| Build | Series A (ms) | Series B (ms) |
| --- | ---: | ---: |
| Previous typurs | [8.56](results/mapped/mapped-2500.json) | [8.73](results/mapped/mapped-2500-repeat.json) |
| Current typurs | [8.74](results/generics/mapped-2500.json) | [8.58](results/generics/mapped-2500-repeat.json) |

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
- The **mapped properties** test transforms an interface with optional
  and readonly fields. Assigning the result to a second interface checks
  every required property. Changing its last type to `never` must produce
  TS2322 at the same position in both compilers.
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
timings on five input shapes. Run `node tools/showcase.mjs --recorded`
to check the tables against the raw samples and view both series offline.

```sh
make test compare demo
node tools/upstream-enums.mjs --bench 10
node bench/check.mjs 20 10 100
node bench/check.mjs 20 10 500
node bench/check.mjs 20 10 500 --emit
node bench/check.mjs 32 10 35 --chain
node bench/check.mjs 2500 10 0 --mapped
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
