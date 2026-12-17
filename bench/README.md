# Checking typurs against TypeScript 7

These development tools use Node 22+ and Go 1.27. They expect a release
`bin/typurs` and the [pinned Microsoft TypeScript source](https://github.com/microsoft/TypeScript/tree/4ba2fafe7b605c38d963d3697128e34b9e9c7618)
at `../TypeScript`. Set `TS_SOURCE` to use another local path and `TYPURS`
to select a specific typurs executable. Run from the typurs root.

```sh
node tools/reference.mjs
node tools/differential.mjs
node tools/project.mjs
node tools/upstream-enums.mjs
node tools/upstream-enums.mjs --bench 10 > enum-timings.json
node test/parallel.mjs
node tools/corpus.mjs 100 > corpus.json
node bench/check.mjs 1000 10 > timings.json
node bench/check.mjs 20 10 100 > project-timings.json
node bench/check.mjs 20 10 500 --emit > compile-timings.json
node bench/check.mjs 32 10 35 --chain > chain-timings.json
```

The first command verifies the source revision and builds Microsoft's Go
compiler, version 7.1.0-dev, with the bundled libraries in `tools/.cache/tsc`.
Rebuild it after changing the reference. Only the test and benchmark tools
invoke this binary.

Run `node bench/verify.mjs` to audit the [published results](RESULTS.md)
without rebuilding either compiler. It checks the corpus totals, changes
in each outcome and the list of new false acceptances. It regenerates the
synthetic inputs, compares repeated output hashes and recalculates each
timing and memory row from individual samples. It verifies Credo's output
paths, negative controls and input hashes. Add `--local` to check
the hashes of `bin/typurs` and `tools/.cache/tsc` against those recorded
for the run. Add `--upstream` to recompute the enum input digest from
the pinned Git blobs and the minimal global declarations. The flags can
be combined.

## Correctness

The differential suite checks the process exit code and every diagnostic's
file, one-based line, UTF-16 column and TS number on isolated inputs in
`test/differential/`. It ignores wording and order. The reference checks
strict ESNext modules with `--noEmit --skipLibCheck`. It also runs
`node tools/emit.mjs`, which compiles trusted examples with
`--noCheck` and compares their exported values under Node. This probes
runtime behavior without assuming byte-identical JavaScript formatting.
The project test checks a type error at a call to an imported function,
the complete set of JavaScript output paths, and an executed ESM entry
point that consumes two reports. Diagnostic paths resolve to their
canonical source file before comparison.

The declaration tests in `make compare` include
[`test/type-functions.mjs`](../test/type-functions.mjs). Both compilers
produce declarations for a generic API using mapped, conditional, tuple,
template and unique symbol types. Both consumers check each set, including
eight invalid uses, with library checking enabled. The harness also runs
the generated JavaScript for the API and the [parcel tracking example](../examples/events/main.mts).
It also checks generic trees twenty levels deep. Two branches share a
child type, and the negative controls change only the last branch of
the source or target. Both compilers must flag the same assignments.
Each compiler checks three [incorrect uses](../examples/events/wrong.mts)
of the parcel API against the declarations produced by each compiler.
Both compilers execute a custom `Symbol.search` method and check computed
keys against each set of declarations. [Ambient module tests](../test/ambient.mjs)
cover triple-slash directives, type roots and declaration merging.
[Namespace tests](../test/namespaces.mjs) exercise global augmentations,
private names, updates to exports and JavaScript execution.
[Module tests](../test/modules.mjs) cover cyclic import graphs in both
directions, circular inference errors and the emitted declarations.
[Generator tests](../test/generators.mjs) check delegation, async iteration,
defaults and declaration consumers. [Node tests](../test/node.mjs) compare
declaration checking with `skipLibCheck` enabled and disabled. They resolve
different types from the same package name in a single compilation.

The optional `node tools/credo-web.mjs` integration probe uses the neighboring
`purescript-credo` project and its installed dependencies. It compiles
`examples/web/src/Web/Http.ts` and `Qr.ts` with strict NodeNext options,
an ES2022 target and declarations. Both compilers check a valid consumer
and five intentional errors against each set of declarations. The probe
compares locally generated QR images and checks five requests with a mocked
`fetch`. It writes to a temporary directory. This is a compatibility check
for those two modules. Run `node tools/credo-project.mjs` separately to
compare the full project using its original configuration. This command
records the revision, input hashes, executable hashes and diagnostic
codes and locations. Use those locations to distinguish resolved errors
from new ones when comparing builds.
A mismatch sets exit status 1.

Run `node --experimental-vm-modules tools/credo-emit.mjs` to compare
the JavaScript output for the full project. Node parses the ECMAScript
modules and links the local imports. The harness compares the output
tree, module requests and exported names. External packages are replaced
with inert modules for linking. No generated JavaScript is evaluated.

Run `node tools/credo-types.mjs` for a separate [negative control](../test/integration/credo.mts).
The fixture has six intentional errors alongside correct assignments.
The probe compares codes and positions with both compilers. It only
checks types and never runs the packages.

Run `node tools/credo-project.mjs --bench 5` twice to measure checking
the full project. The tool requires a clean checkout and a successful
warm-up by each compiler. Timed runs alternate which compiler goes first
and must agree with the warm-up. Input hashes include all tracked TypeScript
sources, the configuration, package metadata and lockfile. The tool also
hashes the installed TypeScript sources and package manifests before and
after the timed runs. Both compilers use their own default libraries and
the original project configuration with `--noEmit`.

Run `node tools/credo-web.mjs --bench 10` twice for the two timed series.
Each compiler checks the original files and writes both JavaScript and
declarations. Both use the installed packages and their own default
libraries. Library coverage differs between the two compilers. Both
warm-ups must pass the consumer and runtime checks. Each measured process
starts with a clean output directory. The harness verifies all four output
hashes against that compiler's warm-up outside the timer. The report also
records the package lock and hashes declaration files and package metadata
for `qrcode`, its types, Node types and `undici-types`.

On macOS, `node tools/credo-web.mjs --memory` records six peak resident
set sizes per compiler with `/usr/bin/time -l`. An optional path after
`--memory` adds a previous typurs binary. This runs independently from
the timings. Each process writes a fresh output directory. The previous
binary must reproduce the current typurs outputs byte for byte.

The upstream enum command reads 35 generated TypeScript API modules directly
from the pinned Git objects in `packages/typescript/src/enums`. It compiles
the modules with both tools, loads the emitted JavaScript in Node, and
compares all exported properties, including reverse mappings. Both tools
consume both sets of declarations with 1,090 positive member checks and a
deliberately invalid assignment per module. The test is limited to this
directory, which contains no imports between these modules.

The optional `--bench 10` mode uses one warm-up and ten fresh processes per
compiler in alternating order. Both read a shared `globals.d.ts` with ten
empty interfaces. TypeScript uses `--noLib --moduleDetection legacy`.
Each run starts with an empty output directory and times checking plus JS
and declaration emission. The harness verifies the 70 output paths and
their SHA-256 digest after every run. Only the last set goes through the
runtime and declaration tests. Validation is outside the timed interval.
The short duration makes process startup and filesystem costs significant.

The corpus command orders upstream compiler and conformance paths by SHA-256
and takes the first requested number. It selects single-file TypeScript
sources using conservative text filters. It skips declarations, module
dependencies, virtual files and harness directives except simple targets,
strict mode and no-emit. Each source is copied into a scratch directory,
then checked in the same fixed strict ESNext mode as the local fixtures.
Consequently these are differential probes on upstream inputs. They do
not reproduce the upstream test runner's configuration matrix. The JSON
includes the eligible count, mismatches and separate process failures
(including the 30-second timeout). A difference causes a nonzero exit.
The optional second argument selects 1 to 16 independent test workers.
Each has its own scratch directory. The report retains the original sorted
order and checks the hashes of both executables before and after the run.

Compare two complete reports with
`node tools/compare-corpus.mjs previous.json current.json`. This requires
identical reference binaries, revision, corpus sizes and settings. The
comparison lists lost agreements and new false acceptances by source path.
The `missedErrors` field includes every input that typurs accepted despite
TypeScript diagnostics, along with the expected positions and codes.

## Parallel project checking

Projects with at least four root files use up to 16 workers,
defaulting to available hardware parallelism within that bound. Set
`TYPURS_JOBS=1` for the serial traversal, or choose another value up to 16.
This controls typurs only. The report records both `TYPURS_JOBS` and
`GOMAXPROCS` if set.

The standard purust build uses local reference counting (`Rc`). Each
worker receives the capture-free `checkBatch` function pointer and an
owned copy of its options. Completed results travel back as owned data.
The Rust boundary copies strings, booleans, arrays and nested records by
field name. Syntax trees and reference-counted values stay local to their
thread. A captured function, unsupported value or thread creation failure
causes a serial retry.

Workers check contiguous groups of root files. Each group has a private
module cache, so multiple workers may read and check the same dependency.
Results merge in input order by canonical file path. A group that discovers
more than twice its root count in modules triggers a serial retry, as
do diagnostics and conflicting import bases for the same canonical file.
Consequently, a failing or tightly connected project can pay for both
traversals. All writes happen after the merge or retry.

Set `TYPURS_TRACE_JOBS=1` to print the number of workers whose outputs
merged, or a serial retry message, on stderr. A direct serial traversal
prints neither. The parallel tests check this trace and compare diagnostics,
JavaScript, source maps and declarations byte for byte with 1, 4 and 8 workers. They
exercise shared imports, Unicode, errors, cycles, a long chain and symlinks.

```sh
make build dev
node test/parallel.mjs
TYPURS=bin/typurs-dev node test/parallel.mjs
```

To measure the effect of worker count on the same release build, run
`TYPURS_JOBS=1 node bench/check.mjs 20 10 100` and repeat with the default.

## Timings

The first argument gives the number of declarations and corresponding
typed calls per input. The second gives measured rounds per executable,
at least three. By default the benchmark uses one file containing points
and a scaling function. Passing a third argument of two or more switches
to a project with that many report modules. These import a common model
through relative ESM specifiers and include type aliases, renamed imports,
object literals and calls. The entry point imports two reports. The other
reports are discovered through the project glob. The project input hash
covers the JSON serialization of the complete map of file paths to contents.
With `--chain` as the fourth argument, the third argument gives the depth
of a dependency chain and the first gives the number of exported interfaces
per file. Only the entry point and any minimal global declarations are roots.
Each layer imports the previous layer under private aliases. Every entry
point call reads a property through the entire chain. Intermediate values
are boolean. The bottom layer alone provides the string and number values
that the calls require.

Each scenario checks a negative control first. A type mismatch in the
final call must yield TS2345 at the same location in both executables. Each
executable then gets one unmeasured valid run. Measured runs alternate order,
launch fresh processes and include startup and input reads with warm OS
caches. Unexpected diagnostics, crashes or status codes abort the benchmark.

The optional fourth argument `--emit` times checking and JavaScript emission
for a project. Before each timed process starts, the runner removes only its
own output directory in the temporary project. After timing, the runner
checks the file paths and the SHA-256 digest of the tree against the warm-up
for that compiler. It loads the final outputs under Node and verifies every
status and the entry point against their expected values. The hash of
the resulting sequence must be identical for both compilers. The time to
execute that JavaScript is excluded. The initial negative control runs with
`--noEmit` in both modes.

- **Minimal** includes a script that defines the ten empty global interfaces
  required by TypeScript in strict mode with `--noLib`. Both compilers read
  byte-identical input.
- **Default libraries** omits the ten declarations.
  TypeScript still loads and binds its standard libraries with
  `--skipLibCheck`. typurs does not load them. This measures the effect
  of that extra work along with any differences in compiler behavior.

The report includes commands' options, input and binary hashes, machine,
raw milliseconds, medians and ranges. Generate the single-file source for profiling
with `node bench/workload.mjs 1000`, adding `--minimal` or `--negative` as
needed. The workload probes a small subset of checking. It cannot establish
a speedup on full TypeScript projects. The local `../altbak.pub/README.md`
has no TypeScript compilation baseline. Its b8x table times PureScript builds
through purust and Cargo, which measure a different operation.

To inspect CPU samples and allocator statistics on macOS, use the same
release binary, keeping the profiled runs separate from timed runs.

```sh
node bench/workload.mjs 20000 --minimal > tools/.cache/points.ts
samply record -s --unstable-presymbolicate --iteration-count 5 \
  -o tools/.cache/cpu.json -- ./bin/typurs --noEmit tools/.cache/points.ts
MIMALLOC_SHOW_STATS=1 /usr/bin/time -l ./bin/typurs --noEmit tools/.cache/points.ts
```
