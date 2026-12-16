# Checking Typurs against TypeScript 7

These development tools use Node 22+ and Go 1.27. They expect a release
`bin/typurs` and the [pinned Microsoft TypeScript source](https://github.com/microsoft/TypeScript/tree/4ba2fafe7b605c38d963d3697128e34b9e9c7618)
at `../TypeScript`. Set `TS_SOURCE` to use another local path and `TYPURS`
to select a specific Typurs executable. Run from the Typurs root.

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
```

The first command verifies the source revision and builds Microsoft's Go
compiler, version 7.1.0-dev, with the bundled libraries in `tools/.cache/tsc`.
Rebuild it after changing the reference. Only the test and benchmark tools
invoke this binary.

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

## Parallel project checking

Projects with at least four root files use up to 16 workers,
defaulting to available hardware parallelism within that bound. Set
`TYPURS_JOBS=1` for the serial traversal, or choose another value up to 16.
This controls Typurs only. The report records both `TYPURS_JOBS` and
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
Each scenario checks a negative control first. Changing the final argument to
a string must yield TS2345 at the same location in both executables. Each
executable then gets one unmeasured valid run. Measured runs alternate order,
launch fresh processes and include startup and input reads with warm OS
caches. Unexpected diagnostics, crashes or status codes abort the benchmark.

The optional fourth argument `--emit` times checking and JavaScript emission
for a project. Before each timed process starts, the runner removes only its
own output directory in the temporary project. After timing, the runner
checks every output path, loads every generated report under Node and verifies
every status and the entry point against their expected values. The hash of
the resulting sequence must be identical for both compilers. The time to
execute that JavaScript is excluded. The initial negative control runs with
`--noEmit` in both modes.

- **Minimal** includes a script that defines the ten empty global interfaces
  required by TypeScript in strict mode with `--noLib`. Both compilers read
  byte-identical input.
- **Default libraries** omits the ten declarations.
  TypeScript still loads and binds its standard libraries with
  `--skipLibCheck`. Typurs does not load them. This measures the effect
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
