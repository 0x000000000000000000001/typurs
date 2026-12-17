# Checking typurs against TypeScript 7

Run `node tools/showcase.mjs --recorded` with Node 22+ for a quick audit
and side-by-side view of the recorded medians. This works offline.

The [README chart](../README.md#performance-wip) shows every workload
with minimal libraries where typurs recorded a lower median in both series.
Each bar shows the percentage of time saved within that series, calculated as
`100 × (1 − typurs median / TypeScript 7 median)`. The rows are ordered by
the smaller of the two gains. A short run can be sensitive to startup costs
and noise even when the direction repeats.

The expandable table includes slower workloads, single series and the
Credo projects with installed dependencies. Ratios divide the typurs median
by the TypeScript 7 median. The [full results](RESULTS.md#repeated-measurements)
link to the samples. Run `node tools/gen-readme-charts.mjs` to refresh both
themes or add `--check` to verify the generated files and README links.

Follow the [build guide](../BUILDING.md#try-it-locally) to set up the
pinned purust workspace. To collect new results, the tools use Node 22+
and Go 1.27. They expect a release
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
node bench/check.mjs 2500 10 0 --mapped > mapped-timings.json
node bench/check.mjs 512 10 0 --filtered > filtered-timings.json
node bench/check.mjs 96 10 0 --indexed > indexed-timings.json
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
the pinned Git blobs and the minimal global declarations, and to check
the selected corpus paths against the upstream checkout. Add
`--npm-sources` to check the original npm inputs on disk. The flags can
be combined. A fresh build can have a different hash because the binary
contains a build timestamp. Use `--local` with the original executables.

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
[Alias tests](../test/import-cycles.mjs) check circular imports and legal
recursive types in both root orders. [Script tests](../test/script-projects.mjs)
compare merge diagnostics across files and check that imported modules can
read global types declared later in the project's file list.
[Import attribute tests](../test/import-attributes.mjs) exercise ambient
module selection and inspect the generated JavaScript and declarations.
[UMD tests](../test/umd.mjs) compare access to globals from scripts and
modules with and without `allowUmdGlobalAccess`. [Augmentation tests](../test/augment.mjs)
follow interface changes through re-exports and check consumers of the
generated declarations.
[Generic API tests](../test/generics.mjs) check that re-exporting a
function from a module with a local `NoInfer` alias preserves its signature.
[Path mapping tests](../test/paths.mjs) distinguish the directories of
the configuration, importer and running process. [Import recovery
tests](../test/import-recovery.mjs) check that errors in other expressions
survive a failed lookup. The [enum suite](../test/enum.mjs) compares
runtime identity and reverse mappings after merged declarations. It also
checks inlined string escapes and which namespaces remain at runtime.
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
the timings. Each process writes a fresh output directory. Each binary must
pass the same declaration and runtime checks in its own warm-up. Every
measured process must reproduce its own four outputs byte for byte.

On macOS, run `node tools/credo-rss.mjs [previous-binary]` to measure
the full Credo project with `--noEmit --project tsconfig.json`. After one
warm-up per compiler, six fresh processes per compiler run in balanced
order. With a previous typurs binary, each of the six possible orders
runs once. Every check must exit successfully without diagnostics.
The probe verifies the clean checkout, source and dependency hashes,
and compiler binaries. It records peak resident bytes from
`/usr/bin/time -l` separately from timing runs. The table reports
the median in MiB.

To compare two typurs releases, save the old binary before rebuilding
and run `node tools/credo-pair.mjs /path/to/old/typurs`. Both releases
must use mimalloc. The [paired probe](../tools/credo-pair.mjs) verifies
that TypeScript 7 accepts the project, then alternates the two releases
over two series. Each series starts with a warm-up pair and measures five
pairs. The first measured release changes between series. Each fresh
process must succeed without diagnostics. The probe checks the project,
dependency and binary hashes and records elapsed time and peak resident
memory. Allocator reporting affects timing, so compare those times only
within this experiment.

The [results](RESULTS.md) keep earlier comparisons on the same Credo
checkout and machine. Each arrow connects two medians from one series.
Before replacing `credo-pair.json`, save the previous report as
`credo-<before>-<after>.json` in `bench/results/`, using the first eight
hex digits of each binary's SHA-256. Update the tables with the medians
from each run. `node bench/verify.mjs` recalculates those medians and
checks the full hashes where consecutive comparisons meet.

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
Both tools now receive `--moduleDetection force`. Earlier typurs builds
used their default file classification because they lacked this option.
These are differential probes on upstream inputs. They do
not reproduce the upstream test runner's configuration matrix. The JSON
includes the eligible count, mismatches and separate process failures
(including the 30-second timeout). A difference causes a nonzero exit.
The optional second argument selects 1 to 16 independent test workers.
Each has its own scratch directory. The report retains the original sorted
order and checks the hashes of both executables before and after the run.

Compare two complete reports with
`node tools/compare-corpus.mjs previous.json current.json`. This requires
the same reference binary, revision, corpus sizes and comparison mode. The
comparison lists lost agreements and new false acceptances by source path.
The `missedErrors` field includes every input that typurs accepted despite
TypeScript diagnostics, along with the expected positions and codes.
The `diagnostics` field also counts errors in files that both compilers
reject. The comparison pairs occurrences with the same input, filename,
position and code. Duplicates count separately. The `missing` and `extra`
totals track changes in each direction. Inspect `newlyMissing` for
previously reported errors that typurs now misses.

## Checking multi-file projects

```sh
node test/corpus-projects.mjs
node tools/corpus.mjs 9999 4 --projects > tools/.cache/projects.json
```

This separate probe extracts the virtual files from
[`@filename` tests](../tools/corpus-projects.mjs) in the same pinned checkout.
The limit selects up to that many projects in SHA-256 path order.
Each project gets a fresh directory, a generated configuration and one
check per compiler. No upstream code runs.

The probe uses strict ESNext, bundler resolution, legacy module detection,
`skipLibCheck` and an empty list of automatic type packages. It checks
scripts in a shared global scope. It normalizes the original target,
module, strictness and emit directives. The sample excludes extended
harness settings, embedded configs, package trees, mixed path roots,
case collisions and filenames outside the supported `.ts` subset.
Source positions refer to the extracted files.

Following the upstream compiler harness, the last file becomes the sole
root when it contains a `require(` or `reference path` marker, or the test
specifies `noImplicitReferences`. Otherwise all files are roots.
The report identifies the exact extracted inputs and configuration with
a digest. Use `tools/compare-corpus.mjs` to compare two runs. A mismatch
returns exit code 1 and preserves the report, including each missed error.

To include JavaScript in the project report, combine the two flags.

```sh
node --experimental-vm-modules test/corpus-project-emit.mjs
node --experimental-vm-modules tools/corpus.mjs 9999 4 --projects --emit > tools/.cache/projects.json
```

For each accepted project the [output check](../tools/corpus-project-emit.mjs)
runs both compilers again with checking enabled, `--noEmitOnError` and
`--rootDir .`. The explicit root preserves nested paths and avoids TS5011
when all implementation files are in a subdirectory. Each tool writes to
its own directory outside the sources. The probe compares every relative
path, including files included through imports. Empty trees and different
path sets count as separate issues.

Node attempts to parse each output as a script or module. A reference
that Node cannot parse stays in `unparsedReference`. The report records
the text comparison separately as `textComparison`. For changed files the probe
checks the leading strict directive and asks TypeScript to reprint
the JavaScript as ESNext with legacy module detection, `--noResolve`,
`--noCheck` and `--removeComments`. A project matches only if all of
its outputs match. This checks text and parsing. It does not link or
execute upstream code or prove runtime equivalence.

## Comparing emitted JavaScript on the corpus

```sh
node --experimental-vm-modules test/corpus-emit.mjs
node --experimental-vm-modules tools/corpus.mjs 4923 4 --emit > tools/.cache/corpus.json
```

The optional `--emit` probe preserves the diagnostic comparison. For each
file accepted by both compilers it launches both again with checking enabled
and requires exactly one JavaScript module from each. Node parses each
output as an ES module without linking or executing it. If the UTF-8 text differs,
the pinned TypeScript compiler reprints both JavaScript modules using
`--allowJs --noCheck --removeComments` with an ESNext target. The runner
compares the resulting text. The JSON records the Node version, counts and
upstream paths for all remaining differences.

With two full emission reports, `tools/compare-corpus.mjs` distinguishes
changes on the shared positive inputs from changes in coverage. It lists
resolved differences, regressions, changes in the kind of difference,
differences on newly accepted files and earlier differences on files
that no longer reach emission. Both probes must use the same Node version.

Normalized equality is a check on the generated code. It cannot prove
runtime equivalence. Different output can also express the same behavior,
for instance through different names for generated variables. Syntax
unsupported by the local Node parser in the reference output gets its own
category. A failed emission or comparison is recorded separately as
`failedEmit`. The process returns status 1 if either probe detects differences.

## Checking declaration files

```sh
node test/corpus-declarations.mjs
node tools/corpus-declarations.mjs > tools/.cache/declarations.json
```

This separate probe selects standalone inputs containing the word
`export`, including occurrences in comments. Pass an optional positive
integer to limit the number of sources. Each compiler checks the file and
emits only declarations with `--noEmitOnError`. The report distinguishes
one-sided rejections from files rejected by both compilers. It does not
compare the diagnostics of the two rejections.

For each shared success, TypeScript checks a namespace import of each
original `.d.ts` separately. Only the default libraries are skipped.
A reference failure is recorded separately. A matched pair of empty
`export {};` markers counts separately because it exposes no API.
For valid pairs with different text, TypeScript reprints `.ts` copies
as declarations using
`--noCheck --removeComments`. A trailing `export {};` can affect visibility
and counts as a difference. Reprinting can hide differences and cannot
establish API equivalence. The command exits with status 1 for differences,
invalid declarations or failed processes.

### Declarations from multi-file projects

```sh
node test/corpus-project-declarations.mjs
node tools/corpus-project-declarations.mjs 9999 --consumers --values > tools/.cache/project-declarations.json
```

The [project declaration probe](../tools/corpus-project-declarations.mjs)
uses the same project selection and input digest as the JavaScript probe.
The optional limit defaults to 100. Only projects accepted by both compilers
reach declaration emission. The report separates source diagnostics,
emission errors and failures when TypeScript checks the generated files.

TypeScript checks each output tree in isolation with `skipLibCheck` disabled.
Original declarations needed by the project live in a separate directory.
The probe uses `rootDirs` to resolve imports across the two directories,
including projects where an input and an output share a relative path.
Implementation files are absent during this check. When some input
declarations are outside the root list, TypeScript's `--listFilesOnly`
determines which belong to the program.

The probe compares relative paths and, after strict checking, reprints
differing declarations from `.ts` copies. A reference failure takes
precedence over an invalid typurs declaration. The JSON retains both
sets of diagnostics. A successful recheck alone cannot tell whether a
public API lost an export. The command exits with status 1 when it
records a difference or a failure.

The optional `--consumers` check asks the pinned TypeScript compiler
which source modules depend on another emitted module. It reads
`Imported via` entries from the English `--explainFiles` output and
requires a top-level import or export in the reference declaration.
This includes type imports and re-exports. It excludes global scripts.
For each selected file, the probe replaces that file's declaration
with its original source and checks the resulting tree with TypeScript.
It repeats the same operation on the other compiler's output. This can
expose a missing export or a changed return type. It can miss an
overly permissive signature that still accepts all the original calls.

The optional `--values` probe checks assignments between the two
`typeof import(...)` types in both directions. It counts only modules
with named or default value exports. Global scripts, empty modules
and type-only exports provide no value comparison. The probe checks
two copies of the reference tree first. If a cross-check fails, it
also checks two copies of the typurs tree. A failure between copies
of one tree makes the result inconclusive. Private class members and
unique symbols can cause this even for identical source text.

In the JSON `values` array, `left` denotes the TypeScript tree and
`right` denotes the typurs tree. A `right-to-left` error means the typurs
module cannot be assigned to the reference type. Passing both checks
does not guarantee identical APIs. For example, `any` can satisfy a
more specific type in both directions.

The [function property tests](../test/function-properties.mjs) import
generated JavaScript and check a caller against each declaration tree.
The [mapped type tests](../test/mapped-declarations.mjs) verify that
callers see the public properties and cannot import a private helper.
The [reference tests](../test/references-preserve.mjs) check where
preserved paths point after moving the output directory.

## Compiling published package sources

The [package runner](../tools/npm-sources.mjs) uses the eight TypeScript
implementation files shipped by `compare-versions@6.1.1`,
`@stablelib/int@2.0.1` and `@stablelib/binary@2.0.1`. Set
`TYPURS_NPM_SOURCE` to the directory containing the installed packages.
It defaults to `../purescript-credo/node_modules`. The [input list](npm-workloads.mjs)
pins the SHA-256 digests of the original files. The binary package imports
the published declaration file and package metadata for the int package.

```sh
node tools/npm-sources.mjs
node tools/npm-sources.mjs --bench 10 > npm-sources.json
node tools/npm-sources.mjs --bench 10 > npm-sources-repeat.json
```

Each compiler builds the same unmodified sources in a temporary directory.
The runner compiles each package entry separately with `--ignoreConfig
--strict --target es2022 --module esnext --declaration --noEmitOnError`.
This tests a shared configuration. The packages' own release pipelines
and test suites are outside this comparison.

The runner checks both compilers with their default libraries, then with
the same [minimal globals](npm-globals.d.ts) and `--skipLibCheck`.
TypeScript also receives `--noLib`. Typurs retains its built-in types.
Only the second configuration is timed. One warm-up precedes ten fresh
processes per compiler, alternating their order. Each run must produce
the same output paths and bytes as that compiler's warm-up.

For both configurations, Node parses each JavaScript module and TypeScript
reprints it without comments. The normalized bytes must agree across both
compilers and configurations. Both compilers then read each set of emitted
declarations in isolation. They must accept valid consumers and report the
expected codes and locations for ten incorrect uses across the three APIs.
All validation runs outside the timer. These checks do not execute package
code or prove complete runtime or API equivalence.

## Checking a project with five packages

Run `node tools/npm-project.mjs` with the same `TYPURS_NPM_SOURCE` setting
to compile seven source files together. The [project runner](../tools/npm-project.mjs)
uses the `@stablelib` packages `hash@2.0.0`, `wipe@2.0.1`, `random@2.0.1`,
`sha512@2.0.2` and `ed25519@2.1.1`. Bare imports resolve to the published
declarations, including those from `@stablelib/binary@2.0.1`. The runner
checks the hashes of the sources, declarations and package metadata.

Both compilers use strict checking and their default libraries. The runner
compares the output paths and JavaScript after TypeScript reprints it.
Each compiler reads each set of declarations in isolation, accepts a valid
client and locates six errors in another. This check runs without timing
or executing the package code.

## Parallel project checking

Projects with at least four root files use up to 16 workers,
defaulting to available hardware parallelism within that bound. Set
`TYPURS_JOBS=1` for the serial traversal, or choose another value up to 16.
This controls typurs only. The report records both `TYPURS_JOBS` and
`GOMAXPROCS` if set.

The standard purust build uses local reference counting (`Rc`). Each
worker receives the capture-free `checkBatch` function pointer, its own
options and a list of independent scripts to check first. Completed
results travel back as owned data.
The Rust boundary copies strings, booleans, arrays and nested records by
field name. Syntax trees and reference-counted values stay local to their
thread. A captured function, unsupported value or thread creation failure
causes a serial retry.

Workers check contiguous groups of root files. Each group has a private
module cache, so multiple workers may read and check the same dependency.
When scripts can contribute globals, the compiler first looks for roots
without imports, exports, namespaces or file references. Each worker
binds those scripts before checking the rest of its group. The compiler
limits this shared list to the size of one group. Discovering additional
globals during checking triggers a serial retry.

Results merge in input order by canonical file path. A group that loads
more than twice its root count in additional modules triggers a serial
retry, as do diagnostics and conflicting import bases for one canonical file.
Workers stop checking additional files once the module budget or a deferred
binding forces a retry. The serial traversal can postpone a root that depends
on a declaration cycle until its imports are available. An earlier request
for that root's exports forces binding on demand. All writes happen after
the merge or retry.

Set `TYPURS_TRACE_JOBS=1` to print the number of workers whose outputs
merged, or a serial retry message, on stderr. A direct serial traversal
prints neither. The parallel tests check this trace and compare diagnostics,
JavaScript, source maps and declarations byte for byte with 1, 4 and 8 workers. They
exercise shared imports, reordered scripts, dynamic imports, Unicode,
errors, cycles, a long chain and symlinks.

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

Use `--mapped` with a zero module count to generate one file with two
interfaces. The source has optional and readonly properties. A mapped
type removes both modifiers before a structural assignment to the target.
The first argument sets the number of properties per interface.
`node bench/workload.mjs 2500 --minimal --mapped` prints the input.

Use `--filtered` to select the enabled fields of a typed schema. The key
filter reads `T[K]` inside a conditional type. The value comes from two
further indexed accesses. The target checks the literal type of every
retained field. Run `node bench/workload.mjs 512 --minimal --filtered` to
inspect the input, or add `--negative` to inspect the failing variant.

Use `--indexed` to build two lookup tables from the same tuple of record
types. Each record supplies its key and two payload types. The program
reads every key from both tables. `node bench/workload.mjs 96 --minimal --indexed`
prints the source. The negative control uses an incompatible type for the
last read. [Tests](../test/mapped-projections.mjs) also check write access.

Each scenario checks a negative control first. The mapped and filtered
workloads change the target's last property to `never`. All three type
projection workloads require TS2322 at the same location in both
compilers. Other workloads require TS2345 at the last call. Each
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

- **Minimal** includes a script that defines the ten global interfaces
  required by TypeScript in strict mode with `--noLib`. These are empty
  except for the numeric index on `Array<T>` in the indexed payload test.
  Both compilers read byte-identical input.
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

### Finding unnecessary symbol-table copies

Profiling the single-file input showed increased time in
[`hoist`](../src/Typurs/Check/Scope.purs) and map insertion after we added
function overloads. A guard for ambient overloads caused purust to generate
a fallback function that borrowed the previous scope. Registering any other
variable then kept two owners of the value map alive during insertion.

To inspect ownership, follow `Typurs_Check_Scope_hoist` to
`Typurs_Check_Scope_declareBinding` in
`output/purust_output/Purs_Typurs_Check_Scope/src/lib.rs`. In an isolated
instrumented build, bind the map argument of `__purust_map_insert_str`
to a local variable, record `Rc::strong_count` by key, then move the map
into the original call. A clone in the instrumentation would skew the count.

With 20,000 points the map had two owners for all 40,000 point and score
insertions. Handling both ambient cases inside their own branch left one
owner at each insertion. This lets purust reuse the map when it is unique.
Nested scopes can still share bindings. The [overload tests](../test/overloads.mjs)
check shadowing, duplicate names and later calls to ambient signatures.
The measured release binaries contain no instrumentation.

### Tracing mapped types and namespace copies

To profile a wide mapped type, generate a file with
`node bench/workload.mjs 2500 --minimal --mapped > tools/.cache/mapped.ts`
and use that file in the commands above. In a separate instrumented build,
count calls to `Typurs_Check_TypeModel_sameField` from
`Typurs_Check_Mapped_reduce`. Checking each new field against every
previous field caused quadratic growth. Distinct public properties now
keep their source order without a pairwise search. The
[projection tests](../test/mapped-projections.mjs) also cover multiple
keys that map to one name.

On Credo, allocation samples still live at the peak led to
`Typurs_Modules_publishScope` in the generated Rust. Nested ambient
namespaces used to export their internal lookup tables alongside the
child namespaces. Each enclosing scope then copied those members again.
[Namespace publication](../src/Typurs/Namespaces.purs) now selects the
immediate declarations and children. The [ambient tests](../test/ambient.mjs)
exercise imports, shadowing and reopened interfaces across those boundaries.
Use the [project memory probe](../tools/credo-rss.mjs) to compare release
builds. Allocator samples and process resident size measure different things.

### Following generic types across modules

Profile the full Credo check with `--noEmit` and look for calls from
`Typurs_Check_Structural_compareAs` to `Typurs_Check_Types_resolveAt`.
In a separate instrumented build, count comparisons and invocations of
`Typurs_Check_Mapped_reduce`. Record the original qualified names of both
arguments to expensive comparisons. Multiple paths through re-exports
can lead to the same declaration with the same arguments.

The [module linker](../src/Typurs/Modules.purs) preserves the original
name when a forwarding reference passes every parameter unchanged.
The [module tests](../test/generics.mjs) exercise argument reordering,
dependent defaults and optional callbacks. Run the [Credo consumer
probe](../tools/credo-types.mjs) too. One early version reduced the number
of comparisons but lost a literal property inferred by a conditional type.
Use uninstrumented release builds for wall times.

For a comparison involving an intersection, inspect the calls below
`Typurs_Check_Structural_intersectFor`. If one member cannot contribute
an object shape, the checker stops assembling fields and uses the ordinary
relation. Otherwise it can end up expanding the same conditional types in
both paths. For generic methods, count calls to
`Typurs_Check_TypeModel_replaceParams`. The checker can share a signature
when the substitution leaves all its parameters, constraints and result
unchanged. The [signature tests](../test/differential/generic-signature-substitution.ts)
cover a method that shadows its owner's type parameter and another that
uses it as a default.

### Checking declaration scopes

Run `node test/declaration-scopes.mjs tools/.cache/tsc` to compare callers
with and without `skipLibCheck`. These cases include an imported type
shadowed in a nested scope and a generic class that merges with two
interfaces across separate namespace blocks. The [overload tests](../test/overloads.mjs)
check the order of ordinary and literal signatures after merging.
The [scope tests](../test/declaration-scopes.mjs) also expose the same
declaration through two aliases and a type query. A private type that
shares a local name gets TS2719. A public export, including a renamed
one, gives TypeScript a path to disambiguate the names and yields TS2322.
The declaration tests also combine a qualified base class, a literal
initializer and a query of a global value. A caller shadows that global
with another type. Both checking modes must reject the same assignment.

On Credo, sampling the native compiler showed repeated work in
`Typurs_Checker_bodyWithGlobals` and `Typurs_Modules_publishScope`.
To trace the cause, count the bindings entering those functions per file
and per pass. Compare the count before and after the [binder](../src/Typurs/Checker.purs)
selects imports. Check the names from the [UMD registry](../src/Typurs/Umd.purs)
separately. Each global name can bring hundreds of qualified types with it.

With `skipLibCheck`, the registry can omit names absent from the source
of an external declaration file. Escaped identifiers and global scripts
keep all candidates. The [UMD tests](../test/umd.mjs) include a caller
that relies on a re-exported type without spelling its global name.
Use `node tools/credo-rss.mjs <previous-binary>` to check peak memory
independently of elapsed time.

### Checking type resolution

The [indexed payload workload](workload.mjs) reads two tables derived
from the same tuple. Repeating a property read used to expand a mapped
type each time. To isolate the cost of that work, use one release binary
and change only `TYPURS_RESOLUTION_CACHE`.

```sh
TYPURS_RESOLUTION_CACHE=0 node bench/check.mjs 96 10 0 --indexed > indexed-off.json
TYPURS_RESOLUTION_CACHE=1 node bench/check.mjs 96 10 0 --indexed > indexed-on.json
TYPURS_RESOLUTION_CACHE=0 node tools/credo-project.mjs --bench 5 > credo-off.json
TYPURS_RESOLUTION_CACHE=1 node tools/credo-project.mjs --bench 5 > credo-on.json
```

Reverse the order for the second series. Each report records the setting
in `resolutionCache`. Compare the minimal-library medians for the generated
file and the original project configuration for Credo. The two workloads
exercise different amounts of repeated type resolution.

[PureScript](../src/Typurs/Check/Types.purs) chooses which root calls
can share results. Each [native worker](../src/Typurs/Parallel.rs) uses
weak references to identify the input type and its definitions. A new
scope or type argument can change the answer. Recursive expansion also
depends on the active alias path and stays outside this cache. Run
`node test/resolution.mjs tools/.cache/tsc` to check changes in scope,
assignment and type arguments, then compare the serial and parallel output.

For the [recorded build](RESULTS.md#repeated-type-resolution) the complete
reports from all three corpus probes were byte-identical with the cache
off and on. To repeat the comparison, use one Node version and binary
for both runs. Exit code 1 from a probe records disagreements with TS7.
Compare the two reports for each probe, including every disagreement.

```sh
(
set -e
for setting in 0 1; do
  export TYPURS_RESOLUTION_CACHE="$setting"
  node --experimental-vm-modules tools/corpus.mjs 4923 4 --emit > "tools/.cache/files-$setting.json" || test "$?" -eq 1
  node --experimental-vm-modules tools/corpus.mjs 9999 4 --projects --emit > "tools/.cache/projects-$setting.json" || test "$?" -eq 1
  node tools/corpus-declarations.mjs > "tools/.cache/declarations-$setting.json" || test "$?" -eq 1
done
for probe in files projects declarations; do
  node -e 'for (const i of [0,1]) require("./tools/.cache/" + process.argv[1] + "-" + i + ".json")' "$probe"
  cmp "tools/.cache/$probe-0.json" "tools/.cache/$probe-1.json"
done
)
```

### Checking retained memory

Run `node test/retention.mjs` with a mimalloc build. The probe compares
the median number of allocator pages still in use at process exit for
32 and 1,024 declarations. It launches three fresh processes at each
size for inherited methods returning `this`, mapped projections, classes,
annotated unions and loops. A clean exit matters here because the compiler
can stop before dropping the syntax tree on errors.

This check caught a recursive closure retaining the symbol table.
In the Rust generated by the pinned purust compiler, a partially applied
local function kept a reference to its recursive caller. Passing all the
arguments explicitly lets purust generate direct calls. See
[`resolveAt`](../src/Typurs/Check/Types.purs) and
[`dependencies`](../src/Typurs/Check/LoopInference.purs).
The page counts depend on the allocator. Use the separate
[Credo probe](../tools/credo-rss.mjs) to measure peak process memory.
