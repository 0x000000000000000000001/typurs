# typurs 0.1.0-dev compared with TypeScript 7

Measured on 17 December 2026 on an Apple M4 Pro, Darwin arm64, with 14 logical
CPUs available. The [TypeScript revision](https://github.com/microsoft/TypeScript/tree/4ba2fafe7b605c38d963d3697128e34b9e9c7618)
reports 7.1.0-dev. Each linked JSON report includes both executable hashes.
The [initial measurements](INITIAL.md) and [previous build](GENERICS.md)
use the same reference compiler.

The timed executable is native. The [pinned purust host](../BUILDING.md#try-it-locally)
compiled the PureScript sources to Rust. The compiler runs without Node.

## Compatibility

Build `2d642dd8` passes `make test compare demo`, including 189 checker
cases, 337 targeted diagnostic comparisons and seven runtime comparisons.
The suite checks package lookup, declarations, project mode, source maps
and execution of the invoice and [parcel tracking](../examples/events/main.mts)
examples. Both compilers also detect three intentional mistakes in a
[parcel consumer](../examples/events/wrong.mts) against either set of
declarations. A second API exercises conditional, template, mapped,
tuple and unique symbol types. Both compilers detected all eight invalid
uses of that API. Separate probes cover triple-slash references, package
type roots, ambient modules, global augmentations and method variance.
[Iterator tests](../test/iterator-helpers.mjs) compare inferred types,
declarations and execution of chained iterator helpers. [Callback
tests](../test/contextual-results.mjs) cover async returns and defaults
in destructured parameters.
Additional tests check [overloaded methods](../test/overloads.mjs),
[computed keys](../test/differential/object-expression-keys.ts), [getter and setter types](../test/differential/accessor-read-write.ts),
[private imports](../test/import-visibility.mjs), [namespace aliases](../test/qualified-imports.mjs),
[block-scoped enums](../test/enum.mjs), [separate type and value exports](../test/export-facets.mjs),
[callback inference](../test/differential/callback-bound-inference.ts) and
[guarded reads](../test/differential/guard-definite-assignment.ts).
[Mapped type tests](../test/mapped-projections.mjs) cover collisions,
modifiers and diagnostic order at different object widths.
[Identifier tests](../test/unicode-identifiers.mjs) compare spelling
suggestions on generated edits. They check the suggested name as well
as the diagnostic code and position. [Receiver tests](../test/interface-this.mjs)
follow inherited and generic methods. [Parameter tests](../test/destructured-defaults.mjs)
exercise default values and nested calls with multiple errors.
Additional checks exercise [config-relative path mappings](../test/paths.mjs),
[merged enums](../test/differential/enum-merge.ts) and
[renamed generic exports](../test/generics.mjs) in source and declaration files.
The [integer](../test/differential/legacy-integers.ts) and
[escape](../test/differential/legacy-escapes.ts) tests check where
diagnostics land inside numeric literals, strings and templates.
The [dynamic import tests](../test/dynamic-imports.mjs) check both Node
resolution modes, inferred declarations and execution of emitted modules.
[Project tests](../test/config-resolution.mjs) exercise package-based
configuration inheritance and relative imports across virtual roots.
[Additional tests](../test/import-attributes.mjs) check import attributes,
re-exports and the selection of ambient modules. The [inference suite](../test/differential/contextual-call-inference.ts)
covers expected result types with nested properties and tuples. The
[`NoInfer` tests](../test/differential/no-infer.ts) check that a fallback
argument must belong to the type inferred from the other inputs.

The [comment tests](../test/comment-directives.mjs) check which diagnostics
an expectation can suppress, including a global conflict that appears
only when the checker combines two files. [Destructuring tests](../test/destructured-globals.mjs)
follow a payload narrowed by a discriminant declared in a different script.
Other comparisons exercise [merged constraints](../test/differential/merged-bounds.ts)
and [object construction](../test/differential/object-construction.ts).

The [upstream probe](results/current/corpus.json) runs all 4,923 eligible
standalone files from the pinned compiler and conformance directories in
a single strict ESNext configuration. Exit status, diagnostic codes and
UTF-16 positions match on **4,051 inputs (82.3%)**, up from 3,409 (69.2%).
This excludes diagnostic wording, projects with dependencies and many
test-specific options. It measures agreement on this selected corpus.

| Outcome | [Initial](results/corpus.json) | [Previous](results/generics/corpus.json) | Current |
| --- | ---: | ---: | ---: |
| Both accepted | 522 | 1,493 | 1,695 |
| Both rejected with the same codes and positions | 429 | 1,916 | 2,356 |
| Typurs accepted an input that TypeScript rejected | 119 | 0 | 0 |
| Typurs rejected an input that TypeScript accepted | 1,329 | 358 | 156 |
| Both rejected with different diagnostics | 2,524 | 1,156 | 716 |
| Failed runs or timeouts | 0 | 0 | 0 |

The [file-by-file comparison](results/progress.json) records **642 new agreements**.
All previous matches still agree. Both builds used the same reference
compiler, input files and module detection settings. Typurs rejected every single file
that TypeScript rejected in this sample. It can still miss individual errors.

### Individual diagnostics

A file can still fail after losing a diagnostic. The [file comparison](results/progress.json)
and [project comparison](results/project-progress.json) count each error by
input, filename, position and code. Missing diagnostics are reported only by
TypeScript. Extra diagnostics are reported only by typurs.

| Corpus | Diagnostic | Earlier | Resolved | Introduced | Current |
| --- | --- | ---: | ---: | ---: | ---: |
| Standalone files | Missing | 3,779 | 2,215 | 2 | 1,566 |
| Standalone files | Extra | 4,349 | 2,211 | 104 | 2,242 |
| Multi-file projects | Missing | 493 | 461 | 0 | 32 |
| Multi-file projects | Extra | 624 | 593 | 0 | 31 |

The earlier builds are the comparison points in the respective tables.
Each report lists newly missed diagnostics under `diagnostics.newlyMissing`.
Moving an error to a different position changes the counts even when
its code stays the same.

### Multi-file projects

The [project probe](README.md#checking-multi-file-projects) checks
2,066 files in 742 projects. It uses strict ESNext with legacy module
detection so that scripts can share global declarations.

The [previous multi-file run](results/projects-initial.json) used `235d6363`.
The [current run](results/projects-current.json) agrees with TypeScript 7
on **733 of 742 projects (98.8%)**, up from 473.
The [comparison](results/project-progress.json) shows that typurs now rejects
every project TypeScript rejected in this sample. Individual errors can
still be missing or misplaced.

| Multi-file outcome | Before | Current |
| --- | ---: | ---: |
| Both accepted | 203 | 267 |
| Both rejected with matching diagnostics | 270 | 466 |
| Only typurs accepted | 11 | 0 |
| Only TypeScript accepted | 64 | 0 |
| Both rejected with different diagnostics | 194 | 9 |

The [script tests](../test/script-projects.mjs) cover declarations shared
across files, global assignments and emission of referenced files.
They follow inferred types through several namespace blocks in different
orders and check how augmentations add members to imported classes and
interfaces. The [ambient module tests](../test/ambient.mjs) cover shorthand
declarations and wildcard matches. The [deferred import tests](../test/import-defer.mjs)
check ESNext output, declaration consumers and invalid import syntax.
[Import specifiers](../test/import-specifiers.mjs) cover invalid import
modifiers and type-only members. [Global overloads](../test/script-projects.mjs)
are checked across scripts and ambient declarations.
The [import tests](../test/import-conflicts.mjs)
check the type, value and namespace meanings of a name.
The [cycle tests](../test/import-cycles.mjs) distinguish circular aliases
from recursive data structures. Cycles through generic arguments and
indexed accesses remain incomplete.

[UMD tests](../test/umd.mjs) compare access to global names from scripts
and modules. [Augmentation tests](../test/augment.mjs) follow a changed
interface through re-exports and check consumers of the declarations.

The [worker tests](../test/parallel.mjs) compare diagnostic positions
and every output byte with one, four and eight workers. Each worker
checks the same independent global scripts before checking its own
modules. Extra globals discovered later trigger a serial retry.
The test cases include declarations at either end of the root list and
a dynamic import at the start of a script.

### JavaScript on accepted inputs

Both tools compiled all 1,695 shared positive cases again with checking
enabled. Node v24.8.0 parsed the output as ES modules without executing
them. TypeScript reprinted differing sources without comments before a
second text comparison. See the [method](README.md#comparing-emitted-javascript-on-the-corpus)
and [individual differences](results/current/corpus.json).

| Result | Files | Meaning |
| --- | ---: | --- |
| `identical` | 148 | Same text before reprinting |
| `normalized` | 1,547 | Same text after reprinting |
| `different` | 0 | Different after reprinting |
| `unparsedReference` | 0 | Node could not parse the TypeScript output |
| `invalidJs` | 0 | Only the typurs output failed to parse in Node |
| `failedEmit` | 0 | Emission or comparison failed |

The two [previous differences](results/progress.json) involved a comment
on an ambient declaration and the grouping of a function expression.
Both now match after reprinting. This comparison checks the JavaScript
text without executing upstream programs. The [runtime tests](../test/run.mjs)
execute locally written examples of both constructs.

### JavaScript on multi-file projects

The [project report](results/projects-current.json) compares relative paths
and JavaScript on all **267 projects** accepted by both compilers.
For **264 projects** every file matched directly or after reprinting.
The [method](README.md#checking-multi-file-projects) also checks for a
leading strict directive before reprinting.

| Result | Projects | Meaning |
| --- | ---: | --- |
| `identical` | 30 | All paths and texts matched directly |
| `normalized` | 234 | All paths and texts matched after reprinting |
| `different` | 0 | Text still differed after reprinting |
| `unparsedReference` | 3 | Node could not parse the TypeScript output |
| `invalidJs` | 0 | Only the typurs output failed to parse in Node |
| `failedEmit` | 0 | Emission or comparison failed |
| `differentPaths` | 0 | Missing or unexpected output files |
| `noOutput` | 0 | Both output trees were empty |

Node v24.8.0 could not parse the reference output for three
projects using deferred imports. TypeScript 7 reprinted both sets of
outputs identically on all three. They remain outside the match count
because Node could not verify the syntax. [Local tests](../test/import-defer.mjs)
also check the declarations. The project probe never executes upstream code.

[Local examples](../test/import-elision.mjs) exercise type imports that
share a name with an exported value. [Namespace tests](../test/namespaces.mjs)
execute scripts in both root orders. [Enum tests](../test/enum.mjs)
compare inlined constants through named, default and namespace imports.
They also check string escapes and the namespace objects that remain
after erasing enum declarations.

### Declaration files

The [declaration probe](results/declarations.json) selects 578 standalone inputs
containing the word `export`. Both compilers use `--moduleDetection force`
and `--emitDeclarationOnly`. TypeScript 7 checks each generated declaration
through a separate namespace import with library checking enabled for
the generated files.

| Declaration outcome | Files |
| --- | ---: |
| Both rejected the source | 352 |
| Only TypeScript rejected the source | 0 |
| Only typurs rejected the source | 35 |
| Reference declarations failed to import | 0 |
| Only typurs declarations failed to import | 0 |
| Both emitted only an empty module marker | 88 |
| Same original text | 13 |
| Same text after reprinting | 45 |
| Extra empty export after reprinting | 10 |
| Other differences after reprinting | 35 |
| Probe failures | 0 |

TypeScript could import both sets of declarations for **191 of 191 files**.
Of these, 88 pairs contained only an empty module marker. Among the
remaining 103 pairs, 58 had matching text before or after reprinting.
The [import check](README.md#checking-declaration-files) can miss
differences in the types of individual exports.

### Declarations from multi-file projects

The [project declaration probe](results/project-declarations.json) uses the
same virtual files as the JavaScript comparison. The table covers projects
that both compilers accepted before declaration emission.

| Project declaration outcome | Projects |
| --- | ---: |
| Both rejected declaration emission | 3 |
| Only TypeScript rejected emission | 1 |
| Only typurs rejected emission | 0 |
| Missing declaration tree | 0 |
| Different output paths | 0 |
| Reference declarations failed rechecking | 8 |
| Only typurs declarations failed rechecking | 0 |
| Both emitted only empty module markers | 12 |
| Same original text | 53 |
| Same text after reprinting | 51 |
| Extra empty export after reprinting | 34 |
| Other differences after reprinting | 105 |

TypeScript 7 checks each tree with the input declarations and without the
implementation files.
The reference tree alone failed strict rechecking on 1 project.
On `compiler/exportDefaultProperty.ts`, TypeScript reported TS2502 on its own generated default export.
Typurs kept the qualified member name.
The other 7 reference failures produced the same diagnostics for both trees.
[Rechecking](README.md#declarations-from-multi-file-projects)
catches unresolved names and malformed declarations. The [consumer tests](../test/declarations.mjs)
also check that an inferred literal key survives a default export and that
accessing an absent property still fails. The [function tests](../test/function-properties.mjs)
check qualified defaults in both the type and value spaces. The
[mapped alias tests](../test/mapped-declarations.mjs) check that a caller
can use a public signature without gaining access to a private helper.
TypeScript also rechecked **218 dependent files from 146 projects**
against both declaration trees, including re-exports. Each check restored
one original source file in place of its declaration.
Both trees passed 217 of these checks.

In `compiler/exportDefaultProperty2.ts`, `b.ts` imports a name that serves
as both a value and a type. TypeScript emitted only the numeric value,
then reported TS2749 on the type annotation. Its checker accepted
the caller with the qualified default export emitted by typurs.
These checks cover the uses in the original projects. Other calls can
still expose differences.

### Assignability of exported values

TypeScript checks whether each module's values can be assigned to the
other compiler's declaration, in both directions. The [probe](README.md#declarations-from-multi-file-projects)
uses two copies of the reference tree as a control. The [report](results/project-declarations.json)
lists files and diagnostics in `values`.

| Value comparison | Projects |
| --- | ---: |
| Assignable in both directions | 170 |
| Differences between trees | 0 |
| Inconclusive control | 38 |
| No value exports to compare | 47 |

Type-only exports require separate checks. Assignment compatibility
also allows types such as `any` to hide changes in the public API.

### Project checks

Both compilers checked two unmodified web modules from `purescript-credo`
and emitted JavaScript and declarations in strict NodeNext mode. Both
accepted a valid consumer and detected all five intentional errors with
either set of declarations. The outputs produced identical QR images and
passed five HTTP scenarios using a local mock.

Both compilers accept the [full ten-file project](results/credo.json)
using its original configuration. Both detect all six intentional errors
in a [separate probe](results/credo-types.json) using the installed
packages, with matching codes and locations. These checks cover protocol
payloads, registry methods and literal inference in the key conversion API.
The [JavaScript comparison](results/credo-emit.json) also checks the ten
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

With minimal libraries, typurs finished sooner in both series
on selected synthetic inputs and the small npm package
[`@stablelib/int`](#npm-package-sources). The [summary chart](../README.md#performance-wip)
ranks repeated gains by the smaller saving of the two series.

TypeScript 7 was faster on the other two npm packages and on both
Credo workloads with dependencies.
Startup time matters especially for small inputs. Small differences
can reflect noise even when they repeat.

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
| [Credo Web, check and emit JS and declarations](results/credo-web.json) | 240.90 | 28.71 | +738.9% |
| [Credo Web, repeat](results/credo-web-repeat.json) | 246.08 | 28.86 | +752.8% |

A [separate memory probe](results/credo-memory.json) compared the same
inputs and verified the four output files after every run. Each entry
is the median of six peak resident set sizes reported by macOS.

| Credo Web | Peak RSS (MiB) |
| --- | ---: |
| Previous typurs | 83.8 |
| Current typurs | 104.0 |
| TypeScript 7 | 79.2 |

### Full Credo project

The project check includes installed dependencies and uses the original
NodeNext configuration with `--noEmit`. Every run must exit cleanly with
no diagnostics. The two compilers provide different built-in libraries.

When checking dependencies with `skipLibCheck`, the [binder](../src/Typurs/Checker.purs)
can skip copying unrelated imports into the scope of a declaration file.
The [linker](../src/Typurs/Modules.purs) still uses all imports to resolve
types exposed to callers. The [signature tests](../test/generics.mjs)
check generic classes, overloaded calls, inherited fields and type queries.

When a type constraint requires one named property of an object
intersection, the [checker](../src/Typurs/Check/Structural.purs) selects
matching members before binding `this`. Inherited methods still see the
[full receiver](../test/differential/intersection-receiver.ts). Computed
keys and mixed intersections use the full comparison. In a conditional
type, [generic bases](../test/differential/conditional-base-members.ts)
can skip unrelated members. A failed comparison reuses the same fields
when checking whether the intersection is possible.

The [binder](../test/binder-context.mjs) collects independent annotated
declarations directly. The [type checker](../test/relation-probes.mjs)
skips fields without `infer` when gathering candidates and still
compares all required fields.

The latest [paired comparison](results/credo-pair.json) also covers
changes to [generic inference](../test/inference-candidates.mjs),
[tuple literals](../test/contextual-results.mjs), [type reduction](../test/type-reduction.mjs)
and [control flow](../test/flow-implications.mjs). Both builds check the
same project. This measures the combined effect of those changes.

When exporting types across module boundaries, typurs reuses
function signatures and type arguments if their names are independent
of the local scope. Ambiguous or deeply nested types still go through
the full rewrite. [Import tests](../test/qualified-imports.mjs) check
the result when a caller shadows a type used by a setter.

For independent ambient declarations, the [namespace checker](../src/Typurs/Namespaces.purs)
can skip a preliminary pass over sibling namespaces. [Scope tests](../test/declaration-scopes.mjs)
check that reopened namespaces still see sibling types when merging
overloads. They also check that a global value queried in a class keeps
its type when a caller shadows its name. Both cases run with and without
`skipLibCheck`.

During dependency discovery, typurs can delay a root that imports a
module waiting for a cyclic dependency. If a later import closes a cycle,
typurs resolves the pending imports before publishing the root's exports.
[Regression tests](../test/parallel.mjs) compare both traversal orders,
including the generated JavaScript and declarations.

| Input and operation | Typurs (ms) | TypeScript 7 (ms) | Change in elapsed time |
| --- | ---: | ---: | ---: |
| [Credo, check all ten files](results/credo-check.json) | 1631.41 | 87.34 | +1767.9% |
| [Credo, repeat](results/credo-check-repeat.json) | 1655.09 | 87.91 | +1782.6% |

A [separate memory probe](results/credo-rss.json) repeats this check on
the same files and installed dependencies. Each compiler ran six times
after warm-up, once in each possible order. The table pairs median peak
resident memory with the two sets of median times from each build's
separate timing runs. Both builds checked the same sources and dependencies.
TypeScript 7 remains substantially faster on this project.

| Full Credo project | Peak RSS (MiB) | Series A (ms) | Series B (ms) |
| --- | ---: | ---: | ---: |
| Previous typurs | 338.3 | [1872.21](results/generics/credo-check.json) | [1882.22](results/generics/credo-check-repeat.json) |
| Current typurs | 348.2 | [1631.41](results/credo-check.json) | [1655.09](results/credo-check-repeat.json) |
| TypeScript 7 | 214.8 | [87.34](results/credo-check.json) | [87.91](results/credo-check-repeat.json) |

The table above uses the generics benchmark as its baseline. A
[second experiment](results/credo-pair.json) compares consecutive
builds on the same Credo project. Each series alternates builds and
starts with a different build. Each build has one warm-up and five
measured runs per series. Both builds report peak memory through
mimalloc, so compare timings within this table.

| Build | A (ms) | B (ms) | A peak (MiB) | B peak (MiB) |
| --- | ---: | ---: | ---: | ---: |
| `236b819c` | 1648.49 | 1649.04 | 347.0 | 346.8 |
| `2d642dd8` | 1684.29 | 1615.28 | 347.9 | 348.1 |

On Credo, each build finished sooner in one series. The new build
used slightly more memory in both.

In an [earlier comparison](results/credo-6223b921-236b819c.json), build
`236b819c` took less time than `6223b921` in both series. Median peak
memory rose slightly in each series.

An [earlier experiment](results/credo-projection.json)
tested member selection and field reuse on build `7db24836`. This
isolated change reduced median time in both series. The subsequent
build `6223b921` included additional compatibility changes and took
longer than `7db24836` in their [paired test](results/credo-7db24836-6223b921.json).
Compare builds within each experiment because the baseline varied.

| Isolated build | A (ms) | B (ms) | A peak (MiB) | B peak (MiB) |
| --- | ---: | ---: | ---: | ---: |
| `7db24836` | 1686.02 | 1706.64 | 345.0 | 345.0 |
| `cbea4bf7` | 1610.43 | 1603.08 | 344.9 | 345.0 |

Earlier experiments used the same project and machine. Each arrow
connects medians measured together in one series.

| Earlier builds | A (ms) | B (ms) | A peak (MiB) | B peak (MiB) |
| --- | ---: | ---: | ---: | ---: |
| [5c7d55f4 → 3ab1ee9d](results/credo-5c7d55f4-3ab1ee9d.json) | 1434.99 → 1665.79 | 1446.85 → 1671.27 | 352.1 → 381.2 | 352.1 → 380.5 |
| [3ab1ee9d → 2c983f7f](results/credo-3ab1ee9d-2c983f7f.json) | 1685.19 → 1664.78 | 1677.64 → 1667.44 | 380.7 → 365.8 | 380.8 → 365.6 |
| [2c983f7f → 3125acc1](results/credo-2c983f7f-3125acc1.json) | 1679.11 → 1651.39 | 1669.20 → 1642.11 | 365.6 → 365.7 | 365.7 → 365.5 |
| [3125acc1 → 654161ea](results/credo-3125acc1-654161ea.json) | 1638.88 → 1646.57 | 1646.70 → 1649.00 | 365.6 → 344.3 | 365.7 → 344.2 |
| [654161ea → 7db24836](results/credo-654161ea-7db24836.json) | 1637.28 → 1637.09 | 1637.78 → 1632.47 | 344.2 → 344.8 | 344.2 → 345.1 |
| [7db24836 → 6223b921](results/credo-7db24836-6223b921.json) | 1833.23 → 1879.72 | 1686.15 → 1734.96 | 342.8 → 345.7 | 345.0 → 346.2 |
| [6223b921 → 236b819c](results/credo-6223b921-236b819c.json) | 1735.19 → 1590.60 | 1713.72 → 1583.43 | 346.1 → 346.4 | 345.8 → 347.2 |

A [separate regression test](../test/retention.mjs) measures live
allocator pages at process exit for inherited methods returning `this`,
mapped projections, classes, unions and loops. It caught
a recursive closure retaining the symbol table. The [build notes](README.md#checking-retained-memory)
describe the fix in PureScript and how to reproduce the test.

### npm package sources

An [untimed project](README.md#checking-a-project-with-five-packages)
also checks five packages together. Both compilers emitted the same
seven JavaScript modules after reprinting. Each compiler accepted a
valid client and located six errors against both sets of declarations.
These sources exercise [assignments in loop headers](../test/comma-flow.mjs)
and [guarded property reads](../test/guarded-access.mjs).

Each process checks a package entry and emits JavaScript and declarations.
The eight original TypeScript files use a common strict ES2022 configuration.
The runner also checks each package with default libraries. The table shows
only the runs with [minimal declarations](npm-globals.d.ts).

| Package | Typurs (ms) | TypeScript 7 (ms) | Change in elapsed time |
| --- | ---: | ---: | ---: |
| [compare-versions 6.1.1](results/npm-sources.json) | 9.99 | 8.99 | +11.2% |
| [@stablelib/int 2.0.1](results/npm-sources.json) | 5.41 | 6.97 | −22.5% |
| [@stablelib/binary 2.0.1](results/npm-sources.json) | 12.32 | 8.86 | +39.0% |
| [compare-versions 6.1.1, repeat](results/npm-sources-repeat.json) | 9.96 | 8.89 | +12.0% |
| [@stablelib/int 2.0.1, repeat](results/npm-sources-repeat.json) | 5.18 | 6.73 | −23.1% |
| [@stablelib/binary 2.0.1, repeat](results/npm-sources-repeat.json) | 12.31 | 8.99 | +36.9% |

Both compilers accepted valid consumers of each other's declarations and
flagged the same ten incorrect uses. Node parsed every emitted module and
the normalized JavaScript matched. These [checks](README.md#compiling-published-package-sources)
do not execute the packages. Typurs retains its built-in types while
TypeScript uses `--noLib`.

### Minimal global declarations

| Input and operation | Typurs (ms) | TypeScript 7 (ms) | Change in elapsed time |
| --- | ---: | ---: | ---: |
| [35 enum modules, check and emit JS and declarations](results/current/upstream-enums.json) | 22.44 | 17.47 | +28.5% |
| [35 enum modules, repeat](results/current/upstream-enums-repeat.json) | 23.35 | 17.24 | +35.4% |
| [100 reports × 20 rows, check](results/current/modules-100.json) | 16.00 | 16.60 | −3.6% |
| [500 reports × 20 rows, check](results/current/modules-500.json) | 43.70 | 41.08 | +6.4% |
| [500 reports × 20 rows, check and emit JS](results/current/emit-500.json) | 85.44 | 88.98 | −4.0% |
| [500 reports, check and emit JS, repeat](results/current/emit-500-repeat.json) | 81.35 | 89.90 | −9.5% |
| [35 linked modules × 32 interfaces, check](results/current/chain-35.json) | 18.64 | 13.80 | +35.1% |
| [35 linked modules, repeat](results/current/chain-35-repeat.json) | 19.22 | 14.22 | +35.2% |
| [2,500 mapped properties, check](results/current/mapped-2500.json) | 11.10 | 11.65 | −4.7% |
| [2,500 mapped properties, repeat](results/current/mapped-2500-repeat.json) | 12.63 | 13.45 | −6.1% |
| [512 fields, conditional key filter](results/current/filtered-512.json) | 8.86 | 9.82 | −9.8% |
| [512 fields, conditional key filter, repeat](results/current/filtered-512-repeat.json) | 9.84 | 11.00 | −10.5% |
| [96 records, indexed payloads](results/current/indexed-96.json) | 8.00 | 8.23 | −2.9% |
| [96 records, indexed payloads, repeat](results/current/indexed-96-repeat.json) | 7.88 | 7.77 | +1.4% |
| [One file, 1,000 points, check](results/current/single-1000.json) | 19.97 | 13.00 | +53.7% |
| [One file, 5,000 points, check](results/current/single-5000.json) | 80.58 | 33.77 | +138.6% |
| [One file, 20,000 points, check](results/current/single-20000.json) | 314.27 | 113.18 | +177.7% |
| [20,000 points, repeat](results/current/single-20000-repeat.json) | 327.47 | 118.86 | +175.5% |

### Mapped properties across builds

The [mapped type checker](../src/Typurs/Check/Mapped.purs) processes
distinct public properties in source order. It retains the original
declaration for projected generic arguments. Overloads, symbols and
index signatures still require separate lookup rules.

The [previous build](GENERICS.md) and current build use the same generated input,
minimal globals, ten measured processes per series and the same last-property
check. Each link includes a TypeScript 7 measurement alongside typurs.

| Build | Series A (ms) | Series B (ms) |
| --- | ---: | ---: |
| Previous typurs | [8.74](results/generics/mapped-2500.json) | [8.58](results/generics/mapped-2500-repeat.json) |
| Current typurs | [11.10](results/current/mapped-2500.json) | [12.63](results/current/mapped-2500-repeat.json) |

The filtered schema exercises a conditional key test and nested indexed
accesses. The [mapped type checker](../src/Typurs/Check/Mapped.purs) can
reuse the selected member when the access refers to that map's own key.
We ran both versions of typurs on this new input. The previous build ran
first in series A and second in series B. The [workload](workload.mjs)
selects enabled fields from an inline schema, then checks each field's
literal value against a target interface. A negative control changes the
last expected value to `never`.

| Filtered schema | Series A (ms) | Series B (ms) |
| --- | ---: | ---: |
| Previous typurs | [159.89](results/generics/filtered-512.json) | [161.25](results/generics/filtered-512-repeat.json) |
| Current typurs | [8.86](results/current/filtered-512.json) | [9.84](results/current/filtered-512-repeat.json) |

On the dependency chain, the previous build (`235d6363`)
visited the imported modules again after discovering the global interfaces.
The [project loader](../src/Typurs/Compiler.purs) now reads independent
type declarations early and preserves the project's order for diagnostics.
The two builds used identical source files, root order and negative controls.

| Dependency chain | Series A (ms) | Series B (ms) |
| --- | ---: | ---: |
| Previous typurs | [23.41](results/scripts/chain-35.json) | [23.36](results/scripts/chain-35-repeat.json) |
| Current typurs | [18.64](results/current/chain-35.json) | [19.22](results/current/chain-35-repeat.json) |

### Repeated type resolution

A [mapped type](../test/mapped-projections.mjs) can build the same
lookup table again on every property read. Each worker now remembers
up to eight root resolutions. A hit requires both the original type
and the original definitions to be the same objects. This keeps local
bindings, generic arguments and scopes separate.

Series A ran the same binary with the cache disabled first and enabled
second. Series B reversed the order. The table shows median milliseconds.
Each link also includes the TypeScript 7 results.

| Resolution cache | A off | A on | B off | B on |
| --- | ---: | ---: | ---: | ---: |
| 96 records | [35.70](results/uncached/indexed-96.json) | [8.00](results/current/indexed-96.json) | [34.41](results/uncached/indexed-96-repeat.json) | [7.88](results/current/indexed-96-repeat.json) |
| Credo | [1924.35](results/uncached/credo-check.json) | [1631.41](results/credo-check.json) | [1855.06](results/uncached/credo-check-repeat.json) | [1655.09](results/credo-check-repeat.json) |

The [regression test](../test/resolution.mjs) compares diagnostics,
JavaScript, declarations and source maps across both settings and
multiple workers. The [method](README.md#checking-type-resolution)
describes the controls and reproduction commands.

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
  The [project](workload.mjs) lists the entry module before the script
  with global interfaces. Both series keep that file order.
- The **mapped properties** test transforms an interface with optional
  and readonly fields. Assigning the result to a second interface checks
  every required property. Changing its last type to `never` must produce
  TS2322 at the same position in both compilers.
- The **indexed payloads** test derives two tables from a tuple of 96
  record types. It reads each entry of both tables and checks the result.
  The final read must fail with TS2322 when assigned an incompatible type.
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
timings on seven input shapes. Run `node tools/showcase.mjs --recorded`
to check the tables against the raw samples and view both series offline.

```sh
make test compare demo
node tools/upstream-enums.mjs --bench 10
node bench/check.mjs 20 10 100
node bench/check.mjs 20 10 500
node bench/check.mjs 20 10 500 --emit
node bench/check.mjs 32 10 35 --chain
node bench/check.mjs 2500 10 0 --mapped
node bench/check.mjs 512 10 0 --filtered
node bench/check.mjs 96 10 0 --indexed
node bench/check.mjs 1000 10
node bench/check.mjs 5000 10
node bench/check.mjs 20000 10
node tools/corpus-declarations.mjs > tools/.cache/declarations.json
node tools/corpus-project-declarations.mjs 9999 --consumers --values > tools/.cache/project-declarations.json
node --experimental-vm-modules tools/corpus.mjs 4923 4 --emit > tools/.cache/corpus.json
node --experimental-vm-modules tools/corpus.mjs 9999 4 --projects --emit > tools/.cache/projects.json
```

The last four commands record mismatches and return status 1 when
differences remain. The repository includes aggregate counts and links
to the comparison for each corpus. Keep the two full `corpus.mjs` reports to compare runs with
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
