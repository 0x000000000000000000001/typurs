# typurs 0.1.0-dev compared with TypeScript 7

The README charts cover build `96a54668`. The [latest milestone summary](PROGRESS.md)
highlights **Tier 3** pure TypeScript exact diagnostic parity on `microsoft/vscode`
(`9cf0128b`, 5,519 files, ~1.9M LOC, `371` vs `371` exact diagnostics at **`5,272.26 ms`**
median wall time, best sample `5,049.13 ms`, vs `5,126.41 ms` on TS7, **`1.03x`**, with
**`5,163.5 MiB`** vs `7,093.4 MiB` Peak RSS, **`-1,930 MiB` / `0.73x`**), alongside major
speedups ahead of TypeScript 7 across every Tier 1 and Tier 2 repository: `hono-core` at
**`41.23 ms`** vs `96.02 ms` (**`0.43x`**, `-57.1%`), `drizzle-orm` at **`457.88 ms`** vs
`738.44 ms` (**`0.62x`**, `-38.0%`, `943.3 MiB` vs `1,161.1 MiB` RSS, `-18.8%` below TS7,
`20.47B` vs `42.54B` instructions), `date-fns-core` at **`84.01 ms`** vs `127.75 ms`
(**`0.66x`**, `-34.2%`), and `zod-src` at **`68.24 ms`** vs `85.35 ms` (**`0.80x`**,
`-20.0%`). On synthetic and Credo workloads, `500 modules` runs at `60.94 ms` / `61.45 ms`
(`0.69x` / `0.71x` vs TS7, `10/10` series ahead of TS7), Credo Web runs 14% ahead of
TypeScript 7 (`25.33 ms` / `25.69 ms` vs `29.62 ms` / `29.99 ms`, `0.86x`), Full Credo
speeds up by 24% to 26% vs `2d0d67b4` (`107.24 / 98.47 ms` vs `145.10 / 130.12 ms` paired;
`101.72 / 101.03 ms` vs `91.89 / 87.73 ms` TS7), standalone corpus parity reaches
`4,856 / 4,923` (`+5` agreements, `0` regressions), multi-file projects remain `742 / 742`,
Node/Rust two-host parity holds at `6,002 / 6,002` byte-for-byte (`2,183` emitting programs),
Rust FFI drops to `5,345 / 5,450` LOC across 6 files (`0` internal `purust` leaks), and
builds use matched Fat LTO + out-of-sample PGO with `--no-auto-par`.

Measured on 29 December 2026 on an Apple M4 Pro, Darwin arm64, with 14 logical
CPUs available. The [TypeScript revision](https://github.com/microsoft/TypeScript/tree/4ba2fafe7b605c38d963d3697128e34b9e9c7618)
reports 7.1.0-dev. Each linked JSON report includes both executable hashes.
The [initial measurements](INITIAL.md) and [previous build](GENERICS.md)
use the same reference compiler.

This native build uses the [purust bootstrap](../BUILDING.md#try-it-locally)
at [`52a5b9f`](https://github.com/0x000000000000000000001/purust/tree/52a5b9f851d504f42fb9f1ffb59d8b6d12a3c98d),
which predates v1.0.0. PureScript implements the scanner, parser, type
checker and emitters. Rust provides storage, I/O, worker threads and
memoization. The [Node host](../BUILDING.md#run-the-same-purescript-on-node)
runs the same core for cross-checks. All timings below use native binaries.

## Compatibility

Build `96a54668` passes `make test compare demo`, including 189 checker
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

The [assertion matrix](../test/assertion-matrix.mjs) compares all ordered
pairs of 51 types in strict mode. Both compilers accepted the same 782
assertions and reported matching codes and positions for the other 1,819.
These generated cases are separate from the upstream corpus. [BigInt
tests](../test/bigint.mjs) cover operator diagnostics and declarations.
[Literal assignments](../test/bigint-radix.mjs) check adjacent integers
beyond the precision of JavaScript numbers. A [declaration consumer](../test/mapped-indexed-declarations.mjs)
checks both directions of assignment and exercises an intersection of
two mapped types with valid and invalid inputs.
Runtime probes check [computed and merged enums](../test/enum-merging.mjs)
and [`new.target` in nested arrows](../test/new-target.mjs).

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
UTF-16 positions match on **4,856 inputs (98.6%)**, up from 4,851 (98.5%).
The compilers agree on which files to accept and reject. All remaining
differences in this sample concern diagnostics on rejected inputs.
This comparison excludes diagnostic wording, projects with dependencies
and many test-specific options.

| Outcome | [Initial](results/corpus.json) | [Previous](results/prev-2d0d67b4/corpus.json) | Current |
| --- | ---: | ---: | ---: |
| Both accepted | 522 | 1,851 | 1,851 |
| Both rejected with the same codes and positions | 429 | 3,000 | 3,005 |
| Typurs accepted an input that TypeScript rejected | 119 | 0 | 0 |
| Typurs rejected an input that TypeScript accepted | 1,329 | 0 | 0 |
| Both rejected with different diagnostics | 2,524 | 72 | 67 |
| Failed runs or timeouts | 0 | 0 | 0 |

The [file-by-file comparison](results/progress.json) records **5 new agreements**
since `2d0d67b4`. All previous matches still agree. Both builds used the same reference
compiler, input files and module detection settings. Typurs rejected every single file
that TypeScript rejected in this sample. It can still miss individual errors.

The [latest comparison](results/recent-progress.json) uses the
[immediately preceding build](results/prior-corpus.json) `2d0d67b4`.
The new build gains 5 matching files across all 4,923 inputs with zero regressions.

The three newly accepted inputs exercise
[member decorators](../test/member-decorator-context.mjs),
[recursive mapped tuples](../test/mapped-recursive-context.mjs) and
[contextual generic signatures](../test/contextual-action-signatures.mjs).
[Intersection tests](../test/intersection-inference.mjs) also check
overlapping properties and impossible combinations.

The [namespace tests](../test/namespace-demand.mjs) compare declaration
imports with and without library checking. Other cases cover
[generic inference](../test/inference-evidence.mjs),
[structural comparisons](../test/structural-signatures.mjs)
and [ambient declarations](../test/ambient-bindings.mjs).
Regression tests cover [recursive template paths](../test/recursive-template-paths.mjs),
[generic signatures](../test/contextual-signature-bounds.mjs) and
[conditional targets](../test/conditional-structures.mjs). Earlier tests
cover [intersection fields](../test/intersection-fields.mjs),
[conditional constraints](../test/distributive-constraints.mjs),
[callback factories](../test/contextual-maps.mjs) and
[assignment diagnostics](../test/diagnostic-recovery.mjs).
Other tests cover [type identity](../test/type-identity.mjs),
[conditional constraints](../test/conditional-constraints.mjs),
[reverse mapped types](../test/reverse-context.mjs) and
[object returns and spreads](../test/flow-patterns.mjs).
Earlier tests cover [argument inference](../test/argument-inference.mjs),
[conditional constraints](../test/conditional-bounds.mjs) and
[DOM callbacks and loops](../test/web-context.mjs).

| Changes since the preceding build | Files |
| --- | ---: |
| Valid programs now accepted | 0 |
| Invalid programs with newly matching diagnostics | 5 |
| Total new matches | 5 |
| Matches lost | 0 |

Tests cover [generic calls](../test/contextual-factories.mjs),
[comparisons](../test/comparison-overlap.mjs) and
[protected access](../test/protected-receivers.mjs).
The [computed key tests](../test/computed-key-expressions.mjs) check
evaluation order in emitted JavaScript. The [parser tests](../test/object-recovery.mjs)
check error locations after malformed object keys.

Targeted tests cover [syntax errors](../test/parser-diagnostics.mjs),
[misspelled names and static members](../test/name-resolution.mjs)
and [mapped tuple and dictionary assignments](../test/constraint-inference.mjs).

The [indexed access tests](../test/indexed-constraints.mjs) cover generic
keys, intersection constraints and inference from tuples. [Contextual
receiver tests](../test/this-type.mjs) check `ThisType<T>` in object methods.
[Intersection tests](../test/intersection-flow.mjs) cover optional
properties and contradictory discriminants. [Import tests](../test/import-order.mjs)
combine type-only and value imports, re-exports and invalid clauses.
[Alias tests](../test/union-any-receiver.mjs) cover unions containing
`any`. [Reverse mapping](../test/reverse-mapped.mjs) and [key constraint
tests](../test/mapped-constraints.mjs) check inference through aliases.

### Individual diagnostics

A file can still fail after losing a diagnostic. The [file comparison](results/progress.json)
and [project comparison](results/project-progress.json) count each error by
input, filename, position and code. Missing diagnostics are reported only by
TypeScript. Extra diagnostics are reported only by typurs.

| Corpus | Diagnostic | Earlier | Resolved | Introduced | Current |
| --- | --- | ---: | ---: | ---: | ---: |
| Standalone files | Missing | 248 | 13 | 0 | 235 |
| Standalone files | Extra | 234 | 62 | 7 | 179 |
| Multi-file projects | Missing | 493 | 493 | 0 | 0 |
| Multi-file projects | Extra | 624 | 624 | 0 | 0 |

The earlier builds are the comparison points in the respective tables.
Each report lists newly missed diagnostics under
`diagnostics.newlyMissing`. A moved diagnostic counts once as missing
and once as extra.

The next table counts each standalone file once. It covers only inputs
that both compilers rejected with different diagnostics. A location
difference preserves every code and its number of occurrences.

| Difference on rejected inputs | Files |
| --- | ---: |
| Only missing diagnostics | 14 |
| Only extra diagnostics | 6 |
| Same codes at different locations | 2 |
| Other differences | 45 |

### The same compiler on two hosts

On the [portable host](../BUILDING.md#run-the-same-purescript-on-node),
the same PureScript runs serially under Node, without native worker
threads or memoization. The [cross-check](../tools/compare-hosts.mjs)
matched exit status and both output streams byte for byte with the native
build on 337 local fixtures, 4,923 upstream files and 742 upstream
projects in check-only mode.

With `--emit`, the cross-check also compares output paths and bytes
for the same inputs. Each host starts with an empty output directory.
Both hosts wrote identical files for all 2,183 accepted programs and
left no output for rejected programs.

| Output | Identical files |
| --- | ---: |
| JavaScript | 2,529 |
| Source maps | 2,529 |
| Type declarations | 2,529 |

Agreement between hosts measures portability. The following comparison
with TypeScript 7 checks diagnostic codes and locations, excluding wording.

### Multi-file projects

The [project probe](README.md#checking-multi-file-projects) checks
2,066 files in 742 projects. It uses strict ESNext with legacy module
detection so that scripts can share global declarations.

The [previous multi-file run](results/projects-initial.json) used `235d6363`.
The [current run](results/projects-current.json) agrees with TypeScript 7
on **742 of 742 projects (100.0%)**, up from 473.
The [comparison](results/project-progress.json) counts a match when exit
status, diagnostic codes, files and UTF-16 positions agree. It excludes
message wording. This result applies only to the selected projects and
configuration. It does not cover every TypeScript feature.

The [class decorator tests](../test/decorators.mjs) and
[recursive callback tests](../test/contextual-recursion.mjs) cover the
last three projects to reach agreement in build `09ce77fa`.
[Initialization tests](../test/computed-initialization.mjs) check
assignments through computed keys and symbol aliases.

| Multi-file outcome | Before | Current |
| --- | ---: | ---: |
| Both accepted | 203 | 267 |
| Both rejected with matching diagnostics | 270 | 475 |
| Only typurs accepted | 11 | 0 |
| Only TypeScript accepted | 64 | 0 |
| Both rejected with different diagnostics | 194 | 0 |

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

Both tools compiled all 1,851 shared positive cases again with checking
enabled and the same explicit ESNext target. Node v24.8.0 could parse
all but four reference outputs as ES modules. Three use
[auto-accessors](../test/auto-accessors.mjs) and one uses
[decorators](../test/member-decorator-emit.mjs) as well.
TypeScript reprinted differing sources without comments before a
second text comparison. See the [method](README.md#comparing-emitted-javascript-on-the-corpus)
and [individual differences](results/current/corpus.json).

| Result | Files | Meaning |
| --- | ---: | --- |
| `identical` | 159 | Same text before reprinting |
| `normalized` | 1,688 | Same text after reprinting |
| `different` | 0 | Different after reprinting |
| `unparsedReference` | 4 | Node could not parse the TypeScript output |
| `invalidJs` | 0 | Only the typurs output failed to parse in Node |
| `failedEmit` | 0 | Emission or comparison failed |

All four outputs matched after reprinting. They remain
separate in the table because Node could not parse that syntax.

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
| Both rejected declaration emission | 352 |
| Only TypeScript rejected declaration emission | 0 |
| Only typurs rejected declaration emission | 0 |
| Reference declarations failed to import | 0 |
| Only typurs declarations failed to import | 0 |
| Both emitted only an empty module marker | 103 |
| Same original text | 28 |
| Same text after reprinting | 82 |
| Extra empty export after reprinting | 0 |
| Other differences after reprinting | 13 |
| Probe failures | 0 |

TypeScript could import both sets of declarations for **226 of 226 files**.
Of these, 103 pairs contained only an empty module marker. Among the
remaining 123 pairs, 110 had matching text before or after reprinting.
The [import check](README.md#checking-declaration-files) can miss
differences in the types of individual exports.

The [export tests](../test/declaration-exports.mjs) check declaration order,
module markers and literal initializers. The [import tests](../test/literal-imports.mjs)
check that a mutable copy of an inferred constant can take a new value
across a re-export. Both compilers reject the assignment when an explicit
literal type or a const assertion fixes the value. They read the original
source and the declarations emitted by each compiler.

A [separate client](../test/recursive-declaration-client.mjs) imports only
types from `recursiveConditionalCrash3.ts`. Both compilers now accept
the valid path and agree on the errors for invalid paths and property
types against either declaration file.

The [standalone value check](README.md#checking-declaration-files)
uses TypeScript to assign the two module types to each other. It excludes
pairs of empty module markers. A failed comparison of two copies of the
same compiler's declarations makes the result inconclusive.

| Standalone value check | Files |
| --- | ---: |
| Assignable in both directions | 81 |
| Incompatible exported values | 0 |
| Inconclusive control | 9 |
| No value exports to compare | 33 |

The check caught [constructor fields](../test/constructor-signatures.mjs)
that still included `undefined` after initialization and [bare returns](../test/return-declarations.mjs)
inferred as `undefined` instead of `void`. Mutual assignability can still
hide inference differences. A separate [consumer test](../test/inferred-options.mjs)
checks literal types through generic aliases.

### Files that explicitly request declarations

The [additional probe](results/explicit-declarations.json) covers 355 separate
upstream files marked `@declaration: true`. It includes files without an
export and applies the same strict ESNext settings. Two rejections count
together even when the diagnostics differ.

| Explicit declaration outcome | Files |
| --- | ---: |
| Both rejected declaration emission | 144 |
| Only TypeScript rejected declaration emission | 0 |
| Only typurs rejected declaration emission | 2 |
| Reference declarations failed to import | 1 |
| Only typurs declarations failed to import | 0 |
| Both emitted only an empty module marker | 157 |
| Same original text | 14 |
| Same text after reprinting | 28 |
| Extra empty export after reprinting | 0 |
| Other differences after reprinting | 9 |
| Probe failures | 0 |

On `compiler/fakeInfinity2.ts`, TypeScript 7 emits invalid `export declare const m: Infinity;`
(rejected with TS2749 when re-imported), whereas typurs emits valid `1e999` (`0` `invalidDeclaration`).

The value check skips empty module markers. It covers the remaining
declarations that TypeScript can import from both compilers.

| Explicit value check | Files |
| --- | ---: |
| Assignable in both directions | 42 |
| Incompatible exported values | 0 |
| Inconclusive control | 6 |
| No value exports to compare | 3 |

The [recursive generic tests](../test/recursive-generics.mjs) cover
expanding types and finite nesting. Other tests cover [initialization
order and accessors](../test/class-initialization-overrides.mjs),
[public uses of `this`](../test/declaration-this.mjs) and
[literal and record types](../test/literal-record-declarations.mjs).

One recursive input, `conditionalTypes2.ts`, illustrates the limit of
counting shared rejections. Both compilers finish and reject the file.
TypeScript reports 7 diagnostics and typurs reports 17.

### Diagnostics during declaration emit

This table splits the shared rejections above by exit status, diagnostic
code and source location. It excludes one-sided failures and ignores
message wording. Declaration emit can report additional errors when
an inferred type cannot be named in a public API.

| Rejected by both | Same diagnostics and status | Different |
| --- | ---: | ---: |
| Standalone | 334 | 18 |
| Explicit request | 91 | 53 |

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
| Both emitted only empty module markers | 13 |
| Same original text | 91 |
| Same text after reprinting | 131 |
| Extra empty export after reprinting | 0 |
| Other differences after reprinting | 20 |

The [declaration printer](../src/Typurs/Declarations.purs) uses the precedence
of the surrounding type operator to decide where parentheses are needed.
For example, `(() => string)[]` is an array of callbacks and `() => string[]`
returns an array. The [regression test](../test/declaration-precedence.mjs)
checks both the printed text and the exported types.

The [previous build](results/prior-project-declarations.json) and the
[current build](results/project-declarations.json) produced declarations
that passed rechecking for the same projects. The table separates changes
in spelling from an extra empty export. The [value comparisons](#assignability-of-exported-values)
test whether callers can use the exports interchangeably.

| Build | Empty modules | Same after reprinting | Extra empty export | Other differences |
| --- | ---: | ---: | ---: | ---: |
| `2d0d67b4` | 13 | 222 | 0 | 20 |
| `96a54668` | 13 | 222 | 0 | 20 |

Comparing the same projects by name counts every difference after
reprinting, including an extra empty export.

| Newly matching | No longer matching | Different in both builds |
| ---: | ---: | ---: |
| 0 | 0 | 20 |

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

With minimal libraries, typurs finished sooner in both series on
[`@stablelib/int`](#npm-package-sources) and on the synthetic test
that checks and emits JavaScript for 500 independent modules.
The [test harness](check.mjs) verifies 10,000 exported results at runtime.
The conditional filter and mapped property checks were close to parity.
The [summary chart](../README.md#performance-wip) shows the original
series A and B alongside eight follow-ups, including the reversals.

TypeScript 7 was faster on the other two npm packages and on both
Credo workloads with dependencies.

Startup time matters especially for small inputs. Small differences
can reflect noise even when they repeat.

In the main suite, each median covers ten fresh processes per compiler, or five for
the full Credo project. Both tools have one warm-up run. The order alternates.
The operating system caches files between runs. The workstation was shared
with other development tasks. All measurements include process startup.
The [import](#import-lists), [namespace](#namespace-imports-in-declarations),
[intersection](#discriminants-in-intersections), [object](#checking-wide-object-literals) and
[inheritance](#inherited-and-merged-fields) experiments use six measured
processes per compiler and rotate in the preceding typurs build.

### Variation across runs

With minimal libraries, typurs finished sooner on `@stablelib/int` in
all ten recorded series. TypeScript 7 finished sooner on the other two
npm packages in every series. On the 500 synthetic modules, typurs
finished sooner in seven series and TypeScript 7 in three.
In a separate [live demo](results/repeats/live.txt)
with other builds running, typurs took 58.15 ms and TypeScript 7 took 87.33 ms.
Only the demo medians were saved.

The table gives median milliseconds for ten fresh processes per compiler
with minimal libraries. The follow-ups used the same binaries on the shared
workstation. We ran the two benchmarks sequentially and paused our other builds.
The first four used the system's default temporary directory. The last
four used a directory under `/tmp`. These batches ran at different times,
so the measurements cannot isolate the effect of the directory.
The links include every sample, the other two npm packages and the
default-library module runs.

| Follow-up | `@stablelib/int` · typurs | TS7 | 500 modules · typurs | TS7 |
|---|---:|---:|---:|---:|
| 1 | [7.43](results/repeats/npm-sources-1.json) | 8.49 | [63.05](results/repeats/emit-500-1.json) | 96.92 |
| 2 | [8.59](results/repeats/npm-sources-2.json) | 10.63 | [63.29](results/repeats/emit-500-2.json) | 89.87 |
| 3 | [6.09](results/repeats/npm-sources-3.json) | 7.50 | [62.43](results/repeats/emit-500-3.json) | 87.02 |
| 4 | [6.97](results/repeats/npm-sources-4.json) | 8.39 | [69.66](results/repeats/emit-500-4.json) | 89.06 |
| 5 | [6.84](results/repeats/npm-sources-5.json) | 8.79 | [59.87](results/repeats/emit-500-5.json) | 89.42 |
| 6 | [6.74](results/repeats/npm-sources-6.json) | 8.15 | [60.09](results/repeats/emit-500-6.json) | 88.52 |
| 7 | [5.96](results/repeats/npm-sources-7.json) | 7.37 | [59.82](results/repeats/emit-500-7.json) | 85.00 |
| 8 | [6.00](results/repeats/npm-sources-8.json) | 7.18 | [61.79](results/repeats/emit-500-8.json) | 91.03 |

### Credo Web with dependencies

The two web modules use strict NodeNext checking, `skipLibCheck` and
the installed packages. Each compiler uses its default library support.
Both warm-ups must pass the runtime and declaration checks above.
Each timed build runs in a fresh output directory and must reproduce
its own four verified files byte for byte.

| Input and operation | Typurs (ms) | TypeScript 7 (ms) | Change in elapsed time |
| --- | ---: | ---: | ---: |
| [Credo Web, check and emit JS and declarations](results/credo-web.json) | 25.33 | 29.62 | −14.5% |
| [Credo Web, repeat](results/credo-web-repeat.json) | 25.69 | 29.99 | −14.3% |

A [separate memory probe](results/credo-memory.json) compared the same
inputs and verified the four output files after every run. Each entry
is the median of six peak resident set sizes reported by macOS.

| Credo Web | Peak RSS (MiB) |
| --- | ---: |
| Previous typurs | 87.1 |
| Current typurs | 118.8 |
| TypeScript 7 | 79.4 |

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

The latest [paired comparison](results/credo-pair.json) includes
support for member decorators, inference through intersections and
recursive tuples, and contextual typing of generic callbacks.

The [scanner](../src/Typurs/Scanner.purs)
decodes escaped identifiers after reading the raw spelling. Its
[storage layer](../src/Typurs/Scanner.rs) keeps four recent spellings
per source so lookahead can reuse text without slicing it again.
The [scanner tests](../test/scanner/ScannerTest.purs) revisit tokens
after collisions and check UTF-16 offsets and long literals.

When preparing exported types, the [module checker](../src/Typurs/Modules.purs)
builds a [name index](../src/Typurs/NameIndex.purs) once per scope.
The [storage layer](../src/Typurs/NameIndex.rs) maps each spelling to its
last position. PureScript keeps the bindings in order and resolves aliases
and type parameters. The [scope tests](../test/qualified-imports.mjs) use
matching private names in different modules and a re-exporting module.
When a field needs a name from its module, the compiler reuses the
preceding fields without inspecting their types again. The
[export tests](../test/export-index.mjs) vary the position of that
field and shadow the name inside a generic method. They also check
`__proto__`, inherited object names and Unicode spellings that look
alike but identify different declarations.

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
| [Credo, check all ten files](results/credo-check.json) | 101.72 | 91.89 | +10.7% |
| [Credo, repeat](results/credo-check-repeat.json) | 101.03 | 87.73 | +15.2% |

A [separate memory probe](results/credo-rss.json) repeats this check on
the same files and installed dependencies. Each compiler ran six times
after warm-up, once in each possible order. The table pairs median peak
resident memory with the two sets of median times from each build's
separate timing runs. Both builds checked the same sources and dependencies.
Build `96a54668` speeds up Full Credo by 24% to 26% vs `2d0d67b4` in paired runs
(`107.24 / 98.47 ms` vs `145.10 / 130.12 ms`) and runs at `101.72 / 101.03 ms` vs `91.89 / 87.73 ms` on TS7.

| Full Credo project | Peak RSS (MiB) | Series A (ms) | Series B (ms) |
| --- | ---: | ---: | ---: |
| Previous typurs | 319.5 | [121.21](results/prev-2d0d67b4/credo-check.json) | [115.42](results/prev-2d0d67b4/credo-check-repeat.json) |
| Current typurs | 365.1 | [101.72](results/credo-check.json) | [101.03](results/credo-check-repeat.json) |
| TypeScript 7 | 218.6 | [91.89](results/credo-check.json) | [87.73](results/credo-check-repeat.json) |

### Tier 1, Tier 2 & Tier 3 real-world pure TypeScript projects

The [real-world harness](real-projects.mjs) checks pinned modern strict ESNext
pure TypeScript repositories (no JSX/TSX) with identical `-p <tsconfig> --noEmit --incremental false --pretty false`
commands in 100% deterministic default mode. All five projects achieve `exactDiagnosticParity: true`
against TypeScript 7 ([Tier 1 report](results/real-projects-tier1.json), [Tier 2 report](results/real-projects-tier2.json), [Tier 3 report](results/real-projects-tier3.json), 5 measured runs after 1 warm-up).

| Project | Tier | Exact diagnostic parity | Typurs (ms) | TS7 (ms) | Typurs RSS (MiB) | TS7 RSS (MiB) | Ratio |
| --- | --- | --- | ---: | ---: | ---: | ---: | ---: |
| `hono-core` (`dfacf896`) | 1 | Yes (`3` vs `3`) | 41.23 | 96.02 | 163.8 | 141.4 | 0.43x |
| `drizzle-orm` (`15454dbe`) | 2 | Yes (`32` vs `32`) | 457.88 | 738.44 | 943.3 | 1,161.1 | 0.62x |
| `date-fns-core` (`717ce0a8`) | 1 | Yes (`0` vs `0`) | 84.01 | 127.75 | 243.0 | 170.9 | 0.66x |
| `zod-src` (`e3087036`) | 1 | Yes (`0` vs `0`) | 68.24 | 85.35 | 195.6 | 102.9 | 0.80x |
| `vscode` (`9cf0128b`) | 3 | Yes (`371` vs `371`) | 5,272.26 | 5,126.41 | 5,163.5 | 7,093.4 | 1.03x |

The table above uses `2d0d67b4` as its baseline. A
[second experiment](results/credo-pair.json) compares consecutive
builds on the same Credo project. Each series alternates builds and
starts with a different build. Each build has one warm-up and five
measured runs per series. Both builds report peak memory through
mimalloc, so compare timings within this table.

| Build | A (ms) | B (ms) | A peak (MiB) | B peak (MiB) |
| --- | ---: | ---: | ---: | ---: |
| `2d0d67b4` | 145.10 | 130.12 | 319.8 | 319.8 |
| `96a54668` | 107.24 | 98.47 | 365.8 | 364.9 |

The two builds traded places on Credo, with less than one percent
between their median times in each series. Peak memory rose by about
one MiB. TypeScript 7 still finished the full project much sooner.

Build `bc1b404f` introduced a shared [lookup index](../test/export-index.mjs)
for importers and reused imported type bindings in sibling
[namespaces](../test/ambient.mjs). Late globals mark the graph visited
so far for another pass. The compiler gathers the keys once after
discovery. [Tuple comparisons](../test/recursive-generics.mjs) can stop
when one position fails. Both builds in the latest pair include these
changes.

The [import experiment](results/credo-imports.json) isolates one change.
The [compiler](../src/Typurs/Compiler.purs) resolves dependencies in source
order and collects each clause's bindings and edges in a separate chunk.
It joins the chunks once per import list. The series disagree on which build finished sooner.

| Import collection build | A (ms) | B (ms) | A peak (MiB) | B peak (MiB) |
| --- | ---: | ---: | ---: | ---: |
| `d6a42aaa` | 1412.82 | 1410.51 | 326.0 | 326.0 |
| `4fb5a918` | 1413.54 | 1404.69 | 325.4 | 325.5 |

The [intersection experiment](results/credo-intersections.json)
changes how the checker finds matching property names. The two
series on Credo disagree on which build finished sooner. The
[wide intersection tests](#discriminants-in-intersections) show
where the index makes a difference.

| Intersection build | A (ms) | B (ms) | A peak (MiB) | B peak (MiB) |
| --- | ---: | ---: | ---: | ---: |
| `1bf95e8b` | 1330.19 | 1342.25 | 319.4 | 320.1 |
| `87f6b210` | 1341.10 | 1340.22 | 319.9 | 320.1 |

The [follow-up experiment](results/credo-deferred.json) changes only
when typurs builds the set of names for an imported namespace.
The compiler can keep all members when it sees as many references
as exported types. Both series recorded higher peak memory and lower
elapsed time on Credo. Other compiler jobs were active during this
comparison. The [separate namespace tests](#namespace-imports-in-declarations)
show how the cost varies with the number of referenced members.

| Deferred lookup build | A (ms) | B (ms) | A peak (MiB) | B peak (MiB) |
| --- | ---: | ---: | ---: | ---: |
| `a6e9c408` | 1495.32 | 1588.84 | 316.2 | 316.3 |
| `df50c062` | 1404.10 | 1538.35 | 319.4 | 319.1 |

The [namespace experiment](results/credo-demand.json) isolates a
PureScript change to [import resolution](../src/Typurs/Modules.purs).
In declaration files with simple signatures and `skipLibCheck`,
the compiler records which namespace members occur in annotations.
It keeps the full namespace for re-exports and type queries.
The native bindings are unchanged. Median peak memory fell by
about 17 MiB in both series. Median time rose by less than half
a percent.

| Namespace build | A (ms) | B (ms) | A peak (MiB) | B peak (MiB) |
| --- | ---: | ---: | ---: | ---: |
| `3fe4139a` | 1345.89 | 1334.12 | 333.2 | 333.0 |
| `c2029ff7` | 1351.30 | 1335.36 | 315.7 | 315.7 |

The [generic comparison experiment](results/credo-relations.json)
keeps the types themselves on the [comparison path](../src/Typurs/Check/Structural.purs)
and compares generic arguments in order. It also escapes string
literals in diagnostics. Both changes are in PureScript. The two
medians rose by less than half a percent. This intermediate build
predates the signed radix literal fix. The comparison measures
Credo only.

| Generic comparison build | A (ms) | B (ms) | A peak (MiB) | B peak (MiB) |
| --- | ---: | ---: | ---: | ---: |
| `bebc7aba` | 1322.34 | 1321.64 | 331.3 | 331.5 |
| `42ec68b8` | 1327.20 | 1322.86 | 331.2 | 331.6 |

The [scope experiment](results/credo-scope.json) isolates a PureScript
refactor. The [type traversal](../src/Typurs/Modules/Qualification.purs)
now takes an immutable scope as an explicit argument.
It finished sooner in both series with a small increase in peak memory.
The native name index was unchanged.

| Qualification scope build | A (ms) | B (ms) | A peak (MiB) | B peak (MiB) |
| --- | ---: | ---: | ---: | ---: |
| `ae728c28` | 1384.87 | 1351.40 | 329.1 | 329.1 |
| `e72f33a9` | 1320.67 | 1307.70 | 331.6 | 331.1 |

The [export experiment](results/credo-qualification.json) changes only
how the [PureScript module checker](../src/Typurs/Modules.purs) qualifies
type names. It visits each child once and shares unchanged subtrees.
Median peak memory fell slightly in both series. The difference in
time was less than half a percent, too small to claim a speedup.

| Export qualification build | A (ms) | B (ms) | A peak (MiB) | B peak (MiB) |
| --- | ---: | ---: | ---: | ---: |
| `993db9e2` | 1369.18 | 1367.64 | 331.4 | 331.5 |
| `8432cc63` | 1362.95 | 1365.26 | 328.4 | 328.6 |

The [literal type comparison](results/credo-origins.json) starts with
an intermediate build that already prints literal initializers. The
second build, `729c32b4`, also carries [literal origins](../src/Typurs/Check/LiteralOrigin.purs)
across imports and handles grouped ambient declarations. Both builds
use the same purust bootstrap. This test checks Credo without emitting
files, so it measures the cost of the new checks on this project.

| Literal types | A (ms) | B (ms) | A peak (MiB) | B peak (MiB) |
| --- | ---: | ---: | ---: | ---: |
| `4b2597db` | 1326.18 | 1320.59 | 319.7 | 320.8 |
| `729c32b4` | 1329.79 | 1325.00 | 323.1 | 323.3 |

The [name index experiment](results/credo-name-index.json) changes only
the lookup of local type names during publication. Both series took less
time on Credo. Each experiment has a separately measured baseline.

| Name index build | A (ms) | B (ms) | A peak (MiB) | B peak (MiB) |
| --- | ---: | ---: | ---: | ---: |
| `200f569d` | 1450.68 | 1444.36 | 325.6 | 325.7 |
| `a0f2bdd5` | 1421.72 | 1398.63 | 325.6 | 325.6 |

In the [preceding comparison](results/credo-c9a10c7c-729c32b4.json),
build `729c32b4` took slightly more time in both series. The difference
was under one percent.

In an [earlier comparison](results/credo-1bf95e8b-c9a10c7c.json),
build `c9a10c7c` checked Credo in slightly less time in both series.
The difference was under one percent.

In an [earlier comparison](results/credo-1f5700a1-1bf95e8b.json),
build `1bf95e8b` checked Credo in slightly less time in both series.
The difference was under one percent.

In an [earlier comparison](results/credo-a6e9c408-1f5700a1.json),
build `1f5700a1` used slightly more memory on Credo. The two
series disagree on which build finished sooner.

In an [earlier comparison](results/credo-3fe4139a-a6e9c408.json),
build `a6e9c408` reduced median peak memory by about 16 MiB in both
series. Median time rose by less than one percent.

In an [earlier comparison](results/credo-bebc7aba-3fe4139a.json),
build `3fe4139a` took slightly longer on Credo and used slightly more
memory in both series.

In an [earlier comparison](results/credo-ae728c28-bebc7aba.json),
build `bebc7aba` took less time on Credo in both series with a small
increase in median peak memory.

In an [earlier comparison](results/credo-993db9e2-ae728c28.json),
build `ae728c28` took slightly longer on Credo in both series. The
difference was less than one percent.

In an [earlier comparison](results/credo-440571e9-993db9e2.json),
build `993db9e2` took slightly longer on Credo in both series. The
differences were below one percent.

In an [earlier comparison](results/credo-3f9be236-440571e9.json),
build `440571e9` finished slightly sooner with a higher median peak in both series.

In an [earlier comparison](results/credo-8600750e-3f9be236.json),
build `3f9be236` took slightly longer in both series.

In an [earlier comparison](results/credo-bc1b404f-8600750e.json),
each build finished sooner in one series.

In an [earlier comparison](results/credo-d6baedea-bc1b404f.json),
build `bc1b404f` took less time in both series.

In an [earlier comparison](results/credo-d6a42aaa-d6baedea.json),
build `d6baedea` took longer in both series.

In an [earlier comparison](results/credo-200f569d-d6a42aaa.json),
build `d6a42aaa` took less time and slightly more peak memory than
`200f569d` in both series.

In an [earlier comparison](results/credo-09ce77fa-200f569d.json),
build `200f569d` finished sooner than `09ce77fa` in both series.
Median peak memory rose slightly.

The [scanner experiment](results/credo-scanner.json) changes only the
way typurs reads token text. Both series took less time on Credo.
The table compares two typurs builds with the same project and options.

| Scanner build | A (ms) | B (ms) | A peak (MiB) | B peak (MiB) |
| --- | ---: | ---: | ---: | ---: |
| `09ce77fa` | 1568.59 | 1561.23 | 325.3 | 325.5 |
| `57955af0` | 1487.24 | 1491.96 | 324.4 | 324.5 |

In an [earlier comparison](results/credo-cdaed384-09ce77fa.json),
build `09ce77fa` used less peak memory in both series. The timing
differences were small relative to the variation between runs.
The build included [object field sharing](../test/qualified-imports.mjs),
[class decorators](../test/decorators.mjs), [recursive callbacks](../test/contextual-recursion.mjs)
and [initialization through computed keys](../test/computed-initialization.mjs).

In an [earlier comparison](results/credo-c7d92b77-cdaed384.json),
build `cdaed384` took longer in both series. The peak memory differences
changed direction between series. That build changed [enum identity](../test/enum-identity.mjs),
[parameter inference](../test/context-bindings.mjs), [syntax recovery](../test/type-recovery.mjs)
and [auto-accessors](../test/auto-accessors.mjs).

In an [earlier comparison](results/credo-2d642dd8-c7d92b77.json),
build `c7d92b77` checked Credo in less time in both series. Median peak
memory rose slightly. That change included the [conditional type cache](../test/conditional-cache.mjs),
[UMD augmentations](../test/umd-augment.mjs), [merged declarations](../test/merged-arguments.mjs)
and [inference cycles](../test/inference-cycles.mjs).

In an [earlier comparison](results/credo-236b819c-2d642dd8.json),
each build finished sooner in one series. Build `2d642dd8` used slightly
more memory than `236b819c` in both.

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
| [236b819c → 2d642dd8](results/credo-236b819c-2d642dd8.json) | 1648.49 → 1684.29 | 1649.04 → 1615.28 | 347.0 → 347.9 | 346.8 → 348.1 |
| [2d642dd8 → c7d92b77](results/credo-2d642dd8-c7d92b77.json) | 1557.27 → 1500.33 | 1541.08 → 1485.94 | 347.9 → 348.9 | 347.5 → 348.6 |
| [c7d92b77 → cdaed384](results/credo-c7d92b77-cdaed384.json) | 1567.74 → 1614.15 | 1562.62 → 1617.43 | 348.7 → 348.5 | 348.3 → 349.3 |
| [cdaed384 → 09ce77fa](results/credo-cdaed384-09ce77fa.json) | 1587.48 → 1580.85 | 1578.11 → 1577.53 | 348.7 → 325.4 | 349.5 → 325.1 |
| [09ce77fa → 200f569d](results/credo-09ce77fa-200f569d.json) | 1607.40 → 1536.66 | 1606.32 → 1537.81 | 325.3 → 325.7 | 324.9 → 325.5 |
| [200f569d → d6a42aaa](results/credo-200f569d-d6a42aaa.json) | 1451.68 → 1414.34 | 1441.86 → 1407.78 | 324.9 → 325.7 | 325.5 → 325.9 |
| [d6a42aaa → d6baedea](results/credo-d6a42aaa-d6baedea.json) | 1405.84 → 1446.17 | 1415.30 → 1458.60 | 326.0 → 326.2 | 326.0 → 326.1 |
| [d6baedea → bc1b404f](results/credo-d6baedea-bc1b404f.json) | 1441.17 → 1345.71 | 1431.57 → 1343.59 | 326.2 → 326.9 | 326.0 → 327.0 |
| [bc1b404f → 8600750e](results/credo-bc1b404f-8600750e.json) | 1575.65 → 1574.21 | 1590.33 → 1614.45 | 326.9 → 327.6 | 327.1 → 328.2 |
| [8600750e → 3f9be236](results/credo-8600750e-3f9be236.json) | 1576.30 → 1580.58 | 1583.90 → 1586.34 | 327.8 → 328.2 | 327.7 → 327.8 |
| [3f9be236 → 440571e9](results/credo-3f9be236-440571e9.json) | 1441.22 → 1416.35 | 1408.64 → 1389.53 | 327.8 → 331.1 | 328.3 → 331.6 |
| [440571e9 → 993db9e2](results/credo-440571e9-993db9e2.json) | 1339.57 → 1345.68 | 1338.03 → 1349.07 | 331.4 → 331.7 | 331.4 → 331.7 |
| [993db9e2 → ae728c28](results/credo-993db9e2-ae728c28.json) | 1342.84 → 1351.76 | 1344.09 → 1350.13 | 331.5 → 329.2 | 331.8 → 329.6 |
| [ae728c28 → bebc7aba](results/credo-ae728c28-bebc7aba.json) | 1356.40 → 1312.17 | 1350.81 → 1311.43 | 329.2 → 331.7 | 329.1 → 331.1 |
| [bebc7aba → 3fe4139a](results/credo-bebc7aba-3fe4139a.json) | 1320.45 → 1329.09 | 1307.90 → 1320.26 | 331.4 → 333.1 | 331.8 → 333.1 |
| [3fe4139a → a6e9c408](results/credo-3fe4139a-a6e9c408.json) | 1323.20 → 1332.44 | 1318.64 → 1324.75 | 332.9 → 316.2 | 332.9 → 316.8 |
| [a6e9c408 → 1f5700a1](results/credo-a6e9c408-1f5700a1.json) | 1334.81 → 1331.71 | 1329.23 → 1334.47 | 316.2 → 320.0 | 316.4 → 320.1 |
| [1f5700a1 → 1bf95e8b](results/credo-1f5700a1-1bf95e8b.json) | 1328.50 → 1323.92 | 1330.85 → 1319.98 | 320.2 → 319.2 | 320.0 → 319.7 |
| [1bf95e8b → c9a10c7c](results/credo-1bf95e8b-c9a10c7c.json) | 1329.19 → 1320.72 | 1317.75 → 1317.03 | 320.3 → 320.2 | 319.6 → 320.2 |
| [c9a10c7c → 729c32b4](results/credo-c9a10c7c-729c32b4.json) | 1321.13 → 1331.00 | 1318.10 → 1326.62 | 319.8 → 323.3 | 319.7 → 323.5 |
| [729c32b4 → 6954a9af](results/credo-729c32b4-6954a9af.json) | 1330.58 → 1336.33 | 1337.47 → 1329.56 | 323.3 → 324.3 | 323.4 → 324.6 |
| [6954a9af → 054299c0](results/credo-6954a9af-054299c0.json) | 1336.73 → 1341.42 | 1335.94 → 1339.65 | 324.4 → 324.2 | 324.1 → 324.4 |
| [054299c0 → daa48db5](results/credo-054299c0-daa48db5.json) | 1351.34 → 192.28 | 1376.76 → 193.99 | 324.5 → 255.0 | 324.8 → 254.9 |
| [daa48db5 → ae6a9766](results/credo-daa48db5-ae6a9766.json) | 191.69 → 117.59 | 195.42 → 116.19 | 254.8 → 320.6 | 255.5 → 320.5 |
| [ae6a9766 → 289b5b2a](results/credo-ae6a9766-289b5b2a.json) | 116.86 → 120.59 | 117.17 → 120.59 | 320.6 → 339.4 | 320.6 → 339.3 |
| [289b5b2a → c5866496](results/credo-289b5b2a-c5866496.json) | 134.77 → 120.97 | 125.04 → 118.05 | 339.6 → 326.3 | 339.9 → 326.2 |
| [c5866496 → a982ce04](results/credo-c5866496-a982ce04.json) | 118.84 → 126.31 | 118.89 → 126.24 | 326.5 → 313.3 | 326.6 → 313.5 |
| [a982ce04 → 2d0d67b4](results/credo-a982ce04-2d0d67b4.json) | 160.54 → 158.32 | 140.23 → 141.81 | 313.3 → 320.6 | 313.6 → 319.8 |

A [separate regression test](../test/retention.mjs) measures live
allocator pages at process exit for inherited methods returning `this`,
mapped projections, classes, unions, collection constructors and loops.
It caught recursive closures retaining the symbol table. The [build notes](README.md#checking-retained-memory)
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
| [compare-versions 6.1.1](results/npm-sources.json) | 9.28 | 9.29 | −0.1% |
| [@stablelib/int 2.0.1](results/npm-sources.json) | 6.11 | 7.21 | −15.3% |
| [@stablelib/binary 2.0.1](results/npm-sources.json) | 8.07 | 9.13 | −11.7% |
| [compare-versions 6.1.1, repeat](results/npm-sources-repeat.json) | 9.84 | 9.05 | +8.7% |
| [@stablelib/int 2.0.1, repeat](results/npm-sources-repeat.json) | 6.53 | 7.85 | −16.8% |
| [@stablelib/binary 2.0.1, repeat](results/npm-sources-repeat.json) | 8.32 | 9.59 | −13.3% |

Both compilers accepted valid consumers of each other's declarations and
flagged the same ten incorrect uses. Node parsed every emitted module and
the normalized JavaScript matched. These [checks](README.md#compiling-published-package-sources)
do not execute the packages. Typurs retains its built-in types while
TypeScript uses `--noLib`.

### Minimal global declarations

| Input and operation | Typurs (ms) | TypeScript 7 (ms) | Change in elapsed time |
| --- | ---: | ---: | ---: |
| [35 enum modules, check and emit JS and declarations](results/current/upstream-enums.json) | 11.47 | 16.54 | −30.7% |
| [35 enum modules, repeat](results/current/upstream-enums-repeat.json) | 11.66 | 16.77 | −30.5% |
| [100 reports × 20 rows, check](results/current/modules-100.json) | 13.76 | 16.72 | −17.7% |
| [500 reports × 20 rows, check](results/current/modules-500.json) | 29.92 | 46.05 | −35.0% |
| [500 reports × 20 rows, check and emit JS](results/current/emit-500.json) | 60.94 | 88.00 | −30.8% |
| [500 reports, check and emit JS, repeat](results/current/emit-500-repeat.json) | 61.45 | 86.46 | −28.9% |
| [35 linked modules × 32 interfaces, check](results/current/chain-35.json) | 14.49 | 13.65 | +6.2% |
| [35 linked modules, repeat](results/current/chain-35-repeat.json) | 15.88 | 14.81 | +7.2% |
| [2,500 mapped properties, check](results/current/mapped-2500.json) | 8.46 | 11.52 | −26.6% |
| [2,500 mapped properties, repeat](results/current/mapped-2500-repeat.json) | 8.32 | 11.41 | −27.1% |
| [512 fields, conditional key filter](results/current/filtered-512.json) | 7.82 | 9.59 | −18.4% |
| [512 fields, conditional key filter, repeat](results/current/filtered-512-repeat.json) | 7.95 | 9.79 | −18.8% |
| [96 records, indexed payloads](results/current/indexed-96.json) | 22.08 | 7.97 | +177.2% |
| [96 records, indexed payloads, repeat](results/current/indexed-96-repeat.json) | 22.66 | 8.34 | +171.8% |
| [One file, 1,000 points, check](results/current/single-1000.json) | 11.73 | 15.11 | −22.4% |
| [One file, 5,000 points, check](results/current/single-5000.json) | 37.83 | 35.89 | +5.4% |
| [One file, 20,000 points, check](results/current/single-20000.json) | 143.95 | 123.72 | +16.4% |
| [20,000 points, repeat](results/current/single-20000-repeat.json) | 146.29 | 127.66 | +14.6% |

### Mapped properties across builds

The [mapped type checker](../src/Typurs/Check/Mapped.purs) processes
distinct public properties in source order. It retains the original
declaration for projected generic arguments. Overloads, symbols and
index signatures still require separate lookup rules.

The [previous build](GENERICS.md) and current build use the same generated input,
minimal globals, ten measured processes per series and the same last-property
check. Both the mapped property and filtered schema comparisons below
reran the earlier binary (`b440474b`) with an explicit ESNext target.
Each link includes a TypeScript 7 measurement alongside typurs.

| Build | Series A (ms) | Series B (ms) |
| --- | ---: | ---: |
| Previous typurs | [8.67](results/generics-esnext/mapped-2500.json) | [8.59](results/generics-esnext/mapped-2500-repeat.json) |
| Current typurs | [8.46](results/current/mapped-2500.json) | [8.32](results/current/mapped-2500-repeat.json) |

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
| Previous typurs | [156.10](results/generics-esnext/filtered-512.json) | [155.58](results/generics-esnext/filtered-512-repeat.json) |
| Current typurs | [7.82](results/current/filtered-512.json) | [7.95](results/current/filtered-512-repeat.json) |

On the dependency chain, the previous build (`235d6363`)
visited the imported modules again after discovering the global interfaces.
The [project loader](../src/Typurs/Compiler.purs) now reads independent
type declarations early and preserves the project's order for diagnostics.
The two builds used identical source files, root order and negative controls.

| Dependency chain | Series A (ms) | Series B (ms) |
| --- | ---: | ---: |
| Previous typurs | [23.41](results/scripts/chain-35.json) | [23.36](results/scripts/chain-35-repeat.json) |
| Current typurs | [14.49](results/current/chain-35.json) | [15.88](results/current/chain-35-repeat.json) |

### Repeated type resolution

A [mapped type](../test/mapped-projections.mjs) can build the same
lookup table again on every property read. Each worker remembers
up to eight root resolutions. A hit requires both the original type
and the original definitions to be the same objects.

A [conditional type](../src/Typurs/Check/Conditional.purs) may test the
same object against the same generic interface many times. A separate
cache holds the last eight such comparisons. The [key](../src/Typurs/Check/Types.purs)
also checks the target application, inference mode, alias path and depth.

On Credo, [verification mode](README.md#checking-type-resolution)
recomputed all 273 cached comparisons and found no disagreement.

These paired runs toggle both caches together. Series B reversed the
order. Numbers are median milliseconds. Each link also includes the
TypeScript 7 results.

| Resolution cache | A off | A on | B off | B on |
| --- | ---: | ---: | ---: | ---: |
| 96 records | [25.14](results/uncached/indexed-96.json) | [22.08](results/current/indexed-96.json) | [23.83](results/uncached/indexed-96-repeat.json) | [22.66](results/current/indexed-96-repeat.json) |
| Credo | [476.32](results/uncached/credo-check.json) | [101.72](results/credo-check.json) | [485.85](results/uncached/credo-check-repeat.json) | [101.03](results/credo-check-repeat.json) |

The [regression test](../test/resolution.mjs) compares diagnostics,
JavaScript, declarations and source maps across both settings and
multiple workers. The [method](README.md#checking-type-resolution)
describes the controls and reproduction commands.

### Import lists

The [scaling experiment](results/imports.json) varies the number of
import clauses in one synthetic module. Each clause imports a value
and a class. A row with fewer dependencies than clauses reuses files.
All compilers check the same source with minimal libraries and no emit.

Each cell is the median of six fresh processes in milliseconds.
The preceding build is `729c32b4` and the current build is
`6954a9af`. The latest build changes parsing and type checking.
The [Credo experiment](results/credo-imports.json) isolates import collection.
The [method](README.md#import-lists) uses a separate run order and sample
count from the primary benchmarks in the README.

| Imports | Dependencies | Prior A | Prior B | Typurs A | Typurs B | TS7 A | TS7 B |
| ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: |
| 16 | 16 | 6.64 | 10.05 | 7.09 | 10.76 | 7.61 | 10.88 |
| 128 | 16 | 10.52 | 9.68 | 11.73 | 9.55 | 13.92 | 9.90 |
| 128 | 128 | 13.60 | 13.19 | 12.73 | 12.53 | 11.71 | 11.44 |
| 512 | 16 | 19.06 | 18.93 | 16.71 | 16.93 | 14.11 | 14.00 |
| 512 | 512 | 46.73 | 44.34 | 38.86 | 42.37 | 24.14 | 26.48 |
| 1024 | 16 | 49.72 | 48.85 | 44.78 | 43.60 | 28.84 | 30.58 |
| 1024 | 1024 | 103.62 | 96.28 | 97.69 | 91.40 | 57.37 | 64.00 |

### Export lookups

A client imports individual literal constants from one module. The
[experiment](results/exports.json) varies the number of constants and
the number of times a client looks up a name. Each row includes the
cost of building the export index, even for one lookup. Each cell is
the median of six fresh processes in milliseconds. The [method](README.md#export-lookups)
uses the same three compilers and flags as the import list experiment.

In both series, typurs finished sooner with 32 exports and TypeScript 7
finished sooner with 1,024 exports at every import count.

| Exports | Imports | Prior A | Prior B | Typurs A | Typurs B | TS7 A | TS7 B |
| ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: |
| 32 | 1 | 6.43 | 5.65 | 6.82 | 6.07 | 8.69 | 7.92 |
| 32 | 32 | 6.16 | 7.45 | 7.01 | 8.01 | 9.20 | 11.02 |
| 32 | 512 | 16.29 | 15.73 | 14.90 | 14.48 | 12.75 | 12.79 |
| 1024 | 1 | 13.74 | 11.69 | 11.02 | 11.54 | 13.68 | 12.75 |
| 1024 | 32 | 10.45 | 9.87 | 9.65 | 9.46 | 9.72 | 9.54 |
| 1024 | 512 | 20.28 | 22.30 | 17.74 | 20.00 | 14.32 | 16.87 |

### Namespace imports in declarations

The [namespace benchmark](results/namespaces.json) varies how many
declaration files import one namespace and how many types each uses.
All runs check a consumer with minimal libraries and `skipLibCheck`.
The table compares consecutive typurs builds with TypeScript 7.
The [paired Credo test](results/credo-deferred.json) isolates the earlier
change to namespace handling.

| Members | Clients | Uses per client | Previous A (ms) | Previous B (ms) | typurs A (ms) | typurs B (ms) | TS7 A (ms) | TS7 B (ms) |
| ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: |
| 512 | 1 | 1 | 6.61 | 6.49 | 7.01 | 7.09 | 8.44 | 8.64 |
| 512 | 1 | 32 | 6.79 | 6.48 | 7.32 | 7.18 | 8.64 | 8.52 |
| 512 | 1 | 512 | 7.42 | 7.36 | 8.28 | 8.15 | 9.07 | 9.06 |
| 512 | 32 | 1 | 8.68 | 8.52 | 9.04 | 8.88 | 10.12 | 9.71 |
| 512 | 32 | 32 | 9.72 | 9.70 | 9.89 | 9.94 | 10.43 | 10.49 |
| 512 | 32 | 512 | 22.36 | 23.88 | 24.49 | 24.52 | 15.51 | 15.68 |

<details>
<summary>How the cost of loading a namespace changed across builds</summary>

The [first comparison](results/namespaces-a6e9c408.json) includes
all changes between two consecutive builds. With 32 clients, the
second build finished sooner when each client used a small subset
of the namespace. It took more time when every client used every
member. Each cell gives a median in milliseconds.

| Original lookup | Clients | Uses per client | 3fe4139a A | 3fe4139a B | a6e9c408 A | a6e9c408 B | TS7 A | TS7 B |
| ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: |
| 512 | 1 | 1 | 6.38 | 6.33 | 6.43 | 6.37 | 6.85 | 6.78 |
| 512 | 1 | 32 | 6.30 | 6.45 | 6.26 | 6.42 | 7.12 | 6.98 |
| 512 | 1 | 512 | 6.91 | 7.04 | 7.29 | 7.32 | 7.18 | 7.20 |
| 512 | 32 | 1 | 11.88 | 13.23 | 9.07 | 10.34 | 7.82 | 8.55 |
| 512 | 32 | 32 | 13.84 | 13.48 | 11.71 | 11.45 | 8.87 | 8.43 |
| 512 | 32 | 512 | 31.45 | 31.66 | 41.85 | 41.91 | 13.67 | 13.63 |

The [isolated comparison](results/namespaces-deferred.json) starts
from a fresh measurement of `a6e9c408`. Build `df50c062` waits until
linking to decide whether to build a set of member names. In the
largest case it reduced median time in both series. TypeScript 7
still finished sooner in every case with 32 clients.

| Deferred lookup | Clients | Uses per client | a6e9c408 A | a6e9c408 B | df50c062 A | df50c062 B | TS7 A | TS7 B |
| ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: |
| 512 | 1 | 1 | 7.09 | 6.77 | 6.98 | 6.93 | 7.25 | 7.29 |
| 512 | 1 | 32 | 6.81 | 6.84 | 7.18 | 6.94 | 7.47 | 7.37 |
| 512 | 1 | 512 | 8.16 | 7.97 | 8.28 | 7.63 | 7.96 | 7.59 |
| 512 | 32 | 1 | 9.78 | 9.65 | 9.71 | 9.72 | 8.00 | 8.05 |
| 512 | 32 | 32 | 11.83 | 12.05 | 11.94 | 11.94 | 8.84 | 8.88 |
| 512 | 32 | 512 | 42.43 | 44.17 | 35.52 | 36.75 | 13.92 | 14.96 |

</details>

### Discriminants in intersections

The [wide intersection benchmark](results/intersections.json) checks
a conditional type over two objects with a common tag. Each object has
extra numeric fields with distinct names or shared names in reverse
order. Both typurs builds use the indexed search measured below.
Each cell gives a median in milliseconds with minimal libraries
and no emit. See the [method and negative controls](README.md#discriminants-in-intersections).

| Extra fields | Names | Prior A | Prior B | typurs A | typurs B | TS7 A | TS7 B |
| ---: | --- | ---: | ---: | ---: | ---: | ---: | ---: |
| 8 | distinct | 5.33 | 5.53 | 6.11 | 6.29 | 7.10 | 7.43 |
| 8 | shared | 6.66 | 8.94 | 7.66 | 8.97 | 9.21 | 9.53 |
| 64 | distinct | 5.99 | 5.64 | 7.00 | 6.48 | 7.91 | 7.67 |
| 64 | shared | 6.00 | 5.75 | 6.37 | 6.17 | 7.84 | 7.47 |
| 512 | distinct | 7.03 | 11.19 | 7.49 | 11.97 | 8.34 | 14.34 |
| 512 | shared | 13.48 | 6.80 | 13.39 | 7.50 | 15.85 | 8.74 |
| 2048 | distinct | 15.66 | 12.66 | 15.35 | 10.83 | 27.38 | 15.37 |
| 2048 | shared | 9.78 | 9.85 | 9.38 | 9.36 | 12.20 | 12.56 |
| 4096 | distinct | 12.16 | 13.74 | 11.16 | 15.50 | 15.21 | 18.52 |
| 4096 | shared | 12.51 | 12.75 | 11.32 | 11.22 | 15.85 | 16.12 |

<details>
<summary>Isolating the cost of finding common properties</summary>

The [isolated run](results/intersections-index.json) compares `1bf95e8b`
with `87f6b210`. Only the property search changed. At the largest width,
the indexed build finished sooner in both series for both distributions.
TypeScript 7 remained faster at that width. For wide objects,
the PureScript checker builds a map from names to declarations once
per pair of objects. It keeps all overloads. This avoids scanning
the second object once for every field in the first. The same builds
showed no consistent gain on [Credo](results/credo-intersections.json).

| Extra fields | Names | Baseline A | Baseline B | Indexed A | Indexed B | TS7 A | TS7 B |
| ---: | --- | ---: | ---: | ---: | ---: | ---: | ---: |
| 8 | distinct | 5.06 | 4.96 | 5.16 | 4.86 | 6.35 | 6.00 |
| 8 | shared | 4.97 | 5.01 | 4.90 | 5.06 | 6.12 | 6.16 |
| 64 | distinct | 5.81 | 5.30 | 5.62 | 5.11 | 6.76 | 6.12 |
| 64 | shared | 5.17 | 5.15 | 5.20 | 5.24 | 6.37 | 6.30 |
| 512 | distinct | 12.10 | 12.04 | 6.86 | 6.71 | 6.99 | 6.89 |
| 512 | shared | 12.08 | 12.19 | 6.71 | 6.84 | 7.26 | 7.08 |
| 2048 | distinct | 96.14 | 95.87 | 12.42 | 12.30 | 10.34 | 10.34 |
| 2048 | shared | 96.90 | 96.01 | 13.29 | 13.05 | 10.87 | 10.46 |
| 4096 | distinct | 363.83 | 364.07 | 19.77 | 19.83 | 14.48 | 14.18 |
| 4096 | shared | 365.94 | 364.72 | 21.07 | 21.52 | 14.84 | 14.54 |

</details>

### Checking wide object literals

In the [first comparison with an index](results/object-index.json),
build `440571e9` took over 50 times as long as `993db9e2` to check
4,096 properties in either order. TypeScript 7 still took about half
the time of `993db9e2`. The table below compares the two latest builds.

This [synthetic test](results/object.json) checks an object against a
declared interface. Reversing the properties keeps the types and values
fixed while changing how the checker finds each property.

The [checker](../src/Typurs/Check/ObjectKeys.purs) builds an immutable
`Data.Map` for repeated lookups on wide objects. PureScript selects the
keys and preserves overload order. The purust collection library
provides native map operations. The [structural comparison](../src/Typurs/Check/Structural.purs)
can try each overload and still checks private identifiers and symbols
by identity. The [regression tests](../test/field-lookup.mjs) cover both
small and large objects.

Cells show median milliseconds for the whole check with minimal libraries
and no emit. The [method](README.md#checking-wide-object-literals) uses
two series per order, with the previous typurs binary in the rotation.
The comparison includes all changes between builds.

| Properties | Order | Prior A | Prior B | typurs A | typurs B | TS7 A | TS7 B |
| --- | --- | ---: | ---: | ---: | ---: | ---: | ---: |
| 64 | forward | 6.07 | 6.14 | 6.54 | 7.03 | 7.94 | 8.42 |
| 64 | reverse | 5.95 | 5.87 | 6.78 | 6.58 | 7.86 | 7.87 |
| 512 | forward | 9.68 | 9.62 | 9.97 | 10.90 | 11.68 | 10.81 |
| 512 | reverse | 7.60 | 7.34 | 8.92 | 8.94 | 8.56 | 8.49 |
| 2048 | forward | 14.95 | 12.76 | 20.04 | 18.84 | 17.08 | 15.50 |
| 2048 | reverse | 11.96 | 12.40 | 17.40 | 18.00 | 11.40 | 11.80 |
| 4096 | forward | 19.19 | 18.18 | 31.69 | 30.57 | 19.90 | 15.65 |
| 4096 | reverse | 19.62 | 19.82 | 34.06 | 33.29 | 16.06 | 14.24 |

### Inherited and merged fields

The [synthetic test](results/inheritance.json) checks a base class,
a subclass and a merged interface with a small consumer. The
[lookup](../src/Typurs/Check/TypeModel.purs) builds an immutable PureScript
`Set` for repeated name checks in wide declarations. The [method](README.md#inherited-and-merged-fields)
includes three negative controls. Each cell gives the median time in
milliseconds for a complete check with minimal libraries and no emit.

| Fields per declaration | Prior A | Prior B | typurs A | typurs B | TS7 A | TS7 B |
| --- | ---: | ---: | ---: | ---: | ---: | ---: |
| 8 | 8.00 | 7.71 | 9.09 | 7.26 | 11.93 | 8.61 |
| 64 | 7.09 | 7.16 | 8.06 | 7.55 | 8.64 | 8.10 |
| 256 | 10.50 | 11.62 | 9.40 | 9.92 | 8.32 | 9.59 |
| 1024 | 51.76 | 52.06 | 27.93 | 26.75 | 13.13 | 13.64 |

The [first build using sets](results/inheritance-set.json) reduced check
time in both series at each width above eight. The table compares the
two latest builds. This synthetic test includes startup
and does not predict the result on a full project.

An [intermediate build](results/inheritance-predicate.json) `53a6ecb2`
was slower than `8600750e` in both series at the largest width.
It returned a predicate over a name index. Profiling showed that the
generated Rust rebuilt the index for each lookup. The current build
shares one set per merge and compares private and computed keys
individually. Both builds used the same purust bootstrap.

### Recursive type comparisons

Each [timing](results/recursive.json) is a median of six fresh processes.
Both typurs builds reported the same errors every time. The
[diagnostic control](README.md#recursive-type-comparisons) records where
those errors agree with TypeScript 7. Only the typurs builds were timed.

Both builds stop comparing the branching tuple when its first
position fails. The upstream file still has diagnostic differences.

| Recursive check | Prior typurs (ms) | Current typurs (ms) | Same diagnostics as TS7 |
| --- | ---: | ---: | --- |
| Branching tuple | 5.27 | 5.63 | Yes |
| Rest and suffix | 4.83 | 5.26 | Yes |
| conditionalTypes2.ts | 8.78 | 12.15 | No |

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

The local `polypurs/README.md` tracks PureScript compilation and runtime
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
node tools/corpus-declarations.mjs --values > tools/.cache/declarations.json
node tools/corpus-declarations.mjs --explicit --values > tools/.cache/explicit-declarations.json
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
