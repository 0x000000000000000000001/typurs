# Variadic tuples and generic callbacks

Build `054299c0` checks arguments on both sides of a spread and preserves
generic callback parameters in declarations. It also checks type arguments
on decorators before generator methods. The changes are in PureScript.

[Full benchmark suite for `6954a9af`](RESULTS.md) · [Run the comparisons](README.md)

## Repeated measurements

With minimal libraries, typurs finished ahead of TypeScript 7 in both
series on `@stablelib/int` and 500 synthetic modules. TypeScript 7 finished
ahead on the other two packages and on the full Credo project.

Times are medians in milliseconds. Bold marks the lower median
where the compilers used the same minimal libraries. The npm packages
use minimal libraries and emit JavaScript and declarations. The synthetic
modules emit JavaScript. Credo checks its project with installed dependencies.
Each series uses ten fresh processes per compiler, or five for Credo.

| Workload | typurs A | TS7 A | typurs B | TS7 B |
| --- | ---: | ---: | ---: | ---: |
| @stablelib/int | **5.49** | 6.60 | **5.32** | 6.54 |
| 500 modules · minimal | **78.15** | 90.34 | **78.63** | 93.21 |
| compare-versions | 10.15 | **8.47** | 10.08 | **8.59** |
| @stablelib/binary | 13.58 | **8.56** | 13.64 | **8.76** |
| 500 modules · default | 69.33 | 99.51 | 68.49 | 102.93 |
| Credo · default | 1342.30 | 84.09 | 1346.02 | 86.96 |

See the samples and controls for npm [A](results/variadics/npm-sources.json)
and [B](results/variadics/npm-sources-repeat.json), synthetic modules
[A](results/variadics/emit-500.json) and [B](results/variadics/emit-500-repeat.json),
and Credo [A](results/variadics/credo-check.json) and [B](results/variadics/credo-check-repeat.json).
The compilers use different built-in libraries in the default configuration.
See the [Credo coverage limits](RESULTS.md#full-credo-project).

A [separate comparison](results/variadics/credo-pair.json) alternates
the two typurs executables on Credo. Both report peak resident memory
through mimalloc. Each series starts with a different build.
The new build was slightly slower in both series.

| Build | A (ms) | B (ms) | A peak (MiB) | B peak (MiB) |
| --- | ---: | ---: | ---: | ---: |
| `6954a9af` | 1336.73 | 1335.94 | 324.4 | 324.1 |
| `054299c0` | 1341.42 | 1339.65 | 324.2 | 324.4 |

## Compatibility

The compilers agree on which inputs to accept. On rejected inputs we
compare exit status, TS codes and UTF-16 positions. The [comparison](results/variadics/progress.json) lists six newly matching
files. Typurs now reports nine errors it previously missed and drops 51 extras.
No previously matching file regressed.

| Strict ESNext | Tested | Accepted | Matching rejections | Total matches | Different diagnostics |
| --- | ---: | ---: | ---: | ---: | ---: |
| Files | 4,923 | 1,851 | 2,692 | 4,543 (92.3%) | 380 |
| Projects | 742 | 267 | 475 | 742 (100.0%) | 0 |

The [standalone](results/variadics/corpus.json) and [project](results/projects-current.json)
JavaScript comparisons are unchanged. Reprinting with TypeScript reconciles
the text for every shared success. Node could not parse four reference
files and three project outputs. These checks do not execute upstream code.

### Declarations

TypeScript could import both declaration files on every shared emission
in the two samples below. Empty pairs contain only the module marker.
The last column counts differences that survive reprinting.

| Declaration sample | Tested | Both rejected | Only typurs rejected | Imported pairs | Empty pairs | Different |
| --- | ---: | ---: | ---: | ---: | ---: | ---: |
| Standalone exports | 578 | 352 | 0 | 226 | 103 | 16 |
| Explicit request | 355 | 144 | 37 | 174 | 136 | 12 |

The [explicit sample](results/variadics/explicit-declarations.json) gains
an empty pair for `genericRestParameters2.ts`. The [standalone sample](results/variadics/declarations.json)
now emits a previously rejected generic callback. Its inferred API differs
from the pinned TypeScript build. The [project results](RESULTS.md#declarations-from-multi-file-projects)
are unchanged.

### Why the receiver matters

In [this test](../test/receiver-inference.mjs) a base class and a subclass
share a generic function created by a factory. When the property type is
inferred, the pinned TypeScript compiler can use the first receiver for
both calls. With an explicit signature both compilers agree.

| Inferred result | Base first | Child first |
| --- | --- | --- |
| typurs, in the order `base.f`, `child.f` | `Base`, `Child` | `Base`, `Child` |
| TypeScript 7, in the same order | `Base`, `Base` | `Child`, `Child` |

Typurs keeps each receiver distinct. In the upstream mapped type example
this makes `outer.log(100)` assignable to `typeof b` in a client of the
typurs declarations. Both readers report TS2322 against the TypeScript
declarations. The automatic assignment check is inconclusive on this case
because the control fails on the reference alone.

## Reproduce

The [run record](results/variadics/reruns.json) identifies the native
executable, the source files and the TypeScript 7.1.0-dev reference.
The native build used [purust `52a5b9f`](../BUILDING.md#try-it-locally),
which predates v1.0.0. Rust provides storage, I/O, workers and memoization.
The same PureScript code on Node produced identical diagnostics, JavaScript,
source maps and declarations on the [two-host check](RESULTS.md#the-same-compiler-on-two-hosts).
The rerun covers 6,002 inputs and 2,181 successful builds with emission.

```sh
node tools/showcase.mjs --recorded
node test/receiver-inference.mjs tools/.cache/tsc --inspect
node --stack_size=7168 tools/compare-hosts.mjs --emit
node tools/npm-sources.mjs --bench 10
node bench/check.mjs 20 10 500 --emit
node tools/credo-project.mjs --bench 5
node tools/credo-pair.mjs bin/typurs-6954a9af
```

The first command works offline without a build. Use the
[setup instructions](../BUILDING.md) and run each timed comparison twice.
The last command collects both series in one invocation and requires the
previous native binary.
