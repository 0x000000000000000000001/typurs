# Build and run typurs

typurs is an experimental native TypeScript compiler. Its source language is
PureScript. The release executable can read, check and emit a small TypeScript
project on its own. Only the development tools invoke Microsoft's compiler.

## See the results with Node alone

Run `node tools/showcase.mjs --recorded` with Node 22 or later. It checks
the stored results and displays the two series of measurements alongside
the compatibility counts. See [the method](bench/README.md) to reproduce them.

## Try it locally

Use Git, Make, Node 22 or later, Rust with Cargo, and Spago. Tests also
use the PureScript compiler. The tested versions are Node 24.8.0,
Rust 1.96, Spago 1.0.3 and PureScript 0.15.15.

Run these commands from the typurs root in a fresh workspace.

```sh
node tools/bootstrap.mjs
make demo
```

The [setup script](tools/bootstrap.mjs) fetches
[purust](https://github.com/0x000000000000000000001/purust/tree/52a5b9f851d504f42fb9f1ffb59d8b6d12a3c98d)
and the 15 local libraries in [spago.lock](spago.lock) into `../purust/`.
It checks each Git revision and preserves existing checkouts. It stops
on a different revision or local changes outside `docs/`, `assets/` and
`README.md`. Run `node tools/bootstrap.mjs --check` to verify the checkouts
offline. Spago and Cargo fetch the remaining dependencies.

The bundled JavaScript host runs purust on the first build. It compiles
the PureScript sources to Rust, then Cargo builds a standalone native
executable. Neither Node nor Microsoft's compiler is needed to run
`bin/typurs`. The demo uses Node to run the generated JavaScript.

### Existing purust workspace

You can skip setup when these directories already exist.

```text
htdocs/
  typurs/
  purust/
    purust/bin/purust
    purust-arrays/
    purust-ordered-collections/
    purust-prelude/
    … other library ports listed in spago.yaml
  TypeScript/                  # only for reference tests
```

The [Spago configuration](spago.yaml) uses the library paths above.
`PURUST` overrides the executable path. The default launcher prefers
`bin/purust-native` when present. Use `PURUST_JS=1 make build` to select
the bundled host explicitly.

### Run the same PureScript on Node

With the workspace dependencies in place, run `make portable` to compile
the same [entry point](src/Main.purs) with `purs`. Then use
`./tools/typurs-js.mjs --noEmit --project path/to/tsconfig.json`.
This serial reference host runs without the Rust caches or workers.
[Node](src/Typurs/System.js) supplies file and process operations, a
[Map](src/Typurs/NameIndex.js) stores name offsets, and the [token
store](src/Typurs/Scanner.js) preserves snapshots across lookahead.
Both hosts use the [same scanner](src/Typurs/Scanner.purs) and
[Unicode 15.1 identifier tables](src/Typurs/UnicodeData.purs).

The tables are checked in. To regenerate them, download
[DerivedCoreProperties.txt](https://www.unicode.org/Public/15.1.0/ucd/DerivedCoreProperties.txt)
and run `node tools/gen-identifier-data.mjs DerivedCoreProperties.txt > /tmp/UnicodeData.purs`.
The [generator](tools/gen-identifier-data.mjs) verifies the input hash.
Compare the result with `src/Typurs/UnicodeData.purs`. See the
[Unicode data license](docs/UNICODE-LICENSE.txt).

### Compile a project

Run these commands from the typurs root.

```sh
make build
./bin/typurs --version
./bin/typurs --project examples/invoice --declaration --sourceMap
node -e 'import("./output/invoice/main.mjs").then(({receipt}) => console.log(receipt))'
```

The program prints **42 EUR**. The output directory also contains declarations
and source maps for both modules. `make demo` also builds and runs a
[parcel tracker](examples/events/main.mts). The [event types](examples/events/handlers.mts)
derive handler names and payloads from one schema using `keyof`, a mapped
type and template literal types. Try the following commands to compare the
working tracker with three invalid uses. The last command exits with status 2.

```sh
./bin/typurs -p examples/events
node -e 'import("./output/events/main.mjs").then(({timeline}) => console.log(timeline))'
./bin/typurs --noEmit examples/events/wrong.mts
```

The checker rejects a malformed tracking code, an unexpected delivery
field and a handler absent from the schema. Both compilers check these
cases against both sets of generated declarations in `make compare`.

A separate one-file example produces a type mismatch and exits with status 2.

```sh
./bin/typurs --noEmit examples/error.ts
```

```text
examples/error.ts(6,38): error TS2322: Type 'string' is not assignable to type 'number'.
```

## Validation

| Command | What it exercises |
| --- | --- |
| `make dev` | Fast native build at `bin/typurs-dev` |
| `make build-pgo` | Matched Fat LTO + out-of-sample PGO native release build via [tools/build-pgo.sh](tools/build-pgo.sh) and [tools/train-pgo.mjs](tools/train-pgo.mjs) (requires `llvm-tools-preview`) |
| `make typecheck` | Independent `purs` type check of compiler sources with CoreFn output |
| `make test-portable` | Run scanner tests and compare diagnostics, JavaScript, declarations and source maps between Node and native builds. |
| `node --stack_size=7168 tools/compare-hosts.mjs` | After building both hosts, compare exit status and output streams on local fixtures and the two upstream corpora. Requires the pinned TypeScript checkout. |
| `node --stack_size=7168 tools/compare-hosts.mjs --emit` | Run both hosts with `--noEmitOnError` on the same inputs. Compare paths and bytes for JavaScript, source maps and declarations. Rejected programs must leave no output. |
| `make test` | Type check, release binary, CLI and checker regressions, project discovery, parallel output, modules, declarations, maps, native scanner tests |
| `make compare` | Build pinned TypeScript 7, compare diagnostics and runtime results, and consume the generated declarations in TypeScript |
| `node tools/corpus.mjs 4923 4 > tools/.cache/corpus.json` | Check eligible single files with four workers after `make compare`. Any difference sets exit status 1. |
| `node tools/corpus.mjs 9999 4 --projects > tools/.cache/projects.json` | Check [multi-file projects](bench/README.md#checking-multi-file-projects) in isolated directories under one strict ESNext configuration. |
| `node --experimental-vm-modules tools/corpus.mjs 4923 4 --emit > tools/.cache/corpus.json` | Also parse and compare emitted JavaScript on every input accepted by both compilers. |
| `node --experimental-vm-modules tools/corpus.mjs 9999 4 --projects --emit > tools/.cache/projects.json` | Compare complete output paths and JavaScript for multi-file projects accepted by both compilers. |
| `node tools/corpus-declarations.mjs --values > tools/.cache/declarations.json` | [Check declaration files](bench/README.md#checking-declaration-files) with TypeScript consumers, compare the reprinted declarations and check exported values in both directions. |
| `node tools/corpus-declarations.mjs --explicit --values` | Check the separate set of upstream files that request declaration emit explicitly. |
| `node tools/npm-sources.mjs` | Check and emit [three published npm packages](bench/README.md#compiling-published-package-sources) with both compilers and check each set of declarations. |
| `node tools/showcase.mjs --npm-sources` | Compare live check and emit times for all three packages with minimal libraries. |
| `node tools/npm-project.mjs` | Compile [five npm packages together](bench/README.md#checking-a-project-with-five-packages) and check consumers of both sets of declarations. |
| `node tools/credo-web.mjs` | Compile and run two real web modules with both compilers. Requires the adjacent `purescript-credo` checkout and its installed packages. |
| `node tools/credo-project.mjs` | Compare the full adjacent project with its original config. Exit status 1 reports a difference. |
| `node --experimental-vm-modules tools/credo-emit.mjs` | Parse and link the full project's emitted modules and compare imports and exported names. |
| `node tools/credo-types.mjs` | Compare six intentional errors in a consumer of the installed Credo packages. |
| `node tools/credo-project.mjs --bench 5` | Time five clean checks of the neighboring project per compiler. |
| `node bench/real-projects.mjs check --projects date-fns-core,hono-core,zod-src` | Verify exact diagnostic parity (`--noEmit --incremental false --pretty false`) against TS7 on pinned pure TypeScript projects from [bench/real-projects.json](bench/real-projects.json). |
| `node bench/real-projects.mjs bench --projects date-fns-core,hono-core,zod-src --runs 5` | Benchmark fresh-process wall-clock time and peak RSS against TS7 on pinned pure TypeScript projects. |
| `node bench/imports.mjs --exports /path/to/old/typurs` | Measure [named import lookups](bench/README.md#export-lookups) with two native builds and TypeScript 7. |
| `node bench/inheritance.mjs /path/to/old/typurs` | Check [inherited and merged fields](bench/README.md#inherited-and-merged-fields) at four widths with both native builds and TypeScript 7. |
| `node bench/recursive.mjs /path/to/old/typurs` | Compare [recursive type checks](bench/README.md#recursive-type-comparisons) between native builds with identical diagnostics. |
| `make showcase` | Run both demos, reference tests and live comparisons on TypeScript's enum modules and five synthetic workloads |
| `make bench` | Run the reference checks, then time the default generated input |

Tests use Node 22 or newer. Comparison requires Go 1.27 and Microsoft's
TypeScript source at revision `4ba2fafe7b605c38d963d3697128e34b9e9c7618`.
Set `TS_SOURCE` to point at that checkout. See the [method](bench/README.md)
and [measurements](bench/RESULTS.md).

## Scope

- The CLI accepts `.ts`, `.mts` and declaration modules. It reads
  JSONC configurations with `files`, `include` and `exclude`.
  [Shared configurations](test/config-resolution.mjs) can extend a list
  of files and packages. Relative imports can span multiple `rootDirs`.
  Project mode recognizes a subset of compiler options,
  including `noUncheckedIndexedAccess` for array and dictionary reads.
  [Path mappings](docs/paths.md) support exact keys, wildcard patterns,
  ordered fallbacks and inherited paths. Emitted imports retain the
  original specifier, so the runtime or bundler must resolve it too.
  [Unresolved imports](test/import-recovery.mjs) leave other type checks
  active. A file with an invalid import may still produce no output even
  when `noEmitOnError` is disabled. Duplicate names from two unresolved
  imports can miss TS2300.
  [Module binding tests](test/module-bindings.mjs) cover quoted export
  names, re-exports, `import()` type queries and the priority of syntax
  errors across files. The tests also load emitted declarations from
  a separate consumer.
  [Project tests](test/project-bindings.mjs) check names shared by scripts,
  `export =` and cycles through namespace members. A parameter or a local
  binding can hide an imported namespace. Recovery after a conflicting
  import and type alias can still miss a type error in a third file.
  The CLI and project files accept `types`, `typeRoots` and
  `moduleDetection`. Forcing module detection keeps non-exported
  declarations private even when the file contains no import or export.
  [Scripts](test/script-projects.mjs) share global values and interfaces.
  Ambient function overloads contributed by several scripts are visible
  inside their declaring files and to consumers.
  When a [function and namespace](test/script-expando.mjs) share a name,
  the checker combines exported members with properties assigned to the
  function. It also detects [inheritance cycles](test/class-script-cycles.mjs)
  across scripts for top-level classes with directly named bases.
  Modules reuse the merged global bindings until a script or augmentation
  changes them. A script being checked again excludes its own previous
  bindings.
  When scripts reopen a namespace, the checker follows exported members
  through the different blocks. It revisits contributing scripts when a
  later block changes an inferred value. Unannotated cycles can still miss
  TS7022 and TS7023.
  The checker reports conflicting block-scoped names, incompatible
  `var` declarations and some invalid namespace merges across files.
  The loader can read independent type declarations before their consumers.
  Merge diagnostics still use the project's root order.
  [Named default exports](test/export-facets.mjs) can conflict with
  declarations that share the same type or value name. A function and
  an interface can coexist. A default class and an interface both
  declare a type, so the checker reports TS2652 at both sites.
  [Module augmentations](test/augment.mjs) can extend interfaces and classes
  through re-exports. An exported class can use members added to its
  `prototype` inside the defining module. Declaration emit preserves a
  direct import that installs the augmentation. An explicit export list
  can leave an interface private even when the list is illegal.
  A quoted module nested inside an ambient module can extend an existing
  package using types imported by its parent. The binder revisits imports
  when the package appears after the extension. Multiple augmenting modules,
  relative names and indirect imports remain incomplete.
  [UMD declarations](test/umd.mjs) can expose a module to scripts via
  `export as namespace`. The checker also handles `allowUmdGlobalAccess`
  in the project configuration and on the command line. Merging UMD names
  with global declarations and accesses via `globalThis` remain partial.
  [Import cycle checks](test/import-cycles.mjs) follow type aliases,
  renamed imports and re-exports. They allow recursion through an object
  member. Cycles through generic arguments, indexed access or several
  competing star exports can still go undiagnosed.
  Declaration files still need an explicit module marker.
  Leading [triple-slash directives](src/Typurs/Directives.purs) can reference files
  by path or request packages by name. Library directives remain unsupported.
- [Comment directives](test/comment-directives.mjs) can suppress semantic
  errors on the following line. The checker reports TS2578 for an unused
  `@ts-expect-error` after checking conflicts between scripts. Leading
  `@ts-nocheck` and `@ts-check` comments control file-level checking.
  Syntax errors and unsupported features can still stop compilation.
- The [resolver](src/Typurs/ModuleResolution.purs) looks up relative ESM
  imports, package declarations in `node_modules`, `types`, `typings`,
  `main`, some conditional and wildcard `exports`, and scoped `@types`.
  Node16 and NodeNext modes use package scope, import and require conditions,
  package self-references and selected `imports` mappings. Namespace imports,
  named re-exports, star exports, inline import types and some declaration
  forms of `export =` and `import = require()` are supported.
  [Export assignment tests](test/export-assignments.mjs) cover duplicate
  assignments and the types a namespace exposes through a forwarding
  module. Conflicting value exports can still affect which members are visible.
  [Static import attributes](test/import-attributes.mjs) can select a
  wildcard ambient module. The emitter keeps attributes on surviving
  imports and re-exports. Complex attribute expressions can produce
  TS90001. Support for options on dynamic imports is separate and partial.
  [Dynamic imports](test/dynamic-imports.mjs) resolve literal specifiers
  with the import condition, even in CommonJS files. An inferred promise
  can retain the module type in a declaration file. A variable specifier
  yields `Promise<any>`. The checker also handles `import.meta.url`,
  `import.meta.resolve` and extensions to the global `ImportMeta` interface.
  [Deferred imports](test/import-defer.mjs) retain `import defer * as`
  and `import.defer()` in ESNext output. Declaration files use ordinary
  namespace imports. Node16 and NodeNext checks report TS18060.
  The compiler does not yet support `--module preserve`.
  [Default assignments](test/export-facets.mjs) can export a global value.
  Named export lists require a local binding.
  [Import specifier tests](test/import-specifiers.mjs) check invalid
  import modifiers and access to a type-only export through a namespace.
  [Namespace writes](test/import-writes.mjs) distinguish a direct
  `import * as ns` from a local copy. Updating `ns.count` is an error
  even when the module exports `let count`. A copy can update that
  property. The tests also cover CommonJS objects in NodeNext mode.
  [Named imports](test/import-visibility.mjs) distinguish private symbols
  from renamed exports. An [import conflict](test/import-conflicts.mjs)
  depends on which type, value or namespace the local declaration uses.
  [Namespace aliases](test/qualified-imports.mjs)
  such as `import B = A.Tools` can carry both types and values. Suggestions
  and secondary diagnostics can differ after several re-exports.
  [Generic re-exports](test/generics.mjs) preserve the defining module,
  dependent defaults and argument order through a renamed import.
  [Generic aliases](test/inferred-options.mjs) can preserve literal options
  passed to a function. Nested objects and `const` type parameters can
  still lose precision through an alias.
  [Contextual receivers](test/this-type.mjs) let `ThisType<T>` supply the
  type of `this` in object methods, including methods behind a generic alias.
  A [function assigned to a property](test/ambient-bindings.mjs) can
  also inherit the receiver's type when its signature leaves `this` open.
  Diagnostics can differ for an unknown receiver or an arrow that captures
  the module's `this`.
  [Constructor tests](test/constructor-signatures.mjs) check that a parameter
  with a default value can be omitted by callers while its initialized
  value determines the field type. [Return tests](test/return-declarations.mjs)
  distinguish a bare return from an explicit `return undefined` in
  inferred declarations.
  When a type and a value share a name, the [export table](src/Typurs/ExportNames.purs)
  records which declarations the module makes public. [Consumer tests](test/export-facets.mjs)
  check named and default imports from the source and from both compilers'
  declaration files. The [declaration probe](bench/README.md#declarations-from-multi-file-projects)
  also compares assignments between both modules' value exports with
  `--values`. Inferred references to the global environment retain
  `typeof globalThis` across imports.
  Some duplicate export diagnostics are still missing.
  Custom conditions, `typesVersions` and CommonJS support remain incomplete.
  CommonJS JavaScript emission reports an explicit diagnostic.
  Each worker [caches](src/Typurs/Lookup.purs) filesystem queries within
  one build. The cache distinguishes the lexical directory, import path
  and resolution mode. Rechecking can reuse syntax and source edits while
  rebinding imports against the completed global environment.
  [Parallel builds](test/parallel.mjs) can prepare global declarations
  from independent scripts in each worker. The compiler retries the
  project serially if it discovers additional globals, a cycle that needs
  another pass or a diagnostic. Set `TYPURS_TRACE_JOBS=1` to see which
  path a parallel build took. Use `TYPURS_JOBS=1` to force a serial run.
- The parser handles typed declarations, objects, arrays, functions,
  templates, branches, labelled loops, switches, try/catch/finally, classes,
  interfaces and enums. The checker supports structural types, unions, some
  intersections, generic inference, constraints, dependent defaults, narrowing,
  index and call signatures, overload selection, `keyof`, `typeof` queries,
  indexed access types and a subset of utility types. The parser and checker
  also cover async functions, promises, optional chains, destructuring,
  spreads, labelled and variadic tuples, const assertions, abstract classes,
  index signatures, accessors and ECMAScript private names.
  [Grammar tests](test/grammar-context.mjs) check error recovery for
  missing arguments, misplaced modifiers and optional chains in assignment
  patterns. They also cover legal uses of contextual keywords as names.
  [Type assertions](test/assertion-comparability.mjs) can compare types
  in either direction, including unions inside object properties.
  A [matrix](test/assertion-matrix.mjs) checks each ordered pair against
  TypeScript in `make compare`. Some constrained unions of literals
  still reject valid assertions.
  [Type identity tests](test/type-identity.mjs) check that combining
  arrays or tuples preserves the distinction between `A & (B | C)`
  and `(A & B) | C`, in either branch order.
  [Generic calls](test/differential/asserted-arguments.ts) preserve literal
  assertions in direct arguments, local constants and rest tuples. If
  several arguments supply the same type parameter, an ordinary literal
  can still widen the result to its primitive type.
  [Callback tests](test/context-bindings.mjs) cover inference from a
  parameter list into a rest tuple, call arity and destructured parameters.
  Defaults in array patterns can still lose their contextual type.
  [Read and write tests](test/generics.mjs) compare inferred types through
  overloads, tuples and emitted declarations. [Assignment tests](test/differential/literal-writes.ts)
  distinguish copying a literal from assigning an arithmetic result.
  [BigInt tests](test/bigint.mjs) cover narrowing, mixed arithmetic,
  binary views and inferred declarations. [Radix tests](test/bigint-radix.mjs)
  check that different spellings of a large integer have the same literal
  type and that adjacent values remain distinct. Interpolating a bigint
  into a string can still produce an overly specific declaration.
  [Structural tests](test/relation-probes.mjs) exercise conditional
  inference, receiver types, overloaded members and recursive aliases.
  [Escaped identifiers](test/unicode-identifiers.mjs) use decoded names
  for lookup and the original UTF-16 offsets for diagnostics. Keyword
  checks depend on where the token occurs. Coverage of contextual
  keywords remains partial. For [misspelled value names](test/unicode-identifiers.mjs)
  the checker looks for nearby local names, then globals from the built-in
  library subset. It skips suggestions for names over 256 UTF-16 units.
  [Name resolution tests](test/name-resolution.mjs) compare suggestions
  for misspelled type names, instance members and indexed reads. A static
  member accessed on an instance can prompt a correction to the class name.
  [Computed
  keys](test/differential/object-expression-keys.ts) in object literals
  include calls and arithmetic expressions. A [generic function](test/differential/literalInferenceObjectMembers.ts)
  can infer a literal key from an object member when the corresponding
  type parameter has a primitive constraint. Union parameters can still
  widen a literal too early. [Getters and setters](test/differential/accessor-read-write.ts)
  can have different read and write types. Inference for circular
  references through deferred functions remains incomplete.
  [Polymorphic `this`](test/interface-this.mjs) preserves the receiver
  when chaining inherited methods. A generic call can infer a type
  from an explicit receiver and direct arguments. Nested occurrences
  and overloads can still lead to different inferences.
  [Destructured parameters](test/destructured-defaults.mjs) can infer
  tuple elements from default values. Short arrays and arrays nested in
  object patterns can still lose element types.
  [Unannotated fields](test/implicit-members.mjs) can acquire a type from
  constructor assignments, including branches and early returns. The
  analysis can miss writes through aliases, switches and exception handlers.
  Reopening a namespace can also repeat an implicit `any` diagnostic.
  [Implicit `any` diagnostics](test/implicit-any.mjs) cover ambient
  variables, imports and captured bindings. A write before a closure
  can still mask an error in a global script.
  The checker distinguishes method parameters from parameters of
  function-valued properties when checking assignments and overrides.
  When two objects have several fields with the same generic types,
  the [structural checker](src/Typurs/Check/Structural.purs) can reuse
  successful comparisons within that pair of objects. It still checks
  each field's name, visibility and optionality. An argument change or
  a different signature mode triggers a separate comparison.
  When a constraint requires a single named property of an object
  intersection, the checker selects matching members before binding
  `this` to the full receiver. If every property is optional, it keeps
  the whole shape to check for a common property. Conflicting literal
  values on a required discriminant can reduce an intersection to
  `never`. Two optional properties can both be absent.
  For [wide intersections](bench/README.md#discriminants-in-intersections),
  the checker indexes the named properties of one side. Each lookup
  keeps every overload. [Tests](test/intersection-fields.mjs) cover
  both declaration orders, getters and unrelated private names.
  [Intersection tests](test/intersection-flow.mjs) check that reading a
  property shared by multiple branches keeps the possibility of
  `undefined` when one declaration is optional and another requires
  `undefined`. A shared tag can still leave several branches in scope.
  [Receiver tests](test/differential/intersection-receiver.ts) cover
  inherited methods, optional properties and the fallback for computed
  keys and intersections with primitive types.
  [Conditional checks on generic bases](test/differential/conditional-base-members.ts)
  can skip instantiating unrelated methods. The checker retains potential
  discriminants from other bases and reuses the same fields when the
  requested property fails its constraint.
  A [distributive conditional](test/differential/conditional-discriminants.ts)
  can discard impossible intersections with conflicting literal tags.
  [Differential tests](test/conditional-intersections.mjs) compare required
  and optional tags with TS7. Conflicts hidden behind two unresolved
  projections can still escape detection.
  When declarations reopen an interface, [the binder](src/Typurs/Check/Bindings.purs)
  can recognize identical generic constructor references before it
  expands their inherited members. It compares different references
  structurally so that equivalent aliases can still agree.
  [Generators](src/Typurs/Check/Generators.purs) support synchronous and
  asynchronous iteration, `yield*`, and common yield, return and input
  types. Generator overloads and contextual inference remain partial.
  [Iterator helpers](test/iterator-helpers.mjs) include `Iterator.from`,
  `map`, `flatMap`, `filter`, `reduce` and `toArray`. These calls require
  a JavaScript runtime with iterator helpers. Error locations can differ
  for array elements checked against a union of iterable types.
  Function and method parameters can have default initializers.
- [Function expressions](test/functions.mjs) can refer to their own names,
  use `arguments` and capture later constants. [Overload checking](test/overloads.mjs)
  separates public call signatures from the implementation. For an
  intersection of call signatures, an assignment can match a later
  overload. Calls still use declaration order. An explicit `this`
  parameter contributes to inference and assignment checks without
  taking a runtime argument. Duplicate overload detection handles
  simple signatures and transparent aliases. Equivalent object types
  written in different ways can still appear as separate signatures.
  [Callable unions](src/Typurs/Check/UnionSignatures.purs) look for
  shared overloads and combine return types. If only one member has
  overloads, the other signatures can constrain each of its parameter
  lists. [Signature tests](test/union-signatures.mjs) cover inherited
  calls, constructors, rest parameters, `void` and abstract classes. Some
  combinations of generic and overloaded signatures remain unsupported.
  [Structural comparisons](test/structural-signatures.mjs) use common
  properties to infer generic return types, including cases where type
  parameters change order. Deep comparisons have a limit of 100 levels.
  Some expanding generic types reach a separate limit earlier.
  [Contextual return types](test/contextual-results.mjs) can guide
  inference inside an async callback, including when it returns
  another function. An arrow that always throws can infer `never` while
  a function declaration with the same body can infer `void`.
  [Callback inference](test/differential/callback-ordered-inference.ts)
  uses a producer's return type to check a consumer's parameter, including
  when the consumer appears first in the call. Some recursive
  functions and higher-order generic calls still infer overly broad types.
  [Contextual inference](test/differential/contextual-call-inference.ts)
  uses the expected result to fill type arguments left open by the inputs.
  [Inference tests](test/inference-evidence.mjs) cover literal returns,
  nested tuple keys and callbacks that share a type parameter. A bad
  property in a union argument can still produce TS2322 on the property
  where TypeScript reports TS2345 on the argument.
  [Argument tests](test/argument-inference.mjs) distinguish spreads
  inside a single array literal from separate arguments to a variadic
  call. A default value on a generic parameter can still lack a
  secondary diagnostic.
  [Spread tests](test/flow-patterns.mjs) cover forwarding a generic
  tuple, copying a readonly array and returning object literals with
  different sets of properties.
  For a [variadic tuple](test/variadic-tuples.mjs) such as
  `[string, ...T, () => void]`, the checker uses the last argument to
  type the callback and infers `T` from the intervening arguments.
  A spread of unknown length cannot guarantee a required final argument.
  A [nested generic call](test/contextual-factories.mjs) can infer a
  result from a nullable context or an earlier argument. A later
  argument can arrive too late to guide inference through `keyof T`.
  [Callback factories](test/contextual-maps.mjs) can infer inputs from
  an expected call signature. A type parameter declared by the returned
  function can shadow one declared by the factory.
  [`NoInfer<T>`](test/differential/no-infer.ts) checks an argument against
  the chosen type without letting that argument determine it. A local
  [type alias](test/differential/no-infer-shadow.ts) can shadow the intrinsic.
  [Properties assigned to functions](test/function-properties.mjs) can
  survive imports and declaration emission. The checker tracks direct
  writes to named properties in the declaring scope. Reads before the
  first write and writes in nested or conditional code remain incomplete.
  Literal alternatives from different return paths survive in declarations.
  [Closure analysis](test/differential/flow-write-scopes.ts) tracks the
  last write to each lexical binding and distinguishes immediate calls
  from deferred callbacks. [Assignment checks](test/differential/guard-definite-assignment.ts)
  recognize guards that exclude the initial undefined value.
  [Control flow tests](test/control-flow.mjs) cover discriminants read
  through constant keys. A guard can reveal a field on a generic value
  that a spread or rest binding still cannot access.
  [Narrowing tests](test/narrowing.mjs) compare guards using `in`,
  `instanceof` and constructor identity. They also cover destructured
  discriminants and writes that can invalidate an earlier check.
  Negative branches over generic classes and nested optional chains
  can still give different results from TypeScript.
  [Guarded reads](test/guarded-access.mjs) track the property path and
  the declaration that a key refers to. A later write can invalidate
  that information. Arbitrary computed keys remain partially supported.
  [Comma expressions](test/comma-flow.mjs) apply assignments in order,
  including when a loop initializes several variables in its header.
  [Conditional assignments](test/diagnostic-recovery.mjs) use the
  guard on each branch before merging the results. Nested short circuits
  can still produce a spurious use-before-assignment error.
  For [simple loops](test/web-context.mjs), the checker can narrow a
  union using its initial value and assignments in the body. It checks
  that the inferred type also holds at the start of the next iteration.
  Nested assignments and explicit iteration steps still limit this analysis.
  [Member and statement tests](test/member-grammar.mjs) cover missing
  separators, invalid index signatures, indexing with `any` and strict
  mode errors in `with` statements. Under `--noCheck` the parser still
  validates the syntax of a property initializer in an interface.
  The [object parser](test/object-recovery.mjs) recovers after stray
  commas and unbracketed template keys. Other malformed keys can still
  stop the parser at the first error.
  [Destructured bindings](test/destructured-globals.mjs) retain the
  relationship between a discriminant and its payload across scripts.
  This covers direct `const` bindings and unmodified parameters, including
  tuple elements and renamed properties. Defaults and rest elements are
  checked independently. [Destructuring assignments](test/differential/assignment-pattern-defaults.ts)
  also check the types of fallback values.
  [Optional property writes](test/differential/optional-property-write.ts)
  can establish that a field is present on the next direct read of a
  `const` object. The checker can lose this information after another
  statement or inside a callback.
- [Class construction](test/class-construction.mjs) covers parameter
  properties, overloads, class expressions and static initialization blocks.
  The ESNext emitter preserves [auto-accessors](test/auto-accessors.mjs).
  Running that output requires a JavaScript engine with `accessor` support.
  The same tests check distinct read and write types on symbol keys.
  [Inheritance and constraint tests](test/constraint-heritage.mjs) cover
  protected members across aliases, diamond inheritance, missing fields
  in generic arguments and constructor assignment patterns.
  The checker tracks [computed field initialization](test/computed-initialization.mjs)
  through symbol aliases and distinguishes shadowed keys.
  [Computed key tests](test/computed-key-expressions.mjs) check that
  method and destructuring keys run once in source order. Some class
  fields with dynamic names still miss index signature errors.
  For [protected members](test/protected-receivers.mjs), typurs checks
  both the enclosing class and the type of the receiver. A protected
  override can restrict which subclasses may access the member.
  For [class](test/decorators.mjs) and [member decorators](test/member-decorator-context.mjs),
  typurs checks the target, context and replacement type. For example,
  a field decorator receives `undefined` and can return an initializer.
  The context distinguishes static members, instance members and private
  identifiers. Decorators can take type arguments immediately before
  a generator method. [JavaScript emission](test/member-decorator-emit.mjs)
  requires an explicit `--target esnext` and a runtime that supports the
  preserved syntax. Declaration files omit decorators. Parameter decorators
  and the legacy `experimentalDecorators` mode remain unsupported.
  Each derived constructor exposes its own instance through `prototype`.
  The checker uses that type when narrowing with `instanceof`.
  [`new.target`](test/new-target.mjs) refers to the enclosing function
  or class constructor. Nested arrows capture that binding. Runtime
  tests exercise both direct calls and construction with a subclass.
  [Generic mixins](test/mixins.mjs) retain inherited constructor parameters
  and instance members when a factory returns a class. A consumer can
  extend the result through its emitted declaration. Nested factories
  and anonymous classes with private or protected members remain limited.
  Tagged templates pass a `TemplateStringsArray`
  to the tag and preserve the native JavaScript template site.
  The scanner reports legacy octal literals and forbidden escapes inside
  strings and untagged templates. [Syntax tests](test/parser-diagnostics.mjs)
  cover merge markers, missing operands, invalid characters and bare
  `super` expressions. The emitter converts U+0085 between tokens to a
  space while preserving the character inside literals and comments.
  [Syntax recovery](test/type-recovery.mjs)
  handles invalid member access after a literal type. A later syntax
  error can still be suppressed after the parser recovers.
- [Iteration](src/Typurs/Check/Iteration.purs) includes existing variables
  and destructuring in loop headers. The checker tracks [element types](src/Typurs/Check/Evolving.purs)
  of local arrays initialized with `[]` across writes and branches.
  [Array unions](test/differential/array-union-callbacks.ts) can supply
  callback parameter types for methods such as `map`, `filter` and `find`.
  A readonly branch restricts writes through the callback's array
  parameter. Explicit type arguments on these methods and calls on other
  unions can still give different results. Logical assignment and bit
  shifts keep JavaScript short-circuit and precedence rules.
- [Conditional types](src/Typurs/Check/Conditional.purs) support union
  distribution and `infer` in common array, tuple, template and function
  patterns. [Mapped types](src/Typurs/Check/Mapped.purs) cover key remapping
  with `as` and the optional and readonly modifiers. [Nested applications](test/differential/mapped-recursive-application.ts)
  resolve the source in its original scope. [Conditional key filters](test/differential/mapped-key-guards.ts)
  reuse each selected member in indexed tests and nested projections.
  [Generic call tests](test/mapped-constraints.mjs) cover recursive
  constraints, tuple arguments and the `Parameters` and
  `ConstructorParameters` utilities.
  [Conditional type tests](test/conditional-bounds.mjs) check recursive
  tuple patterns, calls through a narrowed key and functions chosen
  by a discriminant.
  [Recursive paths](test/recursive-template-paths.mjs) split a string at
  a literal separator supplied by a type parameter. A [client](test/recursive-declaration-client.mjs)
  checks valid and invalid paths against declarations from both compilers.
  [Generic signature tests](test/contextual-signature-bounds.mjs) distinguish
  call and construct signatures in conditional branches.
  [Object tests](test/conditional-structures.mjs) cover excess properties
  when the target intersects a conditional type.
  When a conditional type [infers a property from an intersection](test/conditional-infer-intersections.mjs),
  the checker combines overlapping declarations before capturing the type.
  [Constraint tests](test/conditional-constraints.mjs) check how a
  distributive conditional narrows a type parameter when other
  parameters depend on it. The [union tests](test/distributive-constraints.mjs)
  include conditionals whose branches match different members of the
  target union and cases where only one member fits.
  [Reverse mapped types](test/reverse-context.mjs)
  let a tuple element supply the input type for a callback in the same
  argument, even through a chain of aliases.
  [Recursive tuple tests](test/mapped-recursive-context.mjs) check that
  nested callbacks retain their inferred return types. When an argument
  refines a generic object, [intersection inference](test/intersection-inference.mjs)
  uses the combined property types.
  [Indexed access tests](test/projected-constraints.mjs) check which
  filtered keys still belong to the original object. An optional
  mapping can add `undefined` to the keys and invalidate a lookup.
  [Generic indexing](test/indexed-constraints.mjs) follows the constraints
  of an object and its key. Inference through intersected key sets can
  recover tuples from simple nested array literals. More complex mappings
  can still produce extra property errors.
  [Assignment tests](test/constraint-inference.mjs) map constrained
  tuples, arrays and dictionaries with different `readonly` and optional
  modifiers. Conditional mappings of dictionary keys can still cause
  false rejections.
  Recursive mappings and remapped arrays can still produce extra errors.
  [Reverse inference](test/reverse-mapped.mjs) can recover a tuple
  from mapped arguments and use each position to type a callback.
  Explicitly removing optionality from a named tuple can still leave
  `undefined` in the inferred type.
  [Function components](test/components.mjs) can acquire properties
  through assignments to a named arrow function. Simple higher-order
  calls can preserve a returned callback's generic parameters.
  The [contextual signature tests](test/contextual-action-signatures.mjs)
  cover generic callbacks whose input depends on the expected result.
  A [variadic callback](test/variadic-callbacks.mjs) can pass its type
  parameters and constraints through a function factory into a declaration
  file. [Captured variables](test/generic-capture.mjs) keep their outer
  types when a callback reuses the same type parameter name. Some local
  aliases can still lose their type when a function returns a closure.
  [Receiver tests](test/receiver-inference.mjs) check that reversing two
  calls preserves the type of `this` for each one. The pinned TypeScript
  build can reuse the first receiver when it infers a generic property
  through nested functions. Explicit signatures agree in both orders.
  [Indexed generic references](test/differential/infer-indexed-generic.ts)
  can retain arguments absent from the interface's public members.
  [Template literal tests](test/template-key-relations.mjs) cover key
  remapping, constrained captures, adjacent Unicode characters and
  indexing with a narrower string pattern. Inference between two
  symbolic patterns can still lose the type of a placeholder.
  The checker also handles unique symbols, predicates, assertion functions,
  `const` type parameters and basic variance annotations. Inference for
  recursive and overloaded signatures is incomplete. Large template products
  remain symbolic beyond 4,096 combinations. The checker reports TS2590
  for template substitutions whose union product reaches 100,000.
- [Tuple checks](test/differential/tuple-index-limits.ts) track source
  positions, index bounds and tuple expansion limits. Some [recursive
  projections](test/differential/tuple-mapped-cycles.ts) through mapped
  types report the cycle at each affected container. Indexed object
  properties and nested aliases can still omit related errors.
  [Equality and ordering tests](test/comparison-overlap.mjs) cover
  objects with generic methods and intersections of constrained types.
  Intersections involving `void` can still produce different diagnostics.
  [Large union comparisons](src/Typurs/Check/Complexity.purs) cover a
  finite set of literal intersections. Their complexity estimates do
  not model TypeScript's entire relation cache.
- [Ambient modules](src/Typurs/Ambient.purs) support quoted names and
  wildcard imports. A shorthand declaration such as `declare module "*.raw";`
  makes matching imports untyped. An augmentation of one matching path
  leaves other matches unchanged. [Private namespace imports](test/ambient.mjs) can
  supply types and `typeof` queries to exported aliases. Each ambient
  namespace block decides which declarations it exports. A list in one
  block leaves the implicit exports of a sibling block visible.
  [Augmentations](test/augment.mjs) can extend a namespace attached to
  a function or class exposed through `export =`, including through a
  forwarding import. Illegal re-exports can cause extra diagnostics.
  [Namespaces](src/Typurs/Namespaces.purs) can reopen
  across files. [Executable namespaces](src/Typurs/NamespaceEmit.purs)
  use immediately invoked functions and preserve exported variable updates
  across reopened blocks. A reopened namespace also reuses its exported
  enum objects. A function in one script can read a public variable from a
  namespace block in another script, in either root order.
  [Tests](test/namespaces.mjs) cover bindings shared with
  ambient classes, functions, private enums and getters. The checker
  merges global interface declarations with
  selected built-in interfaces. Under `skipLibCheck` it parses declaration
  files and binds their exported signatures, literal values and classes
  without validating every type. In [independent declaration scopes](test/declaration-scopes.mjs),
  the binder keeps imports that can collide with declarations and child
  namespaces. For simple signatures in a standalone module, the linker
  can limit [namespace imports](test/namespace-demand.mjs) to the type
  members named in annotations. It keeps the full namespace for
  re-exports, `typeof` queries and imports with at least as many
  references as exported types. Multiple export names and queries
  can share the same qualified local declaration. Signatures that need no names rewritten
  can share their original representation. [Accessor tests](test/qualified-imports.mjs)
  check that a setter resolves private names in its declaring module
  even when the consumer declares a type with the same name.
  [Re-export tests](test/qualified-types.mjs) check that conditional
  types preserve the identity of the selected declaration in diagnostics.
  The [binder](test/binder-context.mjs) can collect independent annotated
  declarations directly. It still checks for conflicts with module imports
  and preserves both the instance and constructor types of classes.
  In a declaration with inheritance or
  overloads, the binder keeps every type definition and selects values needed by base classes,
  name collisions and `typeof` queries. An initializer that reads
  another value still gets the full scope.
  [Merged interfaces](test/differential/merged-bounds.ts) share generic
  constraints across fragments. [Tuple checks](test/differential/variadic-bounds.ts)
  track array constraints through conditional types and inferred rest elements.
  A syntax error in a declaration file still
  fails the build. Cross-file merging and declaration cycle resolution
  remain incomplete.
- The [enum evaluator](src/Typurs/Parser/EnumConstant.purs) folds earlier
  members, arithmetic, shifts, bit masks, strings and templates.
  [Merged declarations](test/differential/enum-merge.ts) can use constants
  from earlier blocks of the same enum. Folded string concatenations have a
  limit of 1,048,576 UTF-16 code units. [Block-scoped enums](test/enum.mjs)
  get a fresh object on every loop iteration. [Enum identity tests](test/enum-identity.mjs)
  cover shadowed bindings, namespace members and ambient enums whose
  numeric values are unknown. [Computed members](test/enum-merging.mjs)
  can read parameters or call functions when the enum is initialized.
  Numeric members get reverse mappings. Merged enums with computed
  initializers still have gaps, especially in declaration files.
  The [emitter](src/Typurs/ConstEnumEmit.purs)
  substitutes static reads of local and imported `const enum` members,
  including through named, default and namespace imports. Declaration files
  retain the constants. Some inferred declaration types involving aliases
  still fail. When emitting with `--noCheck`, typurs resolves ordinary
  enum values used by initializers across named imports and re-exports.
  Other runtime reads still access the emitted object. A nonconstant
  initializer in a `const enum` normally triggers TS2474. Skipping that
  check can leave a reference to the erased enum in JavaScript.
- The emitter retains modern JavaScript syntax, erases type spans, prunes
  type-only imports and emits enum initializers. [Import tests](test/import-elision.mjs)
  check that a type import can share its name with a local value. Without
  checking or declarations, import removal relies on syntax alone.
  [Grouping tests](test/differential/emit/assertion-groups.ts)
  cover method receivers, optional chains, object literals in arrow bodies
  and line breaks after `return`. [Runtime tests](test/run.mjs) also cover
  nested assertions and destructuring assignments. The emitter can retain
  redundant parentheses after a colon, including in an object property.
  In `.mts` and `.cts` files, use `as` for
  type assertions and a trailing comma or constraint for a generic arrow
  with one type parameter. The [module tests](test/modules.mjs) check
  marker emission with dynamic imports and `import.meta`.
  Scripts preserve the hashbang and receive a strict mode directive.
  Erasing a declaration can also remove its attached comments from
  JavaScript. Some documentation comments are lost in declaration files.
  The emitter writes declaration files and external source maps. Generated
  enum scaffolding maps to the beginning of the declaration.
  [Declaration tests](test/declarations.mjs) check computed properties,
  inferred index signatures and a key imported through a default export.
  [Export tests](test/declaration-exports.mjs) check statement order and
  the empty export that keeps private helpers out of the public API.
  A mutable copy of `const n = 1` can take a new value, while a copy of
  `const n = 1 as const` retains the literal type. The [checker](src/Typurs/Check/LiteralOrigin.purs)
  tracks this distinction across modules. [Import tests](test/literal-imports.mjs)
  run both readers against source files and both sets of declarations.
  They cover grouped declarations, renamed exports and namespace imports.
  The [name resolver](src/Typurs/DeclarationNames.purs) looks for an
  import alias or a public path to the type, including through re-exports.
  The emitter can copy a [private mapped type](test/mapped-declarations.mjs)
  from a direct dependency under a fresh local name. For an [indexed
  argument](test/mapped-indexed-declarations.mjs) such as `T[number]`,
  it can introduce an inferred parameter to apply the mapping separately
  to each member of a union. Some private constraints still depend on
  types the emitter cannot name. [Preserved references](test/references-preserve.mjs)
  follow declaration output paths when `outDir` moves the emitted files.
  Multiple dynamic keys in an `as const` object can still lose an earlier
  value type in the emitted signature.
- [Module cycles](src/Typurs/Cycles.purs) can carry imported types,
  functions and inferred values. Side-effect imports can close a cycle
  directly. When a file needs an export still being checked, the compiler
  revisits the affected files after the first traversal. It allows up to
  eight additional passes for source cycles. Unstable results produce
  TS90002. Detection of circular inference is partial, especially through
  callbacks, property accesses and re-exports.
- The built-in library models selected Promise, Date, Object, collection,
  iterator, typed array and web APIs. [Standard library tests](test/standard-api.mjs)
  cover `Promise.withResolvers`, `Object.freeze`, type predicates in
  `Array.every` and formatted parts from `Intl.DateTimeFormat` and
  `Intl.NumberFormat`. The [Intl model](src/Typurs/Check/Intl.purs)
  covers a subset of options and return types.
  [Collection tests](test/standard-collections.mjs) exercise `Map` and
  `Set` constructors, weak keys and `matchAll` iterators. The checker
  infers map keys and values separately. Error locations can still
  differ for incompatible entries in arrays marked `as const`.
  [Library tests](test/differential/regexp-library.ts)
  cover the RegExp constructor, match indices, URI conversions and
  `PropertyKey`. The [web tests](test/differential/web-buffers.ts)
  cover text encoding and decoding, `Crypto.getRandomValues` and
  `Crypto.randomUUID`. The [negative cases](test/differential/web-buffers-errors.ts)
  distinguish shared buffers from ordinary buffers. [DOM tests](test/web-context.mjs)
  cover selected element queries and event callbacks. The DOM model
  is partial and leaves out `SubtleCrypto`. Node globals, Node built-in modules,
  BigInt typed arrays and regular expression checks are incomplete. Other
  gaps include project references, incremental builds, JSX,
  CommonJS emission and older JavaScript targets.
  Some valid programs are rejected and some invalid programs pass.
  Keep checking production code with TypeScript.

## Source guide

The [scanner](src/Typurs/Scanner.purs) tracks UTF-16 offsets. The
[parser](src/Typurs/Parser.purs) produces a [typed syntax tree](src/Typurs/Syntax.purs)
and source edits. [Compiler](src/Typurs/Compiler.purs) resolves module
dependencies, supplies imported bindings to the [checker](src/Typurs/Checker.purs)
and collects outputs before writing files. [Emit](src/Typurs/Emit.purs)
and [Declarations](src/Typurs/Declarations.purs) handle JavaScript and
public type signatures. [Modules](src/Typurs/Modules.purs) resolves local
names in exported types using an immutable [index](src/Typurs/NameIndex.purs).
Native Rust FFI handles index storage, source storage, filesystem
access, process operations, worker threads and the per-worker
[resolution cache](bench/README.md#checking-type-resolution).
The Go compiler is a test dependency.
