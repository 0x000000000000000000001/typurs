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
| `make typecheck` | Independent `purs` type check of compiler sources with CoreFn output |
| `make test` | Type check, release binary, CLI and checker regressions, project discovery, parallel output, modules, declarations, maps, native scanner tests |
| `make compare` | Build pinned TypeScript 7, compare diagnostics and runtime results, and consume the generated declarations in TypeScript |
| `node tools/corpus.mjs 4923 4 > tools/.cache/corpus.json` | Check eligible single files with four workers after `make compare`. Any difference sets exit status 1. |
| `node tools/corpus.mjs 9999 4 --projects > tools/.cache/projects.json` | Check [multi-file projects](bench/README.md#checking-multi-file-projects) in isolated directories under one strict ESNext configuration. |
| `node --experimental-vm-modules tools/corpus.mjs 4923 4 --emit > tools/.cache/corpus.json` | Also parse and compare emitted JavaScript on every input accepted by both compilers. |
| `node --experimental-vm-modules tools/corpus.mjs 9999 4 --projects --emit > tools/.cache/projects.json` | Compare complete output paths and JavaScript for multi-file projects accepted by both compilers. |
| `node tools/corpus-declarations.mjs > tools/.cache/declarations.json` | [Check declaration files](bench/README.md#checking-declaration-files) with separate TypeScript consumers and compare the reprinted declarations. |
| `node tools/npm-sources.mjs` | Check and emit [three published npm packages](bench/README.md#compiling-published-package-sources) with both compilers and check each set of declarations. |
| `node tools/npm-project.mjs` | Compile [five npm packages together](bench/README.md#checking-a-project-with-five-packages) and check consumers of both sets of declarations. |
| `node tools/credo-web.mjs` | Compile and run two real web modules with both compilers. Requires the adjacent `purescript-credo` checkout and its installed packages. |
| `node tools/credo-project.mjs` | Compare the full adjacent project with its original config. Exit status 1 reports a difference. |
| `node --experimental-vm-modules tools/credo-emit.mjs` | Parse and link the full project's emitted modules and compare imports and exported names. |
| `node tools/credo-types.mjs` | Compare six intentional errors in a consumer of the installed Credo packages. |
| `node tools/credo-project.mjs --bench 5` | Time five clean checks of the neighboring project per compiler. |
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
  [Generic calls](test/differential/asserted-arguments.ts) preserve literal
  assertions in direct arguments, local constants and rest tuples. If
  several arguments supply the same type parameter, an ordinary literal
  can still widen the result to its primitive type.
  [Read and write tests](test/generics.mjs) compare inferred types through
  overloads, tuples and emitted declarations. [Assignment tests](test/differential/literal-writes.ts)
  distinguish copying a literal from assigning an arithmetic result.
  [Structural tests](test/relation-probes.mjs) exercise conditional
  inference, receiver types, overloaded members and recursive aliases.
  [Escaped identifiers](test/unicode-identifiers.mjs) use decoded names
  for lookup and the original UTF-16 offsets for diagnostics. Keyword
  checks depend on where the token occurs. Coverage of contextual
  keywords remains partial. For [misspelled value names](test/unicode-identifiers.mjs)
  the checker looks for nearby local names, then globals from the built-in
  library subset. It skips suggestions for names over 256 UTF-16 units.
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
  [Member and statement tests](test/member-grammar.mjs) cover missing
  separators, invalid index signatures, indexing with `any` and strict
  mode errors in `with` statements. Under `--noCheck` the parser still
  validates the syntax of a property initializer in an interface.
  Error recovery can stop at the first malformed object in a declaration.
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
  Each derived constructor exposes its own instance through `prototype`.
  The checker uses that type when narrowing with `instanceof`.
  [Generic mixins](test/mixins.mjs) retain inherited constructor parameters
  and instance members when a factory returns a class. A consumer can
  extend the result through its emitted declaration. Nested factories
  and anonymous classes with private or protected members remain limited.
  Tagged templates pass a `TemplateStringsArray`
  to the tag and preserve the native JavaScript template site.
  The scanner reports legacy octal literals and forbidden escapes inside
  strings and untagged templates. Recovery from malformed syntax can
  still change which diagnostics appear in the rest of the project.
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
  [Indexed access tests](test/projected-constraints.mjs) check which
  filtered keys still belong to the original object. An optional
  mapping can add `undefined` to the keys and invalidate a lookup.
  Recursive mappings and remapped arrays can still produce extra errors.
  [Reverse inference](test/reverse-mapped.mjs) can recover a tuple
  from mapped arguments and use each position to type a callback.
  Explicitly removing optionality from a named tuple can still leave
  `undefined` in the inferred type.
  [Function components](test/components.mjs) can acquire properties
  through assignments to a named arrow function. Simple higher-order
  calls can preserve a returned callback's generic parameters.
  Variadic callbacks and assignments in other scopes remain limited.
  [Indexed generic references](test/differential/infer-indexed-generic.ts)
  can retain arguments absent from the interface's public members.
  The checker also handles
  literal template types, unique symbols, predicates, assertion functions,
  `const` type parameters and basic variance annotations. Inference for
  recursive and overloaded signatures is incomplete. Large template products
  remain symbolic beyond 4,096 combinations. The checker reports TS2590
  for template substitutions whose union product reaches 100,000.
- [Tuple checks](test/differential/tuple-index-limits.ts) track source
  positions, index bounds and tuple expansion limits. Some [recursive
  projections](test/differential/tuple-mapped-cycles.ts) through mapped
  types report the cycle at each affected container. Indexed object
  properties and nested aliases can still omit related errors.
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
  namespaces. The linker still sees every import when it qualifies exported
  types. Multiple export names and `typeof` queries can share the same
  qualified local declaration. Signatures that need no names rewritten
  can share their original representation. [Accessor tests](test/qualified-imports.mjs)
  check that a setter resolves private names in its declaring module
  even when the consumer declares a type with the same name.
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
  get a fresh object on every loop iteration. The checker still rejects
  some valid merged declarations. The [emitter](src/Typurs/ConstEnumEmit.purs)
  substitutes static reads of local and imported `const enum` members,
  including through named, default and namespace imports. Declaration files
  retain the constants. Some inferred declaration types involving aliases
  still fail. When emitting with `--noCheck`, typurs resolves ordinary
  enum values used by initializers across named imports and re-exports.
  Other runtime reads still access the emitted object.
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
  [Library tests](test/differential/regexp-library.ts)
  cover the RegExp constructor, match indices, URI conversions and
  `PropertyKey`. The [web tests](test/differential/web-buffers.ts)
  cover text encoding and decoding, `Crypto.getRandomValues` and
  `Crypto.randomUUID`. The [negative cases](test/differential/web-buffers-errors.ts)
  distinguish shared buffers from ordinary buffers. The DOM model is
  partial and leaves out `SubtleCrypto`. Node globals, Node built-in modules,
  BigInt typed arrays and regular expression checks are incomplete. Other
  gaps include project references, incremental builds, JSX, decorators,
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
public type signatures. Native Rust FFI handles source storage, filesystem
access, process operations, worker threads and the per-worker
[resolution cache](bench/README.md#checking-type-resolution).
The Go compiler is a test dependency.
