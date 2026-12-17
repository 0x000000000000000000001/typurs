# Build and run typurs

typurs is an experimental native TypeScript compiler. Its source language is
PureScript. The release executable can read, check and emit a small TypeScript
project on its own. Only the development tools invoke Microsoft's compiler.

## Try it locally

This checkout uses the local purust workspace. It expects these directories
next to one another.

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

The development machine uses purust 1.0.0, Rust 1.96, Spago 1.0.3 and
PureScript 0.15.15. The library paths are listed in [spago.yaml](spago.yaml).
The tested purust workspace contains local changes. Reproduction from a
clean checkout of purust is still unverified. Set `PURUST` to override the
executable path. Spago still needs the library directories.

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
| `node tools/corpus.mjs 4923 4 > tools/.cache/corpus.json` | Check all eligible upstream probes with four test workers after `make compare`. Any difference sets exit status 1. |
| `node tools/credo-web.mjs` | Compile and run two real web modules with both compilers. Requires the adjacent `purescript-credo` checkout and its installed packages. |
| `node tools/credo-project.mjs` | Compare the full adjacent project with its original config. Exit status 1 reports a difference. |
| `node --experimental-vm-modules tools/credo-emit.mjs` | Parse and link the full project's emitted modules and compare imports and exported names. |
| `node tools/credo-types.mjs` | Compare six intentional errors in a consumer of the installed Credo packages. |
| `node tools/credo-project.mjs --bench 5` | Time five clean checks of the neighboring project per compiler. |
| `make showcase` | Run the invoice, reference tests and live comparisons on TypeScript's enum modules and three synthetic workloads |
| `make bench` | Run the reference checks, then time the default generated input |

Tests use Node 22 or newer. Comparison requires Go 1.27 and Microsoft's
TypeScript source at revision `4ba2fafe7b605c38d963d3697128e34b9e9c7618`.
Set `TS_SOURCE` to point at that checkout. See the [method](bench/README.md)
and [measurements](bench/RESULTS.md).

## Scope

- The CLI accepts `.ts`, `.mts` and declaration modules. It reads
  JSONC configurations with `files`, `include`, `exclude` and relative
  `extends` chains. Project mode recognizes a subset of compiler options,
  including `noUncheckedIndexedAccess` for array and dictionary reads.
  The CLI and project files accept `types` and `typeRoots`. Leading
  [triple-slash directives](src/Typurs/Directives.purs) can reference files
  by path or request packages by name. Library directives remain unsupported.
- The [resolver](src/Typurs/ModuleResolution.purs) looks up relative ESM
  imports, package declarations in `node_modules`, `types`, `typings`,
  `main`, some conditional and wildcard `exports`, and scoped `@types`.
  Node16 and NodeNext modes use package scope, import and require conditions,
  package self-references and selected `imports` mappings. Namespace imports,
  named re-exports, star exports, inline import types and some declaration
  forms of `export =` and `import = require()` are supported.
  Custom conditions, `typesVersions` and CommonJS support remain incomplete.
  CommonJS JavaScript emission reports an explicit diagnostic.
  Each worker [caches](src/Typurs/Lookup.purs) filesystem queries within
  one build. The cache distinguishes the lexical directory, import path
  and resolution mode. Rechecking can reuse syntax and source edits while
  rebinding imports against the completed global environment.
- The parser handles typed declarations, objects, arrays, functions,
  templates, branches, labelled loops, switches, try/catch/finally, classes,
  interfaces and enums. The checker supports structural types, unions, some
  intersections, generic inference, constraints, dependent defaults, narrowing,
  index and call signatures, overload selection, `keyof`, `typeof` queries,
  indexed access types and a subset of utility types. The parser and checker
  also cover async functions, promises, optional chains, destructuring,
  spreads, labelled and variadic tuples, const assertions, abstract classes,
  index signatures, accessors and ECMAScript private names. Computed keys
  in object literals accept literals, identifiers and qualified names.
  The checker distinguishes method parameters from parameters of
  function-valued properties when checking assignments and overrides.
  When two objects have several fields with the same generic types,
  the [structural checker](src/Typurs/Check/Structural.purs) can reuse
  successful comparisons within that pair of objects. It still checks
  each field's name, visibility and optionality. An argument change or
  a different signature mode triggers a separate comparison.
  [Generators](src/Typurs/Check/Generators.purs) support synchronous and
  asynchronous iteration, `yield*`, and common yield, return and input
  types. Generator overloads and contextual inference remain partial.
  Function and method parameters can have default initializers.
- [Conditional types](src/Typurs/Check/Conditional.purs) support union
  distribution and `infer` in common array, tuple, template and function
  patterns. [Mapped types](src/Typurs/Check/Mapped.purs) cover key remapping
  with `as` and the optional and readonly modifiers. The checker also handles
  literal template types, unique symbols, predicates, assertion functions,
  `const` type parameters and basic variance annotations. Inference for
  recursive and overloaded signatures is incomplete. Large template products
  remain symbolic beyond 4,096 combinations.
- [Ambient modules](src/Typurs/Ambient.purs) support quoted names and
  wildcard imports. [Namespaces](src/Typurs/Namespaces.purs) can reopen
  across files. [Executable namespaces](src/Typurs/NamespaceEmit.purs)
  use immediately invoked functions and preserve exported variable updates
  across reopened blocks. Tests cover merges with classes, functions and
  enums. The checker merges global interface declarations with
  selected built-in interfaces. Under `skipLibCheck` it parses declaration
  files and binds their exported signatures, literal values and classes
  without validating every type. A syntax error in a declaration file still
  fails the build. Cross-file merging and declaration cycle resolution
  remain incomplete.
- The [enum evaluator](src/Typurs/Parser/EnumConstant.purs) folds earlier
  members of the same enum, arithmetic, shifts, bit masks, strings and
  templates. Folded string concatenations have a limit of 1,048,576 UTF-16
  code units. Dynamic initializers, external references and executable
  `const enum` declarations remain unsupported.
- The emitter retains modern JavaScript syntax, erases type spans, prunes
  type-only imports and emits enum initializers. It can write declaration
  files and external source maps. Generated enum scaffolding maps to the
  beginning of the declaration.
- [Module cycles](src/Typurs/Cycles.purs) can carry imported types,
  functions and inferred values. Side-effect imports can close a cycle
  directly. When a file needs an export still being checked, the compiler
  revisits the affected files after the first traversal. It allows up to
  eight additional passes for source cycles. Unstable results produce
  TS90002. Detection of circular inference is partial, especially through
  callbacks, property accesses and re-exports.
- The built-in library models selected Promise, Date, Object, collection,
  iterator, typed array and web APIs. Node globals, Node built-in modules,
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
access, process operations and worker threads. The Go compiler is a test
dependency.
