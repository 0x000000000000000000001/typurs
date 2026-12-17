# Project path mappings

Use `compilerOptions.paths` in a project configuration to resolve module aliases.

```json
{
  "compilerOptions": {
    "module": "esnext",
    "paths": {
      "api": ["./src/api.ts"],
      "model/*": ["./generated/*", "./src/model/*"]
    }
  }
}
```

An exact key wins. Otherwise Typurs chooses the matching pattern with the longest prefix before `*`. Ties follow configuration order. It tries the selected substitutions in order, then resumes ordinary package lookup. Relative imports bypass the table.

A relative substitution starts at the configuration that declared the table. A leading `${configDir}` starts at the final project's directory. An overriding table replaces every inherited mapping. Use `{}`, `null` or `--paths null` to clear the table. TypeScript 7 removed `baseUrl` and reports TS5102. Start local targets with `./` or `../`.

The project's resolution mode still applies. Under Node ESM, use an explicit extension such as `./src/*.js` for TypeScript sources. Emitted JavaScript and declarations preserve the original module specifier. Configure the runtime or bundler and any declaration consumers to resolve it.

## Shared configs

`extends` accepts a file, a package name, a package subpath or a list of bases. Later entries override earlier options. The child has final precedence. Local paths are resolved relative to the declaring file.

For a shared config such as `@team/config`, Typurs checks package exports using the `types`, `node`, `require` and `default` conditions in package order. Versioned `types@` conditions target the pinned TypeScript 7.1.0-dev compiler. Without an exports map, the package can specify a `tsconfig` field or provide `tsconfig.json`. A package can inherit from its own dependencies.

## Virtual directories

Use `rootDirs` to resolve relative imports across source and generated directories.

```json
{
  "extends": "@team/config",
  "compilerOptions": {
    "rootDirs": ["./src", "./generated"]
  }
}
```

With this configuration, an import of `./model.js` from `src/views/main.ts` can find `generated/views/model.ts`. The original location wins. If roots overlap, the longest matching directory determines the suffix. Typurs tries that suffix under the other roots in configuration order. The option preserves emitted import paths and the project's input file list.

## Scope

- Shared configs use the same supported compiler options as local configs. Legacy `typesVersions` mappings, project references and some uncommon version range forms remain unsupported.
- The resolver uses the existing TypeScript source and declaration formats. This feature adds no TSX, JSON or CommonJS JavaScript emission support.
- Configuration diagnostics cover option shape, empty arrays, wildcard counts, relative targets and the removal of `baseUrl`. Diagnostic ordering with malformed source files can differ. Typurs continues checking files with invalid imports, but can still skip their output even when `noEmitOnError` is false.
- Run `node test/paths.mjs` and `node test/config-resolution.mjs` against the native CLI. Supply a local TypeScript 7 executable as the first argument to compare diagnostic positions, codes and selected outputs.
