PURUST ?= $(if $(wildcard ../purust/purust/bin/purust),../purust/purust/bin/purust,purust)
SPAGO ?= spago

.PHONY: all build dev typecheck test reference compare bench demo showcase
all: build

.spago/typurs-ready: spago.yaml spago.lock
	$(SPAGO) fetch
	touch $@

build: .spago/typurs-ready
	mkdir -p bin
	$(PURUST) --release --main Main -o bin/typurs.new
	mv bin/typurs.new bin/typurs

dev: .spago/typurs-ready
	mkdir -p bin
	$(PURUST) --dev --main Main -o bin/typurs-dev.new
	mv bin/typurs-dev.new bin/typurs-dev

typecheck: .spago/typurs-ready
	sh tools/typecheck.sh

test: typecheck build
	node test/run.mjs
	node test/checker.mjs
	node test/project.mjs
	node test/enum.mjs
	node test/unicode-identifiers.mjs
	node test/regexp.mjs
	node test/sourcemap.mjs
	node test/parallel.mjs
	node test/declarations.mjs
	node test/function-properties.mjs
	node test/references-preserve.mjs
	node test/comment-directives.mjs
	node test/modules.mjs
	node test/dynamic-imports.mjs
	node test/config-resolution.mjs
	node test/paths.mjs
	node test/import-recovery.mjs
	node test/import-conflicts.mjs
	node test/implicit-any.mjs
	node test/import-cycles.mjs
	node test/import-attributes.mjs
	node test/import-specifiers.mjs
	node test/import-elision.mjs
	node test/import-defer.mjs
	node test/script-projects.mjs
	node test/destructured-globals.mjs
	node test/destructured-defaults.mjs
	node test/module-index.mjs
	node test/stars.mjs
	node test/packages.mjs
	node test/node.mjs
	node test/generics.mjs
	node test/declaration-scopes.mjs
	node test/generators.mjs
	node test/indexed.mjs
	node test/predicates.mjs
	node test/type-functions.mjs
	node test/interface-this.mjs
	node test/components.mjs
	node test/mapped-projections.mjs
	node test/mapped-indexed-declarations.mjs
	node test/projected-constraints.mjs
	node test/mapped-constraints.mjs
	node test/reverse-mapped.mjs
	node test/mapped-declarations.mjs
	node test/resolution.mjs
	node test/import-visibility.mjs
	node test/import-writes.mjs
	node test/export-assignments.mjs
	node test/qualified-imports.mjs
	node test/export-facets.mjs
	node test/namespaces.mjs
	node test/ambient.mjs
	node test/umd.mjs
	node test/augment.mjs
	node test/abstract.mjs
	node test/class-construction.mjs
	node test/implicit-members.mjs
	node test/mixins.mjs
	node test/control-flow.mjs
	node test/guarded-access.mjs
	node test/comma-flow.mjs
	node test/member-grammar.mjs
	node test/union-signatures.mjs
	node test/module-bindings.mjs
	node test/narrowing.mjs
	node test/standard-api.mjs
	node test/binder-context.mjs
	node test/project-bindings.mjs
	node test/class-script-cycles.mjs
	node test/script-expando.mjs
	node test/relation-probes.mjs
	node test/flow-implications.mjs
	node test/type-reduction.mjs
	node test/inference-candidates.mjs
	node test/functions.mjs
	node test/overloads.mjs
	node test/contextual-results.mjs
	node test/iterator-helpers.mjs
	$(PURUST) --spago-test --output output/test --dev --main ScannerTest -o bin/scanner-test.new
	mv bin/scanner-test.new bin/scanner-test
	./bin/scanner-test

demo: build
	./bin/typurs --project examples/invoice
	node -e "import('./output/invoice/main.mjs').then(({ receipt }) => console.log(receipt))"
	./bin/typurs --project examples/events
	node -e "import('./output/events/main.mjs').then(({ timeline }) => console.log(timeline.join('\\n')))"

reference:
	node tools/reference.mjs

compare: build reference
	node tools/differential.mjs
	node --experimental-vm-modules test/corpus-emit.mjs
	node --experimental-vm-modules test/corpus-project-emit.mjs
	node test/corpus-declarations.mjs
	node test/corpus-project-declarations.mjs
	node test/corpus-projects.mjs
	node tools/project.mjs
	node tools/upstream-enums.mjs
	node test/enum.mjs tools/.cache/tsc
	node test/unicode-identifiers.mjs tools/.cache/tsc
	node test/checker.mjs tools/.cache/tsc
	node test/declarations.mjs tools/.cache/tsc
	node test/function-properties.mjs tools/.cache/tsc
	node test/references-preserve.mjs tools/.cache/tsc
	node test/comment-directives.mjs tools/.cache/tsc
	node test/modules.mjs tools/.cache/tsc
	node test/dynamic-imports.mjs tools/.cache/tsc
	node test/config-resolution.mjs tools/.cache/tsc
	node test/paths.mjs tools/.cache/tsc
	node test/import-recovery.mjs tools/.cache/tsc
	node test/import-conflicts.mjs tools/.cache/tsc
	node test/implicit-any.mjs tools/.cache/tsc
	node test/import-cycles.mjs tools/.cache/tsc
	node test/import-attributes.mjs tools/.cache/tsc
	node test/import-specifiers.mjs tools/.cache/tsc
	node test/import-elision.mjs tools/.cache/tsc
	node test/import-defer.mjs tools/.cache/tsc
	node test/script-projects.mjs tools/.cache/tsc
	node test/destructured-globals.mjs tools/.cache/tsc
	node test/destructured-defaults.mjs tools/.cache/tsc
	node test/module-index.mjs tools/.cache/tsc
	node test/stars.mjs tools/.cache/tsc
	node test/packages.mjs tools/.cache/tsc
	node test/node.mjs tools/.cache/tsc
	node test/generics.mjs tools/.cache/tsc
	node test/declaration-scopes.mjs tools/.cache/tsc
	node test/generators.mjs tools/.cache/tsc
	node test/indexed.mjs tools/.cache/tsc
	node test/predicates.mjs tools/.cache/tsc
	node test/type-functions.mjs tools/.cache/tsc
	node test/interface-this.mjs tools/.cache/tsc
	node test/components.mjs tools/.cache/tsc
	node test/mapped-projections.mjs tools/.cache/tsc
	node test/mapped-indexed-declarations.mjs tools/.cache/tsc
	node test/projected-constraints.mjs tools/.cache/tsc
	node test/mapped-constraints.mjs tools/.cache/tsc
	node test/reverse-mapped.mjs tools/.cache/tsc
	node test/mapped-declarations.mjs tools/.cache/tsc
	node test/resolution.mjs tools/.cache/tsc
	node test/import-visibility.mjs tools/.cache/tsc
	node test/import-writes.mjs tools/.cache/tsc
	node test/export-assignments.mjs tools/.cache/tsc
	node test/qualified-imports.mjs tools/.cache/tsc
	node test/export-facets.mjs tools/.cache/tsc
	node test/namespaces.mjs tools/.cache/tsc
	node test/ambient.mjs tools/.cache/tsc
	node test/umd.mjs tools/.cache/tsc
	node test/augment.mjs tools/.cache/tsc
	node test/abstract.mjs tools/.cache/tsc
	node test/class-construction.mjs tools/.cache/tsc
	node test/implicit-members.mjs tools/.cache/tsc
	node test/mixins.mjs tools/.cache/tsc
	node test/control-flow.mjs tools/.cache/tsc
	node test/guarded-access.mjs tools/.cache/tsc
	node test/comma-flow.mjs tools/.cache/tsc
	node test/member-grammar.mjs tools/.cache/tsc
	node test/union-signatures.mjs tools/.cache/tsc
	node test/module-bindings.mjs tools/.cache/tsc
	node test/narrowing.mjs tools/.cache/tsc
	node test/conditional-intersections.mjs tools/.cache/tsc
	node test/standard-api.mjs tools/.cache/tsc
	node test/binder-context.mjs tools/.cache/tsc
	node test/project-bindings.mjs tools/.cache/tsc
	node test/class-script-cycles.mjs tools/.cache/tsc
	node test/script-expando.mjs tools/.cache/tsc
	node test/relation-probes.mjs tools/.cache/tsc
	node test/flow-implications.mjs tools/.cache/tsc
	node test/type-reduction.mjs tools/.cache/tsc
	node test/inference-candidates.mjs tools/.cache/tsc
	node test/functions.mjs tools/.cache/tsc
	node test/overloads.mjs tools/.cache/tsc
	node test/contextual-results.mjs tools/.cache/tsc
	node test/iterator-helpers.mjs tools/.cache/tsc
	node test/regexp.mjs tools/.cache/tsc
	node test/sourcemap.mjs tools/.cache/tsc

bench: compare
	node bench/check.mjs

showcase: demo compare
	node tools/showcase.mjs
