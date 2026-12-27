PURUST ?= $(if $(wildcard ../purust/purust/bin/purust),../purust/purust/bin/purust,purust)
SPAGO ?= spago

.PHONY: all build build-pgo dev typecheck portable test-portable test reference compare bench demo showcase playground-build playground-serve test-playground
all: build

.spago/typurs-ready: spago.yaml spago.lock
	$(SPAGO) fetch
	touch $@

build: .spago/typurs-ready
	mkdir -p bin
	$(PURUST) --release --no-auto-par --main Main -o bin/typurs.new
	mv bin/typurs.new bin/typurs

build-pgo: .spago/typurs-ready
	PURUST="$(PURUST)" bash tools/build-pgo.sh bin/typurs

dev: .spago/typurs-ready
	mkdir -p bin
	$(PURUST) --dev --no-auto-par --main Main -o bin/typurs-dev.new
	mv bin/typurs-dev.new bin/typurs-dev

typecheck: .spago/typurs-ready
	sh tools/typecheck.sh

portable: .spago/typurs-ready
	sh tools/typecheck.sh --portable

test-portable: portable build
	node test/portable.mjs

test: typecheck build
	node tools/check-conventions.mjs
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
	node test/recursive-generics.mjs
	node test/union-any-receiver.mjs
	node test/export-index.mjs
	node test/comparison-overlap.mjs
	node test/computed-key-expressions.mjs
	node test/contextual-factories.mjs
	node test/object-recovery.mjs
	node test/protected-receivers.mjs
	node test/constraint-heritage.mjs
	node test/member-decorator-context.mjs
	node test/member-decorator-emit.mjs
	node test/intersection-inference.mjs
	node test/contextual-action-signatures.mjs
	node test/mapped-recursive-context.mjs
	node test/declaration-exports.mjs
	node test/literal-imports.mjs
	node test/conditional-structures.mjs
	node test/recursive-template-paths.mjs
	node test/contextual-signature-bounds.mjs
	node test/intersection-fields.mjs
	node test/diagnostic-recovery.mjs
	node test/distributive-constraints.mjs
	node test/contextual-maps.mjs
	node test/type-identity.mjs
	node test/flow-patterns.mjs
	node test/conditional-constraints.mjs
	node test/reverse-context.mjs
	node test/web-context.mjs
	node test/conditional-bounds.mjs
	node test/argument-inference.mjs
	node test/generic-capture.mjs
	node test/variadic-callbacks.mjs
	node test/variadic-tuples.mjs
	node test/conditional-infer-intersections.mjs
	node test/receiver-inference.mjs
	node test/namespace-demand.mjs
	node test/forward-queries.mjs
	node test/mapped-key-filters.mjs
	node test/ambient-bindings.mjs
	node test/structural-signatures.mjs
	node test/inference-evidence.mjs
	node test/instance-fields.mjs
	node test/reflect-library.mjs
	node test/contextual-signatures.mjs
	node test/declaration-readers.mjs
	node test/generic-closers.mjs
	node test/async-context.mjs
	node test/class-assignments.mjs
	node test/mapped-index-relations.mjs
	node test/grammar-context.mjs
	node test/qualified-types.mjs
	node test/template-key-relations.mjs
	node test/standard-collections.mjs
	node test/field-lookup.mjs
	node test/fixed-arguments.mjs
	node test/optional-call-flow.mjs
	node test/class-heritage-recovery.mjs
	node test/conditional-projections.mjs
	node test/call-context.mjs
	node test/declaration-precedence.mjs
	node test/class-initialization-overrides.mjs
	node test/literal-record-declarations.mjs
	node test/declaration-this.mjs
	node test/import-order.mjs
	node test/this-type.mjs
	node test/indexed-constraints.mjs
	node test/intersection-flow.mjs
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
	node test/umd-augment.mjs
	node test/demand-skiplib.mjs
	node test/merged-arguments.mjs
	node test/inference-cycles.mjs
	node test/conditional-cache.mjs
	node test/computed-initialization.mjs
	node test/contextual-recursion.mjs
	node test/decorators.mjs
	node test/inferred-options.mjs
	node test/return-declarations.mjs
	node test/constructor-signatures.mjs
	node test/parser-diagnostics.mjs
	node test/name-resolution.mjs
	node test/constraint-inference.mjs
	node test/bigint.mjs
	node test/enum-merging.mjs
	node test/assertion-comparability.mjs
	node test/new-target.mjs
	node test/auto-accessors.mjs
	node test/type-recovery.mjs
	node test/context-bindings.mjs
	node test/enum-identity.mjs
	node test/functions.mjs
	node test/overloads.mjs
	node test/contextual-results.mjs
	node test/iterator-helpers.mjs
	node test/phase3-compatibility.mjs
	node test/phase4-declarations.mjs
	node test/tier1-compatibility.mjs
	node test/tier2-compatibility.mjs
	node test/tier3-compatibility.mjs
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
	node test/import-bench.mjs "$${TYPURS:-bin/typurs}"
	node test/inheritance-bench.mjs
	node test/import-bench.mjs --exports "$${TYPURS:-bin/typurs}"
	node bench/namespaces.mjs --smoke "$${TYPURS:-bin/typurs}"
	node bench/checker.mjs --smoke "$${TYPURS:-bin/typurs}"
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
	node test/recursive-generics.mjs tools/.cache/tsc
	node test/union-any-receiver.mjs tools/.cache/tsc
	node test/export-index.mjs tools/.cache/tsc
	node test/comparison-overlap.mjs tools/.cache/tsc
	node test/computed-key-expressions.mjs tools/.cache/tsc
	node test/contextual-factories.mjs tools/.cache/tsc
	node test/object-recovery.mjs tools/.cache/tsc
	node test/protected-receivers.mjs tools/.cache/tsc
	node test/constraint-heritage.mjs tools/.cache/tsc
	node test/member-decorator-context.mjs tools/.cache/tsc
	node test/member-decorator-emit.mjs tools/.cache/tsc
	node test/intersection-inference.mjs tools/.cache/tsc
	node test/contextual-action-signatures.mjs tools/.cache/tsc
	node test/mapped-recursive-context.mjs tools/.cache/tsc
	node test/declaration-exports.mjs tools/.cache/tsc
	node test/literal-imports.mjs tools/.cache/tsc
	node test/conditional-structures.mjs tools/.cache/tsc
	node test/recursive-template-paths.mjs tools/.cache/tsc
	node test/contextual-signature-bounds.mjs tools/.cache/tsc
	node test/intersection-fields.mjs tools/.cache/tsc
	node test/diagnostic-recovery.mjs tools/.cache/tsc
	node test/distributive-constraints.mjs tools/.cache/tsc
	node test/recursive-declaration-client.mjs tools/.cache/tsc
	node test/contextual-maps.mjs tools/.cache/tsc
	node test/type-identity.mjs tools/.cache/tsc
	node test/flow-patterns.mjs tools/.cache/tsc
	node test/conditional-constraints.mjs tools/.cache/tsc
	node test/reverse-context.mjs tools/.cache/tsc
	node test/web-context.mjs tools/.cache/tsc
	node test/conditional-bounds.mjs tools/.cache/tsc
	node test/argument-inference.mjs tools/.cache/tsc
	node test/generic-capture.mjs tools/.cache/tsc
	node test/variadic-callbacks.mjs tools/.cache/tsc
	node test/variadic-tuples.mjs tools/.cache/tsc
	node test/conditional-infer-intersections.mjs tools/.cache/tsc
	node test/receiver-inference.mjs tools/.cache/tsc
	node test/namespace-demand.mjs tools/.cache/tsc
	node test/forward-queries.mjs tools/.cache/tsc
	node test/mapped-key-filters.mjs tools/.cache/tsc
	node test/ambient-bindings.mjs tools/.cache/tsc
	node test/structural-signatures.mjs tools/.cache/tsc
	node test/inference-evidence.mjs tools/.cache/tsc
	node test/instance-fields.mjs tools/.cache/tsc
	node test/reflect-library.mjs tools/.cache/tsc
	node test/contextual-signatures.mjs tools/.cache/tsc
	node test/declaration-readers.mjs tools/.cache/tsc
	node test/generic-closers.mjs tools/.cache/tsc
	node test/async-context.mjs tools/.cache/tsc
	node test/class-assignments.mjs tools/.cache/tsc
	node test/mapped-index-relations.mjs tools/.cache/tsc
	node test/grammar-context.mjs tools/.cache/tsc
	node test/qualified-types.mjs tools/.cache/tsc
	node test/template-key-relations.mjs tools/.cache/tsc
	node test/standard-collections.mjs tools/.cache/tsc
	node test/field-lookup.mjs tools/.cache/tsc
	node test/fixed-arguments.mjs tools/.cache/tsc
	node test/optional-call-flow.mjs tools/.cache/tsc
	node test/class-heritage-recovery.mjs tools/.cache/tsc
	node test/conditional-projections.mjs tools/.cache/tsc
	node test/call-context.mjs tools/.cache/tsc
	node test/declaration-precedence.mjs tools/.cache/tsc
	node test/parser-recovery.mjs tools/.cache/tsc
	node test/class-initialization-overrides.mjs tools/.cache/tsc
	node test/literal-record-declarations.mjs tools/.cache/tsc
	node test/declaration-this.mjs tools/.cache/tsc
	node test/import-order.mjs tools/.cache/tsc
	node test/this-type.mjs tools/.cache/tsc
	node test/indexed-constraints.mjs tools/.cache/tsc
	node test/intersection-flow.mjs tools/.cache/tsc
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
	node test/umd-augment.mjs tools/.cache/tsc
	node test/demand-skiplib.mjs tools/.cache/tsc
	node test/merged-arguments.mjs tools/.cache/tsc
	node test/inference-cycles.mjs tools/.cache/tsc
	node test/conditional-cache.mjs tools/.cache/tsc
	node test/computed-initialization.mjs tools/.cache/tsc
	node test/contextual-recursion.mjs tools/.cache/tsc
	node test/decorators.mjs tools/.cache/tsc
	node test/inferred-options.mjs tools/.cache/tsc
	node test/return-declarations.mjs tools/.cache/tsc
	node test/constructor-signatures.mjs tools/.cache/tsc
	node test/parser-diagnostics.mjs tools/.cache/tsc
	node test/name-resolution.mjs tools/.cache/tsc
	node test/constraint-inference.mjs tools/.cache/tsc
	node test/bigint.mjs tools/.cache/tsc
	node test/enum-merging.mjs tools/.cache/tsc
	node test/assertion-comparability.mjs tools/.cache/tsc
	node test/assertion-matrix.mjs
	node test/bigint-radix.mjs
	node test/new-target.mjs tools/.cache/tsc
	node test/auto-accessors.mjs tools/.cache/tsc
	node test/type-recovery.mjs tools/.cache/tsc
	node test/context-bindings.mjs tools/.cache/tsc
	node test/enum-identity.mjs tools/.cache/tsc
	node test/functions.mjs tools/.cache/tsc
	node test/overloads.mjs tools/.cache/tsc
	node test/contextual-results.mjs tools/.cache/tsc
	node test/iterator-helpers.mjs tools/.cache/tsc
	node test/phase3-compatibility.mjs tools/.cache/tsc
	node test/phase4-declarations.mjs tools/.cache/tsc
	node test/tier1-compatibility.mjs tools/.cache/tsc
	node test/tier2-compatibility.mjs tools/.cache/tsc
	node test/tier3-compatibility.mjs tools/.cache/tsc
	node test/splitcheck.mjs
	node test/regexp.mjs tools/.cache/tsc
	node test/sourcemap.mjs tools/.cache/tsc

bench: compare
	node bench/check.mjs

showcase: demo compare
	node tools/showcase.mjs

playground-build: portable
	bun playground/build.mjs

playground-serve:
	node playground/serve.mjs

test-playground: playground-build
	node test/playground.mjs
