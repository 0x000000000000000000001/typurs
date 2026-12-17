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
	node test/regexp.mjs
	node test/sourcemap.mjs
	node test/parallel.mjs
	node test/declarations.mjs
	node test/modules.mjs
	node test/module-index.mjs
	node test/stars.mjs
	node test/packages.mjs
	node test/node.mjs
	node test/generics.mjs
	node test/generators.mjs
	node test/indexed.mjs
	node test/predicates.mjs
	node test/type-functions.mjs
	node test/namespaces.mjs
	node test/ambient.mjs
	node test/abstract.mjs
	node test/control-flow.mjs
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
	node tools/project.mjs
	node tools/upstream-enums.mjs
	node test/checker.mjs tools/.cache/tsc
	node test/declarations.mjs tools/.cache/tsc
	node test/modules.mjs tools/.cache/tsc
	node test/module-index.mjs tools/.cache/tsc
	node test/stars.mjs tools/.cache/tsc
	node test/packages.mjs tools/.cache/tsc
	node test/node.mjs tools/.cache/tsc
	node test/generics.mjs tools/.cache/tsc
	node test/generators.mjs tools/.cache/tsc
	node test/indexed.mjs tools/.cache/tsc
	node test/predicates.mjs tools/.cache/tsc
	node test/type-functions.mjs tools/.cache/tsc
	node test/namespaces.mjs tools/.cache/tsc
	node test/ambient.mjs tools/.cache/tsc
	node test/abstract.mjs tools/.cache/tsc
	node test/control-flow.mjs tools/.cache/tsc
	node test/regexp.mjs tools/.cache/tsc
	node test/sourcemap.mjs tools/.cache/tsc

bench: compare
	node bench/check.mjs

showcase: demo compare
	node tools/showcase.mjs
