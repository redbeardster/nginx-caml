.PHONY: all build test clean install uninstall

all: build

build:
	dune build

test: build
	dune runtest
	./_build/default/test_parser.exe
	./_build/default/test_plugins.exe
	./_build/default/test_dependencies.exe
	./_build/default/test_more_plugins.exe

install: build
	dune install

uninstall:
	dune uninstall

clean:
	dune clean

examples: build
	./_build/default/main.exe examples/nginx.conf
	./_build/default/main.exe examples/vulnerable.conf

generate-config:
	./_build/default/main.exe --generate-config gixy_config.json

ci-test: build test examples

docker-build:
	docker build -t gixy-ml .

docker-test:
	docker run --rm -v $(PWD)/examples:/examples gixy-ml /examples/nginx.conf

.PHONY: dev
dev:
	dune build --watch
