.PHONY: build test

build:
	bun "$$(command -v spago)" build

test: build
	bun -e '(await import("./output/Test.Main/index.js")).main()'
	bun test ./codegen/index.test.mjs
