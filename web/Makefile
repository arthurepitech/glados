##
## Web demo: compiles glados to WebAssembly with GHC's wasm backend (in Docker,
## image of wasm/Dockerfile), generates the API reference with Haddock (in the CI
## image), then builds and tests the site.
##

WASM_IMAGE	=	glados-wasm

all: build

wasm:
	docker build -q -t $(WASM_IMAGE) wasm > /dev/null
	docker run --rm --user "$$(id -u):$$(id -g)" -e HOME=/tmp \
		-v "$(CURDIR)/..":/work -w /work $(WASM_IMAGE) sh web/wasm/build.sh

api:
	cd .. && sh ci/docker.sh 'make docs'
	rm -rf public/api && cp -R ../build/api public/api

node_modules: package.json
	npm install
	touch node_modules

build: wasm api node_modules
	npm run build

test: wasm api node_modules
	npm run typecheck
	npm test
	npx playwright install --with-deps chromium webkit
	npm run build
	npm run test:e2e

.PHONY: all wasm api build test
