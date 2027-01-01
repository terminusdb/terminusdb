DIST ?= community
# Default was 9.2.9
SWIPL_VERSION ?= 11.0.4

# Embedded web UI versions (tdb-admin / tdb-data) are pinned in UI_VERSIONS,
# the single source of truth also read by CI — see docs/release-steps.md.
# Override on the command line: make docker TDB_ADMIN_VERSION=vX.Y.Z
include UI_VERSIONS

RONN_FILE=docs/terminusdb.1.ronn
ROFF_FILE=docs/terminusdb.1
TARGET=terminusdb

################################################################################

# Build the binary.
.PHONY: default
default:
	@$(MAKE) -f distribution/Makefile.prolog

# Build the development binary (macOS-friendly, no library stripping).
# JWT is enabled by default in dev builds so integration tests work out of the box.
.PHONY: dev
dev: clean-rust generate-dev-jwks
	rm src/rust/target/release/libterminusdb_dylib.dylib || true
	rm src/rust/librust.* || true
	@TERMINUSDB_JWT_ENABLED=true $(MAKE) -f distribution/Makefile.prolog $@

# Generate the dev RSA key pair used by JWT integration tests.
# Writes dashboard/assets/test-jwks.json and /tmp/test-jwt-keypair.json.
.PHONY: generate-dev-jwks
generate-dev-jwks:
	node tests/generate-dev-jwks.js

.PHONY: start
start:
	tests/terminusdb-test-server.sh start

.PHONY: stop
stop:
	tests/terminusdb-test-server.sh stop

.PHONY: restart
restart:
	tests/terminusdb-test-server.sh restart

# Build the release binary and restart the standalone test server (port 6363).
.PHONY: build-restart
build-restart:
	@$(MAKE) -f distribution/Makefile.prolog
	tests/terminusdb-test-server.sh restart

# Build the release binary and restart both TerminusDB (port 7373) and
# vectorlink (port 7372) for paired indexing/search development.
# Requires the vectorlink repo as a sibling of the terminusdb repo.
.PHONY: build-restart-search
build-restart-search:
	@$(MAKE) -f distribution/Makefile.prolog
	../vectorlink/tests/vectorlink-server.sh restart

# Start the test server (port 6363) with the embedded vectorlink engine,
# embedding through a local Ollama. Pulls multilingual-e5-base (768-dim,
# Q8_0/int8 weights) into Ollama and fetches its XLM-RoBERTa tokenizer on
# first run, then rebuilds the dev binary and restarts the server.
.PHONY: test-server-vectorlink
test-server-vectorlink: dev
	@curl -sf --max-time 5 http://localhost:11434/api/tags > /dev/null || { \
		echo "ERROR: Ollama not reachable on localhost:11434"; \
		echo "Start it with: ollama serve"; \
		exit 1; \
	}
	ollama pull hf.co/vectorlink/multilingual-e5-base-GGUF:q8_0
	ollama cp hf.co/vectorlink/multilingual-e5-base-GGUF:q8_0 multilingual-e5-base
	@if [ ! -f tests/.terminusdb-test-e5-tokenizer.json ]; then \
		echo "Fetching multilingual-e5-base XLM-RoBERTa tokenizer..."; \
		curl -fsSL "https://huggingface.co/intfloat/multilingual-e5-base/resolve/main/tokenizer.json" \
			-o tests/.terminusdb-test-e5-tokenizer.json; \
	fi
	@curl -sf http://localhost:11434/api/embed \
		-d '{"model":"multilingual-e5-base","input":"warmup"}' \
		| python3 -c "import json,sys; d=len(json.load(sys.stdin)['embeddings'][0]); assert d==768, 'expected 768-dim embeddings, got {}'.format(d); print('Ollama multilingual-e5-base ready (768-dim)')" || { \
		echo "ERROR: multilingual-e5-base did not return 768-dim embeddings"; exit 1; }
	TERMINUSDB_INDEXER_BACKEND=vectorlink \
	VECTORLINK_EMBED_PROVIDER=openai_compatible \
	VECTORLINK_EMBED_URL=http://localhost:11434 \
	VECTORLINK_MODEL=multilingual-e5-base \
	VECTORLINK_DIM=768 \
	VECTORLINK_TOKENIZER_PATH=$(CURDIR)/tests/.terminusdb-test-e5-tokenizer.json \
	tests/terminusdb-test-server.sh restart

.PHONY: server-clean
# Set REUSE_SERVER=1 to skip (re)starting the server — e.g. when running the
# tests against an already-running instrumented session.
server-clean:
	@if [ "$$REUSE_SERVER" = "1" ]; then \
		echo "Reusing existing server (REUSE_SERVER=1)"; \
	else \
		tests/terminusdb-test-server.sh start --clean; \
	fi

# Build the Docker image for development and testing. To use the TerminusDB
# container, see: https://github.com/terminusdb/terminusdb-bootstrap
# To make with swipl 10, use: make docker SWIPL_VERSION=10.0.0
.PHONY: docker
docker: export DOCKER_BUILDKIT=1
docker: SKIP_TESTS ?= false
docker:
	docker build . \
	  --file Dockerfile \
	  --tag terminusdb/terminusdb-server:local \
	  --build-arg SWIPL_VERSION="$(SWIPL_VERSION)" \
	  --build-arg SKIP_TESTS="$(SKIP_TESTS)" \
	  --build-arg DIST="$(DIST)" \
	  --build-arg TDB_ADMIN_VERSION="$(TDB_ADMIN_VERSION)" \
	  --build-arg TDB_DATA_VERSION="$(TDB_DATA_VERSION)" \
	  --build-arg TERMINUSDB_GIT_HASH="$$(git rev-parse --verify HEAD)"

# Build the Docker image for development using local swipl-rs sources.
.PHONY: docker-debug
docker-debug: export DOCKER_BUILDKIT=1
docker-debug: SKIP_TESTS ?= true
docker-debug:
	docker build . \
	  --file docker/debug/Dockerfile \
	  --tag terminusdb/terminusdb-server:debug \
	  --build-context swipl-rs=../swipl-rs \
	  --build-arg SWIPL_VERSION="$(SWIPL_VERSION)" \
	  --build-arg DIST="$(DIST)" \
	  --build-arg SKIP_TESTS="$(SKIP_TESTS)" \
	  --build-arg TDB_ADMIN_VERSION="$(TDB_ADMIN_VERSION)" \
	  --build-arg TDB_DATA_VERSION="$(TDB_DATA_VERSION)" \
	  --build-arg TERMINUSDB_GIT_HASH="$$(git rev-parse --verify HEAD)"

# Install minimal pack dependencies.
.PHONY: install-deps
install-deps: install-tus

# Install the tus pack.
.PHONY: install-tus
install-tus:
	@$(MAKE) -f distribution/Makefile.deps $@

# Download the lint tool.
.PHONY: download-lint
download-lint:
	@$(MAKE) -f distribution/Makefile.prolog $@

# Download and run the lint tool.
.PHONY: lint
lint:
	@$(MAKE) -f distribution/Makefile.prolog $@

.PHONY: clippy
clippy:
ifeq "$(shell uname)" "Darwin"
	cargo clippy --message-format=json --no-default-features --manifest-path=src/rust/Cargo.toml
else
	cargo clippy --message-format=json --all-features --manifest-path=src/rust/Cargo.toml
endif

# Format gate for the Rust workspace: committed code must match
# src/rust/rustfmt.toml under the stable toolchain.
.PHONY: lint-fmt
lint-fmt:
	cargo fmt --all --check --manifest-path=src/rust/Cargo.toml

.PHONY: lint-mocha
lint-mocha:
	sh -c "cd tests; npx npm run check"

.PHONY: lint-mocha-fix
lint-mocha-fix:
	sh -c "cd tests; npx npm run lint"

# The 1.34.7 version is chosen as the others have a React/styled components
# dependency that is not resolved by npx, making it an issue using npx
.PHONY: lint-openapi
lint-openapi:
	sh -c "npx @redocly/cli@1.34.7 lint docs/openapi.yaml --skip-rule no-server-example.com"

# Build the dylib.
.PHONY: rust
rust:
	@$(MAKE) -f distribution/Makefile.rust

# Build Rust plugin crates and copy shared objects to plugins/.
.PHONY: plugins-rust
plugins-rust:
	@$(MAKE) -f distribution/Makefile.rust $@

# Download and extract the tdb-admin dist package from GitHub releases.
# The tarball contains only the built dist/ folder (no source code).
# Requires TDB_ADMIN_VERSION to match a published release tag (with leading 'v').
.PHONY: admin-dist
admin-dist:
	@echo "Downloading tdb-admin dist $(TDB_ADMIN_VERSION)..."
	rm -rf app/admin/dist
	mkdir -p app/admin/dist
	$(eval TDB_ADMIN_VER := $(TDB_ADMIN_VERSION:v%=%))
	curl -fsSL "https://github.com/terminusdb-org/tdb-admin/releases/download/$(TDB_ADMIN_VERSION)/tdb-admin-$(TDB_ADMIN_VER).tar.gz" \
		| tar xzf - -C app/admin/dist
	@echo "tdb-admin dist extracted to app/admin/dist/"

# Download and extract the tdb-data dist package from GitHub releases.
# The tarball contains only the built dist/ folder (no source code).
# Requires TDB_DATA_VERSION to match a published release tag (with leading 'v').
.PHONY: data-dist
data-dist:
	@echo "Downloading tdb-data dist $(TDB_DATA_VERSION)..."
	rm -rf app/data/dist
	mkdir -p app/data/dist
	$(eval TDB_DATA_VER := $(TDB_DATA_VERSION:v%=%))
	curl -fsSL "https://github.com/terminusdb-org/tdb-data/releases/download/$(TDB_DATA_VERSION)/tdb-data-$(TDB_DATA_VER).tar.gz" \
		| tar xzf - -C app/data/dist
	@echo "tdb-data dist extracted to app/data/dist/"

# Build the static Scalar API dashboard (converts openapi.yaml to JSON).
.PHONY: dashboard
dashboard:
	cd dashboard && npm install && npm run build

# Run unit tests in swipl; all, or just one suite.
# make test OR make test SUITE='[json,terminus_store,tables]'
.PHONY: test
test:
	@$(MAKE) -f distribution/Makefile.prolog $@

.PHONY: test-shard
test-shard:
	@$(MAKE) -f distribution/Makefile.prolog $@ SHARD=$(SHARD) SHARDS=$(SHARDS)

.PHONY: check-shards
check-shards:
	@$(MAKE) -f distribution/Makefile.prolog $@ SHARDS=$(SHARDS)

# Run the integration tests in node. The suite slicing lives in the npm
# scripts (tests/package.json) — CI invokes them directly, so the Makefile
# delegates rather than re-implementing the split.
# Usage: make test-int                    # run all tests
#        make test-int SUITE=data-version # run test/data-version.js
#        make test-int SUITE="cli-*"      # run all cli tests
#        make test-cli                    # run only the cli suite
.PHONY: test-int
test-int: server-clean
ifdef SUITE
	sh -c "cd tests ; npx mocha 'test/$(SUITE).js'"
else ifdef MOCHA_IGNORE
	sh -c "cd tests ; npx mocha $(shell echo '$(MOCHA_IGNORE)' | sed 's/,/ --ignore /g' | sed 's/^/--ignore /')"
else
	sh -c "cd tests ; npm run test-local"
endif

.PHONY: test-cli
test-cli: server-clean
	sh -c "cd tests ; npm run test-cli"

# Formal ACID verification of the atomic commit path (tests/acid/README.md).
# ALICE enumerates every legal crash state of the store from a syscall trace
# and checks each one; Jepsen runs elle-checked append transactions under
# kill/pause nemeses. Both run in Linux containers against the :local image —
# too slow for the regular gates, so they stay opt-in.
.PHONY: test-acid
test-acid: test-acid-alice test-acid-jepsen

.PHONY: test-acid-alice
test-acid-alice: docker
	mkdir -p tests/acid/traces
	docker build -f tests/acid/alice/Dockerfile -t terminusdb-acid-alice:local .
	docker run --rm \
		-v "$(CURDIR)/tests/acid/traces:/acid-work/traces_dir" \
		terminusdb-acid-alice:local

# Docker Compose ships either as the `docker compose` plugin or the
# standalone `docker-compose` binary — pick whichever exists.
COMPOSE := $(shell docker compose version >/dev/null 2>&1 && echo "docker compose" || echo "docker-compose")

# Throwaway SSH keypair for the Jepsen run — generated on demand, never
# committed (tests/acid/jepsen/secret/ is gitignored).
tests/acid/jepsen/secret/id_rsa:
	mkdir -p tests/acid/jepsen/secret
	ssh-keygen -t rsa -b 3072 -f $@ -N "" -C jepsen-acid-throwaway

.PHONY: test-acid-jepsen
test-acid-jepsen: docker tests/acid/jepsen/secret/id_rsa
	cd tests/acid/jepsen && $(COMPOSE) build
	cd tests/acid/jepsen && $(COMPOSE) up --abort-on-container-exit --exit-code-from control
	cd tests/acid/jepsen && $(COMPOSE) down

# Start Docker container for integration testing (no plugins).
# Rebuilds the docker image and recreates the container.
.PHONY: docker-test-server
docker-test-server: docker
	-docker stop terminusdb-sandbox-test-int 2>/dev/null
	-docker rm terminusdb-sandbox-test-int 2>/dev/null
	docker run -d --name terminusdb-sandbox-test-int \
		-p 6363:6363 \
		-e TERMINUSDB_ADMIN_PASS=root \
		-e TERMINUSDB_PLUGINS_PATH=/void \
		terminusdb/terminusdb-server:local
	@echo "Waiting for server to be ready..."
	@sleep 3
	@curl -sf http://127.0.0.1:6363/api/ok > /dev/null && echo "Docker test server ready at http://127.0.0.1:6363"

# Build the development toolchain image (the `dev` stage of the Dockerfile).
# It shares the layer cache of `make docker` up to the cooked Rust dependencies.
.PHONY: docker-dev
docker-dev: export DOCKER_BUILDKIT=1
docker-dev:
	docker build . \
	  --file Dockerfile \
	  --target dev \
	  --tag terminusdb/terminusdb-server:dev-tools \
	  --build-arg SWIPL_VERSION="$(SWIPL_VERSION)"

# Run `make pr-light` inside the development container. The checkout is
# mounted read-only and synced into the terminusdb-dev-work volume, so the
# host build is never touched and build caches survive between runs.
DOCKER_DEV_RUN = docker run --rm --shm-size=2g \
	  -v "$(CURDIR):/src:ro" \
	  -v terminusdb-dev-work:/app/rust \
	  -v terminusdb-dev-cargo:/root/.cargo/registry

.PHONY: docker-pr-light
docker-pr-light: docker-dev
	$(DOCKER_DEV_RUN) terminusdb/terminusdb-server:dev-tools make pr-light

# Open a shell in the development container, e.g. to run a single suite:
# make test-int SUITE=diff-id
.PHONY: docker-dev-shell
docker-dev-shell: docker-dev
	$(DOCKER_DEV_RUN) -it terminusdb/terminusdb-server:dev-tools bash

# Stop the Docker test server.
.PHONY: docker-test-server-stop
docker-test-server-stop:
	-docker stop terminusdb-sandbox-test-int 2>/dev/null
	-docker rm terminusdb-sandbox-test-int 2>/dev/null
	@echo "Docker test server stopped."

# Quick command for interactive
.PHONY: i
i:
	@$(MAKE) -f distribution/Makefile.prolog $@

# Remove the binary.
.PHONY: prolog-clean
prolog-clean:
	@$(MAKE) -f distribution/Makefile.prolog clean

# Remove everything.
.PHONY: clean
clean: realclean-rust clean-deps prolog-clean docs-clean dashboard-clean

# Remove the dylib.
.PHONY: clean-rust
clean-rust:
	@$(MAKE) -f distribution/Makefile.rust clean

# Remove the dylib and all Rust build files.
.PHONY: realclean-rust
realclean-rust:
	@$(MAKE) -f distribution/Makefile.rust realclean

# Remove the deps
.PHONY: clean-deps
clean-deps:
	@$(MAKE) -f distribution/Makefile.deps clean-deps

.PHONY: docs-clean
docs-clean:
	@rm -f $(RONN_FILE)

.PHONY: dashboard-clean
dashboard-clean:
	@rm -f dashboard/src/assets/openapi.json

# Build the documentation.
.PHONY: docs
docs: default $(ROFF_FILE)

################################################################################

# Create input for `ronn` from a template and the `terminusdb` help text.
$(RONN_FILE): docs/terminusdb.1.ronn.template $(TARGET)
	HELP="$$(./$(TARGET) help -m)" envsubst < $< > $@

# Create a man page from using `ronn`.
$(ROFF_FILE): $(RONN_FILE)
	ronn --roff $<

# Run end-to-end plugin tests (TerminusDB + vectorlink + Ollama).
# Brings up the full stack via docker-compose.e2e.yml, runs the e2e mocha suite,
# then tears down. Use --no-down to keep the stack running for debugging.
#
# Usage:
#   make test-e2e              # full: build, up, test, down
#   make test-e2e ARGS=--no-down  # keep stack running after tests
#   make test-e2e ARGS=--no-up    # run against an already-running stack
.PHONY: test-e2e
test-e2e:
	./tests/run-e2e.sh $(ARGS)

.PHONY: pr-light
pr-light: lint lint-mocha lint-openapi lint-fmt clippy dev restart test test-int

.PHONY: pr
pr: dashboard lint lint-mocha lint-openapi clippy dev restart test test-int

.PHONY: pr-full
pr-full: clean pr-light
