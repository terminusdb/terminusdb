# syntax=docker/dockerfile:1.7

# Build a portable, single-file Linux binary. The SWI-Prolog core is linked
# into the emulator; foreign libraries are embedded by qsave. glibc remains
# dynamic because the saved state loads the Rust library with dlopen at runtime,
# which fully static glibc/musl binaries do not support.
ARG SWIPL_VERSION=11.0.4
ARG SWIPL_SHA256=d25db049f58846c5c3faed19501c0c004d13c568ac5b6e1798357efac6690bb6

# ubuntu 22.04 is deliberate, not stale: the binary links glibc dynamically,
# so the build base sets the minimum glibc of every machine the artifact can
# run on. 22.04 keeps releases usable on older enterprise distros (debian 12,
# ubuntu 22.04/24.04). Do not upgrade without deciding to drop them.
FROM ubuntu:22.04 AS swipl-static
ARG SWIPL_VERSION
ARG SWIPL_SHA256
ENV LANG=C.UTF-8
RUN apt-get update && apt-get install -y --no-install-recommends \
  build-essential cmake ninja-build wget curl git ca-certificates pkg-config \
  m4 libtool automake autoconf clang protobuf-compiler libprotobuf-dev \
  libgmp-dev libutf8proc-dev zlib1g-dev libssl-dev libpcre2-dev libncurses-dev libossp-uuid-dev \
  && rm -rf /var/lib/apt/lists/*

# Link the few non-glibc system libraries statically. Removing only the linker
# symlinks makes cmake and the linker choose the corresponding .a archives.
# libcrypt, libz and libtinfo stay dynamic: their x86_64 static archives are
# not built with -fPIC and cannot link into the shared plugin modules, and the
# first two are part of the universal glibc/LSB runtime present on every
# target system anyway.
RUN rm -f /usr/lib/*/libgmp.so /usr/lib/*/libssl.so /usr/lib/*/libcrypto.so \
  /usr/lib/*/libpcre2-8.so /usr/lib/*/libutf8proc.so /usr/lib/*/libossp-uuid.so

WORKDIR /build/src
RUN wget -q https://www.swi-prolog.org/download/stable/src/swipl-${SWIPL_VERSION}.tar.gz \
  && echo "${SWIPL_SHA256}  swipl-${SWIPL_VERSION}.tar.gz" | sha256sum -c - \
  && tar -xzf swipl-${SWIPL_VERSION}.tar.gz
WORKDIR /build/src/swipl-${SWIPL_VERSION}/build
RUN cmake -DCMAKE_BUILD_TYPE=Release \
  -DSWIPL_SHARED_LIB=OFF \
  -DINSTALL_DOCUMENTATION=OFF \
  -DINSTALL_QLF=OFF \
  -DBUILD_TESTING=OFF \
  -DSWIPL_PACKAGES_ARCHIVE=OFF \
  -DSWIPL_PACKAGES_ODBC=OFF \
  -DSWIPL_PACKAGES_BDB=OFF \
  -DSWIPL_PACKAGES_YAML=OFF \
  -DSWIPL_PACKAGES_TIPC=OFF \
  -DSWIPL_PACKAGES_TERM=OFF \
  -DSWIPL_PACKAGES_GUI=OFF \
  -DSWIPL_PACKAGES_JAVA=OFF \
  -DSWIPL_PACKAGES_PYTHON=OFF \
  -DCMAKE_INSTALL_PREFIX=/opt/swipl-static \
  -DCMAKE_EXE_LINKER_FLAGS=-rdynamic \
  -G Ninja .. \
  && ninja \
  && ninja install

ENV PATH=/opt/swipl-static/bin:$PATH

# librust is dlopened by the statically linked emulator and resolves PL_* symbols
# from it. swipl-rs still asks the linker for -lswipl, so replace the real archive
# with an empty one: this avoids embedding a second inert copy of the Prolog core
# in librust while leaving PL_* undefined for resolution from the executable.
RUN libdir=$(swipl --dump-runtime-variables | sed -n 's/^PLLIBDIR="\(.*\)";.*/\1/p') \
  && mkdir -p "$libdir" \
  && rm -f "$libdir/libswipl.a" \
  && ar crs "$libdir/libswipl.a"

# Build the dashboard's generated asset (converts openapi.yaml to JSON).
FROM node:26-slim AS dashboard-build
WORKDIR /app/dashboard
COPY dashboard/package.json dashboard/package-lock.json ./
RUN npm ci --omit=dev
COPY dashboard/build.js .
COPY docs/openapi.yaml ../docs/openapi.yaml
RUN node build.js

# Assemble the SPA applications (dashboard, tdb-admin, tdb-data) into the
# layout the webserver registrations use. The rust-builder stage compiles
# this tree into librust; when the on-disk directory is missing the axum
# static router serves the same paths from the embedded bytes.
FROM ubuntu:22.04 AS apps-assembler
RUN apt-get update && apt-get install -y --no-install-recommends curl ca-certificates \
  && rm -rf /var/lib/apt/lists/*
WORKDIR /apps
COPY UI_VERSIONS UI_VERSIONS
COPY dashboard/src/index.html dashboard/src/api.html dashboard/src/
COPY dashboard/src/output.css dashboard/src/assets/
COPY dashboard/src/assets/scalar-init.js dashboard/src/assets/
COPY --from=dashboard-build /app/dashboard/src/assets/openapi.json dashboard/src/assets/
RUN . ./UI_VERSIONS \
  && mkdir -p app/admin/dist app/data/dist \
  && curl -fsSL "https://github.com/terminusdb-org/tdb-admin/releases/download/${TDB_ADMIN_VERSION}/tdb-admin-${TDB_ADMIN_VERSION#v}.tar.gz" \
     | tar xzf - -C app/admin/dist \
  && curl -fsSL "https://github.com/terminusdb-org/tdb-data/releases/download/${TDB_DATA_VERSION}/tdb-data-${TDB_DATA_VERSION#v}.tar.gz" \
     | tar xzf - -C app/data/dist

FROM swipl-static AS rust-builder-base
ARG CARGO_NET_GIT_FETCH_WITH_CLI=true
RUN curl https://sh.rustup.rs -sSf | sh -s -- -y --profile minimal
ENV PATH=/root/.cargo/bin:$PATH
# cargo-chef splits dependency compilation from workspace compilation: the
# dependency layer survives source edits and is only invalidated when the
# lockfile or a workspace manifest changes.
RUN cargo install cargo-chef --locked
WORKDIR /app/rust

# Dependency recipe: derived only from workspace manifests and Cargo.lock.
FROM rust-builder-base AS rust-planner
COPY src/rust src/rust/
RUN cd src/rust && cargo chef prepare --recipe-path /app/rust/recipe.json

# Compile all dependencies once; reused until the lockfile changes.
FROM rust-builder-base AS rust-deps
COPY --from=rust-planner /app/rust/recipe.json src/rust/recipe.json
RUN cd src/rust && cargo chef cook --release --recipe-path recipe.json

# Sources land on top of the cached dependency layer, so only workspace
# crates recompile. The target dir is deleted afterwards to keep this layer
# thin under cache-to mode=max.
FROM rust-deps AS rust-builder
ARG CARGO_NET_GIT_FETCH_WITH_CLI=true
COPY distribution/Makefile.rust Makefile
COPY src/rust src/rust/
# The applications are compiled into the library and served from memory;
# see terminusdb-webserver/build.rs.
COPY --from=apps-assembler /apps /apps
ENV TERMINUSDB_EMBEDDED_APPS_DIR=/apps
RUN DIST=community make && rm -rf src/rust/target

FROM swipl-static AS binary-builder
ARG TERMINUSDB_GIT_HASH=null
ARG TERMINUSDB_JWT_ENABLED=true
ENV TERMINUSDB_GIT_HASH=${TERMINUSDB_GIT_HASH}
ENV TERMINUSDB_JWT_ENABLED=${TERMINUSDB_JWT_ENABLED}
WORKDIR /app/terminusdb
COPY distribution/Makefile.deps Makefile
RUN make install-tus
COPY distribution/Makefile.prolog Makefile
COPY src src/
COPY --from=rust-builder /app/rust/src/rust/librust.so src/rust/librust.so
COPY builtin_plugins builtin_plugins/
RUN rm -f /usr/bin/objcopy \
  && strip --strip-debug src/rust/librust.so \
  && TERMINUSDB_EMBED_FOREIGN=true DIST=community make \
  && smoke=$(mktemp -d /build/smoke.XXXXXX) \
  && mv src/rust/librust.so src/rust/librust.so.hidden \
  && mv /opt/swipl-static/lib/swipl/lib /opt/swipl-static/lib/swipl/lib.hidden \
  && cd "$smoke" \
  && /app/terminusdb/terminusdb --version \
  && /app/terminusdb/terminusdb store init \
  && /app/terminusdb/terminusdb db create smoke \
  && ldd /app/terminusdb/terminusdb \
  && ! ldd /app/terminusdb/terminusdb | grep -E 'libswipl|libssl|libcrypto|libpcre|libgmp|libutf8proc'

FROM scratch AS export
COPY --from=binary-builder /app/terminusdb/terminusdb /terminusdb
