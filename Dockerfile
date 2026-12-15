# Multi-stage portable Docker build for Orthos
# Works identically on macOS (Apple Silicon / Intel) and Linux with zero local
# OCaml, opam, or Z3 installation.

FROM ocaml/opam:ubuntu-24.04-ocaml-5.2 AS builder

USER root
RUN apt-get update && apt-get install -y --no-install-recommends \
      cmake \
      g++ \
      libgmp-dev \
      pkg-config \
      python3 \
    && rm -rf /var/lib/apt/lists/*

USER opam
WORKDIR /src

# Install OCaml dependencies first for Docker layer caching
RUN opam install -y dune menhir cmdliner yojson z3

COPY --chown=opam:opam dune-project ./
COPY --chown=opam:opam bin ./bin
COPY --chown=opam:opam lib ./lib

RUN eval $(opam env) && dune build bin/main.exe \
    && cp _build/default/bin/main.exe /tmp/orthos \
    && cp "$(opam var lib)/stublibs/libz3.so" /tmp/libz3.so \
    && cp "$(opam var bin)/z3" /tmp/z3

FROM ubuntu:24.04 AS runtime

RUN apt-get update && apt-get install -y --no-install-recommends \
      ca-certificates \
      libgmp10 \
      libstdc++6 \
    && rm -rf /var/lib/apt/lists/*

COPY --from=builder /tmp/orthos /usr/local/bin/orthos
COPY --from=builder /tmp/z3 /usr/local/bin/z3
COPY --from=builder /tmp/libz3.so /usr/local/lib/libz3.so
RUN ldconfig

WORKDIR /work
ENTRYPOINT ["orthos"]
