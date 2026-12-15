# Orthos developer & portable build tasks
# Quickstart on a fresh Mac:
#   Option A (Docker, zero local OCaml/Z3):  just docker-build && just docker-run lint examples/payment/payment.orthos
#   Option B (Native macOS binary):          just setup && just build && ./dist/orthos --help

set shell := ["bash", "-euo", "pipefail", "-c"]

image := "orthos:local"
ocaml_version := "5.2.1"

default:
    @just --list

# One-command native toolchain setup (macOS via Homebrew, or Linux via apt)
setup:
    #!/usr/bin/env bash
    set -euo pipefail
    OS="$(uname -s)"
    if [[ "$OS" == "Darwin" ]]; then
      echo "Installing prerequisites via Homebrew..."
      brew install opam gmp cmake python3
    elif [[ "$OS" == "Linux" ]]; then
      echo "Ensuring opam/gmp/cmake are installed (you may need sudo apt-get install opam libgmp-dev cmake g++ python3)..."
      command -v opam >/dev/null || { echo "Please install opam first"; exit 1; }
    fi
    if [[ ! -d "$HOME/.opam" ]]; then
      opam init -y --disable-sandboxing
    fi
    if [[ ! -d "_opam" ]]; then
      opam switch create . "{{ocaml_version}}" -y
    fi
    eval "$(opam env)"
    opam install -y dune menhir cmdliner yojson z3 alcotest ocamlformat.0.29.0
    echo "Done! Run 'just build' to compile ./dist/orthos."

# Build native orthos binary into ./dist/orthos (embeds libz3 rpath on macOS/Linux)
build:
    #!/usr/bin/env bash
    set -euo pipefail
    eval "$(opam env)"
    dune build bin/main.exe
    mkdir -p dist
    cp -f _build/default/bin/main.exe dist/orthos
    chmod +x dist/orthos
    # On macOS, ensure libz3.dylib is discoverable even outside `opam env`
    if [[ "$(uname -s)" == "Darwin" ]]; then
      STUBLIB="$(opam var lib)/stublibs"
      if [[ -f "$STUBLIB/libz3.dylib" ]]; then
        install_name_tool -add_rpath "$STUBLIB" dist/orthos 2>/dev/null || true
      fi
    fi
    echo "Built ./dist/orthos"

# Install native binary to ~/.local/bin/orthos
install: build
    mkdir -p "$HOME/.local/bin"
    cp -f dist/orthos "$HOME/.local/bin/orthos"
    echo "Installed to $HOME/.local/bin/orthos"

# Check formatting, then run the full test suite
test:
    eval "$(opam env)" && dune build @fmt && dune test --force

# Check file and function size budgets (docs/STYLE.md)
size:
    scripts/size_budget.sh

# Run the formatting and size checks before every commit in this clone
hooks:
    git config core.hooksPath .githooks

# Format all OCaml sources with ocamlformat
fmt:
    eval "$(opam env)" && dune fmt

# Record real orthos output into the website (site/index.html)
site:
    eval "$(opam env)" && dune build bin/main.exe && node site/build.mjs

# Build portable Docker image (works on macOS & Linux with zero local OCaml/Z3)
docker-build:
    docker build -t "{{image}}" .

# Run orthos inside Docker against files in the current directory
docker-run *ARGS:
    docker run --rm -i -v "$PWD:/work" -w /work "{{image}}" {{ARGS}}

# Build a self-contained Linux tarball (dist/orthos-linux.tar.gz) inside Docker
portable-linux: docker-build
    #!/usr/bin/env bash
    set -euo pipefail
    mkdir -p dist/orthos-linux/lib
    CID="$(docker create "{{image}}")"
    trap 'docker rm -f "$CID" >/dev/null' EXIT
    docker cp "$CID:/usr/local/bin/orthos" dist/orthos-linux/orthos-bin
    docker cp "$CID:/usr/local/bin/z3" dist/orthos-linux/z3
    docker cp "$CID:/usr/local/lib/libz3.so" dist/orthos-linux/lib/libz3.so
    cat > dist/orthos-linux/orthos <<'EOF'
    #!/usr/bin/env bash
    DIR="$(cd "$(dirname "$0")" && pwd)"
    export LD_LIBRARY_PATH="$DIR/lib${LD_LIBRARY_PATH:+:$LD_LIBRARY_PATH}"
    export PATH="$DIR:$PATH"
    exec "$DIR/orthos-bin" "$@"
    EOF
    chmod +x dist/orthos-linux/orthos dist/orthos-linux/orthos-bin dist/orthos-linux/z3
    tar -czf dist/orthos-linux.tar.gz -C dist orthos-linux
    echo "Created dist/orthos-linux.tar.gz"
