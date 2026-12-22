#!/usr/bin/env bash
# Builds what the browser compiles with, into assets/compiler:
#
#   elm          elm.wasm         elm 0.19.3, cut down to `elm make`
#   elm-format   elm-format.wasm  elm-format 0.8.8
#   packages     home.bin         the packages in packages/elm.json, compiled
#
# Each comes with a .LICENSE file for everything in it.
#
#   mix wasm.build [elm | elm-format | packages]...    everything by default
#
# elm and elm-format are Haskell. Building them takes autoconf and a GHC that
# targets wasm, which this installs in ~/.ghc-wasm:
#
#   curl https://gitlab.haskell.org/haskell-wasm/ghc-wasm-meta/-/raw/master/bootstrap.sh | FLAVOUR=9.10 sh
set -euo pipefail
cd "$(dirname "$0")"
out=$PWD/../assets/compiler

# fetch <dir> <repository> <commit>: that commit with <dir>/patches applied,
# as <dir>/upstream.
fetch() {
  rm -rf "$1/upstream"
  mkdir "$1/upstream"
  curl -fsSL "https://github.com/$2/archive/$3.tar.gz" | tar xz --strip-components 1 -C "$1/upstream"
  for patch in "$1"/patches/*.patch; do patch -p1 -d "$1/upstream" < "$patch"; done
}

# compile <name>: the executable <name> of the cabal project in <name>/.
compile() (
  cd "$1"
  # In this subshell only: it puts its own node first on the PATH.
  command -v wasm32-wasi-cabal > /dev/null || . ~/.ghc-wasm/env
  wasm32-wasi-cabal build "exe:$1"
  wasm-opt -O2 --strip-debug "$(wasm32-wasi-cabal list-bin "exe:$1")" -o "$out/$1.wasm"
  node ../haskell-notices.mjs "$1" "$out/$1.LICENSE"
)

mkdir -p "$out"
[ $# -gt 0 ] || set -- elm elm-format packages
for target; do
  case $target in
    elm)
      fetch elm elm/compiler 1c278bf5ecf4136f122ce1cba436783c7f561dac
      compile elm
      ;;
    elm-format)
      fetch elm-format avh4/elm-format d07fddc8c0eef412dba07be4ab8768d6abcca796
      compile elm-format
      ;;
    packages)
      node packages/bundle.mjs "$out/home.bin"
      ;;
    *)
      echo "Unknown target: $target (elm, elm-format or packages)" >&2
      exit 1
      ;;
  esac
done
ls -l "$out"
