#!/usr/bin/env bash
# Builds resources/lesart/parsers.wasm: tree-sitter and the grammars that lesart
# reads, as WebAssembly, which runs in the JVM. Only needed to change their
# versions or to add a grammar. Gives the same file every time.
#
# Needs curl, tar and Zig 0.17.1, as `zig` or $ZIG.
set -euo pipefail
here=$(cd "$(dirname "$0")" && pwd)
target=$here/../../resources/lesart
work=$(mktemp -d)
trap 'rm -rf "$work"' EXIT
zig=${ZIG:-zig}
[ "$("$zig" version)" = 0.17.1 ] || { echo "Needs Zig 0.17.1" >&2; exit 1; }

fetch() { # directory url sha256
  mkdir "$work/$1"
  curl -fsSL -o "$work/$1.tgz" "$2"
  echo "$3  $work/$1.tgz" | sha256sum -c --quiet
  tar xzf "$work/$1.tgz" -C "$work/$1" --strip 1
}
notice="parsers.wasm contains the following, built by build/tree-sitter/build.sh."
licenses=""
credit() { # directory name version
  notice+=$'\n'"  $2 $3"
  licenses+=$'\n\n'"== $2"$'\n\n'"$(cat "$work/$1/LICENSE")"
}
grammar() { # name version sha256
  fetch "$1" "https://registry.npmjs.org/tree-sitter-$1/-/tree-sitter-$1-$2.tgz" "$3"
  credit "$1" "tree-sitter-$1" "$2"
}
fetch core https://github.com/tree-sitter/tree-sitter/archive/refs/tags/v0.26.6.tar.gz b4218185a48a791d4022ab3969709e271a70a0253e94792abbcf18d7fcf4291c
credit core tree-sitter 0.26.6
grammar python 0.25.0 63b76b3fa8181fd79eaad4abcdb21e2babcb504dbfc7710a89934fa456d26096
grammar typescript 0.23.2 0fdf63c35930a75885145d75ee63cb879da2d49db9bfe454bd8e60b08ba778a1
grammar java 0.23.5 6b6c1b62605f9d8bb80efd2ebe5951a87b182faafa3eeb67c460a667818551b6
grammar go 0.25.0 f7265544d6b297797dc3675c02b76fb182c177ce29fda10ac1f36e9ab33fd90e
grammar rust 0.24.0 4248da0b9ea40fec13ef010822e7b92a9d1ebdf74f6f2733539b1dbbb086c5bb

# Without inlining: the JVM never compiles methods of more than 8,000 bytes, and
# the main loop of the parser would be one of 40,000.
cd "$work"
compile() { "$zig" cc --target=wasm32-wasi -O2 -fno-inline -DNDEBUG -Icore/lib/include -c "$@"; }
parser() { # name directory
  compile -I"$2" "$2/parser.c" -o "$1.o"
  if [ -f "$2/scanner.c" ]; then compile -I"$2" "$2/scanner.c" -o "$1-scanner.o"; fi
}
compile -Icore/lib/src core/lib/src/lib.c -o core.o
compile "$here/lesart.c" -o lesart.o
parser python python/src
parser typescript typescript/typescript/src
parser tsx typescript/tsx/src
parser java java/src
parser go go/src
parser rust rust/src
"$zig" cc --target=wasm32-wasi -mexec-model=reactor -Wl,--strip-all -Wl,-z,stack-size=1048576 \
  -o parsers.wasm core.o lesart.o python*.o typescript*.o tsx*.o java*.o go*.o rust*.o
mkdir -p "$target"
install -m 644 parsers.wasm "$target/parsers.wasm"
printf '%s\n\nTheir licenses:%s\n' "$notice" "$licenses" > "$target/PARSERS-LICENSE"
ls -l "$target"
