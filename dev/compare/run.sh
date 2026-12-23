#!/usr/bin/env bash
# Compares what lesart finds in a project with what a compiler does:
#
#   dev/compare/run.sh go path/to/project '(?!.*_test).*\.go' 5
#
# The language, a checkout, the paths to look at (a regular expression for all of
# the path) and how many examples to show of what differs. See README.md for what
# each language needs. What the compiler says is kept in .compare/; delete it to
# ask again.
set -euo pipefail
here=$(cd "$(dirname "$0")" && pwd)
language=$1 project=$(cd "$2" && pwd) paths=${3:-.*} samples=${4:-0}
work=$here/../../.compare; mkdir -p "$work"; work=$(cd "$work" && pwd)
out=$work/$language-$(basename "$project")
if [ ! -f "$out.ref" ]; then
  case $language in
    python) "${PYTHON:-python3}" "$here/python.py" "$project" "$paths" "$out.new" ;;
    typescript) node --max-old-space-size=6000 "$here/typescript.js" "$project" "^(?:$paths)$" "$out.new" "${TS_PATHS:-{\}}" ;;
    java) java -Xmx4g "$here/JavaReferences.java" "$project" "$paths" "$out.new" ;;
    go) go run "$here/go.go" "$project" "$paths" "$out.new" ;;
    rust)
      # rust-analyzer runs build scripts and macros of the project and of all its
      # dependencies, whatever its settings say. So without the network, without
      # the home directory, and with a project that it cannot change.
      command -v bwrap > /dev/null || { echo "Needs bubblewrap (bwrap)" >&2; exit 1; }
      cargo=${CARGO_HOME:-$HOME/.cargo} rustup=${RUSTUP_HOME:-$HOME/.rustup}
      # Resolved here, as the project may ask for another version than there is.
      analyzer=$(rustup which rust-analyzer) || exit 1
      (cd "$project" && cargo fetch --quiet)
      rm -rf "$out.box"; mkdir -p "$out.box/target"
      bwrap --unshare-all --die-with-parent --new-session --clearenv \
        --ro-bind /usr /usr --ro-bind /etc /etc --symlink usr/bin /bin --symlink usr/lib /lib --symlink usr/lib64 /lib64 \
        --proc /proc --dev /dev --tmpfs /tmp --dir /tmp/home \
        --ro-bind "$cargo/registry" /cargo/registry --ro-bind-try "$cargo/git" /cargo/git \
        --ro-bind "$rustup" "$rustup" --ro-bind "$project" "$project" --bind "$out.box" /out --chdir "$project" \
        --setenv PATH "$(dirname "$analyzer"):/usr/bin:/bin" --setenv HOME /tmp/home \
        --setenv CARGO_HOME /cargo --setenv RUSTUP_HOME "$rustup" --setenv CARGO_NET_OFFLINE true --setenv CARGO_TARGET_DIR /out/target \
        "$analyzer" scip . --output /out/index.scip
      mv "$out.box/index.scip" "$out.scip"; rm -rf "$out.box"
      python3 -I "$here/rust.py" "$out.scip" "$project" "$paths" "$out.new" ;;
    *) echo "Unknown language $language" >&2; exit 1 ;;
  esac
  mv "$out.new.files" "$out.files"; mv "$out.new" "$out.ref"
fi
(cd "$here/../.." && clojure -J-Xmx4g -M:compare "$project" "$out.files" "$out.lesart")
python3 -I "$here/compare.py" "$project" "$out.ref" "$out.lesart" "$samples"
