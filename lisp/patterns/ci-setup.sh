#!/bin/sh
# Install the tools the nami-patterns tests need (Linux amd64): the pinned SBCL
# (tools/sbcl-version), Quicklisp with Parachute, cffi and
# bordeaux-threads, and Odin (tools/odin-version).
# Usage: lisp/patterns/ci-setup.sh <install-dir>
# Skips anything already in <install-dir> (CI caches it), writes ~/.sbclrc on
# every run, and writes <install-dir>/path holding the bin directories of SBCL and Odin.
set -eu

[ $# -eq 1 ] || { echo "usage: $0 <install-dir>" >&2; exit 2; }
here=$(cd "$(dirname "$0")" && pwd)
root=$(cd "$here/../.." && pwd)
version=$(cat "$root/tools/sbcl-version")
mkdir -p "$1"
dir=$(cd "$1" && pwd)
sbcl_root="$dir/sbcl-$version"
sbcl="$sbcl_root/bin/sbcl"
ql_dir="$dir/quicklisp"

fetch() { curl -fsSL --retry 5 --retry-delay 5 --retry-all-errors -o "$2" "$1"; }

work=$(mktemp -d)
trap 'rm -rf "$work"' EXIT

if [ -e "$sbcl" ]; then
  echo "SBCL $version already installed"
else
  name="sbcl-$version-x86-64-linux"
  fetch "https://downloads.sourceforge.net/project/sbcl/sbcl/$version/$name-binary.tar.bz2" "$work/sbcl.tar.bz2"
  tar -xjf "$work/sbcl.tar.bz2" -C "$work"
  (cd "$work/$name" && INSTALL_ROOT="$sbcl_root" sh install.sh)
fi

# install.sh puts bin/sbcl and lib/sbcl/sbcl.core under INSTALL_ROOT, and sbcl
# finds its core relative to its own executable, so SBCL_HOME is not needed.
if [ -e "$ql_dir/setup.lisp" ]; then
  echo "Quicklisp already installed"
else
  fetch "https://beta.quicklisp.org/quicklisp.lisp" "$work/quicklisp.lisp"
  "$sbcl" --noinform --non-interactive --no-userinit --load "$work/quicklisp.lisp" \
    --eval "(quicklisp-quickstart:install :path \"$ql_dir/\")"
fi

# Odin, at the version the engine pins (tools/odin-version), from the
# odin-lang GitHub release; the engine build (make engine client) needs it.
odin_version=$(cat "$here/../../tools/odin-version")
odin_root="$dir/odin-$odin_version"
if [ -e "$odin_root/odin" ]; then
  echo "Odin $odin_version already installed"
else
  fetch "https://github.com/odin-lang/Odin/releases/download/$odin_version/odin-linux-amd64-$odin_version.tar.gz" "$work/odin.tar.gz"
  mkdir -p "$work/odin"
  tar -xzf "$work/odin.tar.gz" -C "$work/odin" --strip-components=1
  rm -rf "$odin_root"
  mv "$work/odin" "$odin_root"
fi

# The home directory is not cached, so write this every run.
cat > "$HOME/.sbclrc" <<RC
(load "$ql_dir/setup.lisp")
RC

# Download Parachute and the engine client's dependencies into the cached
# Quicklisp directory.
"$sbcl" --noinform --non-interactive --eval '(ql:quickload (list :parachute :cffi :bordeaux-threads :named-readtables))'

printf "%s\n%s\n" "$sbcl_root/bin" "$odin_root" > "$dir/path"
