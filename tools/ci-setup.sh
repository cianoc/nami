#!/bin/sh
# Installs what `make` and `make test` need on Linux amd64, into <install-dir>:
#   - the Odin release named in tools/odin-version (linux-amd64),
#   - the SBCL release named in tools/sbcl-version (sbcl.org's binary),
#   - Quicklisp and the libraries lisp/nami-engine.asd needs (cffi,
#     bordeaux-threads, parachute, and named-readtables for the docs tooling),
# and writes ~/.sbclrc so that SBCL loads Quicklisp. It does not install
# PulseAudio: the real-time checks are not run in CI.
# It replaces ~/.sbclrc. Meant for CI or a throwaway account; an existing
# different ~/.sbclrc is saved as ~/.sbclrc.nami-backup (an existing
# backup is never overwritten).
# Downloads are skipped when <install-dir> already holds them (CI caches it by
# version). It prints the versions it installed and writes <install-dir>/path,
# the directories to put on PATH (one per line; CI appends them to GITHUB_PATH).
# Usage: tools/ci-setup.sh <install-dir>

set -eu
[ $# -eq 1 ] || { echo "usage: $0 <install-dir>" >&2; exit 2; }
root=$(cd "$(dirname "$0")/.." && pwd)
mkdir -p "$1"
dir=$(cd "$1" && pwd)
odin_version=$(cat "$root/tools/odin-version")
sbcl_version=$(cat "$root/tools/sbcl-version")

odin_dir="$dir/odin-$odin_version"
if [ ! -x "$odin_dir/odin" ]; then
	rm -rf "$odin_dir"
	mkdir -p "$odin_dir"
	curl -fsSL --retry 3 -o "$dir/odin.tar.gz" \
		"https://github.com/odin-lang/Odin/releases/download/$odin_version/odin-linux-amd64-$odin_version.tar.gz"
	tar -xzf "$dir/odin.tar.gz" -C "$odin_dir"
	rm -f "$dir/odin.tar.gz"
	# The release may or may not have a top-level directory.
	found=$(find "$odin_dir" -name odin -type f -perm -u+x | head -n 1)
	[ -n "$found" ] || { echo "ci-setup: no odin binary in the release" >&2; exit 1; }
	if [ "$(dirname "$found")" != "$odin_dir" ]; then
		mv "$(dirname "$found")"/* "$odin_dir"/
	fi
fi

sbcl_root="$dir/sbcl-$sbcl_version"
if [ ! -x "$sbcl_root/bin/sbcl" ]; then
	rm -rf "$sbcl_root" "$dir/sbcl-src"
	mkdir -p "$dir/sbcl-src"
	curl -fsSL --retry 3 -o "$dir/sbcl.tar.bz2" \
		"https://downloads.sourceforge.net/project/sbcl/sbcl/$sbcl_version/sbcl-$sbcl_version-x86-64-linux-binary.tar.bz2"
	tar -xjf "$dir/sbcl.tar.bz2" -C "$dir/sbcl-src" --strip-components=1
	(cd "$dir/sbcl-src" && INSTALL_ROOT="$sbcl_root" sh install.sh)
	rm -rf "$dir/sbcl.tar.bz2" "$dir/sbcl-src"
fi

ql="$dir/quicklisp"
if [ ! -f "$ql/setup.lisp" ]; then
	curl -fsSL --retry 3 -o "$dir/quicklisp.lisp" https://beta.quicklisp.org/quicklisp.lisp
	"$sbcl_root/bin/sbcl" --noinform --non-interactive --no-userinit \
		--load "$dir/quicklisp.lisp" \
		--eval "(quicklisp-quickstart:install :path \"$ql/\")"
	rm -f "$dir/quicklisp.lisp"
fi
sbclrc=$(printf '(load "%s/setup.lisp")' "$ql")
if [ -f "$HOME/.sbclrc" ] && ! printf '%s\n' "$sbclrc" | cmp -s - "$HOME/.sbclrc" \
	&& [ ! -e "$HOME/.sbclrc.nami-backup" ]; then
	cp "$HOME/.sbclrc" "$HOME/.sbclrc.nami-backup"
	echo "ci-setup: saved the previous ~/.sbclrc as ~/.sbclrc.nami-backup" >&2
fi
printf '%s\n' "$sbclrc" > "$HOME/.sbclrc"
"$sbcl_root/bin/sbcl" --noinform --non-interactive \
	--eval '(ql:quickload (list "cffi" "bordeaux-threads" "parachute" "named-readtables"))'

printf '%s\n%s\n' "$odin_dir" "$sbcl_root/bin" > "$dir/path"

echo "== installed"
"$odin_dir/odin" version
"$sbcl_root/bin/sbcl" --version
