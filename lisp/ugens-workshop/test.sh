#!/bin/sh
# Run the ugens workshop's tests: docstring examples, contract tests, the
# example ugen's reference comparison and measurements. Not part of
# `make test` or CI. Needs the engine client and the offline harness:
# run `make client harness` first.
# Usage: lisp/ugens-workshop/test.sh   (from anywhere; SBCL overrides sbcl)
set -u
here=$(cd "$(dirname "$0")" && pwd)
root=$(cd "$here/../.." && pwd)
SBCL=${SBCL:-sbcl}
pinned=$(cat "$root/tools/sbcl-version")
have=$($SBCL --version | awk '{print $2}')
if [ "$have" != "$pinned" ]; then
  echo "SBCL version mismatch: $SBCL is '$have', but the workshop requires exactly $pinned (tools/sbcl-version)." >&2
  exit 1
fi
cd "$root" || exit 1
case $(uname -s) in Darwin) ext=dylib ;; *) ext=so ;; esac
for f in "build/libnami_client.$ext" "build/libnami_harness.$ext"; do
  if [ ! -e "$f" ]; then
    echo "missing $f: run 'make client harness' first." >&2
    exit 1
  fi
done
exec "$SBCL" --noinform --non-interactive --disable-debugger \
  --eval '(require :asdf)' \
  --eval '(let ((s (merge-pathnames "quicklisp/setup.lisp" (user-homedir-pathname)))) (when (and (probe-file s) (not (find-package :ql))) (load s)))' \
  --eval '(handler-bind ((error (lambda (c) (format *error-output* "~&ERROR: ~A~%" c) (sb-ext:exit :code 1 :abort t)))) (dolist (f (list "lisp/nami-engine.asd" "lisp/ugens-workshop/nami-ugens-workshop.asd")) (asdf:load-asd (merge-pathnames f (uiop:getcwd)))) (asdf:test-system :nami-ugens-workshop))'
