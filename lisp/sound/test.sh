#!/bin/sh
# Run the nami-sound tests; with `engine`, run the harness/offline-render tests
# (requires `make engine client harness` first); with `docs`, regenerate
# docs/reference/nami-sound.md.
# Usage: lisp/sound/test.sh [engine|docs]
#   (from anywhere; SBCL overrides sbcl)
set -u
here=$(cd "$(dirname "$0")" && pwd)
root=$(cd "$here/../.." && pwd)
SBCL=${SBCL:-sbcl}
pinned=$(cat "$root/tools/sbcl-version")
have=$($SBCL --version | awk '{print $2}')
if [ "$have" != "$pinned" ]; then
  echo "SBCL version mismatch: $SBCL is '$have', but nami-sound requires exactly $pinned (tools/sbcl-version)." >&2
  exit 1
fi
cd "$root" || exit 1
need_engine() {
  case $(uname -s) in Darwin) ext=dylib ;; *) ext=so ;; esac
  for f in build/nami-engine "build/libnami_client.$ext" "build/libnami_harness.$ext"; do
    if [ ! -e "$f" ]; then
      echo "missing $f: run 'make engine client harness' first." >&2
      exit 1
    fi
  done
}
if [ "${1:-}" = engine ]; then
  need_engine
  form='(handler-case (asdf:test-system :nami-sound/engine-tests) (error (c) (format *error-output* "~&ERROR: ~A~%" c) (finish-output) (sb-ext:exit :code 1 :abort t)))'
elif [ "${1:-}" = docs ]; then
  form='(progn (asdf:load-system :nami-sound) (asdf:load-system :nami-doc-tools) (uiop:symbol-call :nami-doc-tools :write-reference "nami-sound" (merge-pathnames "docs/reference/nami-sound.md" (uiop:getcwd))))'
else
  form='(handler-case (asdf:test-system :nami-sound) (error (c) (format *error-output* "~&ERROR: ~A~%" c) (finish-output) (sb-ext:exit :code 1 :abort t)))'
fi
exec "$SBCL" --noinform --non-interactive \
  --eval '(require :asdf)' \
  --eval '(let ((s (merge-pathnames "quicklisp/setup.lisp" (user-homedir-pathname)))) (when (and (probe-file s) (not (find-package :ql))) (load s)))' \
  --eval '(handler-bind ((error (lambda (c) (format *error-output* "~&ERROR: ~A~%" c) (sb-ext:exit :code 1 :abort t)))) (dolist (f (list "lisp/tools/nami-doc-tools.asd" "lisp/nami-engine.asd" "lisp/patterns/nami-scales.asd" "lisp/patterns/nami-patterns.asd" "lisp/patterns/nami-play.asd" "lisp/sound/nami-sound.asd")) (asdf:load-asd (merge-pathnames f (uiop:getcwd)))))' \
  --eval "(handler-bind ((error (lambda (c) (format *error-output* \"~&ERROR: ~A~%\" c) (sb-ext:exit :code 1 :abort t)))) $form)"
