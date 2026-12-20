#!/bin/sh
# Run the nami-scales and nami-patterns tests, the documentation tooling tests and the
# nami-play tests that need no engine; with `engine`, the nami-play tests that
# boot the engine (make engine client first); with `bench`, the garbage
# benchmark; with `docs`, regenerate docs/reference; with `measure-gc [driver]`,
# the GC-pause measurement (60 s on the engine; driver miniaudio or null, default
# miniaudio, which needs an audio device; it exits 1 if any note was late,
# dropped or reported late by the engine, if a run on a driver other than null
# sent fewer than 90% of the expected notes, or if the worst GC pause was not
# below half the lookahead); with `measure-note-cost`, what a note costs the
# engine backend to send (on the null driver, no audio device; it exits 1 at a
# mean of 0.05 ms or 16 KB a note or more; not run on CI); with
# `measure-memory`, the memory measurement over a simulated hour (Lisp only);
# with `measure-stall`, the first scheduler step after an hour's stall, for a
# generator at 16 and 1000 notes a second (Lisp only, a manual clock, no engine
# or audio device; it reports and checks nothing).
# Usage: lisp/patterns/test.sh [engine|bench|docs|measure-gc [driver]|measure-note-cost|measure-memory|measure-stall]
#   (from anywhere; SBCL overrides sbcl)
set -u
here=$(cd "$(dirname "$0")" && pwd)
root=$(cd "$here/../.." && pwd)
SBCL=${SBCL:-sbcl}
pinned=$(cat "$root/tools/sbcl-version")
have=$($SBCL --version | awk '{print $2}')
if [ "$have" != "$pinned" ]; then
  echo "SBCL version mismatch: $SBCL is '$have', but nami-patterns requires exactly $pinned (tools/sbcl-version)." >&2
  exit 1
fi
cd "$root" || exit 1
need_engine() {
  case $(uname -s) in Darwin) ext=dylib ;; *) ext=so ;; esac
  for f in build/nami-engine "build/libnami_client.$ext"; do
    if [ ! -e "$f" ]; then
      echo "missing $f: run 'make engine client' first." >&2
      exit 1
    fi
  done
}
if [ "${1:-}" = engine ]; then
  need_engine
  form='(handler-case (asdf:test-system :nami-play/engine-tests) (error (c) (format *error-output* "~&ERROR: ~A~%" c) (finish-output) (sb-ext:exit :code 1 :abort t)))'
elif [ "${1:-}" = bench ]; then
  form='(progn (asdf:load-system :nami-patterns/bench) (uiop:symbol-call :nami-patterns/bench :run))'
elif [ "${1:-}" = measure-gc ]; then
  need_engine
  case ${2:-} in
    "") args= ;;
    miniaudio|null) args=" :driver :$2" ;;
    *) echo "unknown driver '$2': use miniaudio or null." >&2; exit 1 ;;
  esac
  # The report is printed, then checked: any late, dropped or engine-late note
  # (the player's count or the engine's own, from engine-status),
  # fewer than 90% of the expected notes on a driver other than null, or a worst
  # GC pause of half the lookahead or more, is an error, so the script exits 1.
  form="(progn (asdf:load-system :nami-play/measure) (uiop:symbol-call :nami-play/measure :check-gc-report (uiop:symbol-call :nami-play/measure :gc-pause-run$args)))"
elif [ "${1:-}" = measure-note-cost ]; then
  need_engine
  form='(progn (asdf:load-system :nami-play/measure) (uiop:symbol-call :nami-play/measure :check-note-cost-report (uiop:symbol-call :nami-play/measure :note-cost-run)))'
elif [ "${1:-}" = measure-memory ]; then
  form='(progn (asdf:load-system :nami-play/measure) (uiop:symbol-call :nami-play/measure :memory-run))'
elif [ "${1:-}" = measure-stall ]; then
  form='(progn (asdf:load-system :nami-play/measure) (uiop:symbol-call :nami-play/measure :stall-run))'
elif [ "${1:-}" = docs ]; then
  form='(progn (asdf:load-system :nami-play) (asdf:load-system :nami-syntax) (asdf:load-system :nami-patterns/doc-tools) (dolist (name (list "nami-scales" "nami-patterns" "nami-play" "nami-syntax")) (uiop:symbol-call :nami-patterns/doc-tools :write-reference name (merge-pathnames (format nil "docs/reference/~A.md" name) (uiop:getcwd)))))'
else
  # Run both suites even when the first fails; exit nonzero on any failure.
  form='(let ((ok t)) (dolist (s (list :nami-scales :nami-patterns :nami-patterns/doc-tests :nami-play :nami-syntax)) (handler-case (asdf:test-system s) (error (c) (format *error-output* "~&ERROR: ~A~%" c) (setf ok nil)))) (unless ok (finish-output) (sb-ext:exit :code 1 :abort t)))'
fi
exec "$SBCL" --noinform --non-interactive \
  --eval '(require :asdf)' \
  --eval '(let ((s (merge-pathnames "quicklisp/setup.lisp" (user-homedir-pathname)))) (when (and (probe-file s) (not (find-package :ql))) (load s)))' \
  --eval '(handler-bind ((error (lambda (c) (format *error-output* "~&ERROR: ~A~%" c) (sb-ext:exit :code 1 :abort t)))) (dolist (f (list "lisp/tools/nami-doc-tools.asd" "lisp/nami-engine.asd" "lisp/patterns/nami-scales.asd" "lisp/patterns/nami-patterns.asd" "lisp/patterns/nami-play.asd" "lisp/patterns/nami-syntax.asd")) (asdf:load-asd (merge-pathnames f (uiop:getcwd)))))' \
  --eval "(handler-bind ((error (lambda (c) (format *error-output* \"~&ERROR: ~A~%\" c) (sb-ext:exit :code 1 :abort t)))) $form)"
