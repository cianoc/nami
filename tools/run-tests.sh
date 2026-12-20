#!/bin/sh
# `make test`: builds each step once, then runs every suite even when an
# earlier one failed, and ends with a summary (see tools/suite-runner.sh).
# A suite whose build step failed is skipped and marked so. Exits nonzero if
# any suite failed or was skipped. The Makefile passes MAKE, ODIN, SBCL,
# COLLECTION and TEST_PKGS. ODIN and SBCL are split into words, as make
# splits $(ODIN) and $(SBCL), so they may carry arguments (SBCL='sbcl
# --dynamic-space-size 8Gb').
cd "$(dirname "$0")/.." || exit 1
. tools/suite-runner.sh
: "${MAKE:=make}" "${ODIN:=odin}" "${SBCL:=sbcl}" "${COLLECTION:=-collection:engine=engine}"

ODIN_DEPS='engine client harness fixtures fpenv'
LISP_DEPS='check-sbcl engine client harness fixtures'

# Runs the Lisp suite NAME (NAMI-ENGINE/TEST-RUN:RUN-NAMED-SUITES, as the
# systems' test-op do) after loading SYSTEM; fails if it or the check run
# after it did not pass, or on any error.
lisp_suite() {
	# $SBCL unquoted on purpose: split into the command and its arguments.
	$SBCL --noinform --non-interactive \
	  --eval '(asdf:load-asd (merge-pathnames "lisp/nami-engine.asd" (uiop:getcwd)))' \
	  --eval "(handler-case (asdf:load-system \"$1\") (error (e) (format *error-output* \"~&run-tests: ~A~%\" e) (uiop:quit 1)))" \
	  --eval "(uiop:quit (handler-case (if (uiop:symbol-call :nami-engine/test-run :run-named-suites \"$2\") 1 0) (error (e) (format *error-output* \"~&run-tests: ~A~%\" e) 1)))"
}

run_suite test-sbcl-guard '' tools/test-sbcl-guard.sh
run_suite test-suite-runner '' tools/test-suite-runner.sh

build_step check-sbcl "$MAKE" --no-print-directory check-sbcl SBCL="$SBCL"
for step in fpenv engine client harness fixtures; do
	build_step "$step" "$MAKE" --no-print-directory "$step"
done

for p in $TEST_PKGS; do
	# $ODIN unquoted on purpose, like $SBCL above.
	run_suite "odin $p" "$ODIN_DEPS" $ODIN test "$p" $COLLECTION
done

run_suite 'lisp nami-engine/tests' "$LISP_DEPS" lisp_suite nami-engine/tests nami-engine/tests
run_suite 'lisp nami-engine/measure-tests' "$LISP_DEPS" lisp_suite nami-engine/measure-tests nami-engine/measure-tests
run_suite 'lisp nami-engine/contract-tests' "$LISP_DEPS" lisp_suite nami-engine/measure-tests nami-engine/contract-tests
run_suite 'lisp nami-engine/doc-tests' "$LISP_DEPS" lisp_suite nami-engine/doc-tests nami-engine/doc-tests

suite_summary
