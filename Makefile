# Nami build. Compatible with GNU make 3.81.
ODIN ?= $(or $(ODIN_PATH),odin)

UNAME_S := $(shell uname -s)
ifeq ($(UNAME_S),Darwin)
OS  := darwin
EXT := dylib
else
OS  := linux
EXT := so
endif

FLAGS_FILE := tools/odin-flags-$(OS)
# One flag per line; lines starting with # are comments.
ODIN_FLAGS := $(shell grep -v '^[[:space:]]*\#' $(FLAGS_FILE) | grep -v '^[[:space:]]*$$')
COLLECTION := -collection:engine=engine

FIXTURE_DIRS := $(patsubst engine/testdata/%/,%,$(wildcard engine/testdata/*/))
FIXTURE_LIBS := $(foreach d,$(FIXTURE_DIRS),build/fixtures/$(d).$(EXT))
TEST_PKGS    := $(wildcard engine/core engine/dsp engine/driver engine/tests harness)
ifeq ($(OS),darwin)
# The loopback probe's onset detector (the probe itself is macOS only for now).
TEST_PKGS    += engine/tests/loopback
endif

.PHONY: all check-sbcl test-sbcl-guard test-suite-runner docs check-docs engine miniaudio-lib ma-info fpenv client harness fixtures rt-probe loopback-probe bench-build test-odin test-lisp test-realtime test-loopback test clean

all: engine client harness

engine: miniaudio-lib ma-info fpenv
	@mkdir -p build
	$(ODIN) build engine/main $(COLLECTION) -out:build/nami-engine

# vendor:miniaudio ships a prebuilt static library for macOS but not for Linux,
# where importing it without the library is a compile-time #panic. On Linux
# this builds <odin root>/vendor/miniaudio/lib/miniaudio.a with the script
# Odin ships for it (vendor/miniaudio/src/build_miniaudio.sh; there is no
# Makefile there) if it is missing. On macOS it does nothing.
ODIN_ROOT = $(shell $(ODIN) root)
ifeq ($(OS),linux)
MINIAUDIO_LIB = $(ODIN_ROOT)vendor/miniaudio/lib/miniaudio.a
miniaudio-lib:
	@lib='$(MINIAUDIO_LIB)'; if [ ! -f "$$lib" ]; then \
	  echo "building $$lib"; \
	  sh "$$(dirname "$$lib")/../src/build_miniaudio.sh" || exit 1; \
	fi
else
miniaudio-lib:
endif

# engine/driver/ma_info.c: the only code that reads miniaudio's struct fields,
# compiled against Odin's miniaudio.h (the Odin declarations of ma_context and
# ma_device are wrong on linux-arm64; see engine/driver/ma_info.odin). Every
# platform; engine/driver imports build/libnami_ma_info.a.
# Both rebuild when ma_info.c or Odin's miniaudio.h changes (an Odin upgrade).
CC ?= cc
AR ?= ar
MINIAUDIO_H = $(ODIN_ROOT)vendor/miniaudio/src/miniaudio.h
ma-info: build/libnami_ma_info.a
build/ma_info.o: engine/driver/ma_info.c $(MINIAUDIO_H)
	@mkdir -p build
	$(CC) -c -O2 -fPIC -I'$(ODIN_ROOT)vendor/miniaudio/src' engine/driver/ma_info.c -o $@
build/libnami_ma_info.a: build/ma_info.o
	rm -f $@
	$(AR) rcs $@ build/ma_info.o

# engine/fpenv/fpenv.c: flush-to-zero for the calling thread (arm64 FPCR.FZ,
# x86-64 MXCSR FTZ and DAZ). Linked by the engine and the harness through
# engine/fpenv/fpenv.odin (build/libnami_fpenv.a).
fpenv: build/libnami_fpenv.a
build/fpenv.o: engine/fpenv/fpenv.c
	@mkdir -p build
	$(CC) -c -O2 -fPIC engine/fpenv/fpenv.c -o $@
build/libnami_fpenv.a: build/fpenv.o
	rm -f $@
	$(AR) rcs $@ build/fpenv.o

# Lisp loads the client and harness libraries into one process. On Linux an Odin
# library exports every procedure by default, and the one loaded second then
# binds to the other's copies (runtime::__type_info_of, for one, which reads the
# wrong library's type table: enum names print as ""). So export only the C
# functions. macOS binds each library to its own symbols already.
ifeq ($(OS),linux)
SHARED_LIB_FLAGS := '-extra-linker-flags:-Wl,--version-script=$(CURDIR)/tools/shared-library-exports.map'
endif

client:
	@mkdir -p build
	$(ODIN) build client -build-mode:dll $(COLLECTION) $(SHARED_LIB_FLAGS) -out:build/libnami_client.$(EXT)

# Offline synthdef harness (harness/harness.odin), loaded by the Lisp system nami-engine/measure.
# -o:speed because its FFT and windows are used on long inputs; bounds checks stay on.
harness: fpenv
	@mkdir -p build
	$(ODIN) build harness -build-mode:dll -o:speed $(COLLECTION) $(SHARED_LIB_FLAGS) -out:build/libnami_harness.$(EXT)

fixtures: $(FIXTURE_LIBS)

# Manual real-time check (not run by test-odin): build/rt-probe <shm-name> <socket-path>.
rt-probe:
	@mkdir -p build
	$(ODIN) build engine/tests/rt_probe $(COLLECTION) -out:build/rt-probe

# Capture side of the loopback latency test (macOS only for now):
# build/loopback-probe --device <substring>.
loopback-probe: ma-info fpenv
	@mkdir -p build
	$(ODIN) build engine/tests/loopback $(COLLECTION) -out:build/loopback-probe

# Each fixture rebuilds when its own sources, the engine packages it may import, or the flags file change.
ENGINE_SRCS := $(wildcard engine/abi/*.odin engine/core/*.odin)
define FIXTURE_RULE
build/fixtures/$(1).$(EXT): $$(wildcard engine/testdata/$(1)/*.odin) $$(ENGINE_SRCS) $$(FLAGS_FILE)
	@mkdir -p build/fixtures
	$$(ODIN) build engine/testdata/$(1) $$(COLLECTION) -out:$$@ $$(ODIN_FLAGS)
endef
$(foreach d,$(FIXTURE_DIRS),$(eval $(call FIXTURE_RULE,$(d))))

# engine/tests launches build/nami-engine and loads build/libnami_client.<ext>.
test-odin: engine client harness fixtures fpenv
	@for p in $(TEST_PKGS); do \
	  echo "== odin test $$p"; \
	  $(ODIN) test $$p $(COLLECTION) || exit 1; \
	done

# Loads lisp/nami-engine.asd and runs (asdf:test-system :nami-engine),
# (asdf:test-system :nami-engine/measure), which includes the ugen contract tests
# (lisp/tests/contract-tests.lisp), and (asdf:test-system :nami-engine/doc-tests),
# the docstring examples and the reference pages (lisp/tests/docs-tests.lisp);
# any failure or error exits nonzero. The
# tests launch build/nami-engine and load the client and harness libraries.
SBCL ?= sbcl
# SBCL is pinned like Odin (tools/sbcl-version): the bit-exact references
# depend on how SBCL compiles floating point (SBCL 2.2.9 fuses (- x (* k v))
# into FMSUB on arm64). Any other version, older or newer, is refused. Every
# target that runs $(SBCL) lists check-sbcl first.
SBCL_PINNED := $(shell cat tools/sbcl-version)
check-sbcl:
	@have=`$(SBCL) --version 2>&1 | sed -n 's/^SBCL //p'`; \
	if [ "$$have" != '$(SBCL_PINNED)' ]; then \
	  echo "SBCL version mismatch: $(SBCL) is '$$have', but this repository requires exactly $(SBCL_PINNED) (tools/sbcl-version). Install it (tools/ci-setup.sh) or pass SBCL=/path/to/sbcl-$(SBCL_PINNED)." >&2; \
	  exit 1; \
	fi

# A fake sbcl reporting another version must be refused before any build.
test-sbcl-guard:
	tools/test-sbcl-guard.sh

# The logic of `make test`'s runner (tools/suite-runner.sh), with stub suites.
test-suite-runner:
	tools/test-suite-runner.sh

test-lisp: check-sbcl engine client harness fixtures
	$(SBCL) --noinform --non-interactive \
	  --eval '(asdf:load-asd (merge-pathnames "lisp/nami-engine.asd" (uiop:getcwd)))' \
	  --eval '(handler-case (asdf:test-system :nami-engine) (error (e) (format *error-output* "~&test-lisp: ~A~%" e) (uiop:quit 1)))' \
	  --eval '(handler-case (asdf:test-system :nami-engine/measure) (error (e) (format *error-output* "~&test-lisp: ~A~%" e) (uiop:quit 1)))' \
	  --eval '(handler-case (asdf:test-system :nami-engine/doc-tests) (error (e) (format *error-output* "~&test-lisp: ~A~%" e) (uiop:quit 1)))' \
	  --eval '(uiop:quit 0)'

# The engine client's reference pages, docs/reference/nami-engine.md and
# nami-engine-measure.md, generated from the docstrings of nami-engine and
# nami-engine/measure (lisp/tests/docs-tests.lisp, lisp/tools/reference.lisp).
# check-docs (run by CI) writes them into a temporary directory and fails
# with a diff when the committed pages differ. Neither needs the engine built.
DOCS_LISP = $(SBCL) --noinform --non-interactive \
	  --eval '(asdf:load-asd (merge-pathnames "lisp/nami-engine.asd" (uiop:getcwd)))' \
	  --eval '(handler-case (asdf:load-system :nami-engine/doc-tests) (error (e) (format *error-output* "~&docs: ~A~%" e) (uiop:quit 1)))'
docs: check-sbcl
	$(DOCS_LISP) --eval '(progn (uiop:symbol-call :nami-engine/doc-tests :write-engine-reference (merge-pathnames "docs/reference/" (uiop:getcwd))) (uiop:quit 0))'

check-docs: check-sbcl
	@tmp=`mktemp -d`; \
	$(DOCS_LISP) --eval "(progn (uiop:symbol-call :nami-engine/doc-tests :write-engine-reference (uiop:ensure-directory-pathname \"$$tmp\")) (uiop:quit 0))" || { rm -rf "$$tmp"; exit 1; }; \
	status=0; \
	for f in nami-engine.md nami-engine-measure.md; do \
	  diff -u "docs/reference/$$f" "$$tmp/$$f" || status=1; \
	done; \
	rm -rf "$$tmp"; \
	if [ $$status -ne 0 ]; then echo "docs/reference is out of date: run 'make docs' and commit." >&2; fi; \
	exit $$status

# Opens the audio device and plays a tone; not part of `make test`. On Linux,
# tools/linux-check.sh runs it against a PulseAudio null sink.
test-realtime: check-sbcl engine client fixtures
	$(SBCL) --noinform --non-interactive \
	  --eval '(asdf:load-asd (merge-pathnames "lisp/nami-engine.asd" (uiop:getcwd)))' \
	  --eval '(handler-case (asdf:test-system :nami-engine/realtime-tests) (error (e) (format *error-output* "~&test-realtime: ~A~%" e) (uiop:quit 1)))' \
	  --eval '(uiop:quit 0)'

# Plays clicks through a loopback device (BlackHole 2ch: `brew install
# blackhole-2ch`) and compares their arrival with the timing record's
# prediction (macOS only for now); not part of `make test`.
test-loopback: check-sbcl engine client fixtures loopback-probe
	$(SBCL) --noinform --non-interactive \
	  --eval '(asdf:load-asd (merge-pathnames "lisp/nami-engine.asd" (uiop:getcwd)))' \
	  --eval '(handler-case (asdf:test-system :nami-engine/loopback-tests) (error (e) (format *error-output* "~&test-loopback: ~A~%" e) (uiop:quit 1)))' \
	  --eval '(uiop:quit 0)'

# Best-of-5 clean build times of an empty library and test-tone, and best-of-3
# for 20 synthdefs at 1 job and at the :auto job count (tools/bench-build.sh).
bench-build: check-sbcl engine client
	tools/bench-build.sh build/bench-synthdefs

# Every suite of test-sbcl-guard, test-suite-runner, test-odin (one per
# package) and test-lisp (nami-engine/tests, measure, contract, doc), each run even if
# an earlier one failed, then a summary listing each as passed, failed or
# skipped (its build step failed). Each build step runs once; exits nonzero
# if any suite failed or was skipped (tools/run-tests.sh). The recipe names
# make through SUBMAKE, not $(MAKE): a recipe that mentions $(MAKE) runs even
# under `make -n`, which would run every suite; this way `make -n test` only
# prints it. So `make -j test` passes no job slots to the sub-makes: each
# build step runs one job at a time, and GNU make 4.3 (Ubuntu, CI) prints
# "make[1]: warning: jobserver unavailable: using -j1.  Add '+' to parent
# make rule." That is expected. Adding '+' would make `make -n test` run the
# suites. (macOS make 3.81 and GNU make 4.4 print nothing.)
SUBMAKE := $(MAKE)
test:
	MAKE='$(SUBMAKE)' ODIN='$(ODIN)' SBCL='$(SBCL)' COLLECTION='$(COLLECTION)' \
	  TEST_PKGS='$(TEST_PKGS)' tools/run-tests.sh

clean:
	rm -rf build
