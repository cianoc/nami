# Nami

A Common Lisp front end for an audio engine written in Odin. The engine runs as
a separate process; Lisp starts it, defines synths with `defsynth`, and talks to
it through shared-memory rings.

## Documentation

- [`lisp/README.md`](lisp/README.md): the engine's Lisp client, `nami-engine`,
  in brief.
- [`docs/guides/engine-getting-started.md`](docs/guides/engine-getting-started.md):
  a tutorial that defines a synth and a ugen, plays the synth, changes it
  while it plays, measures the ugen and renders to a WAV file.
- [`docs/reference/nami-engine.md`](docs/reference/nami-engine.md) and
  [`docs/reference/nami-engine-measure.md`](docs/reference/nami-engine-measure.md):
  every export, generated from the docstrings (`make docs`).
- [`lisp/patterns/README.md`](lisp/patterns/README.md): patterns, scales and
  playing them on the engine.

## Prerequisites

- Odin `dev-2026-12` (see `tools/odin-version`).
- A C compiler (`cc`) and `ar`: `make` compiles `engine/driver/ma_info.c`, the
  small helper through which the engine reads miniaudio's structs.
- SBCL, exactly the version in `tools/sbcl-version` (`2.6.11`). It is pinned
  like Odin because the bit-exact references depend on how SBCL compiles
  floating point (Ubuntu's SBCL 2.2.9 fuses `(- x (* k v))` into one FMSUB on
  arm64). Any other version, older or newer, is refused by every Lisp target
  with a message naming both versions; `SBCL=/path/to/sbcl` selects another
  binary.
- Quicklisp, with these libraries available: `cffi` and `bordeaux-threads`
  (needed by `nami`), and `parachute` (needed by the tests and, at run
  time, by `nami-engine/measure`, whose `deftest-ugen` and contract tests are
  Parachute tests), and `named-readtables` (needed by the documentation
  tooling, `lisp/tools/nami-doc-tools.asd`, which `make test` runs).
  `ironclad` is not used.
- Real-time audio (the `:miniaudio` driver) works on macOS arm64 and on
  Linux, where miniaudio picks PulseAudio, ALSA or JACK. On Linux `make`
  first builds Odin's `vendor/miniaudio` static library (`make miniaudio-lib`),
  which Odin ships prebuilt only for macOS and Windows.

### Linux prerequisites

Checked on Ubuntu 24.04 (arm64) with `tools/linux-check.sh`:

- clang and make; `libzstd-dev` (to build SBCL 2.6 from source); PulseAudio
  (`pulseaudio`, `pulseaudio-utils`) for the headless real-time check.
- SBCL 2.6.11 (`tools/sbcl-version`), built from source on arm64: Ubuntu's
  SBCL 2.2.9 lacks functions the client uses and is refused by the version
  guard.
- Odin `dev-2026-12` for linux-arm64 or linux-amd64.

## Build and test

    make                 # builds into build/: the engine, the client library,
                         # the offline harness (libnami_harness) and the
                         # miniaudio helper libnami_ma_info.a (cc and ar)
    make test            # engine and Lisp tests; opens no audio device
    make test-realtime   # plays a one-second tone through the speakers
    make test-loopback   # latency through a loopback device (macOS, BlackHole 2ch:
                         # `brew install blackhole-2ch`); opens audio devices
    make bench-build     # best-of-5 clean build times of synthdef libraries
    make docs            # regenerates docs/reference/nami-engine*.md from the
                         # docstrings; commit the result
    make check-docs      # fails with a diff when those pages are out of date

On Linux, `tools/linux-check.sh` runs `make && make test`, starts PulseAudio
with a null sink (`nami_null`) and runs `make test-realtime` against it, so
it needs no sound card; it prints `LINUX CHECK PASSED` or the failing step.

### Continuous integration

`.github/workflows/ci.yml` runs on every push and pull request, in one job
(`linux-amd64`, `ubuntu-latest`): `tools/ci-setup.sh` installs the Odin and
SBCL releases named in `tools/odin-version` and `tools/sbcl-version`, plus
Quicklisp and its libraries (cached by version); then `make`, `make test`
and `make check-docs`.
CI does not run the real-time checks (no audio device); run
`tools/linux-check.sh` for those. Timing-dependent assertions are reported
but not asserted when the `CI` environment variable is set.

### Upgrading Odin

`tools/odin-version` names the Odin release that CI installs and the Prerequisites
above require. To upgrade, change it (and the version named under Prerequisites),
then run `make test` on macOS and `tools/linux-check.sh` on Linux. Because a new
Odin brings a new LLVM, also check whether this workaround is still needed:

- **LLVM 20's SLP vectoriser** (seen on Linux with LLVM 20.1.8) drops the sign
  extension when SIMD code converts a signed integer to a wider unsigned type,
  so -1 converted to u64 gives 255. The compiler works around it by passing
  every scalar signed-to-unsigned conversion through a volatile load (`opaque_<type>`;
  the comment in `lisp/src/compiler/emit.lisp` explains). To check, delete that
  clause in `emit.lisp` so the conversion has no volatile load, then run both
  conversion tests on Linux, from the repository root after `make`:

      sbcl --non-interactive \
        --eval '(asdf:load-asd (merge-pathnames "lisp/nami-engine.asd" (uiop:getcwd)))' \
        --eval '(asdf:load-system "nami-engine/measure-tests")' \
        --eval '(uiop:quit (if (every (lambda (test) (eq :passed (parachute:status (parachute:test test)))) (quote (nami-engine/measure-tests::int-signed-to-unsigned nami-engine/measure-tests::int-signed-to-unsigned-lanes))) 0 1))'

  If both pass, the LLVM bug is fixed and the clause can go; otherwise restore
  it.

## Quickstart

From the repository root, in an SBCL REPL:

    (asdf:load-asd (merge-pathnames "lisp/nami-engine.asd" (uiop:getcwd)))
    (asdf:load-system :nami-engine)
    (nami:defsynth test-tone ((freq 220) (cutoff 1000) (q 707/1000) (amp 1/4))
      (out 0 (list (* amp (lpf (saw freq) cutoff q)) (* amp (lpf (saw freq) cutoff q)))))
    (nami:boot)
    (nami:play 'test-tone :args '(:freq 330))   ; you should hear a tone
    (sleep 2)
    (nami:quit)

`boot` uses the real-time `:miniaudio` driver by default; pass
`:driver :null` to open no audio device. `(nami:boot :device "BlackHole")`
picks the playback device by a case-insensitive match on its name (a name
equal to it, else the one name containing it); the engine's own flag is
`build/nami-engine --driver miniaudio --device NAME`. If the name matches
no device, or several, the engine's message lists the device names.

### Arithmetic, loading and `now`

`(- x)` flips the sign of x (so `(- 0d0)` is -0d0) and `(/ x)` is `(/ 1d0 x)`;
a constant-zero divisor is a compile error. Arithmetic on constants is never
folded in Lisp: the emitted Odin computes it.

The client protocol is version 5. HELLO_OK now reports the device latency D and
the callback period, and STATUS / `(engine-status)` returns device health and
late-event totals. `LOAD_SYNTHDEF` carries a list of entries
`{path, descriptor, display name}` (`nami:load-synthdef-entries`; for a
compiled synthdef the descriptor is its hash). The engine checks every entry
first and, if any fails, binds nothing and answers with one `invalid_argument`
error naming each failing entry; otherwise it binds all the display names in
one step, so a `NEW_NODE` sent after the `LOAD` sees all of them. An empty
display name is an error.

`(now)` never returns less than the value it last returned for that server.

### Writing ugens

Ugens are written in Lisp with `defugen`; the built-ins (`sin-osc`, `lpf`,
`hpf`, `bpf`, `onepole`, and the naive `lf-saw` and `lf-pulse`, for modulation)
are defined this way in `lisp/src/compiler/ugen-library.lisp`, and the
band-limited `saw` and `pulse` in `ugen-library-blep.lisp` beside it. A one-pole
lowpass:

    (nami:defugen leaky (in (coef :range (0d0 1d0) :default 0.5d0))
      :description "One-pole lowpass."
      :version 1
      (state (z 0d0))
      (let ((y (+ (* (- 1d0 coef) in) (* coef z))))
        (setf z y)
        y))

An input is `name` or `(name &key range default units (expand t) (align t)
one-of)`; `:one-of` lists the values of a literal input, such as a mode, each
compiled separately. `(state (var init) ...)` comes first; each INIT is a
constant or init-rate expression and goes into the synth's initial state, not
its `start`. `(setf var expr)`, at the top level of the body, or of a `let` or
`let*` body or a chosen branch of an `if` there (not in an argument, such as
`select`'s), sets a state variable: later forms of the same sample see the new
value, and so does the next sample. The last form is the output. Other options
are `:latency`, `:characteristic`, `:max-output`, `:min-block-size` and
`:reference` (a closure the measure tests compare the ugen against).

A call passes inputs positionally, then by keyword, as `(lpf in :freq 500)`;
missing inputs take their defaults, and an input without a default is
required. The body is compiled once into a template and inlined at each call
with its own state; list arguments expand it across channels, except for
inputs declared `:expand nil`, which take the whole list (the template is
compiled for each width they are given, so `(chan xs 2)` on such an input
needs at least three channels at the call). A ugen can call only the ugens
defined before it. A synthdef's hash covers each ugen it uses (its `:version`,
inputs and body). Under the `:live` profile, redefining a ugen compiles and
builds again every synthdef and ugen that uses it and switches them all or
none (see `defugen`); under `:installation`, call `propagate-ugen`.

A server's profile is a named bundle of settings chosen at boot:
`(boot :profile :installation :overrides '(:compile-jobs 2))`. `:live` (the
default) and `:installation` differ in `:propagate` (`:auto` or
`:explicit`). `:compile-jobs` is how many synthdef builds run at once:
`:auto` keeps cores free for audio, or give a number. With no server
running, `*default-profile*` and `*profile-overrides*` apply. See the
docstrings of `boot`, `profile-setting` and `*server-profiles*`.

## Measuring ugens

The system `nami-engine/measure` runs synthdef libraries offline through the
harness (`build/libnami_harness`, built by `make`), with no engine process
and no audio device, and measures them: frequency response, THD, THD+N,
alias energy, latency, cost. It also defines `deftest-ugen` and the contract
tests generated from ugen metadata (as Parachute tests, so it needs
`parachute`). From the repository root:

    (asdf:load-asd (merge-pathnames "lisp/nami-engine.asd" (uiop:getcwd)))
    (asdf:load-system :nami-engine/measure)
    (let ((r (nami-engine/measure:measure-response '(lpf :freq 1000 :q 0.707d0))))
      (nami-engine/measure:magnitude-at r 1000))   ; about -3.01 dB

The package has no global nickname; give it a package-local one, e.g.
`(:local-nicknames (#:am #:nami-engine/measure))`. `(asdf:test-system
:nami-engine/measure)` runs its tests and the contract tests.
