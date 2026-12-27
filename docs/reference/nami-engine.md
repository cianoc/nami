# nami-engine

Client for the Nami audio engine.

## Functions

### await

`(future &key (timeout 5))`

Waits up to TIMEOUT seconds (NIL: forever) for FUTURE. Returns its value, or
signals the condition it failed with, or FUTURE-TIMEOUT.

Examples:

```lisp
(let ((f (make-future)))
  (fulfil f 42)
  (await f))
=> 42
```

### boot

`(&key (driver :miniaudio) (sample-rate 48000) (block-size 64) (outputs 2) device (profile :live) (overrides (quote nil)) report-latency report-period array-pool (seed 0))`

Starts an engine process, connects to it and says HELLO. Returns the
server and sets *SERVER*. DRIVER is :MINIAUDIO or :NULL. DEVICE (a string,
:MINIAUDIO only) picks the playback device by a case-insensitive match on its
name: a name equal to DEVICE, else the one name containing it; NIL is the
default device. Signals ENGINE-START-FAILED if the engine does not start
(the engine's message lists the device names when DEVICE matches none, or
several). PROFILE is a key of *SERVER-PROFILES* and OVERRIDES a plist of
that profile's settings (see PROFILE-SETTING); an unknown one is an error
naming the valid ones. Reads the build environment (see
REFRESH-BUILD-ENVIRONMENT).

ARRAY-POOL (values, from 64 to 2^26; default NIL, which is 262144, 2 MiB)
sizes the engine's array pool, where the values of an array parameter's
SET-PARAM wait until the sample they apply at. It is rounded up to a
multiple of 64. A SET-PARAM whose values do not fit in what is free is
refused: its future fails with an ENGINE-ERROR of kind :ARRAY-POOL-FULL
whose message names the array pool.

REPORT-LATENCY and REPORT-PERIOD (frames, from 0 to 2^32 - 1; default NIL,
which is 0) are for the :NULL driver only, for tests: they set the device
latency and callback period the engine reports at HELLO (see
SERVER-DEVICE-LATENCY, SERVER-CALLBACK-PERIOD and SERVER-REQUIRED-LEAD) and
change nothing else. REPORT-PERIOD :NONE acts like a device that reports no
period: the engine reports the block size as the period and warns at boot
that the required lead may be understated. Given with :MINIAUDIO, either is
an error.

SEED, an (unsigned-byte 64) (default 0), is the global random seed, from
which every node's random ugens are seeded (see SET-RANDOM-SEED); anything
else is a TYPE-ERROR, before the engine starts.

For example, (boot) starts a real-time engine on the default device and
(boot :device "BlackHole") one on the device whose name contains
"BlackHole". The :NULL driver renders offline, with no audio device.

Examples (engine):

```lisp
(server-sample-rate (boot :driver :null))
=> 48000.0d0
(quit)
(boot :driver :null :report-latency 512 :report-period 256)
(server-required-lead)
=> 768
(quit)
(boot :driver :null :seed 42)
(server-seed)
=> 42
(quit)
```

### build-statistics

`nil`

Returns a plist: :BUILDS, the `odin build` runs in this process (as
ODIN-BUILD-COUNT), and :MAX-CONCURRENT, the most running at once since the
last RESET-BUILD-STATISTICS.

Examples:

```lisp
(loop for (key) on (build-statistics) by #'cddr collect key)
=> (:BUILDS :MAX-CONCURRENT)
```

### build-synthdef

`(name &key (block-size (default-block-size)) (simd *simd*))`

Builds synthdef NAME for BLOCK-SIZE and returns the library's path,
<cache>/<hash>/synth.<ext> (or, if the hash was built in a batch, that
batch's library), and the hash as a second value. A cache hit
returns without building, so identical bodies under different names share
one build. It is one job of the build queue (see BUILD-SYNTHDEFS) and runs in
the calling thread, at low priority and on one thread; a failure signals
SYNTH-BUILD-ERROR with Odin's output. SIMD (default *SIMD*, which is T)
true emits SIMD code: a per-sample region of N >= 2 channels computes them
in #simd[W]f64 lanes (one with a delay line, a runtime loop or a local-feedback
only for a vector at least 32 wide inside one channel, see SYNTHDEF-REGIONS), and
stateless regions are vectorised across time (when *VECTORIZE-ACROSS-TIME*); NIL emits
every channel as scalar code. It is part of the hash, so the two builds are
cached apart; the output is the same, bit for bit. Reads the build environment
first (see REFRESH-BUILD-ENVIRONMENT).

Examples:

```lisp
(defsynth doc-gain ((amp 1/2)) (out 0 (* amp 3)))
(multiple-value-bind (library hash) (build-synthdef 'doc-gain :block-size 64)
  (list (and (probe-file library) t) (string= hash (synthdef-hash 'doc-gain 64))))
=> (T T)
```

### build-synthdefs

`(names &key (block-size (default-block-size)) (jobs (resolve-compile-jobs (profile-setting :compile-jobs))) split)`

Builds the synthdefs NAMES for BLOCK-SIZE and returns a list of (library
hash) in the order of NAMES. Names with one hash share one build. By
default, when two or more hashes are not cached they are built together, in
one batched library (%BUILD-BATCH), each under its own hash, so they share
its path. With SPLIT true, the uncached ones are instead dealt into (min
JOBS <their count>) batches, contiguous runs in the order of NAMES whose
sizes differ by at most one, built in parallel; a batch of one is a normal
single build. If a batch fails, its synthdefs are built one by one in
parallel instead (see BUILD-SYNTHDEFS-SEPARATELY): the ones that build are
cached and the failures are signalled together as SYNTH-BUILD-ERRORS, each
with its own error. A failed batch whose synthdefs all build on their own
is reported with the warning BATCHED-BUILD-FALLBACK. JOBS (default: the
:COMPILE-JOBS setting) is the limit on `odin build` runs in the whole
process, the number of batches SPLIT makes at most, and the size of the
fallback's thread pool. An error other than a build failure (a file error,
an error in lowering or emission) is not retried one by one. When the build
runs in the caller's thread (one batch), it propagates as it is. From split
batches built in threads, the first such error is signalled as an ERROR
naming its batch. Reads the build environment first (see
REFRESH-BUILD-ENVIRONMENT).

Examples:

```lisp
(defsynth doc-gain ((amp 1/2)) (out 0 (* amp 3)))
(defsynth doc-pair ((freq 220)) (out 0 (list (saw freq) (z1 (saw freq)))))
(let ((built (build-synthdefs '(doc-gain doc-pair) :block-size 64)))
  (list (length built)
        (every #'pathnamep (mapcar #'first built))
        (equal (mapcar #'second built)
               (list (synthdef-hash 'doc-gain 64) (synthdef-hash 'doc-pair 64)))))
=> (2 T T)
```

### decode-reply

`(octets)`

Decodes one reply message (a vector of octets) into a plist:

  (:type :ok       :request-id r)
  (:type :hello-ok :request-id r :client-id c :protocol-version v
                   :sample-rate f :block-size b :num-outputs n :output-latency l
                   :device-latency d :callback-period p)
  (:type :error    :request-id r :kind k :node-id n :message m)
  (:type :late     :request-id 0 :node-id n :late-by k)
  (:type :status-ok :request-id r :callbacks c :late-callbacks l
                    :likely-underruns u :worst-gap-ns g :oversized-callbacks o
                    :late-events e :late-notifications-dropped d)

KIND is one of :BAD-MESSAGE :PROTOCOL-VERSION :LOAD-FAILED :UNKNOWN-SYNTHDEF
:UNKNOWN-NODE :BAD-PARAM :NOT-OFFLINE :IO-ERROR :INVALID-ARGUMENT
:ARRAY-POOL-FULL :LOAD-CHECK-FAILED. Signals MALFORMED-MESSAGE.

Examples:

```lisp
(decode-reply (coerce '(16 0 0 0 100 0 0 0 5 0 0 0 0 0 0 0)
                      '(vector (unsigned-byte 8))))
=> (:TYPE :OK :REQUEST-ID 5)
```

### encode-command

`(type request-id &rest fields)`

Encodes a command as a simple (unsigned-byte 8) vector. TYPE is a code or
keyword; FIELDS are, in order:

  1 :hello          protocol-version
  2 :load-synthdef  entries: a non-empty list of (path descriptor display-name),
                    path a string or pathname, the others strings
  3 :new-node       node-id def-name time frac params [seed]
  4 :set-param      node-id time frac index value
  5 :free-node      node-id time frac
  6 :render         until path format (0 or :f32, 1 or :f64)
  7 :quit
  8 :status
  9 :set-seed       seed

PARAMS is a flat list of alternating parameter index and value, e.g. (0 220).
A VALUE (in PARAMS or SET-PARAM) is a real, sent as one value (count 1), or
a vector of reals, an array parameter's elements, sent as its length (the
count, at most 65535) and the elements: #(400 800) is count 2, #() count 0.
SEED, an (unsigned-byte 64), is NEW_NODE's random seed for the node, or
NIL (the default) for none, so the engine derives it from the global seed;
SET-SEED's is the global seed. TIME is in samples (-1 = as soon as
possible). Every f64 field (frac, value)
accepts any real and is converted to double-float. Conses only the vector
returned (and the UTF-8 octets of a string with a non-ASCII character).
Signals an error for an unknown TYPE, the wrong number of FIELDS or a field
out of range.

Examples:

```lisp
(encode-command :status 5)
=> #(16 0 0 0 8 0 0 0 5 0 0 0 0 0 0 0)
(length (encode-command :set-param 6 1001 -1 0 0 440))
=> 52
(length (encode-command :set-param 6 1001 -1 0 0 #(400 800 1200)))
=> 68
(length (encode-command :set-seed 7 42))
=> 24
```

### engine-status

`(&optional (server *server*))`

Asks SERVER's engine for its status (a STATUS round trip) and returns a
plist of counts, all integers:

  :CALLBACKS            device callbacks with at least one frame
  :LATE-CALLBACKS       callbacks more than 1.5 periods after the previous one
  :LIKELY-UNDERRUNS     times the frames delivered fell behind wall-clock time
                        x the sample rate by more than the device buffer
  :WORST-GAP-NS         the longest time between two callbacks, nanoseconds
  :OVERSIZED-CALLBACKS  callbacks asking for more frames than the engine's
                        block adapter holds (the excess was played as silence)
  :LATE-EVENTS          every late event the engine's RT thread detected,
                        including those whose notification was dropped
  :LATE-NOTIFICATIONS-DROPPED
                        late notifications the engine dropped: those dropped
                        because the RT thread's list of pending late reports
                        was full (the engine's Engine.late_dropped), plus
                        those dropped because the ring from the RT thread to
                        the control thread was full
                        (Control_Rt.late_reports_dropped)
  :LATE-NOTIFICATIONS-RECEIVED
                        :LATE notifications this client has received from
                        SERVER (counted by the receiver, before
                        *NOTIFICATION-HOOK* runs)

The fields are separate relaxed reads of the engine's counters, not one
snapshot: under load they can differ by what happens between the reads.
The first five are the device health estimates (miniaudio reports no
xruns); the null driver has no device and reports 0 for them. Waits up to 5
s for the reply (FUTURE-TIMEOUT); signals ENGINE-GONE if the engine is not
running. Called on SERVER's receiver thread (for example from
*NOTIFICATION-HOOK*) it signals an error at once, since that thread is the one
that would deliver the reply.

Examples (engine):

```lisp
(boot :driver :null)
(getf (engine-status) :late-events)
=> 0
(loop for (key) on (engine-status) by #'cddr collect key)
=> (:CALLBACKS :LATE-CALLBACKS :LIKELY-UNDERRUNS :WORST-GAP-NS :OVERSIZED-CALLBACKS :LATE-EVENTS :LATE-NOTIFICATIONS-DROPPED :LATE-NOTIFICATIONS-RECEIVED)
(quit)
```

### fail

`(future condition)`

Resolves FUTURE with CONDITION, which AWAIT then signals. Returns true if
this call resolved it, NIL if FUTURE was already resolved.

Examples:

```lisp
(let ((f (make-future)))
  (fail f (make-condition 'simple-error :format-control "refused"))
  (handler-case (await f) (error (c) (princ-to-string c))))
=> "refused"
```

### find-param-type

`(name)`

Returns the parameter type named NAME (a symbol, matched by name) as a
plist (:name :base :range :curve :units :default :description :convert),
or NIL when there is none (see DEFPARAM-TYPE). The range is in
double-floats, at its widest over the supported sample rates when it uses the
rate; :convert is the symbol naming the conversion ugen. A type with a range has
:clamp too, T or NIL, after those, and one whose range uses the sample rate then
has :range-form, the range as written (see RANGE-AT). For any other type those
keys are left out, so GETF gives NIL.

Examples:

```lisp
(getf (find-param-type 'freq) :range)
=> (20.0d0 20000.0d0)
(getf (find-param-type 'freq) :range-form)
=> (20 (MIN 20000 (:NYQUIST 0.98d0)))
(getf (find-param-type 'midinote) :base)
=> :INT
(getf (find-param-type 'midinote) :clamp)
=> T
(getf (find-param-type 'db) :convert)
=> NAMI::DB->AMP
(find-param-type 'no-such-type)
=> NIL
```

### free

`(node &key at (server *server*))`

Frees NODE at time AT (as for PLAY; NIL is the client's current time): it
outputs nothing from that sample on. Returns the command's future when it
sends the FREE. NODE's free time is the time of its earliest FREE. A FREE
scheduled at or after it, or called once it has passed (or once NODE was
dropped), does nothing and returns NIL: its goal is already met. An earlier
FREE is sent and becomes the free time. Signals UNKNOWN-NODE, before
anything is sent, if PLAY never started NODE on SERVER. Drops the nodes past
their free time first. If the send fails (COMMAND-RING-FULL, ENGINE-GONE),
NODE's free time is put back as it was and the error is signalled.

Examples (engine):

```lisp
(defsynth doc-tone ((freq 440) (amp 1/4)) (out 0 (* amp (sin-osc freq))))
(boot :driver :null)
(let ((n (play 'doc-tone :at 1)))
  (list (typep (free n :at 3) 'future)
        (typep (free n :at 2) 'future)
        (free n :at 5/2)))
=> (T T NIL)
(quit)
```

### fulfil

`(future value)`

Resolves FUTURE with VALUE, which AWAIT then returns. Returns true if this
call resolved it, NIL if FUTURE was already resolved (it keeps its first
result).

Examples:

```lisp
(let ((f (make-future)))
  (list (fulfil f :a) (fulfil f :b) (await f)))
=> (T NIL :A)
```

### future-done-p

`(future)`

Returns true once FUTURE has been fulfilled or failed, else NIL.

Examples:

```lisp
(let ((f (make-future)))
  (list (future-done-p f) (progn (fulfil f 1) (future-done-p f))))
=> (NIL T)
```

### future-request-id

`(instance)`

Returns the request ID of FUTURE, the one given to MAKE-FUTURE, or NIL.

Examples:

```lisp
(future-request-id (make-future 42))
=> 42
```

### ir-ranges

`(ir param-ranges)`

Returns the range of every node of IR, a vector by node id of RANGE
structures (NIL for an OUT node); read them with RANGE-LO, RANGE-HI and
RANGE-UNBOUNDED-SOURCE. IR is a graph IR (see SYNTHDEF-IR), or the name of
a synthdef, whose IR is analysed with what its compilation recorded: the
declared :OUTPUT-RANGE of each ugen call (see DEFUGEN), the ugen each state
variable belongs to and the source form of each node. A bare IR has none of
these, so a ugen's state is reported as (:feedback node). PARAM-RANGES is a
list of (name lo hi), NAME a symbol or string matched to a parameter's name
without regard to case, giving that parameter (or array parameter's
elements) the range [LO, HI] in place of its own; NIL uses the ranges
declared in the IR. Bounds are rounded outward (see ranges.lisp).

Examples:

```lisp
(defsynth doc-ranged ((amp :range (0 1)) (time 1)) (out 0 (* amp time)))
(range-unbounded-source (aref (ir-ranges 'doc-ranged nil) 2))
=> (:PARAM "time")
(let ((r (aref (ir-ranges 'doc-ranged '((time 0 5))) 2)))
  (list (range-lo r) (range-hi r) (range-unbounded-source r)))
=> (0.0d0 5.0d0 NIL)
```

### load-client-library

`nil`

Loads the client library from *CLIENT-LIBRARY-PATH* and looks up its
exports; returns the library's namestring. Called by BOOT; safe to call any
number of times. If *CLIENT-LIBRARY-PATH* now names another file, the old
library is unloaded and the new one loaded.

The library is loaded with :DONT-SAVE, so a saved image never records the
build machine's path (SBCL would try to reopen it at startup), and
CLIENT-LIBRARY-SAVE-HOOK clears the state before saving: the restarted image
loads the library afresh, from the then current path, at the next BOOT.

Signals an error when the library file is missing (run `make client`) or
lacks one of the client's symbols.

Examples:

```lisp
(stringp (load-client-library))
=> T
```

### load-synthdef-entries

`(entries &key (server *server*))`

Sends one LOAD_SYNTHDEF (protocol v3) for ENTRIES, a non-empty list of
(path descriptor display-name) strings (path may be a pathname), and returns
its future. The engine opens each library once, checks every entry (the
library opens, it holds a descriptor of that name, the display name is not
empty) and, only if all pass, binds every display name to its descriptor in
one step: a NEW-NODE sent after the reply (or even right after the LOAD, the
engine handles commands in order) sees all of them. If any entry fails
nothing is bound and the future signals one ENGINE-ERROR naming each failing
entry. For a compiled synthdef the descriptor is its hash.

The low-level protocol layer: it bypasses PLAY's rule (a node never starts
on a version the client has not successfully loaded on that server) and
does not update the client's record of loaded versions, which PLAY and
propagation rely on.

Examples (engine):

```lisp
(boot :driver :null)
(handler-case (await (load-synthdef-entries '(("/nonexistent/lib.so" "0123" "doc-missing"))))
  (engine-error (c) (engine-error-kind c)))
=> :INVALID-ARGUMENT
(quit)
```

### make-future

`(&optional request-id)`

Returns a new pending FUTURE for the command with REQUEST-ID (default NIL).

Examples:

```lisp
(future-done-p (make-future 1))
=> NIL
```

### now

`(&optional (server *server*))`

The current speaker time in seconds on the session timeline, from the
engine's timing record (see TIMING-NOW-SECONDS): the render sample being
heard now plus the output latency. An event scheduled at (+ (NOW) d) is heard
d seconds later. With the offline :NULL driver there is no wall clock: NOW is
the render position, and it advances only by rendering. On a real device
the record follows the jitter of the callback time the engine stamps from, so
NOW is held at the last value it returned (see NOW-AT): it never steps back,
though it may pause for a moment when the record does. L is nominal: the true
render-to-speaker delay of a block is count + D (count, the frames ahead of
it in its callback, is up to the callback size - 1). Reads the record under
SERVER-TIMING-LOCK, so it never waits for a sender (a full command ring holds
SERVER-SEND-LOCK). Returns a double-float; signals an error when no server
is running.

Examples (engine):

```lisp
(boot :driver :null)
(now)
=> 0.0d0
(quit)
```

### play

`(name &key at args seed (server *server*))`

Starts a node of synthdef NAME at time AT (seconds, (SAMPLES n), or NIL
for as soon as possible) and returns its node id. ARGS is a plist of
parameter names and numbers, e.g. (:freq 440 :amp 0.1), or vectors for
array parameters, e.g. (:freqs #(400 800 1200)); the others keep their
defaults. The synthdef is built for the server's block size and
loaded first if needed (awaiting the load), after reading the build
environment. A play that needs neither (this version of the synthdef is
loaded on SERVER, and the build environment has not been read differently
since) does no file-system, hashing or ASDF work: its hash is remembered
per synthdef version and block size (see REFRESH-BUILD-ENVIRONMENT for when
a change to the environment takes effect). Signals UNKNOWN-PARAM, before
anything is sent, for a name the synthdef does not have, and
PARAM-TYPE-ERROR for a value its parameter's kind does not take: an :int
takes an integer or a float with no fractional part that fits in an i64
(60d0 is sent as 60), a :bool T or NIL (sent as 1 or 0), an :enum one of its
members (sent as its index), an array a vector of at most its :max reals
(its current length becomes the vector's) and an f64 any real. A number outside
its parameter's range is sent unchanged, and the synth clamps it unless the
parameter is :CLAMP NIL (see DEFSYNTH). If the LOAD fails, no node is started
and nothing more is sent: it signals SYNTHDEF-LOAD-REFUSED if the engine
rejected the LOAD (STABILITY-CHECK-FAILED, a kind of it, if one of the
synthdef's stability checks failed at the server's sample rate), else the
timeout (FUTURE-TIMEOUT) or connection error (ENGINE-GONE, ...). Either way no
loaded version is recorded for the synthdef on SERVER, so the next PLAY sends
the LOAD again: a node started by PLAY never runs a version the client has not
successfully loaded on that server. Signals an error when no server is running.

SEED, an (unsigned-byte 64), is the node's random seed, used as it is;
with NIL (the default) the engine derives it from the global seed (see
SET-RANDOM-SEED) and the node ID. Anything else is a TYPE-ERROR naming
SEED, before anything is sent.

The client remembers the node's synthdef, for SET-PARAM, until the node's
free time (see FREE) has passed; PLAY first drops the nodes whose free time
has, so the table holds only nodes not yet past it. If the NEW_NODE send
fails, the node is forgotten and the error is signalled.

Examples (engine):

```lisp
(defsynth doc-tone ((freq 440) (amp 1/4)) (out 0 (* amp (sin-osc freq))))
(boot :driver :null)
(let ((n (play 'doc-tone :at (+ (now) 1/10) :args '(:freq 220))))
  (typep (free n :at (+ (now) 6/10)) 'future))
=> T
(quit)
```

### profile-setting

`(key &optional (server *server*))`

The value of setting KEY for SERVER's profile with its overrides, else for
*DEFAULT-PROFILE* with *PROFILE-OVERRIDES*. An unknown KEY is an error naming
the valid settings. With no live server, *PROFILE-OVERRIDES* is checked as
BOOT checks :overrides: an unknown setting, or a value of the wrong type, is
an error naming that setting.

Examples:

```lisp
(let ((*server* nil) (*default-profile* :live) (*profile-overrides* '()))
  (profile-setting :propagate))
=> :AUTO
```

Examples (engine):

```lisp
(boot :driver :null :profile :installation :overrides '(:compile-jobs 1))
(list (profile-setting :propagate) (profile-setting :compile-jobs))
=> (:EXPLICIT 1)
(quit)
```

### propagate-ugen

`(name)`

Compiles again every ugen and synthdef that uses ugen NAME (a symbol,
matched by name), directly or through other ugens, builds the synthdefs and,
only if every one succeeds, replaces them all in their registries at once
and sends each server where any of them is loaded one LOAD_SYNTHDEF with an
entry for each of those. If any fails nothing changes, and it signals
UGEN-PROPAGATION-ERROR listing every failure with its error and call sites.
Nodes already running keep their code; new nodes use the new one. The LOADs
follow the switch: every server is tried, and if any LOAD fails (rejected,
timed out or unreachable), the change stays installed and the warning
PROPAGATION-LOAD-FAILED names those servers with their errors. On such a
server the next PLAY of one of them retries the LOAD, and if it fails again
signals an error (SYNTHDEF-LOAD-REFUSED for a rejection, else the timeout or
connection error) without starting a node. Generated
test wrappers (UGEN-TEST-SYNTHDEF) that use NAME are dropped, not compiled
again; the next one is made from the new ugen. What
DEFUGEN does by itself under the profile setting :PROPAGATE :AUTO; under
:EXPLICIT (the :INSTALLATION profile), call it after redefining NAME.
The :PROPAGATE setting used is that of *SERVER*'s profile (PROFILE-SETTING,
or *DEFAULT-PROFILE* with no server); a propagation loads the new synthdefs
on every live server where any of them is loaded, whatever that server's
profile.
Returns NAME's symbol; signals an error when no ugen NAME is defined.

Examples:

```lisp
(defugen doc-double (x) (* 2 x))
(defsynth doc-doubled ((freq 100)) (out 0 (doc-double (sin-osc freq))))
(let ((*server* nil) (*default-profile* :installation))
  (defugen doc-double (x) (+ x x))
  (propagate-ugen 'doc-double))
=> DOC-DOUBLE
```

### quit

`(&optional (server *server*))`

Asks SERVER's engine to quit and waits for it to exit (killing it after
2 s), then detaches; sets *SERVER* to NIL when it was SERVER. Returns NIL.
Idempotent, and safe after the engine has died.

Examples (engine):

```lisp
(let ((server (boot :driver :null)))
  (list (quit) (server-alive-p server) *server*))
=> (NIL NIL NIL)
```

### range-at

`(range sample-rate)`

Returns the bounds that RANGE, a parameter's or ugen input's range as
written, has at SAMPLE-RATE, as two values: the low and the high one, both
double-floats, the same to the last bit as the ones the synth computes when it
loads. RANGE is (lo hi), each a number, or an expression of numbers and
(SAMPLE-RATE) with +, -, *, /, MIN and MAX; (:NYQUIST F) is short for (* F 1/2
(SAMPLE-RATE)). Where the low bound is above the high one, the high one is the
low one. Below +MIN-SAMPLE-RATE+ or above +MAX-SAMPLE-RATE+, the bounds are the
ones at that rate. Signals an error when RANGE is no range, or a bound divides
by 0, overflows or underflows at that rate. SYNTHDEF-PARAM-INFO gives a
parameter's range as written, as :RANGE-FORM.

Examples:

```lisp
(multiple-value-list (range-at '(20 (min 20000 (:nyquist 98/100))) 48000))
=> (20.0d0 20000.0d0)
(multiple-value-list (range-at '(20 (min 20000 (:nyquist 98/100))) 22050))
=> (20.0d0 10804.5d0)
(multiple-value-list (range-at '(0 (/ 480 (sample-rate))) 96000))
=> (0.0d0 0.005d0)
```

### range-hi

`(r)`

Returns the upper bound of the RANGE R, a double-float. When
RANGE-UNBOUNDED-SOURCE of R is NIL, every value of the node is at most
this (in a body that uses (SAMPLE-RATE), at a rate from +MIN-SAMPLE-RATE+ to
+MAX-SAMPLE-RATE+); otherwise it is only what the analysis derived (possibly
positive infinity) and guarantees nothing: the node may take larger values, an
infinity or NaN.

Examples:

```lisp
(defsynth doc-ranged ((amp :range (0 1))) (out 0 (* amp 3)))
(range-hi (aref (ir-ranges 'doc-ranged nil) 2))
=> 3.0d0
```

### range-lo

`(r)`

Returns the lower bound of the RANGE R, a double-float. When
RANGE-UNBOUNDED-SOURCE of R is NIL, every value of the node is at least
this (in a body that uses (SAMPLE-RATE), at a rate from +MIN-SAMPLE-RATE+ to
+MAX-SAMPLE-RATE+); otherwise it is only what the analysis derived (possibly
negative infinity) and guarantees nothing: the node may take smaller values, an
infinity or NaN.

Examples:

```lisp
(defsynth doc-ranged ((amp :range (0 1))) (out 0 (* amp 3)))
(range-lo (aref (ir-ranges 'doc-ranged nil) 2))
=> 0.0d0
```

### range-unbounded-source

`(r)`

Returns NIL when the RANGE R is bounded (its bounds are finite, every
value of the node lies within them and none is NaN; in a body that uses
(SAMPLE-RATE), at a rate from +MIN-SAMPLE-RATE+ to +MAX-SAMPLE-RATE+), else a
plist naming why it is not: (:param name) for a parameter with no range,
(:input k), (:state ugen) for a ugen's state, (:feedback form),
(:division form) for a division by a range holding 0, (:function f form)
for sqrt, log or tan outside their bounded domain, (:overflow form), or
(:newton form) for the value of a SOLVE-NEWTON.
FORM is the source form that made the node.

Examples:

```lisp
(defsynth doc-ranged ((amp :range (0 1)) (time 1)) (out 0 (* amp time)))
(range-unbounded-source (aref (ir-ranges 'doc-ranged nil) 0))
=> NIL
(range-unbounded-source (aref (ir-ranges 'doc-ranged nil) 2))
=> (:PARAM "time")
```

### refresh-build-environment

`nil`

Reads the build environment again now: the Odin flags file, the Odin path
and version, and the cache directory. It always runs `odin version` again,
even when the executable looks unchanged (the automatic reads ask it again
only when the executable's path, inode, size or times change). Returns it as
a plist (:FLAGS-FILE :FLAGS :ODIN-PATH :ODIN-VERSION :CACHE-DIRECTORY).

It is otherwise read only when a synthdef is defined or built (by
BUILD-SYNTHDEF, BUILD-SYNTHDEFS, or a PLAY that has to build) and when a
server boots: a PLAY that needs no build uses the snapshot taken then, so a
change made in between (an edited flags file, another Odin) takes effect at
the next of those or at this call; until then plays keep the version
already loaded. A synthdef whose hash changes is built and loaded again at
its next PLAY.

A snapshot read while *ODIN-PATH* or *ODIN-FLAGS-FILE* is bound with LET
serves that binding only.

After editing tools/odin-flags-<os>, (refresh-build-environment) makes the
next PLAY of a synthdef build it with the new flags.

Examples:

```lisp
(loop for (key) on (refresh-build-environment) by #'cddr collect key)
=> (:FLAGS-FILE :FLAGS :ODIN-PATH :ODIN-VERSION :CACHE-DIRECTORY)
(stringp (getf (refresh-build-environment) :odin-version))
=> T
```

### render-offline

`(thunk path &key (duration 1) (sample-rate 48000) (block-size 64) (format :f64) (seed 0))`

Boots an engine with the offline :NULL driver, calls THUNK with *SERVER*
bound to it (THUNK schedules with absolute times, e.g. PLAY with :AT),
renders DURATION (seconds, or (SAMPLES n)) from time 0 to the WAV file PATH
in FORMAT (:F32 or :F64), awaits the render, quits the engine and returns
PATH. The global *SERVER* is left as it was. The WAV file has one channel
per engine output (2). SEED, an (unsigned-byte 64), 0 by default, is the
global random seed of the engine it boots, whatever the seed of a live
server: give (SERVER-SEED) to use the live session's. Signals a TYPE-ERROR
naming SEED for anything else, before an engine starts.

Examples (engine):

```lisp
(defsynth doc-tone ((freq 440) (amp 1/4)) (out 0 (* amp (sin-osc freq))))
(let ((path (render-offline (lambda ()
                              (let ((n (play 'doc-tone :at 0)))
                                (free n :at 1/2)))
                            (merge-pathnames "build/doc-render-offline.wav" (repository-root))
                            :duration 1)))
  (with-open-file (s path :element-type '(unsigned-byte 8))
    (file-length s)))
=> 768056

;; With the seed of the live session, for its random ugens:
(boot :driver :null :seed 42)
(defsynth doc-hiss () (out 0 (* 1/10 (white-noise))))
(let ((path (merge-pathnames "build/doc-render-seed.wav" (repository-root))))
  (equal path (render-offline (lambda () (play 'doc-hiss :at 0)) path
                              :duration 1/10 :seed (server-seed))))
=> T
(quit)
```

### repository-root

`nil`

Returns the repository directory, a pathname: the parent of the directory
holding nami-engine.asd. The default engine, library and build paths are
relative to it. It is looked up once per process, through ASDF (which reads
the file system), and again when a saved image starts or the system is
loaded again.

Examples:

```lisp
(uiop:directory-pathname-p (repository-root))
=> T
(and (probe-file (merge-pathnames "lisp/nami-engine.asd" (repository-root))) t)
=> T
```

### reset-build-statistics

`nil`

Resets the :MAX-CONCURRENT of BUILD-STATISTICS to the number of builds
running now. Returns NIL.

Examples:

```lisp
(progn (reset-build-statistics) (getf (build-statistics) :max-concurrent))
=> 0
```

### resolve-compile-jobs

`(setting &key (cores (available-cpu-count)) (audio-threads 1))`

The number of concurrent builds for the :COMPILE-JOBS SETTING. :AUTO is 1
when CORES is at most 4, else (max 1 (min 8 (- cores audio-threads 2))): a
machine with few cores keeps them for audio. An integer is used as given
(at least 1); anything else is an error.

Examples:

```lisp
(resolve-compile-jobs :auto :cores 4)
=> 1
(resolve-compile-jobs :auto :cores 12)
=> 8
(resolve-compile-jobs 3)
=> 3
```

### sample-time-n

`(instance)`

Returns the sample number (an integer) of INSTANCE, an exact sample time (a
SAMPLE-TIME) made by SAMPLES. Signals a TYPE-ERROR for anything else.

Examples:

```lisp
(sample-time-n (samples 96))
=> 96
(flet ((frames (time sample-rate)
         (if (typep time 'sample-time)
             (sample-time-n time)
             (round (* time sample-rate)))))
  (list (frames (samples 96) 48000) (frames 1/2 48000)))
=> (96 24000)
```

### samples

`(n)`

Returns the exact sample time N (an integer): the engine's render
position N, with no sub-sample fraction. PLAY, SET-PARAM and FREE take it as
a time; it prints as #<SAMPLES n>.

Examples:

```lisp
(samples 96)
=> #<SAMPLES 96>
```

Examples (engine):

```lisp
(defsynth doc-tone ((freq 440) (amp 1/4)) (out 0 (* amp (sin-osc freq))))
(boot :driver :null)
(integerp (play 'doc-tone :at (samples 96)))
=> T
(quit)
```

### send-command

`(server type &rest fields)`

Encodes and sends a command (see ENCODE-COMMAND for TYPE and FIELDS) and
returns its future. While the command ring is full, retries every 1 ms for up
to 2 s, then signals COMMAND-RING-FULL. Signals ENGINE-GONE if the engine is
not running.

The low-level protocol layer: a NEW_NODE or LOAD_SYNTHDEF sent with it
bypasses PLAY's rule (a node never starts on a version the client has not
successfully loaded on that server) and does not update the client's record
of loaded versions (nodes.lisp).

Examples (engine):

```lisp
(boot :driver :null)
(getf (await (send-command *server* :status)) :late-events)
=> 0
(quit)
```

### server-alive-p

`(server)`

Returns true while SERVER's engine is running and attached, else NIL.

Examples (engine):

```lisp
(let ((server (boot :driver :null)))
  (list (server-alive-p server) (progn (quit) (server-alive-p server))))
=> (T NIL)
```

### server-block-size

`(instance)`

Returns the block size of SERVER's engine in frames, as reported at
HELLO.

Examples (engine):

```lisp
(server-block-size (boot :driver :null :block-size 128))
=> 128
(quit)
```

### server-callback-period

`(instance)`

The callback period of SERVER's audio device, in frames at the engine's
sample rate, as reported at HELLO. The null driver reports 0 unless SERVER
was booted with :REPORT-PERIOD. When the device reports no period, the block
size is reported instead (the engine warns at boot); :REPORT-PERIOD :NONE
makes the null driver take that path.

Examples (engine):

```lisp
(server-callback-period (boot :driver :null :report-period 256))
=> 256
(quit)
(server-callback-period (boot :driver :null :report-period :none))
=> 64
(quit)
```

### server-client-id

`(instance)`

Returns the ID the engine gave SERVER's client at HELLO, an integer.

Examples (engine):

```lisp
(integerp (server-client-id (boot :driver :null)))
=> T
(quit)
```

### server-device-latency

`(instance)`

The device latency D of SERVER's engine, in frames at the engine's
sample rate, as reported at HELLO: from the callback's entry until its first
frame is heard. The null driver reports 0 unless SERVER was booted with
:REPORT-LATENCY.

Examples (engine):

```lisp
(server-device-latency (boot :driver :null :report-latency 512))
=> 512
(quit)
```

### server-num-outputs

`(instance)`

Returns the number of output channels of SERVER's engine, as reported
at HELLO.

Examples (engine):

```lisp
(server-num-outputs (boot :driver :null :outputs 4))
=> 4
(quit)
```

### server-output-latency

`(instance)`

Returns the output latency L of SERVER's engine in frames, as reported
at HELLO: the engine renders an event scheduled for speaker time t at render
time t - L. (SAMPLES n) times are render positions, so the client adds L to
them. The null driver reports 0.

Examples (engine):

```lisp
(server-output-latency (boot :driver :null))
=> 0
(quit)
```

### server-process

`(instance)`

Returns the engine process of SERVER, a UIOP process-info object.

Examples (engine):

```lisp
(uiop:process-alive-p (server-process (boot :driver :null)))
=> T
(quit)
```

### server-required-lead

`(&optional (server *server*))`

The lead an event needs, in frames: SERVER's device latency D plus one
callback period (SERVER-DEVICE-LATENCY plus SERVER-CALLBACK-PERIOD, both from
HELLO). An event sent later than its onset minus this lead is late. Unlike
this function, SERVER-DEVICE-LATENCY and SERVER-CALLBACK-PERIOD take the
server explicitly (they are accessors of SERVER).

Examples (engine):

```lisp
(boot :driver :null :report-latency 512 :report-period 256)
(server-required-lead)
=> 768
(quit)
```

### server-sample-rate

`(instance)`

Returns the sample rate of SERVER's engine in Hz, a double-float, as
reported at HELLO.

Examples (engine):

```lisp
(server-sample-rate (boot :driver :null :sample-rate 44100))
=> 44100.0d0
(quit)
```

### server-seed

`(&key (server *server*))`

SERVER's global random seed, an (unsigned-byte 64), as the client last
set it: 0 after a plain BOOT, BOOT's :SEED, or the last SET-RANDOM-SEED.
The pattern player takes it as its session seed, so patterns and synths
share one seed. Signals an error when no server is running.

Examples (engine):

```lisp
(boot :driver :null)
(server-seed)
=> 0
(quit)
```

### server-shm-name

`(instance)`

Returns the name of SERVER's shared-memory region, a string starting
with "/nmi-", which BOOT passed to the engine.

Examples (engine):

```lisp
(subseq (server-shm-name (boot :driver :null)) 0 5)
=> "/nmi-"
(quit)
```

### server-socket-path

`(instance)`

Returns the path of the socket SERVER's engine reported in its READY
line, a string; the client library attaches through it.

Examples (engine):

```lisp
(stringp (server-socket-path (boot :driver :null)))
=> T
(quit)
```

### set-param

`(node param value &key at (server *server*))`

Sets parameter PARAM (a keyword, matched by name) of NODE to VALUE at time
AT (as for PLAY; NIL is the client's current time). Returns the command's
future. Signals UNKNOWN-PARAM, before anything is sent, for a name NODE's
synthdef does not have, and PARAM-TYPE-ERROR for a value of the wrong kind
(see PLAY). Signals UNKNOWN-NODE, before anything is sent, if
PLAY never started NODE on SERVER, if AT is at or after NODE's free time
(the time its earliest FREE is scheduled for), or if that free time has
passed, however AT is scheduled. Drops the nodes past their free time first.

Examples (engine):

```lisp
(defsynth doc-tone ((freq 440) (amp 1/4)) (out 0 (* amp (sin-osc freq))))
(boot :driver :null)
(let ((n (play 'doc-tone :at 1)))
  (free n :at 2)
  (list (typep (set-param n :freq 330 :at 3/2) 'future)
        (handler-case (set-param n :freq 330 :at 2)
          (unknown-node () :refused))))
=> (T :REFUSED)
(quit)
```

### set-random-seed

`(n &key (server *server*))`

Sets SERVER's global random seed to N, an (unsigned-byte 64), and
returns N. It applies to nodes whose PLAY the engine receives after it:
each seeds its random ugens from N and its node ID (or from the :SEED given
to PLAY), so a score renders the same numbers on every run until the seed
changes. Nodes already running, and one already scheduled for a later time,
keep the seed they were given. Waits up to 5 s for the engine's reply.
Signals a TYPE-ERROR naming N for anything but an (unsigned-byte 64), such
as -1, 2^64 or 1.5, before anything is sent: the seed stays as it was.
Signals an error when no server is running. If the reply doesn't come in time the wait's error is
signalled and the engine may or may not have taken N, while SERVER-SEED
still returns the old seed: call SET-RANDOM-SEED again.

Examples (engine):

```lisp
(boot :driver :null)
(set-random-seed 1234)
=> 1234
(server-seed)
=> 1234
(quit)
```

### shared-library-extension

`nil`

Returns the file extension of shared libraries on this platform:
"dylib" on macOS, else "so".

Examples:

```lisp
(if (member (shared-library-extension) '("dylib" "so") :test #'string=) t nil)
=> T
```

### synthdef-dependencies

`(name)`

Returns the ugens synthdef NAME uses (symbols, sorted by name): the ones
it calls and, transitively, the ones they call, as it was last compiled.
Redefining any of them recompiles it (see DEFUGEN). A fresh list.

Examples:

```lisp
(defsynth doc-pair ((freq 220)) (out 0 (list (saw freq) (z1 (saw freq)))))
(synthdef-dependencies 'doc-pair)
=> (NAMI::SAW)
```

### synthdef-graphviz

`(name &optional (stream *standard-output*))`

Writes a Graphviz DOT digraph of the graph IR of synthdef NAME to STREAM,
for debugging, and returns NIL. There is one node line per live node of the
IR (the nodes that can reach an output, the set the emitter compiles; an
unread sample node is left out), labelled with its id, op, width and rate
class, and one edge from each operand to the node that reads it. Each region
(see SYNTHDEF-REGIONS) is a cluster labelled with its kind, holding its
nodes, :input nodes included; the other nodes are at top level. Nodes are in
id order, so the output is the same on every call.

  (defsynth tone ((freq 220d0)) (out 0 (* 0.1d0 (lf-saw freq))))
  (synthdef-graphviz 'tone)
  ;; digraph "tone" {
  ;;   node [shape=box];
  ;;   subgraph cluster_0 {
  ;;     label="region 0: per-sample";
  ;;     "n3" [label="3 :FB-VAR\nw1 sample"];
  ;;     ...
  ;;   }
  ;;   "n0" [label="0 :PARAM 0 \"freq\" 220.0\nw1 block"];
  ;;   ...
  ;;   "n0" -> "n9";
  ;;   ...
  ;; }

Examples:

```lisp
(defsynth doc-gain ((amp 1/2)) (out 0 (* amp 3)))
(let ((dot (with-output-to-string (s) (synthdef-graphviz 'doc-gain s))))
  (list (search "digraph \"doc-gain\" {" dot)
        (and (search ":PARAM 0 \\\"amp\\\"" dot) t)
        (and (search " -> " dot) t)))
=> (0 T T)
```

### synthdef-hash

`(name block-size)`

The content hash of synthdef NAME built for BLOCK-SIZE: lowercase hex
SHA-256 of its graph IR, which of its state is a vector inside one channel (as
that of saw and pulse is), the fingerprint (version, inputs and body) of every
ugen it inlines, *COMPILER-VERSION*,
*VECTORIZE-ACROSS-TIME*, *SIMD* (the :simd build option), the ABI version, the Odin
version, the flags file, the block size and the target. The name is not
part of it, so identical bodies under different names have one hash. The
Odin version and flags file are those of the current build environment
(see REFRESH-BUILD-ENVIRONMENT).

Examples:

```lisp
(defsynth doc-gain ((amp 1/2)) (out 0 (* amp 3)))
(length (synthdef-hash 'doc-gain 64))
=> 64
(defsynth doc-gain-2 ((amp 1/2)) (out 0 (* amp 3)))
(string= (synthdef-hash 'doc-gain 64) (synthdef-hash 'doc-gain-2 64))
=> T
(string= (synthdef-hash 'doc-gain 64) (synthdef-hash 'doc-gain 128))
=> NIL
```

### synthdef-ir

`(name)`

Returns the graph IR of synthdef NAME: a list of nodes (id op . operands)
in topological order (see graph.lisp), the operands of an operation being
the ids of the nodes it reads.

Examples:

```lisp
(defsynth doc-gain ((amp 1/2)) (out 0 (* amp 3)))
(synthdef-ir 'doc-gain)
=> ((0 :PARAM 0 "amp" 0.5d0) (1 :CONST 3.0d0) (2 :* 0 1) (3 :OUT 0 2))
```

### synthdef-num-outputs

`(name)`

Returns the number of output channels of synthdef NAME: the widths of its
OUT signals, summed.

Examples:

```lisp
(defsynth doc-tone ((freq 440) (amp 1/4)) (out 0 (* amp (sin-osc freq))))
(synthdef-num-outputs 'doc-tone)
=> 1
```

### synthdef-param-info

`(name)`

Returns synthdef NAME's parameters in index order, each a plist (:name
:index :kind :type :default :range :curve :units :description), with :clamp too
for an :f64 or :int with a range, then :range-form for a range that uses the
sample rate, :members for an :enum, and :max and :element for an :array. NAME
is the library's parameter name (a lowercase string); KIND is :f64, :int, :bool,
:enum or :array; TYPE is the parameter type's symbol (see DEFPARAM-TYPE), or
NIL; DEFAULT is a double-float for :f64, an integer for :int, T or NIL for
:bool, the member for :enum and a vector for :array (doubles, or integers for an
integer element type); RANGE is (lo hi) in double-floats or NIL ((0 1) for
:bool, (0 n-1) for an :enum of n members, which are sent as their indices; NIL
for :array). A range that uses the sample rate is there at its widest over the
supported rates, and RANGE-FORM is that range as written; for its bounds at a
rate see RANGE-AT. For any other range the key is left out, so GETF gives NIL.
CLAMP is T for a parameter that the synth clamps to its range, or NIL for one
declared :CLAMP NIL; for any other parameter the key is left out (a :bool or an
:enum has no choice: it is always clamped). MAX is an array's most elements and
ELEMENT its element type (:f64, or an integer type such as :i32). CURVE, UNITS
and DESCRIPTION are the metadata that stays in Lisp.

Examples:

```lisp
(defsynth doc-pad ((freq :type freq) (level :type db :default -12) (wave :type (:enum :sine :saw)))
  (out 0 (* level (select (= wave 0) (sin-osc freq) (saw freq)))))
(mapcar (lambda (p) (getf p :kind)) (synthdef-param-info 'doc-pad))
=> (:F64 :F64 :ENUM)
(first (synthdef-param-info 'doc-pad))
=> (:NAME "freq" :INDEX 0 :KIND :F64 :TYPE NAMI::FREQ :DEFAULT 440.0d0 :RANGE (20.0d0 20000.0d0) :CURVE :EXP :UNITS "Hz" :DESCRIPTION NIL :CLAMP T :RANGE-FORM (20 (MIN 20000 (:NYQUIST 0.98d0))))
(getf (third (synthdef-param-info 'doc-pad)) :members)
=> (:SINE :SAW)
(defsynth doc-chord ((freqs :type (array :max 16) :default #(400 800 1200)))
  (out 0 (* 1/4 (mix (sin-osc (channels freqs))))))
(first (synthdef-param-info 'doc-chord))
=> (:NAME "freqs" :INDEX 0 :KIND :ARRAY :TYPE NIL :DEFAULT #(400.0d0 800.0d0 1200.0d0) :RANGE NIL :CURVE NIL :UNITS NIL :DESCRIPTION NIL :MAX 16 :ELEMENT :F64)
```

### synthdef-params

`(name)`

Returns synthdef NAME's parameters in index order, as a list of (name
default): the library's parameter name (a lowercase string) and the
double-float default.

Examples:

```lisp
(defsynth doc-tone ((freq 440) (amp 1/4)) (out 0 (* amp (sin-osc freq))))
(synthdef-params 'doc-tone)
=> (("freq" 440.0d0) ("amp" 0.25d0))
```

### synthdef-regions

`(name)`

The regions of synthdef NAME: a list of (:kind k :nodes (id ...) :width
w), one per connected component of its :sample nodes (graph IR ids, in IR
order), ordered by first node. K is :per-sample when the region holds a
node with state (z1, fb, a delay line or a ugen's state variable), :chunked
when its only state is that of local-feedback forms, else :vector; W is its
widest node's width. Each region is emitted as one fused loop; a :vector
region is vectorised across time (see *VECTORIZE-ACROSS-TIME*), a :chunked
one too, in chunks of at most the local-feedback's delay, and a :per-sample
region of width 2 or more across its channels (see *SIMD*). A region with a
delay line has :DELAY T beside the others, one with a runtime loop :LOOP T and one
with a local-feedback :CHUNKS T: these are computed across their channels only
when they also have :INNER T, that is, when W is the width of a vector that a ugen
keeps inside one channel, as SAW does, rather than the number of channels, and W is
at least 32.

Examples:

```lisp
(defsynth doc-pair ((freq 220)) (out 0 (list (lf-saw freq) (z1 (lf-saw freq)))))
(mapcar (lambda (region) (list (getf region :kind) (getf region :width)))
        (synthdef-regions 'doc-pair))
=> ((:PER-SAMPLE 1))
(defsynth doc-gain ((amp 1/2)) (out 0 (* amp 3)))
(synthdef-regions 'doc-gain)
=> NIL
(defsynth doc-ringing ((x 1/4)) (out 0 (local-feedback (y :delay 37) (+ x (* 1/2 y)))))
(mapcar (lambda (region) (list (getf region :kind) (getf region :chunks)))
        (synthdef-regions 'doc-ringing))
=> ((:CHUNKED T))
```

### synthdef-value-range

`(name form)`

Returns the range of FORM's value evaluated as in the body of synthdef
NAME, with its parameters, as three values: the lower and upper bounds
(double-floats, possibly infinite) and NIL when the value is bounded, else
the plist naming the source of its unboundedness (see
RANGE-UNBOUNDED-SOURCE). A value of several channels gives the hull of
its channels. FORM is compiled into a scratch graph, as a DEFSYNTH body
form other than OUT is; it signals SYNTH-COMPILE-ERROR as that would. The
synthdef is not changed.

Examples:

```lisp
(defsynth doc-ranged ((a :range (0 10)) (time 1)) (out 0 a))
(multiple-value-list (synthdef-value-range 'doc-ranged '(* (+ a 1) 2)))
=> (2.0d0 22.0d0 NIL)
(multiple-value-list (synthdef-value-range 'doc-ranged '(lf-saw (* a 100))))
=> (-1.0d0 1.0d0 NIL)
(third (multiple-value-list (synthdef-value-range 'doc-ranged '(/ 1 a))))
=> (:DIVISION (/ 1 A))
(third (multiple-value-list (synthdef-value-range 'doc-ranged '(lpf (saw 220) 1000))))
=> (:STATE NAMI::LPF)
```

### ugen-metadata

`(name)`

A plist describing ugen NAME (a symbol, matched by name), or NIL: :NAME
:INPUTS (each (name :range :default :units :expand), :RANGE in double-floats,
at its widest over the supported sample rates when it uses the rate, and then
the range as written follows as :RANGE-FORM; then :TYPE or :WIDTH when
declared, and :ALIGN NIL when declared so; a literal input has :ONE-OF, its
values, and :DEFAULT only when it has one, as NIL may be a value) :STATE
(the state variables' names) :TEMPLATE (the IR template with every input one
channel wide, or as wide as the :WIDTH it declares, see TEMPLATE-FORM; NIL for
a ugen whose :EXPAND NIL input declares no :WIDTH and must be wider; a literal
input is its default there, or its first value when it has none) :REFERENCE
:LATENCY :MIN-BLOCK-SIZE :CHARACTERISTIC :MAX-OUTPUT :DESCRIPTION :VERSION
:LIBM (the libm functions the template calls, in order of first use)
:OUTPUT-RANGE (NIL, or the declared (lo hi) in double-floats; see DEFUGEN). An
input's range says what the ugen accepts; a call's argument is not clamped to it,
so no input has the :CLAMP of a parameter (SYNTHDEF-PARAM-INFO).

Examples:

```lisp
(getf (ugen-metadata 'lpf) :characteristic)
=> (:CUTOFF NAMI::FREQ)
(getf (ugen-metadata 'lf-saw) :output-range)
=> (-1.0d0 1.0d0)
(first (getf (ugen-metadata 'lf-saw) :inputs))
=> (NAMI::FREQ :RANGE (0.0d0 96000.0d0) :DEFAULT 440.0d0 :UNITS "Hz" :EXPAND T :RANGE-FORM (0 (:NYQUIST 1)))
(defugen doc-sign ((of :one-of (:plus :minus) :default :plus) x)
  (if (eq of :plus) x (- x)))
(first (getf (ugen-metadata 'doc-sign) :inputs))
=> (OF :RANGE NIL :DEFAULT :PLUS :UNITS NIL :EXPAND NIL :ONE-OF (:PLUS :MINUS))
(ugen-metadata 'no-such-ugen)
=> NIL
```

### ugen-test-synthdef

`(ugen-name &key (block-size 64) (width 1) (simd *simd*) input-widths literals)`

Defines and builds (for BLOCK-SIZE, with BUILD-SYNTHDEF's SIMD) the test
wrapper of ugen UGEN-NAME (a symbol, matched by name), of WIDTH lanes (see
the file comment). Returns (values synthdef-name library-path hash). The build
is cached by content hash like any synthdef's. The wrapper is made afresh
on each call; redefining a ugen it uses drops it from the registry (it is
not a dependent; see propagate.lisp). The wrapper has a parameter for each
ranged input, named like it, and reads each unranged input from the
harness's input channels. It writes all the ugen's output channels, lane by
lane.

An input declared :expand nil gets the channels its :width declares, else its
width in INPUT-WIDTHS, a plist from input name to width, else 1. A ranged one
N channels wide, N above 1, is the parameters NAME/0 to NAME/N-1. It is an
error for INPUT-WIDTHS to name any other input, or to give a width that
differs from the declared one.

A literal input (DEFUGEN's :ONE-OF) has the value LITERALS gives it, a plist
from input name to value, as in (:mode :x4), else its default, else the first of
its values; it is no parameter of the wrapper. Any other name or value in
LITERALS is an error.

Examples:

```lisp
(multiple-value-bind (name library) (ugen-test-synthdef 'lpf)
  (list name (pathnamep library)))
=> (NAMI::UGEN-TEST/LPF T)
(synthdef-params 'nami::ugen-test/lpf)
=> (("freq" 1000.0d0) ("q" 0.707d0))
(defugen doc-spread ((x :expand nil)) (- x (mix x)))
(synthdef-num-outputs (ugen-test-synthdef 'doc-spread :input-widths '(:x 5)))
=> 5
(defugen doc-voices ((n :one-of (1 2)) x) (if (= n 1) x (list x (- x))))
(synthdef-num-outputs (ugen-test-synthdef 'doc-voices :literals '(:n 2)))
=> 2
```

## Macros

### defparam-type

`(name &key (base :f64) range (clamp t) curve units (default nil) description convert)`

Defines the parameter type NAME, for defsynth parameters written (param
:type NAME ...). Its arguments are not evaluated. BASE is :f64 (the
default), :int, :bool or (:enum key ...), keywords; RANGE is (lo hi), lo <=
hi (integers for :int; none for :bool and :enum), each bound a finite number or
an expression of numbers and (sample-rate) that follows the sample rate (see
RANGE-AT); CLAMP, only with a RANGE, is T (the default), for parameters that the
synth clamps to their range (see DEFSYNTH), or NIL for ones it takes as sent;
CURVE is :lin, :exp or :db; UNITS and DESCRIPTION are strings; DEFAULT is a
number for :f64, an integer for :int, T or NIL for :bool, a member for :enum
(without one: 0, or the nearer end of RANGE when 0 is outside it, for :f64 and
:int; NIL for :bool; the first member for :enum). The same rule gives a defsynth
parameter without a default, and without a type to take one from, its default. A
number outside RANGE at every supported sample rate is an error (see DEFSYNTH).
A parameter with a RANGE of its own takes the type's default too: one declared
here is checked against that range in the same way, one that isn't is held in it.
CONVERT designates a ugen of one input, as 'db->amp or #'db->amp: a
parameter of this type is that ugen applied to the value sent, inlined at
the parameter, so it runs when the parameter changes rather than every
sample. Types are matched by name, from any package. A new definition
replaces the old one. When it changes the type, under the profile setting
:PROPAGATE :AUTO, every synthdef that uses the type is compiled again from
its source, built and loaded where it is loaded, as a ugen's redefinition
propagates (see PROPAGATE-UGEN): all or nothing, so if any of them fails the
old definition stays and nothing changes. Under :EXPLICIT (the
:INSTALLATION profile) the new definition is for synthdefs defined after
it; the others keep the old one until they are redefined. If the change
fails, the error is a PARAM-TYPE-PROPAGATION-ERROR naming each failing
synthdef with its error; if a server's LOAD of the new synthdefs fails,
the warning PROPAGATION-LOAD-FAILED (of kind :PARAM-TYPE). Single floats in DEFAULT or
RANGE give the style warning SINGLE-FLOAT-LITERAL once the definition is
valid and installed. DEFAULT and RANGE are literals, so a single float in
them converts through its printed form, as a DEFSYNTH literal does
(docs/spec.md, "Float literals"): a default of 3.0e10 is 3.0d10. A value
sent at run time (PLAY, SET-PARAM) converts the same way, so a single float
always means the number it prints as. The names buffer and bus are reserved
for plan 3c. Signals an error for an invalid argument.
Returns NAME.

The built-in types: freq (20 to 20000, or to 0.98 of Nyquist where that is
lower, :exp, "Hz", default 440), db (-90
to 12, :db, "dB", default 0, converted by db->amp to an amplitude), amp (0
to 1, :lin, default 1), pan (-1 to 1, :lin, default 0), midinote (:int, 0
to 127, default 60), ms (0 to 10000, "ms", default 10), seconds (0 to 3600,
"s", default 1), beats (0 to 1024, "beats", default 1) and bool (:bool,
default NIL).

Examples:

```lisp
(defparam-type doc-cutoff :range (20 20000) :curve :exp :units "Hz" :default 1000)
=> DOC-CUTOFF
(defsynth doc-filter ((cutoff :type doc-cutoff)) (out 0 (lpf (saw 110) cutoff)))
(synthdef-params 'doc-filter)
=> (("cutoff" 1000.0d0))
(defparam-type doc-shape :base (:enum :sine :saw :square) :default :saw)
=> DOC-SHAPE
(defparam-type doc-cutoff :range (20 10000) :curve :exp :units "Hz" :default 1000)
=> DOC-CUTOFF
(getf (first (synthdef-param-info 'doc-filter)) :range)
=> (20.0d0 10000.0d0)
(defparam-type doc-below-nyquist :range (20 (:nyquist 9/10)) :curve :exp :units "Hz" :default 1000)
=> DOC-BELOW-NYQUIST
(defparam-type doc-any-gain :range (0 2) :clamp nil :default 1)
=> DOC-ANY-GAIN
(getf (find-param-type 'doc-any-gain) :clamp)
=> NIL
```

### defsynth

`(name (&rest params) &body body)`

Defines synthdef NAME. PARAMS lists its parameters, numbered from 0 in the
order written: (name default), a double-float without a range, or (name
&key type default range clamp curve units description), typed. TYPE is a
parameter type (DEFPARAM-TYPE; built in: freq, db, amp, pan, midinote, ms,
seconds, beats and bool) or a base: :f64, :int, :bool or (:enum key ...);
the other keys override the type's (see DEFPARAM-TYPE for their values; a
parameter with no type is an f64). In the body an :int or :enum parameter
is an i64, converted from the f64 sent (truncated toward zero, saturated,
NaN 0; an enum value is its member's index), a :bool is 1 or 0, and a type's
:convert ugen is applied to the value at the parameter, so the conversion
runs when the parameter changes, not every sample. An :f64 or :int parameter
with a range is clamped to it where its value enters the synth, at the start and
at every change, before any conversion; NaN is ignored (the parameter keeps the
value it had, its default at the start). In the same way a :bool is always held
between 0 and 1 and an :enum between its members' indices. A parameter without a
default takes its type's.
A default outside the range at every supported sample rate is a compile error;
one outside it only at some rates is clamped when loaded at those rates, with a
warning (DEFAULT-CLAMPED); one that neither the parameter nor its type declares
is held in the range without either. With :CLAMP NIL, here or in the type,
values arrive as sent, and the range is only metadata that also sizes delay
lines and loops. The engine gets each parameter's kind, range and default; the
rest is kept in Lisp (SYNTHDEF-PARAM-INFO). PLAY and SET-PARAM check values by
kind (PARAM-TYPE-ERROR). A buffer or bus type is a compile error until plan 3c.
An array parameter, (name :type (array :max n [:element type]) :default
#(...)), holds up to N (1 to 1024) values, f64 or of an integer type; its
current length is the length of the vector last sent.
The BODY forms are
(OUT bus signal), BUS a literal integer: the signal's channels go to
consecutive channels from BUS; and stability checks, (LOAD-CHECK test message
argument ...) (below). Signals are numbers, parameter names,
ugen calls such as (SAW freq), (SIN-OSC freq), (PULSE freq width), (LPF in
freq q), (HPF in freq q), (BPF in freq q) and (ONEPOLE in freq) (see
ugen-library.lisp; inputs by position, then by keyword, as (LPF x :q 2), a
missing one taking its default) or of ugens defined with DEFUGEN; the
delay lines (DELAY-N in time &key max), (DELAY-L ...) and (DELAY-C ...),
none, linear and cubic (4-point Hermite) interpolation, TIME in seconds,
each line sized when the synth is created from :MAX (a literal number of
seconds) or else TIME's range: an unbounded TIME without :MAX is a compile
error, as is a line above 2^22 samples (32 MB) at 192 kHz; at run time TIME
is clamped to [0, max] (NaN gives 0); (+ a b ...), (- a b ...), (- a) (a sign flip), (* a b ...), (/ a b) and (/ a)
(the reciprocal); (min a b), (max a b), (abs x), (floor x), (sqrt x), (sin x), (cos x),
(tan x), (exp x), (log x); the comparisons (< a b), (<= a b), (> a b), (>= a b), (= a b)
and (/= a b), giving 1 or 0; (select c a b), a where c is not 0 (NaN included) and
b otherwise, chosen per sample; (select-nth i a b ...), one of 2 to 64 values
by index, I truncated to an integer and clamped to the values given (NaN is
0): both compute every value on every sample, as SuperCollider's Select, so
stateful ugens in any of them keep advancing; (if c a b), when, unless, cond,
case and ecase, which choose as the body compiles (below); pi and
(sample-rate); and
(let ((name value) ...) body ...) and let*, which name signals (no nodes are
created for the names; a name shadows a parameter).

Choosing as the body compiles: (if c a [b]), (when c form ...), (unless c
form ...), (cond (c form ...) ...), (case key (keys form ...) ...) and ecase
choose like Lisp's, but when the definition is compiled: C must be known
then, and only the chosen forms are compiled, so the others cost nothing and
their errors are not reported. A condition is built from numbers, keywords, T
and NIL, variables LET or LET* binds to such values, a ugen's literal inputs
(:ONE-OF, see DEFUGEN), and (length x) of a fixed-size array or a flat signal,
with =, /=, <, <=, >, >=, eq, eql, not, and, or, +, -, *, /, min, max, abs,
mod, rem and floor, computed exactly, a float as the double it stands for. NIL
is false, T and keywords are true, and a number as the condition, or as an
argument that not, and or or tests (any but the last of and and or), is a
compile error: compare it, as in (/= n 0). A condition that depends on a
parameter, a signal or (sample-rate) is a compile error too; SELECT chooses by
those. When no form is chosen, or a cond clause that has only a condition,
there is no value, a compile error where one is used, and so is an ecase
without a match.

Time: (sample-time) is the engine's sample counter, an i64;
(session-seconds) is the same time in seconds. (node-elapsed), or
(node-elapsed :seconds), is the time since the node's start, and (node-elapsed
:samples) the same in samples. Both count from the exact, sub-sample start: a
node started at sample 1000.25 reads 0.75 samples at sample 1001. At its first
sample, which can lie just before the exact start, it reads 0. A node asked to
start at a time already past starts late, on a whole sample, and counts from
there, not from the time asked for. The units :beats and :bars are a compile
error until plan 5.

Stability checks: (load-check test message argument ...) runs once, when the
synthdef is loaded at the engine's sample rate, and refuses the load if TEST is 0
or NaN: PLAY signals STABILITY-CHECK-FAILED, and the version loaded before keeps
playing. Use it where a model works only at some sample rates. MESSAGE is a literal
string, in which ~A stands for the next argument and ~~ for a tilde; it takes no
other directive, and at most 8 arguments. TEST and the arguments may use only
numbers, (sample-rate) and values computed from them; anything else, such as a
parameter or the time, is a compile error. Checks run in the order written, and
the first to fail is reported. A check has no value: it is a form of the body
beside OUT, or a form before the last in the body of a LET or of a ugen, where it
runs whether or not the ugen's value is used. Equal checks, as of a ugen called
twice, run once; a multichannel test or argument makes one check per channel.

Numeric types: signals are f64 unless converted with (i8 x), (i16 x),
(i32 x), (i64 x), (u8 x), (u16 x), (u32 x), (u64 x) or back with (f64 x).
Integers wrap on overflow and take +, -, *, / (truncating), (mod a b) (the
sign of b), (rem a b) (the sign of a), min, max, abs, the comparisons,
select and select-nth, (logand a b ...), (logior a b ...), (logxor a b ...), (lognot a),
(ash a n) (left for positive n, right for negative n; n an integer) and
(wrap-bits a n) (the low N bits, N a literal from 1 to 64, sign-extended
for a signed type). Division, mod and rem by a literal 0 are compile
errors; by a 0 computed at run time they give 0. The most negative value
divided by -1 wraps to itself, and its mod and rem by -1 give 0.
Converting a float to an integer truncates toward zero and saturates at
the type's limits; NaN gives 0. Converting between integer types keeps the
low bits; converting an integer to f64 rounds to nearest, ties to even. An
integer literal, or a variable bound to one by LET or LET*, takes the type
of the integer it meets (a compile error if it does not fit), so naming a
constant never changes the arithmetic: (let ((k 3)) (* (i32 x) k)) is i32
arithmetic. An integer and a float combine as floats; two different
integer types need an explicit conversion. Comparisons give f64 1 or 0.
OUT, ugen inputs and parameters are f64: an integer reaching them is
converted.

Feedback of one sample: (z1 x) is x's value one sample earlier (0 at the
node's first sample), and (fb (y) expr) is expr's value, in which y names
that value one sample earlier (0 at the first sample; y is bound only
inside the form). Both keep their state per channel and make the code
around them run one sample at a time (see SYNTHDEF-REGIONS).

Feedback of d samples: (local-feedback (y :delay d) expr) is expr's value,
in which y names that value d samples earlier (0 before the node has run d
samples), D a literal positive integer of samples or (samples d); with d
= 1 it is fb. (local-feedback (y :block) expr) delays by the block size
the synthdef is built for, so its output depends on the block size by
design. Both count from the node's own start sample and keep their state
per channel, as fb's variable (y is bound only inside the form, and has the
value's width). The code around them runs in chunks of at most d samples,
vectorised within each chunk when nothing else in it has state (see
SYNTHDEF-REGIONS). A local-feedback inside a runtime LOOP's body is a
compile error.

Multichannel expansion follows SuperCollider: (list a b ...) of
one-channel signals is a signal of that many channels; a list holding a
wider signal is nested. A call with a multichannel argument is computed on
every channel (one-channel arguments are used by every channel, and shorter
lists wrap), and a nested argument expands the call into one per element,
recursively. (chan signal i), I a literal, is element I of a nested signal
or channel I of a flat one; (length signal) is a flat signal's number of
channels, an i64 constant; (mix signal) sums the channels left to right;
(splay signal &key (spread 1) (level 1) (center 0) (level-comp t)) spreads
the channels across two, as SuperCollider's Splay.ar. OUT takes a flat
signal only.

Where a literal number is asked for (for instance :MAX of a delay line or a
LOOP, the index of CHAN, the D of LOCAL-FEEDBACK), a variable that LET or LET*
binds to one counts as that number.

Arrays: a vector literal #(400 800 1200) is one constant array and never
expands; so is an array parameter's name. An array is taken only by LET
and LET* bindings, (aref a i) (I an integer literal or integer value,
clamped to [0, length - 1]; 0 for an empty array), (length a) (an i64),
(channels a) (a flat signal of its maximum's channels, 0 past the current
length), LOOP's ACROSS, ugen inputs declared :type (array :max n) and, when it
is a vector, the operators below; anywhere else it is a compile error.

Vectors and matrices: a vector is an array whose length is a constant from 2 to
8: (vec a b ...), of any one-channel values, a vector literal or a state array
of that length, or a COLLECT that always gives that many; an array parameter or
array input is not one. (mat (a b) (c d)) is a matrix of 1 to 8 rows and
columns, given row by row. + - * / work element by element on operands of one
shape, or with one-channel numbers. (aref v i) and (mref m i j), I and J
literals from 0, take an element; (identity-mat n), N a literal, is the N by N
identity matrix; (dot u v) is the sum of the products of two vectors; (mat* a b)
multiplies the matrix A by a matrix or a vector; (transpose m) swaps rows and
columns; (solve m v) is the vector X for which (mat* m x) is V, by Gaussian
elimination with partial pivoting. Sums run left to right, row by row. A
singular matrix has no single answer: SOLVE gives infinite or NaN values, or,
when rounding hides that it is singular, finite ones, which may be very large or
look ordinary. Shapes that do not agree are a compile error, and so is a matrix
anywhere but in a LET binding and these operators. The elements have one type,
by the rules of LIST; SOLVE computes in f64.

Equations: (solve-newton (lambda (x) form ...) x0) finds the X for which the
last form is 0, by Newton's method from X0, a number (each channel on its own) or
a vector (the form then gives a vector of its length). Options:
:MAX-ITERATIONS, a literal from 1 to 64 (default 8); :TOLERANCE, a one-channel
value (default 1d-9); and :DERIVATIVE, (lambda (x) form ...), which replaces the
derivative that the compiler works out: a number, or for a vector the matrix whose
element I J is the derivative of the form's element I by X's element J. Where a
slope jumps, the compiler takes the argument's own for ABS at 0, and the second
argument's for MIN and MAX of equal ones. One
iteration computes the form, its derivative and the step, the form divided by the
derivative (SOLVE for a vector). If the step would make an element of X infinite
or NaN it stops, and X stays as it was; otherwise it subtracts the step from X, and
stops if every element of the step is below the tolerance. The value is the last X, in f64,
converged or not: nothing tells the two apart, so choose X0 near the answer. Where
the derivative is close to 0, or its matrix close to singular, a step can be huge.
So if X0 is the last answer, kept in a state variable, clamp it, as in (max -10
(min 10 last)). Without the clamp, when the form has an EXP in it, X can stick at a
finite, wrong value for good: from a huge start the EXP can overflow at every later
sample, and then no step is taken again. The function may use any value from outside it,
but has no memory: Z1, FB, LOCAL-FEEDBACK, SETF, delays, random numbers and ugens
with any of these in it are compile errors. So are an integer operation on X
without :DERIVATIVE, a derivative that is 0 whatever X is, and a SOLVE-NEWTON in
the body of a runtime LOOP or in the function of another, when it depends on that
one's variable. Its range is unbounded: a delay time made from it needs :MAX.

The definition is compiled to the graph IR when the DEFSYNTH form is
evaluated (anything else in the body is a SYNTH-COMPILE-ERROR then);
BUILD-SYNTHDEF turns it into a library. Single-float literals are converted
through their printed form, with a style warning. The source is kept: when
a ugen it uses, directly or through other ugens, is redefined, the synthdef
is compiled again from it (see DEFUGEN and SYNTHDEF-DEPENDENCIES). Returns
NAME.

Examples:

```lisp
(defsynth doc-tone ((freq 440) (amp 1/4)) (out 0 (* amp (sin-osc freq))))
=> DOC-TONE
(synthdef-params 'doc-tone)
=> (("freq" 440.0d0) ("amp" 0.25d0))
(defsynth doc-stereo ((freq 220)) (out 0 (list (saw freq) (saw (* freq 3/2)))))
(synthdef-num-outputs 'doc-stereo)
=> 2
(defsynth doc-waves ((freq 220) (wave :type (:enum :sine :saw :pulse)))
  (out 0 (select-nth wave (sin-osc freq) (saw freq) (pulse freq))))
=> DOC-WAVES
(defsynth doc-gate ((freq 220) (open :type :bool)) (out 0 (select open (saw freq) 0)))
=> DOC-GATE
(defsynth doc-thick ((freq 220))
  (out 0 (let ((voices 2))
           (if (> voices 1) (mix (saw (list freq (* 101/100 freq)))) (saw freq)))))
=> DOC-THICK
(handler-case (defsynth doc-no-if ((x 1)) (out 0 (if (> x 0) 1 2)))
  (synth-compile-error (c) (synth-compile-error-message c)))
=> "The condition (> X 0) of IF must be known when the body compiles, but it depends on X, which is known only as the synth runs. SELECT chooses per sample, computing every value: (SELECT c a b)."
(defsynth doc-fade ((freq 220) (seconds 2))
  (out 0 (* (min 1 (/ (node-elapsed) seconds)) (saw freq))))
=> DOC-FADE
(handler-case (defsynth doc-beats () (out 0 (node-elapsed :beats)))
  (synth-compile-error (c) (synth-compile-error-message c)))
=> "The unit :BEATS of NODE-ELAPSED arrives with plan 5 (clocks); for now it is :SECONDS or :SAMPLES."
(defsynth doc-mix-matrix ((angle 3/10))
  (out 0 (let* ((c (cos angle)) (s (sin angle))
                (rotation (mat (c (- s)) (s c))))
           (channels (mat* rotation (vec (saw 220) (saw 331)))))))
(synthdef-num-outputs 'doc-mix-matrix)
=> 2
(defsynth doc-solve ((r 2))
  (out 0 (let ((x (solve (mat (r 1) (1 3)) (vec 5 10)))) (dot x #(1/10 1/10)))))
=> DOC-SOLVE
(handler-case (defsynth doc-shapes ((x 1)) (out 0 (dot (vec x 1) #(1 2 3))))
  (synth-compile-error (c) (synth-compile-error-message c)))
=> "DOT takes two vectors of one length, not a vector of 2 and a vector of 3."
(defsynth doc-clipper ((drive 4))
  (out 0 (let ((u (* drive (sin-osc 220))))
           (solve-newton (lambda (v) (+ (- v u) (* 1/100 (- (exp (* 4 v)) (exp (* -4 v))))))
                         (max -1 (min 1 u))))))
=> DOC-CLIPPER
(defsynth doc-newton-vector ((r 2))
  (out 0 (channels (solve-newton (lambda (v)
                                   (let ((x (aref v 0)) (y (aref v 1)))
                                     (vec (- (+ (* x x) (* y y)) (* r r)) (- (* x y) 1))))
                                 (vec r 1/2)))))
(synthdef-num-outputs 'doc-newton-vector)
=> 2
(handler-case (defsynth doc-newton-memory ((x 1))
                (out 0 (solve-newton (lambda (v) (- v (z1 x))) 0)))
  (synth-compile-error (c) (synth-compile-error-message c)))
=> "The function of SOLVE-NEWTON has no memory (state, delays, feedback, random numbers), but Z1 does: compute it outside the function, and use its value there."
(defsynth doc-string-step ()
  (load-check (< (/ 340 (sample-rate)) 1/100) "~A m is too long a step" (/ 340 (sample-rate)))
  (out 0 (/ 340 (sample-rate))))
=> DOC-STRING-STEP
(handler-case (defsynth doc-bad-check ((freq 220)) (load-check (> freq 0) "no") (out 0 freq))
  (synth-compile-error (c) (synth-compile-error-message c)))
=> "The test (> FREQ 0) of LOAD-CHECK is not known when the synthdef is loaded: it may use only numbers, (sample-rate) and values computed from them."
(defsynth doc-crush ((x 1/3)) (out 0 (/ (f64 (i16 (* x 32767))) 32767)))
=> DOC-CRUSH
(handler-case (defsynth doc-mixed ((x 1) (y 2)) (out 0 (+ (i32 x) (u8 y))))
  (synth-compile-error (c) (synth-compile-error-message c)))
=> "+ combines i32 and u8: two integer types combine only through an explicit conversion, as in (i32 x)."
(handler-case (defsynth doc-let-literal ((x 1)) (out 0 (let ((k 300)) (+ (u8 x) k))))
  (synth-compile-error (c) (synth-compile-error-message c)))
=> "The literal 300 does not fit in u8 (0 to 255)."
(defsynth doc-pad ((freq :type freq) (level :type db :default -12) (pan :type pan))
  (out 0 (* level (sin-osc freq) (list (- 1 pan) (+ 1 pan)))))
(synthdef-params 'doc-pad)
=> (("freq" 440.0d0) ("level" -12.0d0) ("pan" 0.0d0))
(defsynth doc-loud ((level :type amp :default 1/2) (drive :range (1 10) :default 2 :clamp nil))
  (out 0 (* level (sin (* drive (sin-osc 220))))))
(synthdef-params 'doc-loud)
=> (("level" 0.5d0) ("drive" 2.0d0))
(handler-case (defsynth doc-too-loud ((level :type amp :default 3)) (out 0 (sin-osc 220 level)))
  (synth-compile-error (c) (synth-compile-error-message c)))
=> "Parameter LEVEL: the default 3.0 is outside its range (0.0 1.0)."
(handler-case (defsynth doc-sampler ((buf :type buffer)) (out 0 buf))
  (synth-compile-error (c) (synth-compile-error-message c)))
=> "Parameter BUF: buffer parameters arrive with plan 3c (buffers and buses are created there)."
(defsynth doc-chord ((freqs :type (array :max 4) :default #(220 330)))
  (out 0 (list (aref freqs 1) (length freqs))))
(synthdef-num-outputs 'doc-chord)
=> 2
(defsynth doc-echo ((time :type seconds :range (0 2)))
  (out 0 (+ (saw 220) (* 1/2 (delay-l (saw 220) time)))))
=> DOC-ECHO
(handler-case (defsynth doc-unsized ((time 1/2)) (out 0 (delay-n (saw 220) time)))
  (synth-compile-error (c)
    (and (search "parameter time has no range" (synth-compile-error-message c)) t)))
=> T
(defsynth doc-comb ((freq 220) (feedback 1/2))
  (out 0 (local-feedback (y :delay 37) (+ (saw freq) (* feedback y)))))
=> DOC-COMB
(defsynth doc-block-echo ((freq 220))
  (out 0 (local-feedback (y :block) (+ (sin-osc freq) (* 1/4 y)))))
=> DOC-BLOCK-ECHO
(handler-case (defsynth doc-no-delay () (out 0 (local-feedback (y :delay 0) (saw 220))))
  (synth-compile-error (c)
    (and (search "positive integer" (synth-compile-error-message c)) t)))
=> T
```

### defugen

`(name (&rest inputs) &body options-and-body)`

Defines ugen NAME, usable in DEFSYNTH and DEFUGEN bodies as (NAME input
...): inputs by position, then keyword arguments for the rest, as in (lpf x
:q 2). A missing input takes its default; an input without a default is
required. Returns NAME.

  (defugen name (input-spec ...)
    [:description string] [:version n] [:latency n] [:characteristic (kind input)]
    [:max-output x] [:min-block-size n] [:reference fn] [:output-range (lo hi)]
    form ...)

An INPUT-SPEC is NAME, (NAME &key range default units (expand t) type width
(align t)) or, for a literal input, (NAME :one-of values [:default value]):
RANGE is (lo hi), each bound a number or an expression of numbers and
(sample-rate), as in (0 (:nyquist 1)) (see RANGE-AT); DEFAULT is a number.
A default outside RANGE at every supported sample rate (8, 44.1, 48, 88.2, 96,
176.4 and 192 kHz) is an error; one outside it only at some rates is held in it,
in a call that leaves the input out, when the synth is loaded at such a rate, with
a warning (DEFAULT-CLAMPED). An
input declared :EXPAND NIL takes no part
in multichannel expansion: the body gets its whole value, and is compiled for
its width at each call (a body that needs it wider than one channel is checked
there, not at definition). In the body, (length x) of
such an input X is its number of channels, an i64 constant (F64 converts
it, as integer division truncates); of an input that expands it is 1, as
each channel is an instance of its own. So IF, CASE and their like (see
DEFSYNTH) can choose by it. The errors of a branch that only another width
chooses are found when the ugen is first compiled at that width, not at its
definition; so is a branch through which the ugen would call itself, and
that may be at a later call, or at the definition of a ugen making one. A
LOOP over (length x) needs no :MAX, but is a runtime loop, not one of
constant count, with a runtime loop's limits: no random ugen, delay line or
other runtime loop in its body, for example. CHAN takes a literal index, so
not (length x). An :EXPAND NIL input may declare :WIDTH n, a positive
integer: every call must give it exactly n channels,
else a compile error names the input and both widths, and the body is
compiled at that width at definition. With N above 1 every call must give
the input, as its DEFAULT, one number, is one channel. An input declared :TYPE
(array :max n) takes an array whole (see DEFSYNTH, Arrays): in the body it
is an array of N f64 elements and its current length, padded with zeros
past the array given; it has no range, default or expansion, and any
other value there is a compile error, as is an array given to an input
not declared so.

An input declared :ONE-OF (value ...) is literal: each VALUE is a keyword, T,
NIL or a finite number, all different, and DEFAULT, if given, is one of them;
it takes no other key. A call must give one of the values: as a literal, as a
variable that LET or LET* binds to one, or as a literal input of the ugen the
call is in. Anything else, such as a parameter, is a compile error naming the
input and its values. Numbers match when they are equal, a float as the double
it stands for. A keyword is given by name, (shaper x :mode :x4), as by position
it would read as the name of an input. The body is compiled separately for each
combination of values of the literal inputs, and in it each is a variable bound
to its value, as VALUES has it: IF, CASE and their like can choose by it, and a
number counts as if it were written there, for instance as a LOOP's constant
count or its :MAX, or as the index of CHAN. A literal input is no signal and no
parameter, and takes no part in expansion. Every combination is compiled at the
definition, at most 64, so an error in any is found then, and names the values;
and a redefinition that takes away a value in use is refused like any other
that breaks a dependent (below).

An input declared :ALIGN NIL is not delay-compensated, as :ALIGN NIL means on
a bus: the ugen delays it on purpose (an echo that gives only the delayed
sound, a delayed sidechain key) or reads it ahead of the others, so its
timing against them is part of the effect. Until the compiler compensates
delays, this affects only the contract tests, which don't check that its
latency is LATENCY. Any other input must reach the output LATENCY samples
later (see NAMI-ENGINE/MEASURE:DEFINE-CONTRACT-TESTS).

The body is the language of DEFSYNTH bodies (without OUT), plus (state
(var init) ...) as its first form, per-instance and per-channel variables
starting at INIT (a constant or init-rate expression: constants and
(sample-rate) only; (var init :type u32) gives the variable a numeric type,
f64 or an integer type, else it has INIT's), and (setf var expr) at the
body's top level (or in the body of a LET or LET* there, or a form that an
IF, WHEN, UNLESS, COND, CASE or ECASE chooses there, but not in an argument,
such as SELECT's, or a binding's value), after which later forms of the same
sample see the new value, and so does the next sample (EXPR must have the
variable's type: an integer literal takes it, and an integer given to an f64
variable is converted). A state array, (var #(init ...)) (with
:type as for a variable; the inits are literal numbers), is a variable per
element, read as an array of their current values (AREF, LENGTH,
CHANNELS) and set an element at a time with (setf (aref var i) expr), I
clamped to the array's indices like AREF's; a literal I sets one element,
any other sets the element it selects. (setf var vector) sets the whole array
from a vector (see DEFSYNTH) or another array of its length, every element of
which is computed before any is set. SETF of state is also allowed in
the forms of a LOOP's DO (docs/spec.md, Arrays and loops). A stability check,
(load-check test message argument ...) (see DEFSYNTH), goes before the last form,
after STATE. It may read the ugen's inputs; then each call must give those only
numbers, (sample-rate) and values computed from them, else it is a compile error
naming the input. The value of
the last form is the ugen's output. Its inputs are f64. A ugen may call the ugens defined before it,
but not itself, nor one that calls it, directly or through others. The body is compiled when the DEFUGEN
form is evaluated (an error then is a SYNTH-COMPILE-ERROR naming the ugen)
into an IR template, inlined at each call with fresh state; a multichannel
call is one instance per channel. A runtime LOOP's count is one channel, so
a multichannel call in which a count depends on an expanding input given
more than one channel is a compile error naming the input; declare that
input :EXPAND NIL to share one count.

Redefining a ugen with a new fingerprint (name, :VERSION, inputs, body or
:OUTPUT-RANGE) under the profile setting :PROPAGATE :AUTO (the :LIVE profile) compiles
again every ugen and synthdef that uses it, directly or through other ugens,
and builds the synthdefs; only if all of them succeed does it replace them
all, with the ugen, and load them again on each server where any is loaded.
Otherwise nothing changes and it signals UGEN-PROPAGATION-ERROR, naming each
failure and its call sites (see PROPAGATE-UGEN). Under :PROPAGATE :EXPLICIT
(the :INSTALLATION profile) it only records the new ugen; PROPAGATE-UGEN
does the rest. The :PROPAGATE setting used is that of *SERVER*'s profile
(PROFILE-SETTING, or *DEFAULT-PROFILE* with no server); a propagation loads
the new synthdefs on every live server where any of them is loaded, whatever
that server's profile. Definitions are serialised: concurrent DEFUGEN and
DEFSYNTH forms run one at a time.

DESCRIPTION is the ugen's documentation, (DOCUMENTATION name 'UGEN) (see
UGEN): a redefinition without it clears it.

Metadata, for the test framework (nami-engine/measure): DESCRIPTION; VERSION,
part of the hash of every synthdef using the ugen; LATENCY in samples;
CHARACTERISTIC, NIL or (:fundamental input), (:cutoff input) or (:center
input), not a literal one; MAX-OUTPUT, the bound on |output| (default 1e6);
MIN-BLOCK-SIZE, the smallest block size it allows (default 1); REFERENCE, NIL
or (lambda (sample-rate) -> (lambda (inputs) -> y)): a fresh closure per run
taking the list of every input's value at one sample, in declaration order, and
computing the same equations in the same order as the body. An :EXPAND NIL
input of W channels, W above 1, is a list of W values there, an array input a
vector of its current elements, 0 to :max of them, and a literal input its
value, as :ONE-OF has it. The closure returns a number, or a list of K numbers
for K output channels. The contract tests compare it with the compiled output
bit for bit, but for the sign of a zero: the output is read from a bus, which
turns -0.0 into 0.0.

OUTPUT-RANGE, (lo hi), declares that every output sample lies in [lo, hi]
when every input is finite. Range analysis (SYNTHDEF-VALUE-RANGE,
IR-RANGES) takes it as given for each call, instead of the range of the
inlined body, which is unbounded when it reads a state variable; a call
with an unbounded input is unbounded. It changes emitted code only where a
range sizes something, such as a delay line fed from the output. The
built-in oscillators sin-osc, lf-saw and lf-pulse declare (-1 1), and the
band-limited saw and pulse, whose edges ring, (-2.4 2.4). It is a promise
about the output value, which is attached to the node holding it; identical
nodes are shared, so a ugen that returns its input unchanged gives that
input the declared range everywhere it is used.

Examples:

```lisp
(defugen doc-double (x) (* 2 x))
=> DOC-DOUBLE
(defsynth doc-doubled ((freq 100)) (out 0 (doc-double (sin-osc freq))))
(synthdef-dependencies 'doc-doubled)
=> (DOC-DOUBLE NAMI::SIN-OSC)
(defugen doc-ramp ((rate :range (0 1) :default 1/100))
  :description "A ramp from 0 to 1 that wraps."
  (state (phase 0))
  (setf phase (let ((p (+ phase rate))) (- p (floor p))))
  phase)
=> DOC-RAMP
(getf (ugen-metadata 'doc-ramp) :state)
=> (PHASE)
(handler-case (defugen doc-dull (x (freq :range (20 (:nyquist 1)) :default 100000)) (lpf x freq))
  (error (c) (princ-to-string c)))
=> "defugen DOC-DULL: input FREQ has default 100000, outside its range (20 (:NYQUIST 1)) at every supported sample rate."
(defugen doc-lfsr ()
  :description "A 17-bit LFSR, taps 17 and 14, from 1 to 131071."
  (state (s 1 :type u32))
  (let ((y (f64 s)))
    (setf s (wrap-bits (logior (ash s 1) (logand (logxor (ash s -16) (ash s -13)) 1)) 17))
    y))
=> DOC-LFSR
(defugen doc-sum ((xs :type (array :max 8))) (mix (channels xs)))
=> DOC-SUM
(defugen doc-remove-mean ((x :expand nil))
  :description "The channels of X, less their mean."
  (- x (/ (mix x) (f64 (length x)))))
(defsynth doc-centred () (out 0 (doc-remove-mean (list 1 2 6))))
(synthdef-num-outputs 'doc-centred)
=> 3
(defugen doc-average ((x :expand nil))
  :description "The mean of X's channels; X itself when it has one."
  (if (= (length x) 1) x (/ (mix x) (f64 (length x)))))
=> DOC-AVERAGE
(defsynth doc-averages () (out 0 (list (doc-average 5) (doc-average (list 1 2 6)))))
(synthdef-num-outputs 'doc-averages)
=> 2
(defugen doc-mid-side ((x :expand nil :width 2))
  :description "Mid and side of a stereo pair."
  (list (+ (chan x 0) (chan x 1)) (- (chan x 0) (chan x 1))))
(handler-case (defsynth doc-ms () (out 0 (doc-mid-side (list 1 2 3))))
  (synth-compile-error (c) (synth-compile-error-message c)))
=> "Input X of DOC-MID-SIDE is declared :width 2: every call must give it exactly 2 channels, and this one gives it 3."
(defugen doc-power (x (n :one-of (2 3)) (sign :one-of (:keep :drop) :default :keep))
  :description "X to the N, with X's sign or without."
  (let ((y (if (= n 2) (* x (abs x)) (* x x x))))
    (if (eq sign :keep) y (abs y))))
=> DOC-POWER
(defsynth doc-powers () (out 0 (list (doc-power -2 2) (doc-power -2 3 :sign :drop))))
(synthdef-num-outputs 'doc-powers)
=> 2
(handler-case (defsynth doc-power-4 () (out 0 (doc-power -2 4)))
  (synth-compile-error (c) (synth-compile-error-message c)))
=> "Input N of DOC-POWER takes one of 2, 3, not 4."
(defugen doc-delay4 (x)
  :description "X four samples late: a state array as a ring buffer."
  (state (buf #(0 0 0 0)) (pos 0 :type i64))
  (let ((y (aref buf pos)))
    (setf (aref buf pos) x)
    (setf pos (mod (+ pos 1) 4))
    y))
=> DOC-DELAY4
(defugen doc-resonator (in)
  :description "A two-variable linear system: x becomes A x + B in; the output is C x."
  (state (x #(0 0)))
  (setf x (+ (mat* (mat (9/10 -1/5) (1/5 9/10)) x) (* #(1 0) in)))
  (dot x #(1 1/2)))
=> DOC-RESONATOR
(defugen doc-ducker (in (key :align nil) (time :range (1/1000 1/100) :default 1/200))
  :description "IN, turned down by KEY, which arrives TIME seconds late."
  (* in (- 1 (min 1 (abs (delay-l key time :max 1/100))))))
(second (getf (ugen-metadata 'doc-ducker) :inputs))
=> (KEY :RANGE NIL :DEFAULT NIL :UNITS NIL :EXPAND T :ALIGN NIL)
(defugen doc-phase ((rate :range (0 1) :default 1/100))
  :output-range (0 1)
  (state (phase 0))
  (setf phase (let ((p (+ phase rate))) (- p (floor p))))
  phase)
(defsynth doc-phases ((rate :range (0 1/2))) (out 0 (doc-phase rate)))
(multiple-value-list (synthdef-value-range 'doc-phases '(doc-phase rate)))
=> (0.0d0 1.0d0 NIL)
```

## Generic functions

### batched-build-fallback-error

`(condition)`

Returns the batch's SYNTH-BUILD-ERROR from the BATCHED-BUILD-FALLBACK C.

Examples:

```lisp
(let ((e (make-condition 'synth-build-error :name 'kick :command '() :output "")))
  (eq e (batched-build-fallback-error
         (make-condition 'batched-build-fallback :names '(kick) :error e))))
=> T
```

### batched-build-fallback-names

`(condition)`

Returns the batch's synthdef names, in order, from the
BATCHED-BUILD-FALLBACK C.

Examples:

```lisp
(batched-build-fallback-names
 (make-condition 'batched-build-fallback :names '(kick snare) :error nil))
=> (KICK SNARE)
```

### default-clamped-default

`(condition)`

Returns the default as declared, a double-float, from the DEFAULT-CLAMPED
condition C.

Examples:

```lisp
(default-clamped-default (make-condition 'default-clamped :default 5000d0))
=> 5000.0d0
```

### default-clamped-parameter

`(condition)`

Returns the name of the parameter, or ugen's input, whose default is clamped, a
symbol, from the DEFAULT-CLAMPED condition C.

Examples:

```lisp
(default-clamped-parameter (make-condition 'default-clamped :parameter 'cutoff))
=> CUTOFF
```

### default-clamped-sample-rate

`(condition)`

Returns the sample rate the synthdef was loaded for, a real, from the
DEFAULT-CLAMPED condition C.

Examples:

```lisp
(default-clamped-sample-rate (make-condition 'default-clamped :sample-rate 8000))
=> 8000
```

### default-clamped-synthdef

`(condition)`

Returns the name of the synthdef loaded, a symbol, or NIL when several share the
library and the harness can't tell which, from the DEFAULT-CLAMPED condition C.

Examples:

```lisp
(default-clamped-synthdef (make-condition 'default-clamped :synthdef 'voice))
=> VOICE
```

### default-clamped-ugen

`(condition)`

Returns the name of the ugen whose input's default is clamped, a symbol, or
NIL when it is a parameter's, from the DEFAULT-CLAMPED condition C.

Examples:

```lisp
(default-clamped-ugen (make-condition 'default-clamped :ugen 'hum :parameter 'freq))
=> HUM
```

### default-clamped-value

`(condition)`

Returns the value the synth uses in place of the default, a double-float, from
the DEFAULT-CLAMPED condition C.

Examples:

```lisp
(default-clamped-value (make-condition 'default-clamped :value 3920d0))
=> 3920.0d0
```

### engine-error-kind

`(condition)`

Returns the kind of the ENGINE-ERROR C, a keyword: :BAD-MESSAGE,
:PROTOCOL-VERSION, :LOAD-FAILED, :UNKNOWN-SYNTHDEF, :UNKNOWN-NODE,
:BAD-PARAM, :NOT-OFFLINE, :IO-ERROR, :INVALID-ARGUMENT, :ARRAY-POOL-FULL
(a SET-PARAM whose array values do not fit in the engine's array pool; see
BOOT's :ARRAY-POOL) or :LOAD-CHECK-FAILED (a synthdef's stability check failed
when it was loaded; ENGINE-ERROR-NODE-ID is then the index of its LOAD entry).

Examples:

```lisp
(engine-error-kind (make-condition 'engine-error :kind :bad-param))
=> :BAD-PARAM
```

### engine-error-message

`(condition)`

Returns the engine's message for the ENGINE-ERROR C, a string.

Examples (engine):

```lisp
(boot :driver :null)
(handler-case (await (send-command *server* :new-node 5 "nope" -1 0 '()))
  (engine-error (c) (engine-error-message c)))
=> "unknown synthdef 'nope'"
(quit)
```

### engine-error-node-id

`(condition)`

Returns the node ID the ENGINE-ERROR C concerns, or 0 when it concerns
no node. For the kind :LOAD-CHECK-FAILED it is no node ID but the index, from 0,
of the LOAD entry whose synthdef's stability check failed.

Examples (engine):

```lisp
(boot :driver :null)
(handler-case (await (send-command *server* :free-node 999999 -1 0))
  (engine-error (c) (engine-error-node-id c)))
=> 999999
(quit)
```

### engine-start-failed-exit-code

`(condition)`

Returns the engine's exit code from the ENGINE-START-FAILED condition C,
or NIL when no engine process ran.

Examples (engine):

```lisp
(handler-case (boot :driver :null :block-size 0)
  (engine-start-failed (c) (engine-start-failed-exit-code c)))
=> 1
```

### engine-start-failed-message

`(condition)`

Returns why the engine did not start, a string, from the
ENGINE-START-FAILED condition C.

Examples:

```lisp
(let ((*engine-path* "/nonexistent/nami-engine"))
  (handler-case (boot :driver :null)
    (engine-start-failed (c) (engine-start-failed-message c))))
=> "/nonexistent/nami-engine not found (run `make engine`, or set *ENGINE-PATH*)"
```

### engine-start-failed-stderr

`(condition)`

Returns the end of the engine's standard error output (up to its last
50 lines, as one string) from the ENGINE-START-FAILED condition C, or NIL
when no engine process ran.

Examples (engine):

```lisp
(handler-case (boot :driver :null :block-size 0)
  (engine-start-failed (c) (engine-start-failed-stderr c)))
=> "nami-engine: bad --block-size \"0\": must be a power of two from 1 to 65536"
```

### param-type-error-expected

`(condition)`

Returns what the parameter takes, from the PARAM-TYPE-ERROR condition C:
its kind, :f64, :int or :bool, or (:enum key ...) listing its members.

Examples (engine):

```lisp
(defsynth doc-osc ((wave :type (:enum :sine :saw))) (out 0 wave))
(boot :driver :null)
(handler-case (play 'doc-osc :args '(:wave :tri))
  (param-type-error (c) (param-type-error-expected c)))
=> (:ENUM :SINE :SAW)
(quit)
```

### param-type-error-param

`(condition)`

Returns the parameter name given (a keyword, as passed to PLAY or
SET-PARAM), from the PARAM-TYPE-ERROR condition C.

Examples:

```lisp
(param-type-error-param (make-condition 'param-type-error :param :gate :synthdef 'voice
                                                          :value 1 :expected :bool))
=> :GATE
```

### param-type-error-synthdef

`(condition)`

Returns the name of the synthdef, a symbol, from the PARAM-TYPE-ERROR
condition C.

Examples:

```lisp
(param-type-error-synthdef (make-condition 'param-type-error :param :gate :synthdef 'voice
                                                             :value 1 :expected :bool))
=> VOICE
```

### param-type-error-value

`(condition)`

Returns the value that was refused, from the PARAM-TYPE-ERROR condition C.

Examples:

```lisp
(param-type-error-value (make-condition 'param-type-error :param :gate :synthdef 'voice
                                                          :value 1 :expected :bool))
=> 1
```

### param-type-propagation-error-type

`(condition)`

Returns the name (a symbol) of the parameter type whose change
failed, from the PARAM-TYPE-PROPAGATION-ERROR C.

Examples:

```lisp
(param-type-propagation-error-type
 (make-condition 'param-type-propagation-error :param-type 'doc-level :failures '()))
=> DOC-LEVEL
```

### propagation-error-failures

`(condition)`

Returns the failures of the PROPAGATION-ERROR C: a plist per failure
with :KIND (:UGEN or :SYNTHDEF), :NAME (a symbol), :FORMS (the forms
naming the changed definition: call sites for a ugen, parameter specs for
a parameter type) and :ERROR (the SYNTH-COMPILE-ERROR or
SYNTH-BUILD-ERROR); ugens first, then synthdefs, each sorted by name.

Examples:

```lisp
(propagation-error-failures
 (make-condition 'param-type-propagation-error :param-type 'doc-level :failures '()))
=> NIL
```

### propagation-load-failed-failures

`(condition)`

Returns (server . error) for each server whose LOAD failed, in the
order they were tried, from the PROPAGATION-LOAD-FAILED C.

Examples:

```lisp
(propagation-load-failed-failures
 (make-condition 'propagation-load-failed :ugen 'doc-twice :failures '()))
=> NIL
```

### propagation-load-failed-kind

`(condition)`

Returns :UGEN or :PARAM-TYPE, the kind of definition whose change
was installed, from the PROPAGATION-LOAD-FAILED C (:UGEN unless given).

Examples:

```lisp
(propagation-load-failed-kind
 (make-condition 'propagation-load-failed :ugen 'doc-level :kind :param-type
                                          :failures '()))
=> :PARAM-TYPE
```

### propagation-load-failed-ugen

`(condition)`

Returns the name (a symbol) of the ugen or parameter type whose
change was installed (see PROPAGATION-LOAD-FAILED-KIND), from the
PROPAGATION-LOAD-FAILED C.

Examples:

```lisp
(propagation-load-failed-ugen
 (make-condition 'propagation-load-failed :ugen 'doc-twice :failures '()))
=> DOC-TWICE
```

### stability-check-failed-message

`(condition)`

Returns the message of the stability check that failed, a string, from the
STABILITY-CHECK-FAILED condition C: the check's control string with its arguments,
a whole number below 1e15 as an integer and any other with 6 significant digits.

Examples:

```lisp
(stability-check-failed-message
 (make-condition 'stability-check-failed :synthdef 'tone :kind :load-check-failed
                                         :check-message "dx 0.01 is too small"
                                         :sample-rate 22050d0))
=> "dx 0.01 is too small"
```

### stability-check-failed-sample-rate

`(condition)`

Returns the sample rate in Hz at which the stability check failed, the
server's, a double-float, from the STABILITY-CHECK-FAILED condition C.

Examples:

```lisp
(stability-check-failed-sample-rate
 (make-condition 'stability-check-failed :synthdef 'tone :kind :load-check-failed
                                         :check-message "dx 0.01 is too small"
                                         :sample-rate 22050d0))
=> 22050.0d0
```

### synth-build-error-command

`(condition)`

Returns the build command that failed, a list of strings, from the
SYNTH-BUILD-ERROR C.

Examples:

```lisp
(synth-build-error-command (make-condition 'synth-build-error :name 'tone :output ""
                                                              :command '("odin" "build")))
=> ("odin" "build")
```

### synth-build-error-exit-code

`(condition)`

Returns the exit code of the failed build, or NIL, from the
SYNTH-BUILD-ERROR C.

Examples:

```lisp
(synth-build-error-exit-code (make-condition 'synth-build-error :name 'tone :command '()
                                                                :output "" :exit-code 1))
=> 1
```

### synth-build-error-name

`(condition)`

Returns the name (a symbol) of the synthdef whose build failed, from
the SYNTH-BUILD-ERROR C.

Examples:

```lisp
(synth-build-error-name (make-condition 'synth-build-error :name 'tone :command '()
                                                           :output ""))
=> TONE
```

### synth-build-error-output

`(condition)`

Returns the build's output (Odin's messages), a string, from the
SYNTH-BUILD-ERROR C.

Examples:

```lisp
(synth-build-error-output (make-condition 'synth-build-error :name 'tone :command '()
                                                             :output "error"))
=> "error"
```

### synth-build-error-source

`(condition)`

Returns the generated source file of the failed build, or NIL, from
the SYNTH-BUILD-ERROR C.

Examples:

```lisp
(synth-build-error-source (make-condition 'synth-build-error :name 'tone :command '()
                                                             :output ""))
=> NIL
```

### synth-build-errors-failures

`(condition)`

Returns the SYNTH-BUILD-ERROR of each synthdef that failed, in the
order of the names given to BUILD-SYNTHDEFS, from the SYNTH-BUILD-ERRORS C.

Examples:

```lisp
(let ((failure (make-condition 'synth-build-error :name 'tone :command '() :output "")))
  (mapcar #'synth-build-error-name
          (synth-build-errors-failures
           (make-condition 'synth-build-errors :failures (list failure)))))
=> (TONE)
```

### synth-compile-error-form

`(condition)`

Returns the form that could not be compiled, or NIL, from the
SYNTH-COMPILE-ERROR C.

Examples:

```lisp
(handler-case (defsynth doc-bad () (out 0 (nope 1)))
  (synth-compile-error (c) (synth-compile-error-form c)))
=> (NOPE 1)
```

### synth-compile-error-message

`(condition)`

Returns what is wrong, a string, from the SYNTH-COMPILE-ERROR C.

Examples:

```lisp
(handler-case (defsynth doc-bad () (out 0 (nope 1)))
  (synth-compile-error (c) (synth-compile-error-message c)))
=> "Unknown operator NOPE."
```

### synth-compile-error-name

`(condition)`

Returns the name (a symbol) of the synthdef or ugen that failed to
compile, from the SYNTH-COMPILE-ERROR C.

Examples:

```lisp
(handler-case (defsynth doc-bad () (out 0 (nope 1)))
  (synth-compile-error (c) (synth-compile-error-name c)))
=> DOC-BAD
```

### synthdef-load-refused-cause

`(condition)`

Returns the ENGINE-ERROR of the failed LOAD, from the
SYNTHDEF-LOAD-REFUSED condition C.

Examples:

```lisp
(let ((cause (make-condition 'engine-error :kind :load-failed :message "bad library")))
  (eq cause (synthdef-load-refused-cause
             (make-condition 'synthdef-load-refused :synthdef 'tone :cause cause
                                                    :kind :load-failed))))
=> T
```

### synthdef-load-refused-server

`(condition)`

Returns the server whose engine rejected the LOAD, from the
SYNTHDEF-LOAD-REFUSED condition C.

Examples:

```lisp
(synthdef-load-refused-server (make-condition 'synthdef-load-refused :server nil
                                              :synthdef 'tone :kind :load-failed))
=> NIL
```

### synthdef-load-refused-synthdef

`(condition)`

Returns the name of the synthdef PLAY tried to load, a symbol, from the
SYNTHDEF-LOAD-REFUSED condition C.

Examples:

```lisp
(synthdef-load-refused-synthdef (make-condition 'synthdef-load-refused
                                                :synthdef 'tone :kind :load-failed))
=> TONE
```

### ugen-propagation-error-failures

`(condition)`

Returns the failures of the UGEN-PROPAGATION-ERROR C: a plist per
failure with :KIND (:UGEN or :SYNTHDEF), :NAME (a symbol), :FORMS (the
forms of its body that call the changed ugen or a ugen that calls it) and
:ERROR (the SYNTH-COMPILE-ERROR or SYNTH-BUILD-ERROR); ugens first, then
synthdefs, each sorted by name.

Examples:

```lisp
(defugen doc-twice (x) (* 2 x))
(defsynth doc-twice-tone ((freq 100)) (out 0 (doc-twice (sin-osc freq))))
(handler-case (defugen doc-twice (x y) (* x y))
  (ugen-propagation-error (c)
    (mapcar (lambda (f) (list (getf f :kind) (getf f :name) (getf f :forms)))
            (ugen-propagation-error-failures c))))
=> ((:SYNTHDEF DOC-TWICE-TONE ((DOC-TWICE (SIN-OSC FREQ)))))
```

### ugen-propagation-error-ugen

`(condition)`

Returns the name (a symbol) of the ugen whose change failed, from the
UGEN-PROPAGATION-ERROR C.

Examples:

```lisp
(ugen-propagation-error-ugen
 (make-condition 'ugen-propagation-error :ugen 'doc-twice :failures '()))
=> DOC-TWICE
```

### unknown-node-node

`(condition)`

Returns the node ID of the UNKNOWN-NODE condition C, as given to SET-PARAM
or FREE (any object).

Examples (engine):

```lisp
(boot :driver :null)
(handler-case (free :nope) (unknown-node (c) (unknown-node-node c)))
=> :NOPE
(quit)
```

### unknown-node-server

`(condition)`

Returns the server of the UNKNOWN-NODE condition C: the one SET-PARAM or
FREE was called for.

Examples (engine):

```lisp
(boot :driver :null)
(handler-case (free :nope)
  (unknown-node (c) (eq (unknown-node-server c) *server*)))
=> T
(quit)
```

### unknown-param-known

`(condition)`

Returns the synthdef's parameter names, a list of symbols in order,
from the UNKNOWN-PARAM condition C.

Examples (engine):

```lisp
(defsynth doc-tone ((freq 440) (amp 1/4)) (out 0 (* amp (sin-osc freq))))
(boot :driver :null)
(handler-case (play 'doc-tone :args '(:pitch 1))
  (unknown-param (c) (unknown-param-known c)))
=> (FREQ AMP)
(quit)
```

### unknown-param-param

`(condition)`

Returns the parameter name that was given, from the UNKNOWN-PARAM
condition C.

Examples:

```lisp
(unknown-param-param (make-condition 'unknown-param :synthdef 'tone :param :pitch))
=> :PITCH
```

### unknown-param-synthdef

`(condition)`

Returns the name of the synthdef, a symbol, from the UNKNOWN-PARAM
condition C.

Examples:

```lisp
(unknown-param-synthdef (make-condition 'unknown-param :synthdef 'tone :param :pitch))
=> TONE
```

## Variables and symbol macros

### *client-library-path*

The client library that LOAD-CLIENT-LIBRARY loads, a pathname or
namestring. NIL means build/libnami_client.<ext> under the repository, where
<ext> is SHARED-LIBRARY-EXTENSION.

Examples:

```lisp
(let ((*client-library-path* "/nonexistent/libnami_client.so"))
  (handler-case (load-client-library)
    (error (c) (princ-to-string c))))
=> "Nami client library /nonexistent/libnami_client.so not found (run `make client`, or set *CLIENT-LIBRARY-PATH*)."
```

### *compiler-version*

The version of the defsynth compiler, a string; part of every synthdef
hash, so a new compiler rebuilds every synthdef.

Examples:

```lisp
(stringp *compiler-version*)
=> T
```

### *default-profile*

The profile PROFILE-SETTING uses when no server is running, a key of
*SERVER-PROFILES*.

Examples:

```lisp
(let ((*server* nil) (*default-profile* :installation))
  (profile-setting :propagate))
=> :EXPLICIT
```

### *engine-path*

The engine executable that BOOT launches, a pathname or namestring. NIL
means build/nami-engine under the repository (REPOSITORY-ROOT).

Examples:

```lisp
(let ((*engine-path* "/nonexistent/nami-engine"))
  (handler-case (boot :driver :null)
    (engine-start-failed (c) (engine-start-failed-message c))))
=> "/nonexistent/nami-engine not found (run `make engine`, or set *ENGINE-PATH*)"
```

### *notification-hook*

A function of one plist, called on the receiver thread for each
notification: (:late :node-id n :late-by k :late-ms m) (K in frames, M in
milliseconds), or (:error :kind k :node-id n
:message m) for an ERROR that answers no request. It must not define ugens
or synthdefs (DEFUGEN, DEFSYNTH, PROPAGATE-UGEN): a propagation awaits its
LOAD replies on this thread while holding the lock definitions take (see
*DEFINITION-LOCK*). An error it signals is logged and the notification is
dropped.

It must not wait for an engine reply, because only the receiver thread
delivers replies: not ENGINE-STATUS (which signals an error at once when called
here), and not a PLAY that has to load a synthdef.

The hook runs on the receiver thread, so it sees the global value: set it
with SETF, not LET. For example, (setf *notification-hook* (lambda (n) (when
(eq (first n) :late) (push n my-late-events)))) sees every late
notification, with no rate limit. Its default is DEFAULT-NOTIFICATION-HOOK.

Examples:

```lisp
(functionp *notification-hook*)
=> T
```

### *odin-path*

The Odin executable. NIL means the environment variable ODIN_PATH, else "odin".
Part of the build environment (see REFRESH-BUILD-ENVIRONMENT): a snapshot
read while it is bound with LET serves that binding only.

Examples:

```lisp
(let ((*odin-path* "/nonexistent/odin"))
  (handler-case (refresh-build-environment)
    (error (c) (and (search "/nonexistent/odin" (princ-to-string c)) :no-odin))))
=> :NO-ODIN
```

### *profile-overrides*

A plist of settings overriding *DEFAULT-PROFILE* when no server is running.

Examples:

```lisp
(let ((*server* nil) (*profile-overrides* '(:compile-jobs 2)))
  (profile-setting :compile-jobs))
=> 2
```

### *server*

The server BOOT started last, the default server of the functions that
take one; NIL before the first BOOT and after QUIT.

Examples (engine):

```lisp
(eq (boot :driver :null) *server*)
=> T
(progn (quit) *server*)
=> NIL
```

### *server-profiles*

A plist from profile name to that profile's settings (a plist). Every
profile defines every setting: :COMPILE-JOBS (:AUTO or a positive integer,
the parallel Odin builds) and :PROPAGATE (:AUTO rebuilds a redefined ugen's
dependents at once, :EXPLICIT waits for PROPAGATE-UGEN). BOOT's :PROFILE
names one.

Examples:

```lisp
(getf (getf *server-profiles* :installation) :propagate)
=> :EXPLICIT
```

### *simd*

The default of BUILD-SYNTHDEF's :SIMD option, read when the hash is
computed and the source emitted, in the same thread. True (the default):
a :per-sample region of width N >= 2 computes its values and state in
#simd[W]f64 lanes (SIMD across channels; see EMIT-SYNTHDEF-BODY), and
:vector regions are vectorised across time when *VECTORIZE-ACROSS-TIME*.
A region with a delay line, a runtime loop or a local-feedback is computed in
lanes only when it is wide because of a vector at least 32 wide inside one
channel, as SAW's is, not because of its many channels (see SYNTHDEF-REGIONS).
NIL: no SIMD at all; every channel is scalar code. Part of the synthdef
hash.

Examples:

```lisp
(defsynth doc-gain ((amp 1/2)) (out 0 (* amp 3)))
(string= (synthdef-hash 'doc-gain 64)
         (let ((*simd* nil)) (synthdef-hash 'doc-gain 64)))
=> NIL
```

### *synthdef-cache-directory*

Where built synthdef libraries are cached, one subdirectory per hash, a
directory pathname. NIL means (uiop:xdg-cache-home "nami" "synthdefs").

Examples:

```lisp
(let ((*synthdef-cache-directory* #p"/tmp/nami-synthdefs/"))
  (getf (refresh-build-environment) :cache-directory))
=> #P"/tmp/nami-synthdefs/"
```

### *vectorize-across-time*

True (the default) to emit each stateless (:vector) region of a synthdef
as a #simd[4]f64 loop across time, between scalar prologue and epilogue
loops; NIL to emit every region as one scalar loop. Part of the synthdef
hash, so the two builds are cached apart; read when the hash is computed
and the source emitted, in the same thread.

Examples:

```lisp
(defsynth doc-gain ((amp 1/2)) (out 0 (* amp 3)))
(string= (synthdef-hash 'doc-gain 64)
         (let ((*vectorize-across-time* nil)) (synthdef-hash 'doc-gain 64)))
=> NIL
```

### +max-sample-rate+

The highest supported sample rate, in Hz (see +MIN-SAMPLE-RATE+). The
compiler checks a delay line against the most samples one holds at this rate.

Examples:

```lisp
+max-sample-rate+
=> 192000
```

### +min-sample-rate+

The lowest supported sample rate, in Hz: a bound of a range that uses the
sample rate is taken at its widest from here to +MAX-SAMPLE-RATE+.

Examples:

```lisp
+min-sample-rate+
=> 8000
```

### +protocol-version+

The version of the wire protocol this client speaks. BOOT sends it in
HELLO, and the engine refuses a client whose version differs from its own
(an ENGINE-ERROR of kind :PROTOCOL-VERSION naming both). Version 6 (array
parameters) gave each parameter of NEW_NODE and SET_PARAM a count of
values; version 7 (random seeds) added SET_SEED and an optional seed to
NEW_NODE; version 8 (stability checks) added the error kind
:LOAD-CHECK-FAILED.

Examples:

```lisp
+protocol-version+
=> 8
```

## Conditions

### batched-build-fallback

Signalled (with WARN) by BUILD-SYNTHDEFS when a batched
build failed but each of its synthdefs then built on its own, so they are
kept, each in its own library. BATCHED-BUILD-FALLBACK-NAMES and
BATCHED-BUILD-FALLBACK-ERROR read the batch's names and its error. It points
to a compiler bug: the test suites fail on it.

Examples:

```lisp
(typep (make-condition 'batched-build-fallback :names '(kick snare) :error nil)
       'warning)
=> T
```

### command-ring-full

Signalled by SEND-COMMAND when the command ring to the engine
stayed full for the retry time (2 s): the engine is not draining commands.
The report names the time.

Examples:

```lisp
(princ-to-string (make-condition 'command-ring-full :seconds 2))
=> "The Nami command ring stayed full for 2 s."
```

### default-clamped

Signalled (with WARN) when a synthdef is loaded, by PLAY, by a
redefinition or by the measurement harness, at a sample rate where the declared
default of a parameter, or of a ugen's input that a call leaves out, is outside its
range, which follows the rate: the synth uses the nearer end of the range. Once
for each such default and load. A default outside its range at every supported
rate is a compile error (see DEFSYNTH and DEFUGEN). DEFAULT-CLAMPED-SYNTHDEF,
-UGEN (NIL for a parameter of the synthdef), -PARAMETER, -SAMPLE-RATE, -DEFAULT
and -VALUE read the names, the rate, the default and the value used. The harness
opens a library by its path, and synthdefs with the same body share one: when it
can't tell which was meant, DEFAULT-CLAMPED-SYNTHDEF is NIL.

Examples:

```lisp
(princ-to-string (make-condition 'default-clamped :synthdef 'voice :parameter 'cutoff
                                                  :sample-rate 8000 :default 5000d0 :value 3920d0))
=> "Synthdef VOICE: the default of parameter CUTOFF, 5000.0, is outside its range at 8000 Hz; 3920.0 is used."
```

### engine-error

An ERROR reply from the engine, signalled by AWAIT on the
command's future. ENGINE-ERROR-KIND is the error kind (a keyword, see
DECODE-REPLY), ENGINE-ERROR-NODE-ID the node it concerns (0 for none; for
:LOAD-CHECK-FAILED no node, but the index of a LOAD's entry) and
ENGINE-ERROR-MESSAGE the engine's text.

Examples (engine):

```lisp
(boot :driver :null)
(handler-case (await (send-command *server* :free-node 999999 -1 0))
  (engine-error (c) (princ-to-string c)))
=> "Nami engine error :UNKNOWN-NODE (node 999999): unknown node 999999"
(quit)
```

### engine-gone

Signalled when a command is sent to a server whose engine is not
running: it exited, was killed, or QUIT was called. The report names the
engine's process ID.

Examples (engine):

```lisp
(let ((server (boot :driver :null)))
  (quit)
  (handler-case (send-command server :status)
    (engine-gone () :gone)))
=> :GONE
```

### engine-start-failed

Signalled by BOOT when the engine does not start.
ENGINE-START-FAILED-MESSAGE says why, ENGINE-START-FAILED-EXIT-CODE is the
engine's exit code and ENGINE-START-FAILED-STDERR the end of its standard
error output, a string; both are NIL when no engine process ran.

Examples:

```lisp
(let ((*engine-path* "/nonexistent/nami-engine"))
  (handler-case (boot :driver :null)
    (engine-start-failed (c) (engine-start-failed-exit-code c))))
=> NIL
```

Examples (engine):

```lisp
(handler-case (boot :driver :null :block-size 0)
  (engine-start-failed (c) (engine-start-failed-message c)))
=> "the engine exited before READY"
```

### future-timeout

Signalled by AWAIT when its future is not resolved within the
timeout. Its report names the timeout and the future's request ID.

Examples:

```lisp
(handler-case (await (make-future 3) :timeout 0)
  (future-timeout (c) (princ-to-string c)))
=> "No result within 0 s for request 3."
```

### malformed-message

Signalled by DECODE-REPLY for a message that does not follow
the wire protocol: shorter than its header, a size field that differs from
its length, a truncated or unknown field, invalid UTF-8 or trailing bytes.
The report gives the reason.

Examples:

```lisp
(handler-case (decode-reply (make-array 3 :element-type '(unsigned-byte 8)))
  (malformed-message (c) (princ-to-string c)))
=> "Malformed Nami message: 3 bytes is shorter than the 16-byte header"
```

### param-type-error

Signalled by PLAY and SET-PARAM, before anything is sent,
for a value its parameter's kind does not take (see SYNTHDEF-PARAM-INFO).
An :int takes a whole number as the synth receives it: an integer, or a
float whose double as sent has no fractional part (60d0 counts as 60; a
single float counts as the number it prints as), that fits in an i64 and
that a double holds exactly, since values travel as doubles (10^300, -10^300
and 2^53 + 1 are refused; saturation applies only to arithmetic inside a
synth). Outside the parameter's range, 200d0 for a 0 to 127 midinote, it is
sent as the integer 200 is, unchanged, and clamped in the synth (see DEFSYNTH).
An :enum takes a member keyword, a :bool T or NIL, and an f64 a real that fits
in a double-float (10^400 is refused); an f64 outside its range is sent as it
is, and clamped in the synth. An array parameter takes a vector of at most its
:max reals (#(400 800), whole numbers for an integer element type, each fitting
in a double-float); a number, a list or a longer vector is refused, as is a
vector given to any other parameter. PARAM-TYPE-ERROR-PARAM is the parameter
name given, -SYNTHDEF the synthdef's name, -VALUE the value and -EXPECTED the
kind: :f64, :int, :bool, (:enum key ...), or for an array (:array :max n), with
:element e after it for an integer element type E.

Examples (engine):

```lisp
(defsynth doc-voice ((note :type midinote) (wave :type (:enum :sine :saw)) (gate :type bool))
  (out 0 (* gate (select (= wave 0) (sin-osc note) (saw note)))))
(boot :driver :null)
(handler-case (play 'doc-voice :args '(:wave :tri))
  (param-type-error (c) (princ-to-string c)))
=> "Parameter :WAVE of synthdef DOC-VOICE takes one of :SINE, :SAW, not :TRI."
(handler-case (play 'doc-voice :args '(:note 60.5))
  (param-type-error (c) (princ-to-string c)))
=> "Parameter :NOTE of synthdef DOC-VOICE takes an integer (a whole number that fits in an i64 and that a double holds exactly), not 60.5."
(typep (play 'doc-voice :args '(:note 62 :wave :saw :gate t)) 'integer)
=> T
(defsynth doc-chord ((freqs :type (array :max 4) :default #(220 330))) (out 0 (mix (channels freqs))))
(handler-case (play 'doc-chord :args '(:freqs (220 330 440)))
  (param-type-error (c) (princ-to-string c)))
=> "Parameter :FREQS of synthdef DOC-CHORD takes a vector of at most 4 reals, written #(...) as in #(220 330), not (220 330 440)."
(quit)
```

### param-type-propagation-error

Signalled when a parameter type's change (DEFPARAM-TYPE
under :PROPAGATE :AUTO) breaks a synthdef that uses it, when the synthdef
is compiled again or built; a PROPAGATION-ERROR. Nothing was changed: the
old type and synthdefs stay. PARAM-TYPE-PROPAGATION-ERROR-TYPE is the type,
and PROPAGATION-ERROR-FAILURES lists each failure, a plist: :KIND :SYNTHDEF,
:NAME (a symbol), :FORMS (its parameter specs of that type, as written) and
:ERROR (the SYNTH-COMPILE-ERROR or SYNTH-BUILD-ERROR), sorted by name.

Examples:

```lisp
(defparam-type doc-level :range (0 1))
(defsynth doc-ranged ((level :type doc-level :range (0 4))) (out 0 level))
(handler-case (defparam-type doc-level :base :bool)
  (param-type-propagation-error (c)
    (list (param-type-propagation-error-type c)
          (getf (first (propagation-error-failures c)) :forms))))
=> (DOC-LEVEL ((LEVEL :TYPE DOC-LEVEL :RANGE (0 4))))
```

### propagation-error

The parent of the errors a failed propagation signals:
UGEN-PROPAGATION-ERROR, when a ugen's change (DEFUGEN under :PROPAGATE
:AUTO, or PROPAGATE-UGEN) breaks a ugen or synthdef that uses it, and
PARAM-TYPE-PROPAGATION-ERROR, when a parameter type's change (DEFPARAM-TYPE
under :PROPAGATE :AUTO) breaks a synthdef that uses it. Nothing was changed:
the old definitions stay. PROPAGATION-ERROR-FAILURES lists each failure.
A failed LOAD after a change was installed is the warning
PROPAGATION-LOAD-FAILED instead.

Examples:

```lisp
(defparam-type doc-level :range (0 1))
(defsynth doc-ranged ((level :type doc-level :range (0 4))) (out 0 level))
(handler-case (defparam-type doc-level :base :bool)
  (propagation-error (c)
    (mapcar (lambda (f) (getf f :name)) (propagation-error-failures c))))
=> (DOC-RANGED)
```

### propagation-load-failed

Signalled (with WARN) by DEFUGEN, PROPAGATE-UGEN or
DEFPARAM-TYPE when a ugen's or parameter type's change was installed (the
definitions and synthdefs switched) but one or
more servers' LOAD of the new synthdefs failed (rejected, timed out or
unreachable). The other servers were loaded. Such a server forgot the names' bindings, so its next PLAY of
any of them tries the LOAD again, and if that fails too signals an error
(SYNTHDEF-LOAD-REFUSED for a rejection, else the timeout or connection
error) and starts no node: never the old version.
PROPAGATION-LOAD-FAILED-UGEN, PROPAGATION-LOAD-FAILED-KIND and
PROPAGATION-LOAD-FAILED-FAILURES read the changed definition's name, its
kind (:UGEN or :PARAM-TYPE) and the failures.

Examples:

```lisp
(typep (make-condition 'propagation-load-failed :ugen 'doc-twice :failures '())
       'warning)
=> T
```

### single-float-literal

A style warning signalled by DEFSYNTH and DEFUGEN for a body
holding single-float literals, such as 0.5 read with the default
*READ-DEFAULT-FLOAT-FORMAT*, and by DEFSYNTH and DEFPARAM-TYPE for a
parameter's default or range holding them (DEFPARAM-TYPE warns only once the
definition is valid). Each is converted to a double-float through its
printed form, so 0.707 becomes 0.707d0. Write 0.5d0 or 1/2, or bind
*READ-DEFAULT-FLOAT-FORMAT* to DOUBLE-FLOAT, to avoid it. The report begins
with what is being defined: "Synthdef NAME:", "Ugen NAME:" or
"Parameter type NAME:".

Examples:

```lisp
(handler-bind ((single-float-literal #'muffle-warning))
  (defsynth doc-half () (out 0 0.5))
  (synthdef-ir 'doc-half))
=> ((0 :CONST 0.5d0) (1 :OUT 0 0))
```

### stability-check-failed

Signalled by PLAY when a stability check of the synthdef, a
LOAD-CHECK in its body or in a ugen it uses (see DEFSYNTH), fails at the engine's
sample rate. It is a SYNTHDEF-LOAD-REFUSED: no node was started, the engine still
holds the version it held before under that name (if any), whose nodes keep
playing, and the next PLAY tries again. STABILITY-CHECK-FAILED-MESSAGE and
-SAMPLE-RATE read the check's message and the rate, SYNTHDEF-LOAD-REFUSED-SYNTHDEF
the synthdef's name. A ugen or parameter type whose redefinition makes a check fail
gives it as a failure of the warning PROPAGATION-LOAD-FAILED. When one LOAD holds
several synthdefs, the condition names the first whose check failed, and its
ENGINE-ERROR-MESSAGE lists the others.

Examples (engine):

```lisp
(defsynth doc-strict ()
  (load-check (< (sample-rate) 40000) "~A Hz is too high" (sample-rate))
  (out 0 0))
(boot :driver :null)
(handler-case (play 'doc-strict)
  (stability-check-failed (c)
    (list (synthdef-load-refused-synthdef c) (stability-check-failed-message c))))
=> (DOC-STRICT "48000 Hz is too high")
(quit)
```

### synth-build-error

Signalled when `odin build` fails on a synthdef's generated
source. SYNTH-BUILD-ERROR-NAME is the synthdef, SYNTH-BUILD-ERROR-COMMAND
the command (a list of strings), SYNTH-BUILD-ERROR-EXIT-CODE its exit code,
SYNTH-BUILD-ERROR-OUTPUT Odin's output and SYNTH-BUILD-ERROR-SOURCE the
generated source file (or NIL). A failure is a compiler bug or a broken
toolchain, never a fault of the synthdef's body.

Examples:

```lisp
(search "Building synthdef TONE failed (exit code 1)."
        (princ-to-string (make-condition 'synth-build-error :name 'tone
                                                             :command '("odin" "build")
                                                             :exit-code 1 :output "error")))
=> 0
```

### synth-build-errors

Signalled by BUILD-SYNTHDEFS (and BUILD-SYNTHDEFS-SEPARATELY) once every
build has finished, when one or more synthdefs failed to build;
SYNTH-BUILD-ERRORS-FAILURES lists each one's SYNTH-BUILD-ERROR in the order
of the names. The synthdefs that built are cached.

Examples:

```lisp
(let ((failure (make-condition 'synth-build-error :name 'tone :command '() :output "")))
  (search "1 synthdef build failed: TONE."
          (princ-to-string (make-condition 'synth-build-errors :failures (list failure)))))
=> 0
```

### synth-compile-error

Signalled when a DEFSYNTH or DEFUGEN body cannot be compiled.
SYNTH-COMPILE-ERROR-NAME is the synthdef or ugen, SYNTH-COMPILE-ERROR-FORM
the offending form (or NIL) and SYNTH-COMPILE-ERROR-MESSAGE says what is
wrong.

Examples:

```lisp
(handler-case (defsynth doc-bad () (out 0 (nope 1)))
  (synth-compile-error (c) (synth-compile-error-message c)))
=> "Unknown operator NOPE."
```

### synthdef-load-refused

Signalled by PLAY when the LOAD of the synthdef's current
version fails (the engine rejected it). Nothing else was sent: no node was
started. The engine binds a LOAD all or nothing, so it still holds the
version it held before under that name (if any), and the synthdef cannot
play on that server until a LOAD succeeds; the next PLAY tries again. Its
kind, node id and message are the cause's. SYNTHDEF-LOAD-REFUSED-SERVER,
-SYNTHDEF and -CAUSE read the server, the synthdef's name and the
ENGINE-ERROR of the failed LOAD.

Examples:

```lisp
(let ((c (make-condition 'synthdef-load-refused :synthdef 'tone :kind :load-failed
                                                :message "bad library")))
  (list (typep c 'engine-error) (engine-error-kind c)))
=> (T :LOAD-FAILED)
```

### ugen-propagation-error

Signalled when a ugen's change (DEFUGEN under :PROPAGATE
:AUTO, or PROPAGATE-UGEN) breaks a ugen or synthdef that uses it; a
PROPAGATION-ERROR. Nothing was changed. UGEN-PROPAGATION-ERROR-UGEN is the changed ugen and
UGEN-PROPAGATION-ERROR-FAILURES lists each failure.

Examples:

```lisp
(defugen doc-twice (x) (* 2 x))
(defsynth doc-twice-tone ((freq 100)) (out 0 (doc-twice (sin-osc freq))))
(handler-case (defugen doc-twice (x y) (* x y))
  (ugen-propagation-error (c) (ugen-propagation-error-ugen c)))
=> DOC-TWICE
(getf (ugen-metadata 'doc-twice) :inputs)
=> ((X :RANGE NIL :DEFAULT NIL :UNITS NIL :EXPAND T))
```

### unknown-node

Signalled by SET-PARAM and FREE, before anything is sent,
for a node PLAY never started on that server, and by SET-PARAM for a node
past its free time: the free time is the time the node's earliest FREE is
scheduled for (a FREE with no time is scheduled for now). SET-PARAM is
refused when it is scheduled at or after the free time, or sent once that
time has passed, however it is scheduled. (FREE on a node past its free time
is not an error: it does nothing and returns NIL.)

Examples (engine):

```lisp
(defsynth doc-tone ((freq 440) (amp 1/4)) (out 0 (* amp (sin-osc freq))))
(boot :driver :null)
(let ((n (play 'doc-tone :at 1)))
  (free n :at 2)
  (handler-case (set-param n :freq 330 :at 2)
    (unknown-node () :refused)))
=> :REFUSED
(handler-case (set-param 12345 :freq 330)
  (unknown-node (c) (unknown-node-node c)))
=> 12345
(quit)
```

### unknown-param

Signalled by PLAY and SET-PARAM, before anything is sent, for a
parameter name the synthdef does not have. UNKNOWN-PARAM-SYNTHDEF is the
synthdef's name, UNKNOWN-PARAM-PARAM the name given and UNKNOWN-PARAM-KNOWN
the synthdef's parameters.

Examples (engine):

```lisp
(defsynth doc-tone ((freq 440) (amp 1/4)) (out 0 (* amp (sin-osc freq))))
(boot :driver :null)
(handler-case (play 'doc-tone :args '(:pitch 1))
  (unknown-param (c) (princ-to-string c)))
=> "Synthdef DOC-TONE has no parameter :PITCH; its parameters are freq, amp."
(quit)
```

## Classes and types

### future

The pending result of a command, resolved once by FULFIL or FAIL and read
with AWAIT. MAKE-FUTURE makes one, with an optional request ID.

Examples:

```lisp
(typep (make-future 7) 'future)
=> T
```

### sample-time

The type of an exact sample time, as made by SAMPLES; SAMPLE-TIME-N reads its
sample number. Immutable. PLAY, SET-PARAM, FREE and RENDER-OFFLINE's duration
take one wherever they take a time in seconds.

Examples:

```lisp
(typep (samples 96) 'sample-time)
=> T
(typep 96 'sample-time)
=> NIL
```

### server

A running (or finished) engine process and the client's connection to it,
made by BOOT. Its readers give what the engine reported at HELLO:
SERVER-SAMPLE-RATE, SERVER-BLOCK-SIZE, SERVER-NUM-OUTPUTS,
SERVER-OUTPUT-LATENCY, SERVER-DEVICE-LATENCY, SERVER-CALLBACK-PERIOD and
SERVER-CLIENT-ID; and how it was started: SERVER-PROCESS, SERVER-SHM-NAME and
SERVER-SOCKET-PATH.

Examples (engine):

```lisp
(typep (boot :driver :null) 'server)
=> T
(quit)
```

### ugen

A ugen defined by DEFUGEN. NAMI:UGEN is also a documentation type: (DOCUMENTATION
name 'UGEN) is the :DESCRIPTION of the ugen NAME names (matched by name, as in
DEFSYNTH bodies), or NIL when it has none or NAME names no ugen; a ugen is not
a Lisp function, and a function of the same name keeps its own docstring.
Redefining a ugen replaces its documentation with the new definition's
:DESCRIPTION. (SETF (DOCUMENTATION name 'UGEN) string-or-nil) sets it for
the ugen as defined now, and returns the new value; it is an error when NAME
names no ugen. The documentation is metadata: it does not change the ugen's
code or content hash.

Examples:

```lisp
(documentation 'lf-saw 'ugen)
=> "Naive (aliasing) sawtooth from -1 to 1, rising, for modulation; SAW is the band-limited one."
(defugen doc-thrice (x) :description "Triples X." (* 3 x))
=> DOC-THRICE
(documentation 'doc-thrice 'ugen)
=> "Triples X."
(setf (documentation 'doc-thrice 'ugen) "Thrice X.")
=> "Thrice X."
(getf (ugen-metadata 'doc-thrice) :description)
=> "Thrice X."
(documentation 'no-such-ugen 'ugen)
=> NIL
```

---

Generated by lisp/tools/reference.lisp (`make docs`); do not edit.
