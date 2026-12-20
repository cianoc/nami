# nami-scales

Nami scales: tunings, Scala files, scales, modes, chords and symbolic pitch.

## Functions

### cents

`(c &key above)`

Return the pitch C cents (a real) above the pitch ABOVE, or above the mode
root of the pitch environment when ABOVE is nil.

Examples:

```lisp
(resolve-pitch (cents 1200 :above :a4) (make-pitch-env))
=> 880.0d0
```

### cents->ratio

`(cents)`

Return the frequency ratio of CENTS, a real, as a double-float: 2 to the
power CENTS/1200.

Examples:

```lisp
(cents->ratio 1200)
=> 2.0d0
(cents->ratio 0)
=> 1.0d0
```

### chord

`(root-or-symbol &key quality intervals octave bass)`

Return a CHORD. ROOT-OR-SYMBOL is a chord symbol keyword, such as :C,
:CM7, :FMAJ7#11 or :C7/E, or, with QUALITY (a keyword such as :MAJ7) or
INTERVALS (a list of steps above the root, starting with 0), a root spelling
or an integer step. OCTAVE (an integer or nil) is the root's octave; nil
leaves it to the chord tone. BASS is a spelling keyword for a slash chord.

The grammar: a root letter with + (sharp) or - (flat); then one of nothing
(major), M or MIN (minor), MAJ, DIM, AUG, SUS2, SUS4, 5, 6, M6, 6/9, 7, 9, 11,
13, MAJ7, MAJ9, MAJ13, M7, M9, M11, M13, MMAJ7, M7B5 or DIM7; then any of
SUS2, SUS4, ADD9, ADD11, ADD13, B5, #5, B9, #9, #11, B13; then /BASS. A
keyword reads in upper case, so minor is always M and major seventh MAJ7;
- is always a flat. Anything else signals PITCH-ERROR naming the first
character not understood.

Examples:

```lisp
(map 'list #'car (chord-members (chord :c7b9)))
=> (:ROOT :THIRD :FIFTH :SEVENTH :NINTH)
(chord-root (chord :e- :quality :m7))
=> :E-
(map 'list #'cdr (chord-members (chord :c :intervals '(0 3 7))))
=> (0 3 7)
(handler-case (chord :cxyz) (pitch-error () :signalled))
=> :SIGNALLED
```

### chord-bass

`(instance)`

Return the bass spelling of a slash CHORD, a keyword, or nil.

Examples:

```lisp
(chord-bass (chord :c7/e))
=> :E
```

### chord-members

`(instance)`

Return the CHORD's members: a simple vector of (function . interval),
root first, in ascending order. A symbol chord's interval is (fifths .
octaves); an explicit one's is a number of steps.

Examples:

```lisp
(map 'list #'car (chord-members (chord :cm7)))
=> (:ROOT :THIRD :FIFTH :SEVENTH)
```

### chord-octave

`(instance)`

Return the octave of the CHORD's root, or nil when the chord leaves it
to the chord tone.

Examples:

```lisp
(chord-octave (chord :c9 :octave 3))
=> 3
```

### chord-p

`(object)`

Return true when X is a CHORD.

Examples:

```lisp
(chord-p (chord :g7))
=> T
```

### chord-root

`(instance)`

Return the CHORD's root: a spelling keyword without octave, or an
integer step.

Examples:

```lisp
(chord-root (chord :b-m7))
=> :B-
```

### chord-symbol

`(instance)`

Return the chord symbol the CHORD was made from, a keyword, or nil.

Examples:

```lisp
(chord-symbol (chord :c7b9))
=> :C7B9
```

### chord-tone

`(which &key (octave 0) at-octave)`

Return a chord-tone pitch: a note of the current harmony. WHICH is a
position, an integer counting the chord's notes upwards from the root, 1
(positions past the chord continue an octave up, and 0 and below go down), or
a function: :ROOT, :SECOND, :THIRD, :FOURTH, :FIFTH, :SIXTH, :SEVENTH, :NINTH,
:ELEVENTH, :THIRTEENTH, or :BASS for a slash chord's bass. AT-OCTAVE sets the
root's octave, overriding the chord's; OCTAVE then moves by whole periods.

Examples:

```lisp
(chord-tone 3)
=> #<CHORD-TONE 3>
(chord-tone :third :octave 1)
=> #<CHORD-TONE :THIRD :OCTAVE 1>
```

### degree

`(n &key (octave 0) mode)`

Return a degree pitch: degree N (a real; 0 is the root, fractions lie
between degrees in cents) of MODE, OCTAVE periods up. MODE nil means the mode
of the pitch environment it is resolved in.

Examples:

```lisp
(degree 2)
=> #<DEGREE 2>
(resolve-pitch (degree 2 :mode (mode :major :c4)) (make-pitch-env))
=> 329.6275569128699d0
```

### degree-step

`(mode degree &key (octave 0))`

Return the step of degree DEGREE of MODE, OCTAVE periods up (or down).
Integer degrees count from the root, 0, and wrap across periods: degree -1 is
the top degree one period down. A fractional DEGREE lies between its
neighbouring degrees, interpolated in cents, and gives a fractional step (a
double-float). OCTAVE is an integer.

Examples:

```lisp
(degree-step (mode :major :c4) 7)
=> 72
(degree-step (mode :major :c4) -1)
=> 59
(degree-step (mode :major :c4) 2 :octave -1)
=> 52
(degree-step (mode :major :c4) 11/2)
=> 70.0d0
```

### find-scale

`(name)`

Return the scale registered as NAME, a keyword; a SCALE is returned as it
is. An unknown name signals SCALE-ERROR. Built in: :12-EDO-A440 (12-EDO, A4 =
440 Hz), :19-EDO-A440, :24-EDO-A440, :31-EDO-A440, :53-EDO-A440, and :JUST-C
(5-limit just intonation on C4 = 261.6255653005986 Hz, 12-EDO's C4 at A440).

Examples:

```lisp
(scale-reference-step (find-scale :24-edo-a440))
=> 138
(handler-case (find-scale :nope) (scale-error () :signalled))
=> :SIGNALLED
```

### find-tuning

`(name)`

Return the tuning registered as NAME, a keyword. A TUNING is returned as it
is. An unknown name signals SCALE-ERROR. Built in: :12-EDO, :19-EDO, :24-EDO,
:31-EDO, :53-EDO, :JUST-5-LIMIT (a 12-step 5-limit just scale), :PYTHAGOREAN-12
and :BOHLEN-PIERCE (13 just steps in a 3/1 period).

Examples:

```lisp
(tuning-size (find-tuning :53-edo))
=> 53
(handler-case (find-tuning :no-such) (scale-error () :signalled))
=> :SIGNALLED
```

### hz

`(f)`

Return the pitch of the frequency F in Hz, a positive real. Transposition
in the pitch environment does not move it.

Examples:

```lisp
(resolve-pitch (hz 300) (make-pitch-env :transpose 12))
=> 300.0d0
```

### kbm-first-key

`(instance)`

Return the first key the KBM maps; keys below it are unmapped.

Examples:

```lisp
(kbm-first-key (read-kbm (make-string-input-stream "! a.kbm
12
0
127
60
69
440.0
12
0
x
2
3
4
5
6
7
8
9
10
11
")))
=> 0
```

### kbm-key-step

`(kbm key tuning)`

Return the step of TUNING (a tuning or its name) that the integer KEY plays
under KBM, or nil when KEY is unmapped (outside the first and last keys, or an
x entry). As in Scala, the middle key plays the tuning's first step (1/1): it
is the step at or below the middle key's number that is a whole number of
periods, so in a 12-step tuning a middle key of 60 is step 60, and in a 7-step
one step 56.

Examples:

```lisp
(kbm-key-step (read-kbm (make-string-input-stream "0
0
127
60
69
440
12
")) 64 :12-edo)
=> 64
```

### kbm-last-key

`(instance)`

Return the last key the KBM maps; keys above it are unmapped.

Examples:

```lisp
(kbm-last-key (read-kbm (make-string-input-stream "! a.kbm
12
0
127
60
69
440.0
12
0
x
2
3
4
5
6
7
8
9
10
11
")))
=> 127
```

### kbm-mapping

`(instance)`

Return the KBM's mapping: a simple vector of scale degrees, nil for an unmapped key (x).

Examples:

```lisp
(kbm-mapping (read-kbm (make-string-input-stream "! a.kbm
12
0
127
60
69
440.0
12
0
x
2
3
4
5
6
7
8
9
10
11
")))
=> #(0 NIL 2 3 4 5 6 7 8 9 10 11)
```

### kbm-middle-key

`(instance)`

Return the KBM's middle key, where the first entry of the mapping (degree 0) is.

Examples:

```lisp
(kbm-middle-key (read-kbm (make-string-input-stream "! a.kbm
12
0
127
60
69
440.0
12
0
x
2
3
4
5
6
7
8
9
10
11
")))
=> 60
```

### kbm-p

`(object)`

Return true when X is a KBM.

Examples:

```lisp
(kbm-p (read-kbm (make-string-input-stream "! a.kbm
12
0
127
60
69
440.0
12
0
x
2
3
4
5
6
7
8
9
10
11
")))
=> T
```

### kbm-period-degree

`(instance)`

Return the scale degree the KBM treats as the formal octave: one repeat of its mapping moves by this many degrees.

Examples:

```lisp
(kbm-period-degree (read-kbm (make-string-input-stream "! a.kbm
12
0
127
60
69
440.0
12
0
x
2
3
4
5
6
7
8
9
10
11
")))
=> 12
```

### kbm-reference-freq

`(instance)`

Return the frequency of the KBM's reference key, a double-float in Hz.

Examples:

```lisp
(kbm-reference-freq (read-kbm (make-string-input-stream "! a.kbm
12
0
127
60
69
440.0
12
0
x
2
3
4
5
6
7
8
9
10
11
")))
=> 440.0d0
```

### kbm-reference-key

`(instance)`

Return the KBM's reference key, the key whose frequency is given.

Examples:

```lisp
(kbm-reference-key (read-kbm (make-string-input-stream "! a.kbm
12
0
127
60
69
440.0
12
0
x
2
3
4
5
6
7
8
9
10
11
")))
=> 69
```

### kbm-size

`(instance)`

Return the size of the KBM's mapping pattern; 0 means a linear mapping, key k to degree k minus the middle key.

Examples:

```lisp
(kbm-size (read-kbm (make-string-input-stream "! a.kbm
12
0
127
60
69
440.0
12
0
x
2
3
4
5
6
7
8
9
10
11
")))
=> 12
```

### key-table

`(scale &key (keys 128) kbm)`

Return a (simple-array double-float (KEYS)) of the frequency in Hz of each
key from 0 below KEYS (128 by default) in SCALE. Without KBM, key k plays
step k. With KBM (see READ-KBM), key k plays the step KBM-KEY-STEP gives, and
an unmapped key holds 0d0. This is the Lisp side of the engine's per-key
tuning table; its exact format is fixed by the engine plan that adds tunings.

Examples:

```lisp
(aref (key-table (find-scale :12-edo-a440)) 69)
=> 440.0d0
(length (key-table (find-scale :just-c) :keys 256))
=> 256
```

### make-mode

`(scale root intervals &key name)`

Return a MODE of SCALE (a scale or a registered scale's name) whose root
is ROOT (a note keyword, or an integer step) and whose degrees are separated
by INTERVALS, a list of positive integers in steps that adds up to one period
of the scale's tuning (the last interval returns to the root). NAME is a
keyword or nil.

Examples:

```lisp
(mode-degrees (make-mode :12-edo-a440 :c4 '(2 2 3 2 3)))
=> #(0 2 4 7 9)
(handler-case (make-mode :12-edo-a440 :c4 '(2 2 3)) (scale-error () :signalled))
=> :SIGNALLED
```

### make-pitch-env

`(&key scale mode harmony (transpose 0))`

Return a PITCH-ENV. SCALE is a scale or a registered scale's name, or nil
(then the mode's scale, else :12-EDO-A440, serves note names and MIDI
numbers). MODE is a MODE or nil, for degrees. HARMONY is a CHORD, a chord
symbol keyword, or nil, for chord tones. TRANSPOSE moves every pitch but a
frequency: a real number of steps, or a pitch made by RATIO-PITCH or CENTS
with no ABOVE, as an interval.

Examples:

```lisp
(resolve-pitch :a4 (make-pitch-env :transpose 12))
=> 880.0d0
(resolve-pitch :a4 (make-pitch-env :transpose (ratio-pitch 3/2)))
=> 660.0d0
```

### make-scale

`(tuning &key reference-step (reference-freq 440) names name)`

Return a SCALE on TUNING (a tuning or a registered tuning's name).
REFERENCE-STEP (an integer step, or a note keyword) sounds at REFERENCE-FREQ
Hz (a positive real; 440 by default). NAMES is :DEFAULT (or nil), :NONE, or an
alist of (spelling . offset), a spelling keyword without octave and its
integer offset from the step of C in the same octave. By default an equal
division of the octave and any 12-step tuning are named from a chain of
fifths (a sharp is 7 fifths less 4 octaves), with ups and downs (^ v, one
step) in an equal division other than 12; other tunings have no names. NAME
is a keyword or nil; MAKE-SCALE does not register it.

Examples:

```lisp
(step-freq (make-scale :12-edo :reference-step :a4 :reference-freq 432) 69)
=> 432.0d0
(note-step (make-scale :19-edo :reference-step :a4) :c+4)
=> 96
(note-step (make-scale :bohlen-pierce :reference-step 0 :names '((:j . 0) (:k . 1))) :k4)
=> 66
```

### make-tuning

`(&key ratios cents edo (period 2) period-cents name description)`

Return a TUNING from exactly one of RATIOS (a list of rationals above 1,
ascending, below the period; 1/1 is implied), CENTS (a list of reals, likewise)
or EDO (a positive integer: equal divisions of the period). PERIOD is a
rational ratio, 2 by default; PERIOD-CENTS gives it in cents instead. NAME is
a keyword or nil; MAKE-TUNING does not register it (see REGISTER-TUNING).
DESCRIPTION is a string or nil. Signals SCALE-ERROR when the steps do not
ascend, stray outside the period, or more or fewer than one of RATIOS, CENTS
and EDO is given.

Examples:

```lisp
(tuning-steps (make-tuning :ratios '(9/8 5/4)))
=> #(1 9/8 5/4)
(tuning-steps (make-tuning :edo 3))
=> #(1 400.0d0 800.0d0)
(tuning-period (make-tuning :edo 13 :period 3))
=> 3
(handler-case (make-tuning :ratios '(5/4 9/8)) (scale-error () :signalled))
=> :SIGNALLED
```

### midi

`(n)`

Return the pitch of MIDI note number N, a real (fractions allowed): step N
of the pitch environment's scale, 12-EDO at A = 440 Hz when none is set.

Examples:

```lisp
(resolve-pitch (midi 69) (make-pitch-env))
=> 440.0d0
```

### mode

`(name root &key (scale :12-edo-a440))`

Return the named MODE on ROOT (a note keyword or step) of SCALE (by
default :12-EDO-A440). The names, all for 12-step tunings: :CHROMATIC, :MAJOR,
:MINOR, :HARMONIC-MINOR, :MELODIC-MINOR, :NEAPOLITAN-MINOR, :HUNGARIAN-MINOR,
the church modes :IONIAN to :LOCRIAN, :WHOLE-TONE, :ALTERED,
:MAJOR-PENTATONIC, :MINOR-PENTATONIC, :SUSPENDED-PENTATONIC, :BLUES-MINOR and
:JAPANESE-PENTATONIC. An unknown name signals SCALE-ERROR.

Examples:

```lisp
(mode-degrees (mode :dorian :d4))
=> #(0 2 3 5 7 9 10)
(mode-root-step (mode :minor :a3 :scale :just-c))
=> 57
```

### mode-degrees

`(instance)`

Return the MODE's degrees: a simple vector of steps above the root,
starting with 0, ascending, within one period.

Examples:

```lisp
(mode-degrees (mode :major :c4))
=> #(0 2 4 5 7 9 11)
```

### mode-name

`(instance)`

Return the name of the MODE, a keyword, or nil.

Examples:

```lisp
(mode-name (mode :lydian :f4))
=> :LYDIAN
```

### mode-p

`(object)`

Return true when X is a MODE.

Examples:

```lisp
(mode-p (mode :dorian :d4))
=> T
```

### mode-root-note

`(instance)`

Return the keyword note spelling given for MODE's root, or NIL when
constructed from an integer step or rotated.

Examples:

```lisp
(mode-root-note (mode :major :g-4))
=> :G-4
```

### mode-root-step

`(instance)`

Return the step of the MODE's root, degree 0 in octave 0.

Examples:

```lisp
(mode-root-step (mode :major :c4))
=> 60
```

### mode-rotate

`(mode n &key name)`

Return the Nth mode of MODE: the same steps, with degree N (an integer)
as the new root.

Examples:

```lisp
(mode-degrees (mode-rotate (mode :major :c4) 1))
=> #(0 2 3 5 7 9 10)
(mode-root-step (mode-rotate (mode :major :c4) 1))
=> 62
```

### mode-scale

`(instance)`

Return the SCALE of the MODE.

Examples:

```lisp
(scale-name (mode-scale (mode :major :c4)))
=> :12-EDO-A440
```

### mode-size

`(mode)`

Return the number of degrees in one period of MODE.

Examples:

```lisp
(mode-size (mode :major-pentatonic :c4))
=> 5
```

### mode-subset

`(mode indices &key name)`

Return a MODE made of the degrees of MODE at INDICES, a list of distinct
ascending integers from 0 below MODE's size. The new root is the first chosen
degree.

Examples:

```lisp
(degree-step (mode-subset (mode :major :c4) '(0 1 2 4 5)) 3)
=> 67
(mode-degrees (mode-subset (mode :major :c4) '(1 3 5)))
=> #(0 3 7)
```

### nearest-degree

`(mode freq)`

Return three values for the frequency FREQ (Hz) in MODE: the nearest
degree (from 0 below the mode's size), its octave relative to the root's
(0 for the root's period), and how far FREQ is from it, in cents.

Examples:

```lisp
(multiple-value-bind (degree octave) (nearest-degree (mode :major :c4) 440)
  (list degree octave))
=> (5 0)
(multiple-value-bind (degree octave) (nearest-degree (mode :major :c4) 130)
  (list degree octave))
=> (0 -1)
```

### nearest-note

`(scale freq)`

Return three values for the frequency FREQ (Hz, a positive real) in SCALE:
the nearest integer step, its note names (see STEP-NAMES), and how far FREQ
is from that step, in cents (positive when FREQ is higher).

Examples:

```lisp
(multiple-value-bind (step names) (nearest-note (find-scale :12-edo-a440) 445)
  (list step (first names)))
=> (69 :A4)
(round (nth-value 2 (nearest-note (find-scale :12-edo-a440) 445)) 1/100)
=> 1956
```

### note

`(name &optional octave)`

Return a note pitch. With no OCTAVE, NAME is a full note keyword (see
PARSE-NOTE) and is returned as it is. With OCTAVE (any integer, negative
included), NAME is a spelling without an octave, such as :C or :B-.

Examples:

```lisp
(note :c4)
=> :C4
(note :c -1)
=> #<NOTE :C -1>
(handler-case (note :h -1) (pitch-error () :signalled))
=> :SIGNALLED
```

### note-step

`(scale keyword)`

Return the integer step of SCALE named by the note KEYWORD (see
PARSE-NOTE). A name the scale cannot spell, ups or downs in 12-EDO or in a
tuning that is not an equal division, or a scale with no note names, signal
PITCH-ERROR with MISSING :SPELLING.

Examples:

```lisp
(note-step (find-scale :12-edo-a440) :c4)
=> 60
(note-step (find-scale :12-edo-a440) :b+3)
=> 60
(handler-case (note-step (find-scale :12-edo-a440) :c^4)
  (pitch-error (c) (pitch-error-missing c)))
=> :SPELLING
```

### parse-note

`(keyword)`

Parse the note name KEYWORD and return four values: the letter (a
keyword from :A to :G), the sharps (positive) or flats (negative), the ups
(positive, ^) or downs (negative, v), and the octave (0 or more; C4 is the
octave of MIDI note 60). Accidentals follow the letter: + sharp, - flat
(at most two), ^ up and v down (any number), and never both directions of one
kind. Anything else signals PITCH-ERROR.

Examples:

```lisp
(multiple-value-list (parse-note :c4))
=> (:C 0 0 4)
(multiple-value-list (parse-note :d--3))
=> (:D -2 0 3)
(multiple-value-list (parse-note :e^^+5))
=> (:E 1 2 5)
(handler-case (parse-note :h4) (pitch-error () :signalled))
=> :SIGNALLED
```

### pitch+

`(pitch n)`

Return PITCH moved by the real N in its own unit: degrees for a degree,
positions for a chord tone given by position, semitones (steps) for a MIDI
pitch, cents for a cents pitch. Note names, functional chord tones, ratio
pitches and frequencies signal SCALE-ERROR, since no unit is implied.

Examples:

```lisp
(pitch+ (degree 0) 2)
=> #<DEGREE 2>
(pitch+ (midi 60) -12)
=> #<MIDI 48>
(handler-case (pitch+ :c4 1) (scale-error () :signalled))
=> :SIGNALLED
```

### pitch-env-p

`(object)`

Return true when X is a PITCH-ENV.

Examples:

```lisp
(pitch-env-p (make-pitch-env :scale :just-c))
=> T
```

### pitch-p

`(x)`

Return true when X is a symbolic pitch: a note keyword such as :C4, or a
value made by NOTE, DEGREE, CHORD-TONE, RATIO-PITCH, CENTS, MIDI or HZ.

Examples:

```lisp
(pitch-p :c4)
=> T
(pitch-p (degree 2))
=> T
(pitch-p :bd)
=> NIL
(pitch-p 60)
=> NIL
```

### pitch=

`(a b)`

Return true when the pitches A and B are the same symbolic pitch: the same
kind, with numbers compared by eql (so 2 and 2.0 differ) and modes and
pitches inside compared in the same way. Note keywords compare by eq.

Examples:

```lisp
(pitch= (degree 2) (degree 2))
=> T
(pitch= (degree 2) (degree 2.0))
=> NIL
(pitch= :c4 :c4)
=> T
```

### ratio->cents

`(ratio)`

Return the size in cents of the frequency ratio RATIO, a positive real, as
a double-float: 1200 times its base-2 logarithm.

Examples:

```lisp
(ratio->cents 2)
=> 1200.0d0
(round (ratio->cents 3/2))
=> 702
```

### ratio-pitch

`(r &key above)`

Return the pitch a frequency ratio R (a positive real; rationals stay
exact) above the pitch ABOVE, or above the mode root of the pitch environment
when ABOVE is nil.

Examples:

```lisp
(ratio-pitch 3/2 :above :c4)
=> #<RATIO-PITCH 3/2 :ABOVE :C4>
(resolve-step (ratio-pitch 5/4 :above :c4) (make-pitch-env :scale :just-c))
=> 64
```

### read-kbm

`(source)`

Read a Scala keyboard mapping from SOURCE (a stream, or a pathname or
namestring) and return a KBM. Lines starting with ! are comments. In order:
the map size, the first and last keys mapped, the middle key, the reference
key, the reference frequency, the degree that is the formal octave, then one
line per mapping entry, a scale degree or x for an unmapped key. Malformed or
missing lines, or extra entries, signal SCALA-ERROR with the file name and line.

Examples:

```lisp
(kbm-mapping (read-kbm (make-string-input-stream "! a.kbm
3
0
127
60
69
440
3
0
x
2
")))
=> #(0 NIL 2)
```

### read-scl

`(source &key name)`

Read a Scala scale from SOURCE (a stream, or a pathname or namestring) and
return a TUNING whose description is the file's description line and whose
NAME is the keyword NAME (nil by default). Lines starting with ! are comments.
After the description comes the number of pitches, then one pitch per line
(only the first token counts): with a dot it is cents, otherwise a ratio n/d
or an integer n meaning n/1. The last pitch is the period. Pitches must
ascend. Any malformed line, too few pitches, or extra pitches signal
SCALA-ERROR with the file name and line number.

Examples:

```lisp
(tuning-steps (read-scl (make-string-input-stream "! test.scl
!
A small scale
 3
!
5/4
 701.955 fifth
2
")))
=> #(1 5/4 701.955d0)
(handler-case (read-scl (make-string-input-stream "x
2
5/4
3/0
"))
  (scala-error (c) (scala-error-line c)))
=> 4
```

### register-scale

`(scale)`

Register SCALE under its name, replacing any scale of that name, and
return it. A scale without a name signals SCALE-ERROR.

Examples:

```lisp
(scale-name (register-scale (make-scale :19-edo :reference-step :a4 :name :my-19)))
=> :MY-19
```

### register-tuning

`(tuning)`

Register TUNING under its name, replacing any tuning of that name, and
return it. A tuning without a name signals SCALE-ERROR.

Examples:

```lisp
(tuning-name (register-tuning (make-tuning :edo 22 :name :my-22)))
=> :MY-22
(eq (find-tuning :my-22) (find-tuning :my-22))
=> T
```

### resolve-pitch

`(pitch env)`

Return the frequency in Hz, a double-float, that PITCH resolves to in the
pitch environment ENV (see RESOLVE-STEP for the rules and errors).

Examples:

```lisp
(resolve-pitch :a4 (make-pitch-env))
=> 440.0d0
(resolve-pitch (chord-tone :third) (make-pitch-env :harmony (chord :a :octave 4)))
=> 554.3652619537442d0
(resolve-pitch (ratio-pitch 3/2 :above :a4) (make-pitch-env))
=> 660.0d0
```

### resolve-step

`(pitch env)`

Return the step that PITCH resolves to in the pitch environment ENV, and
the scale it is a step of, as two values. The step is an integer when the
pitch lands exactly on one (ratio pitches in a rational tuning included), else
a real. A degree uses its mode's scale; other pitches use the environment's
scale (see MAKE-PITCH-ENV). Missing context signals PITCH-ERROR, whose
MISSING names it: :MODE, :HARMONY, :OCTAVE, :FUNCTION or :SPELLING.

Examples:

```lisp
(resolve-step :c4 (make-pitch-env))
=> 60
(resolve-step (degree 4) (make-pitch-env :mode (mode :minor :a3)))
=> 64
(handler-case (resolve-step (degree 4) (make-pitch-env))
  (pitch-error (c) (pitch-error-missing c)))
=> :MODE
```

### scale-from-kbm

`(tuning kbm &key name)`

Return a SCALE on TUNING whose reference is the KBM's reference key at its
reference frequency, through the mapping (see KBM-KEY-STEP). An unmapped
reference key signals SCALA-ERROR.

Examples:

```lisp
(step-freq (scale-from-kbm :12-edo (read-kbm (make-string-input-stream "0
0
127
60
69
440
12
"))) 57)
=> 220.0d0
```

### scale-name

`(instance)`

Return the name of the SCALE, a keyword, or nil.

Examples:

```lisp
(scale-name (find-scale :just-c))
=> :JUST-C
```

### scale-p

`(object)`

Return true when X is a SCALE.

Examples:

```lisp
(scale-p (find-scale :just-c))
=> T
```

### scale-reference-freq

`(instance)`

Return the frequency of the SCALE's reference step, a double-float in Hz.

Examples:

```lisp
(scale-reference-freq (find-scale :12-edo-a440))
=> 440.0d0
```

### scale-reference-step

`(instance)`

Return the step of the SCALE whose frequency is given.

Examples:

```lisp
(scale-reference-step (find-scale :12-edo-a440))
=> 69
```

### scale-tuning

`(instance)`

Return the TUNING of the SCALE.

Examples:

```lisp
(tuning-name (scale-tuning (find-scale :12-edo-a440)))
=> :12-EDO
```

### step-freq

`(scale step)`

Return the frequency in Hz, a double-float, of the step STEP (a real) of
SCALE: the reference frequency times the ratio from the reference step to
STEP. A fractional step interpolates in cents.

Examples:

```lisp
(step-freq (find-scale :12-edo-a440) 69)
=> 440.0d0
(step-freq (find-scale :12-edo-a440) 81)
=> 880.0d0
(step-freq (find-scale :just-c) 67)
=> 392.43834795089793d0
```

### step-names

`(scale step)`

Return the note keywords that spell the integer STEP of SCALE, preferred
first: fewest accidentals, sharps before flats, then letter order. Only
octaves 0 and above have names; a scale without names, or a fractional step,
gives nil.

Examples:

```lisp
(step-names (find-scale :12-edo-a440) 60)
=> (:C4 :B+3 :D--4)
(first (step-names (find-scale :12-edo-a440) 61))
=> :C+4
```

### tuning-description

`(instance)`

Return the description of the TUNING (a string, such as a Scala file's
description line), or nil.

Examples:

```lisp
(tuning-description (make-tuning :edo 5 :description "five"))
=> "five"
```

### tuning-edo

`(instance)`

Return the number of equal divisions of the TUNING's period when its
steps are equal in cents (within a millionth of a cent), else nil. Ups and downs
(the ^ and v accidentals) need it.

Examples:

```lisp
(tuning-edo (find-tuning :31-edo))
=> 31
(tuning-edo (find-tuning :just-5-limit))
=> NIL
```

### tuning-name

`(instance)`

Return the name of the TUNING, a keyword, or nil.

Examples:

```lisp
(tuning-name (find-tuning :19-edo))
=> :19-EDO
```

### tuning-p

`(object)`

Return true when X is a TUNING.

Examples:

```lisp
(tuning-p (find-tuning :just-5-limit))
=> T
(tuning-p 12)
=> NIL
```

### tuning-period

`(instance)`

Return the period of the TUNING: a rational ratio (2 for an octave) or a
double-float in cents.

Examples:

```lisp
(tuning-period (find-tuning :bohlen-pierce))
=> 3
```

### tuning-size

`(tuning)`

Return the number of steps in one period of TUNING.

Examples:

```lisp
(tuning-size (find-tuning :12-edo))
=> 12
(tuning-size (find-tuning :bohlen-pierce))
=> 13
```

### tuning-step-cents

`(tuning step)`

Return the size in cents, as a double-float, of the step STEP of TUNING
above its first step. STEP is any real: integers wrap across periods (negative
ones go down), and a fractional step interpolates linearly in cents between
its neighbouring steps.

Examples:

```lisp
(tuning-step-cents (find-tuning :12-edo) 7)
=> 700.0d0
(tuning-step-cents (find-tuning :12-edo) -1)
=> -100.0d0
(tuning-step-cents (find-tuning :12-edo) 1/2)
=> 50.0d0
```

### tuning-step-ratio

`(tuning step)`

Return the frequency ratio of the step STEP of TUNING above its first
step. Integer steps wrap across periods: step s of an n-step tuning is the
period to the power floor(s/n) times step (s mod n). The result is an exact
rational when the step and the period are rational, else a double-float. A
fractional STEP interpolates in cents and returns a double-float.

Examples:

```lisp
(tuning-step-ratio (find-tuning :just-5-limit) 4)
=> 5/4
(tuning-step-ratio (find-tuning :just-5-limit) 16)
=> 5/2
(tuning-step-ratio (find-tuning :just-5-limit) -1)
=> 15/16
(tuning-step-ratio (find-tuning :bohlen-pierce) 13)
=> 3
```

### tuning-steps

`(instance)`

Return the steps of the TUNING: a simple vector whose first element is
1, then each step above it within one period, ascending. A rational is an exact
ratio; a double-float is cents.

Examples:

```lisp
(tuning-steps (make-tuning :ratios '(5/4 3/2)))
=> #(1 5/4 3/2)
(tuning-steps (make-tuning :cents '(100.0d0)))
=> #(1 100.0d0)
```

### write-scl

`(tuning stream)`

Write TUNING to STREAM in Scala .scl format: a comment line, the
description (or the name, or "Nami tuning"), the count, then each step after
the first and the period, ratios as n/d and cents with a dot. READ-SCL reads it
back to the same steps and period. Returns TUNING.

Examples:

```lisp
(let ((text (with-output-to-string (s) (write-scl (make-tuning :ratios '(3/2)) s))))
  (tuning-steps (read-scl (make-string-input-stream text))))
=> #(1 3/2)
```

## Generic functions

### pitch-error-missing

`(condition)`

Return what resolution was missing for the PITCH-ERROR C (:SCALE,
:MODE, :HARMONY, :OCTAVE, :FUNCTION or :SPELLING), or nil.

Examples:

```lisp
(pitch-error-missing (make-condition 'pitch-error :missing :octave))
=> :OCTAVE
```

### pitch-error-pitch

`(condition)`

Return the pitch of the PITCH-ERROR C, or nil.

Examples:

```lisp
(pitch-error-pitch (make-condition 'pitch-error :pitch :c4))
=> :C4
```

### scala-error-file

`(condition)`

Return the file name of the SCALA-ERROR C, or nil for a stream.

Examples:

```lisp
(scala-error-file (make-condition 'scala-error :file "a.scl"))
=> "a.scl"
```

### scala-error-line

`(condition)`

Return the line number, from 1, of the SCALA-ERROR C, or nil.

Examples:

```lisp
(scala-error-line (make-condition 'scala-error :line 3))
=> 3
```

### scale-error-detail

`(condition)`

Return the detail text of the SCALE-ERROR C.

Examples:

```lisp
(scale-error-detail (make-condition 'scale-error :detail "bad"))
=> "bad"
```

### scale-error-value

`(condition)`

Return the offending value of the SCALE-ERROR C, or nil.

Examples:

```lisp
(scale-error-value (make-condition 'scale-error :value 7))
=> 7
```

## Conditions

### pitch-error

A pitch could not be read or resolved. PITCH-ERROR-PITCH
gives the pitch; PITCH-ERROR-MISSING names what resolution needed and did not
have, one of :SCALE, :MODE, :HARMONY, :OCTAVE, :FUNCTION or :SPELLING, or nil
when the pitch itself is malformed.

Examples:

```lisp
(handler-case (error 'pitch-error :detail "no mode" :pitch 2 :missing :mode)
  (pitch-error (c) (pitch-error-missing c)))
=> :MODE
```

### scala-error

A Scala .scl or .kbm file was malformed.
SCALA-ERROR-FILE gives the file name (nil for a stream) and SCALA-ERROR-LINE
the line number, counted from 1.

Examples:

```lisp
(handler-case (error 'scala-error :detail "bad pitch" :file "a.scl" :line 4)
  (scala-error (c) (princ-to-string c)))
=> "a.scl:4: bad pitch"
```

### scale-error

The root of every error nami-scales signals: a malformed
tuning, scale, mode or chord. SCALE-ERROR-DETAIL gives the text and
SCALE-ERROR-VALUE the offending value (nil when there is none).

Examples:

```lisp
(handler-case (error 'scale-error :detail "boom" :value 3)
  (scale-error (c) (list (scale-error-detail c) (scale-error-value c))))
=> ("boom" 3)
```

## Classes and types

### chord

A chord: a root (a spelling such as :C, or an integer step), an
optional octave for the root, and its members, each a function and an
interval, ascending. Make one with the function CHORD.

Examples:

```lisp
(typep (chord :cm7) 'chord)
=> T
```

### kbm

A Scala keyboard mapping (.kbm), from READ-KBM: which keys map to which
scale degrees, and the reference key and frequency.

Examples:

```lisp
(typep (read-kbm (make-string-input-stream "0
0
127
60
69
440.0
12
")) 'kbm)
=> T
```

### mode

A mode: a root step of a scale and the steps above it that are its
degrees, within one period. Degree 0 is the root; degrees beyond the mode's
size continue into the next period. Make one with MAKE-MODE or MODE.

Examples:

```lisp
(typep (mode :major :c4) 'mode)
=> T
```

### pitch-env

A pitch environment: the scale, mode, harmony and transposition that
symbolic pitches resolve against. Until timelines exist it is given
explicitly; later the timeline builds one at each event's position. Make one
with MAKE-PITCH-ENV.

Examples:

```lisp
(typep (make-pitch-env) 'pitch-env)
=> T
```

### scale

A scale: a tuning, the frequency of one of its steps (the reference),
and note names. Steps are numbered absolutely: step 0 is the tuning's first
step in octave -1, so in a 12-step scale C4 is step 60, as in MIDI. Make one
with MAKE-SCALE or SCALE-FROM-KBM; it is immutable.

Examples:

```lisp
(typep (find-scale :12-edo-a440) 'scale)
=> T
```

### tuning

A tuning: the steps of one period above its first step, and the period.
Each step and the period is a rational (an exact frequency ratio) or a
double-float (a size in cents). Make one with MAKE-TUNING or READ-SCL; it is
immutable.

Examples:

```lisp
(typep (find-tuning :12-edo) 'tuning)
=> T
```

---

Generated by lisp/tools/reference.lisp; do not edit.
