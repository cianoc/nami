# nami-patterns

Nami patterns: TidalCycles-style functions of exact time.

## Functions

### !%

`(&rest patterns)`

Take the earlier values of PATTERNS modulo the later (a pitch class, say),
keeping the rhythm of the left pattern. The ! marks the side whose structure
is kept, and !%! keeps both. Takes two or more patterns, folded left to
right. See also %! and !%!.
The result keeps the length of a phrase on the left.

Examples:

```lisp
(mapcar #'event-value
        (query (!% (seq 60 62 64) 12)
               0 4))
=> (0 2 4)
```

### !%!

`(&rest patterns)`

Take the earlier values of PATTERNS modulo the later (a pitch class, say),
keeping the rhythm of both patterns. The ! marks the side whose structure is
kept, and !%! keeps both. Takes two or more patterns, folded left to right.
See also !% and %!.
The result has the shorter length of two phrases, or
the length of the one phrase among them.

Examples:

```lisp
(mapcar #'event-value
        (query (!%! (seq 60 62 64) 12)
               0 4))
=> (0 2 4)
```

### !*

`(&rest patterns)`

Multiply the values of PATTERNS (to scale an amplitude, say), keeping the
rhythm of the left pattern. The ! marks the side whose structure is kept,
and !*! keeps both. Takes two or more patterns, folded left to right. See
also *! and !*!.
The result keeps the length of a phrase on the left.

Examples:

```lisp
(mapcar #'event-value
        (query (!* (seq (fields :s :bd :amp 1) (fields :s :sn :amp 3/4))
                   1/2)
               0 4))
=> (#<FIELDS :S :BD :AMP 1/2> #<FIELDS :S :SN :AMP 3/8>)
```

### !*!

`(&rest patterns)`

Multiply the values of PATTERNS (to scale an amplitude, say), keeping the
rhythm of both patterns. The ! marks the side whose structure is kept, and
!*! keeps both. Takes two or more patterns, folded left to right. See also
!* and *!.
The result has the shorter length of two phrases, or
the length of the one phrase among them.

Examples:

```lisp
(mapcar #'event-value
        (query (!*! (seq (fields :s :bd :amp 1) (fields :s :sn :amp 3/4))
                    1/2)
               0 4))
=> (#<FIELDS :S :BD :AMP 1/2> #<FIELDS :S :SN :AMP 3/8>)
```

### !+

`(&rest patterns)`

Add the values of PATTERNS (a melody and a transposition, say), keeping the
rhythm of the left pattern. The ! marks the side whose structure is kept,
and !+! keeps both. Takes two or more patterns, folded left to right. See
also +! and !+!.
The result keeps the length of a phrase on the left.

Examples:

```lisp
(mapcar #'event-value
        (query (!+ (seq 60 62 64) 12)
               0 4))
=> (72 74 76)
(query (!+ (seq 60 62) (seq 0 7 12))
       0 2)
=> (#<EVENT 60 whole [0, 2) part [0, 4/3)> #<EVENT 67 whole [0, 2) part [4/3, 2)>)
```

### !+!

`(&rest patterns)`

Add the values of PATTERNS (a melody and a transposition, say), keeping the
rhythm of both patterns. The ! marks the side whose structure is kept, and
!+! keeps both. Takes two or more patterns, folded left to right. See also
!+ and +!.
The result has the shorter length of two phrases, or
the length of the one phrase among them.

Examples:

```lisp
(mapcar #'event-value
        (query (!+! (seq 60 62 64) 12)
               0 4))
=> (72 74 76)
(query (!+! (seq 60 62) (seq 0 7 12))
       0 2)
=> (#<EVENT 60 whole [0, 4/3) part [0, 4/3)> #<EVENT 67 whole [4/3, 2) part [4/3, 2)>)
```

### !-

`(&rest patterns)`

Subtract the later values of PATTERNS from the earlier, keeping the rhythm
of the left pattern. The ! marks the side whose structure is kept, and !-!
keeps both. Takes two or more patterns, folded left to right. See also -!
and !-!.
The result keeps the length of a phrase on the left.

Examples:

```lisp
(mapcar #'event-value
        (query (!- (seq 72 74 76) 12)
               0 4))
=> (60 62 64)
```

### !-!

`(&rest patterns)`

Subtract the later values of PATTERNS from the earlier, keeping the rhythm
of both patterns. The ! marks the side whose structure is kept, and !-!
keeps both. Takes two or more patterns, folded left to right. See also !-
and -!.
The result has the shorter length of two phrases, or
the length of the one phrase among them.

Examples:

```lisp
(mapcar #'event-value
        (query (!-! (seq 72 74 76) 12)
               0 4))
=> (60 62 64)
```

### !/

`(&rest patterns)`

Divide the earlier values of PATTERNS by the later (integers give exact
rationals), keeping the rhythm of the left pattern. The ! marks the side
whose structure is kept, and !/! keeps both. Takes two or more patterns,
folded left to right. See also /! and !/!.
The result keeps the length of a phrase on the left.

Examples:

```lisp
(mapcar #'event-value
        (query (!/ (seq 1 3) 2)
               0 4))
=> (1/2 3/2)
```

### !/!

`(&rest patterns)`

Divide the earlier values of PATTERNS by the later (integers give exact
rationals), keeping the rhythm of both patterns. The ! marks the side whose
structure is kept, and !/! keeps both. Takes two or more patterns, folded
left to right. See also !/ and /!.
The result has the shorter length of two phrases, or
the length of the one phrase among them.

Examples:

```lisp
(mapcar #'event-value
        (query (!/! (seq 1 3) 2)
               0 4))
=> (1/2 3/2)
```

### !<

`(&rest patterns)`

Merge the fields of PATTERNS, the left side winning where both have a field,
keeping the rhythm of the left pattern. The ! marks the side whose structure
is kept, and !<! keeps both. Takes two or more patterns, folded left to
right. See also <! and !<!. To build the values, see FIELDS and AS-FIELD.
The result keeps the length of a phrase on the left.

Examples:

```lisp
(mapcar #'event-value
        (query (!< (fields :note 60 :amp 1)
                   (fields :amp 1/2 :instrument :bells))
               0 4))
=> (#<FIELDS :AMP 1 :INSTRUMENT :BELLS :NOTE 60>)
(query (!< (seq (fields :note 60) (fields :note 64))
           (fields :instrument :bells :amp 1/2))
       0 4)
=> (#<EVENT #<FIELDS :INSTRUMENT :BELLS :AMP 1/2 :NOTE 60> whole [0, 2) part [0, 2)> #<EVENT #<FIELDS :INSTRUMENT :BELLS :AMP 1/2 :NOTE 64> whole [2, 4) part [2, 4)>)
```

### !<!

`(&rest patterns)`

Merge the fields of PATTERNS, the left side winning where both have a field,
keeping the rhythm of both patterns. The ! marks the side whose structure is
kept, and !<! keeps both. Takes two or more patterns, folded left to right.
See also !< and <!.
The result has the shorter length of two phrases, or
the length of the one phrase among them.

Examples:

```lisp
(mapcar #'event-value
        (query (!<! (fields :note 60 :amp 1)
                    (fields :amp 1/2 :instrument :bells))
               0 4))
=> (#<FIELDS :AMP 1 :INSTRUMENT :BELLS :NOTE 60>)
(query (!<! (seq (fields :note 60) (fields :note 64))
            (fields :instrument :bells :amp 1/2))
       0 4)
=> (#<EVENT #<FIELDS :INSTRUMENT :BELLS :AMP 1/2 :NOTE 60> whole [0, 2) part [0, 2)> #<EVENT #<FIELDS :INSTRUMENT :BELLS :AMP 1/2 :NOTE 64> whole [2, 4) part [2, 4)>)
```

### !>

`(&rest patterns)`

Merge the fields of PATTERNS, the right side winning where both have a
field, keeping the rhythm of the left pattern. The ! marks the side whose
structure is kept, and !>! keeps both. Takes two or more patterns, folded
left to right. See also >! and !>!. To build the values, see FIELDS and
AS-FIELD.
The result keeps the length of a phrase on the left.

Examples:

```lisp
(mapcar #'event-value
        (query (!> (fields :note 60 :amp 1)
                   (fields :amp 1/2 :instrument :bells))
               0 4))
=> (#<FIELDS :NOTE 60 :AMP 1/2 :INSTRUMENT :BELLS>)
(query (!> (seq (fields :note 60) (fields :note 64))
           (fields :instrument :bells :amp 1/2))
       0 4)
=> (#<EVENT #<FIELDS :NOTE 60 :INSTRUMENT :BELLS :AMP 1/2> whole [0, 2) part [0, 2)> #<EVENT #<FIELDS :NOTE 64 :INSTRUMENT :BELLS :AMP 1/2> whole [2, 4) part [2, 4)>)
(phrase-length (!> (phrase (euclid 3 8) 4) (fields :note 60)))
=> 4
```

### !>!

`(&rest patterns)`

Merge the fields of PATTERNS, the right side winning where both have a
field, keeping the rhythm of both patterns. The ! marks the side whose
structure is kept, and !>! keeps both. Takes two or more patterns, folded
left to right. See also !> and >!.
The result has the shorter length of two phrases, or
the length of the one phrase among them.

Examples:

```lisp
(mapcar #'event-value
        (query (!>! (fields :note 60 :amp 1)
                    (fields :amp 1/2 :instrument :bells))
               0 4))
=> (#<FIELDS :NOTE 60 :AMP 1/2 :INSTRUMENT :BELLS>)
(query (!>! (seq (fields :note 60) (fields :note 64))
            (fields :instrument :bells :amp 1/2))
       0 4)
=> (#<EVENT #<FIELDS :NOTE 60 :INSTRUMENT :BELLS :AMP 1/2> whole [0, 2) part [0, 2)> #<EVENT #<FIELDS :NOTE 64 :INSTRUMENT :BELLS :AMP 1/2> whole [2, 4) part [2, 4)>)
(phrase-length (!>! (phrase (fields :a 1) 4) (phrase (fields :b 2) 2)))
=> 2
```

### %!

`(&rest patterns)`

Take the earlier values of PATTERNS modulo the later (a pitch class, say),
keeping the rhythm of the right pattern. The ! marks the side whose
structure is kept, and !%! keeps both. Takes two or more patterns, folded
left to right. See also !% and !%!.
The result keeps the length of a phrase on the right.

Examples:

```lisp
(mapcar #'event-value
        (query (%! (seq 60 62 64) 12)
               0 4))
=> (0 2 4)
```

### *!

`(&rest patterns)`

Multiply the values of PATTERNS (to scale an amplitude, say), keeping the
rhythm of the right pattern. The ! marks the side whose structure is kept,
and !*! keeps both. Takes two or more patterns, folded left to right. See
also !* and !*!.
The result keeps the length of a phrase on the right.

Examples:

```lisp
(mapcar #'event-value
        (query (*! (seq (fields :s :bd :amp 1) (fields :s :sn :amp 3/4))
                   1/2)
               0 4))
=> (#<FIELDS :S :BD :AMP 1/2> #<FIELDS :S :SN :AMP 3/8>)
```

### +!

`(&rest patterns)`

Add the values of PATTERNS (a melody and a transposition, say), keeping the
rhythm of the right pattern. The ! marks the side whose structure is kept,
and !+! keeps both. Takes two or more patterns, folded left to right. See
also !+ and !+!.
The result keeps the length of a phrase on the right.

Examples:

```lisp
(mapcar #'event-value
        (query (+! (seq 60 62 64) 12)
               0 4))
=> (72 74 76)
(query (+! (seq 60 62) (seq 0 7 12))
       0 2)
=> (#<EVENT 60 whole [0, 4/3) part [0, 4/3)> #<EVENT 67 whole [4/3, 8/3) part [4/3, 2)>)
```

### -!

`(&rest patterns)`

Subtract the later values of PATTERNS from the earlier, keeping the rhythm
of the right pattern. The ! marks the side whose structure is kept, and !-!
keeps both. Takes two or more patterns, folded left to right. See also !-
and !-!.
The result keeps the length of a phrase on the right.

Examples:

```lisp
(mapcar #'event-value
        (query (-! (seq 72 74 76) 12)
               0 4))
=> (60 62 64)
```

### /!

`(&rest patterns)`

Divide the earlier values of PATTERNS by the later (integers give exact
rationals), keeping the rhythm of the right pattern. The ! marks the side
whose structure is kept, and !/! keeps both. Takes two or more patterns,
folded left to right. See also !/ and !/!.
The result keeps the length of a phrase on the right.

Examples:

```lisp
(mapcar #'event-value
        (query (/! (seq 1 3) 2)
               0 4))
=> (1/2 3/2)
```

### <!

`(&rest patterns)`

Merge the fields of PATTERNS, the left side winning where both have a field,
keeping the rhythm of the right pattern. The ! marks the side whose
structure is kept, and !<! keeps both. Takes two or more patterns, folded
left to right. See also !< and !<!.
The result keeps the length of a phrase on the right.

Examples:

```lisp
(mapcar #'event-value
        (query (<! (fields :note 60 :amp 1)
                   (fields :amp 1/2 :instrument :bells))
               0 4))
=> (#<FIELDS :AMP 1 :INSTRUMENT :BELLS :NOTE 60>)
(query (<! (seq (fields :note 60) (fields :note 64))
           (fields :instrument :bells :amp 1/2))
       0 4)
=> (#<EVENT #<FIELDS :INSTRUMENT :BELLS :AMP 1/2 :NOTE 60> whole [0, 4) part [0, 2)> #<EVENT #<FIELDS :INSTRUMENT :BELLS :AMP 1/2 :NOTE 64> whole [0, 4) part [2, 4)>)
```

### >!

`(&rest patterns)`

Merge the fields of PATTERNS, the right side winning where both have a
field, keeping the rhythm of the right pattern. The ! marks the side whose
structure is kept, and !>! keeps both. Takes two or more patterns, folded
left to right. See also !> and !>!.
The result keeps the length of a phrase on the right.

Examples:

```lisp
(mapcar #'event-value
        (query (>! (fields :note 60 :amp 1)
                   (fields :amp 1/2 :instrument :bells))
               0 4))
=> (#<FIELDS :NOTE 60 :AMP 1/2 :INSTRUMENT :BELLS>)
(query (>! (seq (fields :note 60) (fields :note 64))
           (fields :instrument :bells :amp 1/2))
       0 4)
=> (#<EVENT #<FIELDS :NOTE 60 :INSTRUMENT :BELLS :AMP 1/2> whole [0, 4) part [0, 2)> #<EVENT #<FIELDS :NOTE 64 :INSTRUMENT :BELLS :AMP 1/2> whole [0, 4) part [2, 4)>)
(phrase-length (>! (fields :amp 1/2) (phrase (euclid 3 8) 4)))
=> 4
```

### almost-always

`(fn p &key (salt 0) repeat-each-pass)`

Return P with FN applied to each event with probability 9/10. This is
SOMETIMES-BY with X = 9/10.

Examples:

```lisp
(mapcar #'event-value
        (query (almost-always (lambda (p) (!+! p 100)) (seq 1 2 3 4)) 0 4))
=> (101 102 103 104)
```

### almost-never

`(fn p &key (salt 0) repeat-each-pass)`

Return P with FN applied to each event with probability 1/10. This is
SOMETIMES-BY with X = 1/10.

Examples:

```lisp
(mapcar #'event-value
        (query (almost-never (lambda (p) (!+! p 100)) (seq 1 2 3 4)) 0 4))
=> (1 2 3 4)
```

### anga-at

`(tl pos)`

Return (values ANGA-INDEX BEAT-IN-ANGA ANGA-KIND) at POS on TL.

Examples:

```lisp
(multiple-value-list (anga-at (make-timeline :meter :adi) (bar 1 5)))
=> (2 1 :DRUTAM)
```

### apply-groove

`(tl-or-groove p)`

Apply a GROOVE template (from TL-OR-GROOVE, either a GROOVE or a TIMELINE
whose :GROOVE lane is read at each event's onset) to pattern P, shifting wholes
and parts by the step offset and scaling :VELOCITY on fields maps. Widens the
query window and clips shifted parts to [START, END) for split consistency.
A phrase keeps its length.

Examples:

```lisp
(event-whole-start
 (third (query (apply-groove (make-groove 1/2 '(0 1/16)) (seq :a :b)) 0 1 (make-context :cycle 1))))
=> 9/16
```

### as-field

`(key p)`

Return P with each value v replaced by (fields KEY v). A KEY that is not
a keyword signals FIELDS-ERROR when the pattern is queried. A phrase keeps its
length.

Examples:

```lisp
(mapcar #'event-value (query (as-field :note (seq 60 62)) 0 4))
=> (#<FIELDS :NOTE 60> #<FIELDS :NOTE 62>)
(phrase-length (as-field :note (phrase (seq 60 62) 4)))
=> 4
```

### bar

`(n &optional (beat 1))`

Return a 1-based bar position for bar N (integer >= 1) and 1-based BEAT
within the bar (exact rational >= 1, default 1). For example, (bar 5 1) is the
downbeat of bar 5, and (bar 5 3/2) is "the and of 1".

Examples:

```lisp
(bar-pos-bar (bar 5 1))
=> 5
(bar-pos-beat (bar 5 3/2))
=> 3/2
```

### bar->beats

`(tl pos)`

Convert POS (a BAR-POS from BAR, or an exact rational beat count) to an
exact rational number of beats from the start of TL. (bar 1 1) is 0 beats in.

Examples:

```lisp
(bar->beats (make-timeline) (bar 5 3/2))
=> 33/2
```

### bar-at

`(tl pos)`

Return the 1-based integer bar number containing POS (beats or BAR-POS) on TL.
For negative beats before bar 1, returns 0, -1, ... (for example (bar-at tl -1) => 0).

Examples:

```lisp
(bar-at (make-timeline) 16)
=> 5
(bar-at (make-timeline) -1)
=> 0
```

### bar-fraction

`(tl pos)`

Return the exact rational fraction in [0, 1) of POS within its bar on TL.

Examples:

```lisp
(bar-fraction (make-timeline) 17)
=> 1/4
```

### bar-pos-bar

`(instance)`

The 1-based bar number of BAR-POS.

Examples:

```lisp
(bar-pos-bar (bar 5 3/2))
=> 5
```

### bar-pos-beat

`(instance)`

The 1-based beat within the bar of BAR-POS, an exact rational.

Examples:

```lisp
(bar-pos-beat (bar 5 3/2))
=> 3/2
```

### bar-pos-p

`(object)`

Return T when OBJECT is a BAR-POS created by BAR, else NIL.

Examples:

```lisp
(bar-pos-p (bar 5))
=> T
```

### beat-in-bar

`(tl pos)`

Return the 1-based exact rational beat within the bar for POS on TL.

Examples:

```lisp
(beat-in-bar (make-timeline) 33/2)
=> 3/2
```

### beats

`(n)`

Validate and return N as an exact rational number of beats. A float signals
TIME-NOT-RATIONAL.

Examples:

```lisp
(beats 5)
=> 5
(beats 3/2)
=> 3/2
```

### cat

`(&rest ps)`

Return the patterns PS one per cycle, in turn (Tidal's slowcat). In cycle
n (numbered from 0), child i = n mod k plays its cycle m = floor((n - i) / k),
shifted so that its cycle m lands on cycle n. With no arguments the result is
silence; with one, that pattern.

Examples:

```lisp
(mapcar #'event-value (query (cat :a :b) 0 16))
=> (:A :B :A :B)
(mapcar #'event-part-start (query (cat :a :b) 0 16))
=> (0 4 8 12)
```

### check-time

`(x)`

Return X when it is an exact rational, else signal TIME-NOT-RATIONAL.
A float, infinity, NaN or non-number is not a time; for a finite float the
detail names the rational to write instead.

Examples:

```lisp
(check-time 3/2)
=> 3/2
(handler-case (check-time 0.5) (time-not-rational () :signalled))
=> :SIGNALLED
```

### choose

`(list &key (salt 0) repeat-each-pass)`

Return a continuous pattern choosing at random among the values of LIST,
as RAND picks an index. An empty LIST signals PATTERN-ERROR, and a function in
LIST signals FIELDS-ERROR. SALT and REPEAT-EACH-PASS are as for RAND.

Examples:

```lisp
(mapcar #'event-value (query (segment 4 (choose '(:a :b :c))) 0 4))
=> (:A :C :C :B)
(handler-case (choose '()) (pattern-error () :signalled))
=> :SIGNALLED
```

### chunk

`(n fn p &key over)`

Return P with FN applied, in cycle c (numbered from 0), to the (mod c N)-th
of N equal parts of the cycle, chosen by whole start. N must be a positive
integer, else PATTERN-ERROR is signalled. FN is called once, with P (a phrase
without its length, so FN works cycle by cycle), and its result is made a
pattern by TO-PATTERN. With OVER, a positive rational number of beats, each
OVER-beat span j from 0 beats applies FN to its (mod j N)-th part instead. On a
phrase of length L without OVER, the phrase plays once per step, yielding a
phrase of length N * L; with OVER (a divisor of L), it splits the phrase in
place and keeps length L.

Examples:

```lisp
(mapcar #'event-value
        (query (chunk 4 (lambda (p) (!+! p 10)) (seq 1 2 3 4)) 0 16))
=> (11 2 3 4 1 12 3 4 1 2 13 4 1 2 3 14)
```

### combine

`(fn a b &key (structure :both))`

Return a pattern of the events of A and B joined by (FN va vb), the
values of an A event and a B event that overlap. A and B are made patterns by
TO-PATTERN. STRUCTURE says whose wholes the result has, as in Tidal: :left
(A's, one event per overlap with B, so an A event is fragmented where B
changes), :right (B's, likewise), or :both (the intersection of the two
wholes, and of the parts). FN returning a function signals FIELDS-ERROR.
A phrase's length is kept from the side whose structure is kept: with :both,
the shorter of two lengths, or the one there is.

Examples:

```lisp
(mapcar #'event-value
        (query (combine #'+ (seq 1 2) (seq 10 20 30)) 0 4))
=> (11 21 22 32)
(query (combine #'+ (seq 1 2) (seq 10 20 30) :structure :left) 0 2)
=> (#<EVENT 11 whole [0, 2) part [0, 4/3)> #<EVENT 21 whole [0, 2) part [4/3, 2)>)
(query (combine #'+ (seq 1 2) (seq 10 20 30) :structure :right) 0 2)
=> (#<EVENT 11 whole [0, 4/3) part [0, 4/3)> #<EVENT 21 whole [4/3, 8/3) part [4/3, 2)>)
(phrase-length (combine #'+ (phrase (seq 1 2) 4) (phrase 10 2)))
=> 2
```

### context-cycle

`(instance)`

The context's cycle length in beats (a positive rational), :bar, or :free.

Examples:

```lisp
(context-cycle (make-context))
=> 4
(context-cycle (make-context :cycle :free))
=> :FREE
```

### context-loop

`(instance)`

The context's loop region, nil or a cons (start . end) of beats.

Examples:

```lisp
(context-loop (make-context :loop '(0 . 8)))
=> (0 . 8)
(context-loop (make-context))
=> NIL
```

### context-part

`(instance)`

The optional keyword part name bound to CTX for Level 3 timeline :SWING
lane lookup, or NIL.

Examples:

```lisp
(context-part (make-context))
=> NIL
(context-part (make-context :part :drums))
=> :DRUMS
```

### context-pass

`(instance)`

The context's pass number, an integer >= 0; 0 for a context made without
one.

Examples:

```lisp
(context-pass (make-context))
=> 0
(context-pass (make-context :pass 2))
=> 2
```

### context-salt

`(instance)`

The context's integer salt (for example a player's :salt); 0 by default.

Examples:

```lisp
(context-salt (make-context))
=> 0
(context-salt (make-context :salt 3))
=> 3
```

### context-seed

`(instance)`

The context's random seed, an integer; 0 for a context made without one.

Examples:

```lisp
(context-seed (make-context))
=> 0
(context-seed (make-context :seed 7))
=> 7
```

### context-swap-beats

`(instance)`

The exact rational beat position where a phrase starts playing (0 offline,
the swap point live). Used by (land-on :sam ...).

Examples:

```lisp
(context-swap-beats (make-context))
=> 0
(context-swap-beats (make-context :swap-beats 8))
=> 8
```

### context-swing

`(instance)`

The player-level swing spec bound to CTX, or NIL.

Examples:

```lisp
(context-swing (make-context))
=> NIL
(context-swing (make-context :swing 1/3))
=> 1/3
```

### context-timeline

`(instance)`

The immutable TIMELINE-SNAPSHOT bound to CTX, or NIL.

Examples:

```lisp
(context-timeline (make-context))
=> NIL
(timeline-snapshot-p (context-timeline (make-context :timeline (make-timeline))))
=> T
```

### context-with

`(ctx &key (cycle (context-cycle ctx) cycle-p) (seed (context-seed ctx)) (pass (context-pass ctx)) (loop (context-loop ctx)) (salt (context-salt ctx)) (timeline (context-timeline ctx)) (swing (context-swing ctx)) (part (context-part ctx)) (swap-beats (context-swap-beats ctx)))`

Return a copy of CTX with the given slots changed. Slots not given keep
their value in CTX; the new values are checked as by MAKE-CONTEXT.

Examples:

```lisp
(context-cycle (context-with (make-context) :cycle 2))
=> 2
(context-seed (context-with (make-context :seed 5) :cycle 2))
=> 5
```

### convert-position

`(from-tl to-tl pos)`

Convert POS (a BAR-POS or exact rational beats) on FROM-TL to the exact
corresponding beats on TO-TL. Derived timelines sharing an ancestor convert by
exact rational ratio unless either has a local :TEMPO override; independent
timelines (and locally-temped derived timelines) convert via seconds.

Examples:

```lisp
(let ((a (make-timeline :tempo 120))
      (b (make-timeline :tempo 60)))
  (convert-position a b 4))
=> 2
```

### counter

`(structure &key (from 0) (by 1) (region-start 0) (salt 0) repeat-each-pass)`

Return a pattern that counts the onsets of STRUCTURE: its events have the
values FROM, FROM + BY, ... in onset order. FROM and BY must be numbers, else
PATTERN-ERROR is signalled. REGION-START, SALT and REPEAT-EACH-PASS are as for
UNFOLD.

Examples:

```lisp
(mapcar #'event-value (query (counter (seq :a :b :c)) 0 4))
=> (0 1 2)
(mapcar #'event-value (query (counter (seq :a :b :c) :from 10 :by 5) 0 8))
=> (10 15 20 25 30 35)
(mapcar #'event-value
        (query (counter (seq :a :b)) 0 4
               (make-context :pass 1 :loop '(0 . 4))))
=> (2 3)
(mapcar #'event-value
        (query (counter (seq :a :b) :repeat-each-pass t) 0 4
               (make-context :pass 1 :loop '(0 . 4))))
=> (0 1)
```

### cue-action

`(instance)`

The pure-data action descriptor of CUE.

Examples:

```lisp
(cue-action (make-cue :intro :start))
=> :START
```

### cue-at

`(tl pos &key (pass 0) (default nil))`

Return the CUE at POS on TL, or DEFAULT (nil) when unset. Never executes
any action.

Examples:

```lisp
(cue-at (make-timeline) (bar 1))
=> NIL
```

### cue-data

`(instance)`

The pure-data payload of CUE, or NIL.

Examples:

```lisp
(cue-data (make-cue :intro :start :data '(:bar 1)))
=> (:BAR 1)
```

### cue-name

`(instance)`

The name of CUE.

Examples:

```lisp
(cue-name (make-cue :intro :start))
=> :INTRO
```

### cue-p

`(object)`

Return T when OBJECT is a CUE, else NIL.

Examples:

```lisp
(cue-p (make-cue :intro :start))
=> T
```

### cues-in

`(tl start end &key (pass 0) local-only)`

Return a list of (BEATS . CUE) pairs for all :CUE entries on TL whose
position in beats lies in [START, END). PASS (default 0) is passed to
:COMPUTED cue functions. When LOCAL-ONLY is true, only TL's own :CUE entries
are returned without inheriting from parent timelines. Never executes any
action.

Examples:

```lisp
(let ((tl (make-timeline)))
  (timeline-set tl :cue 4 (make-cue :a :go))
  (length (cues-in tl 0 8)))
=> 1
```

### cycle-end

`(ctx n)`

Return the end, in beats, of cycle N, an integer (numbered from 0), in CTX.

Examples:

```lisp
(cycle-end (make-context) 2)
=> 12
```

### cycle-number

`nil`

Return a pattern with one event per cycle whose value is the cycle's
integer number (numbered from 0), and whose whole is the cycle.

Examples:

```lisp
(mapcar #'event-value (query (cycle-number) 0 12))
=> (0 1 2)
```

### cycle-of

`(ctx time)`

Return the integer index of the cycle of CTX containing TIME, a rational.
Cycles are numbered from 0. Signal NO-CYCLE when the cycle of CTX is :free.

Examples:

```lisp
(cycle-of (make-context) 9)
=> 2
(cycle-of (make-context :cycle 1) -1/2)
=> -1
```

### cycle-start

`(ctx n)`

Return the start, in beats, of cycle N, an integer (numbered from 0), in CTX.

Examples:

```lisp
(cycle-start (make-context) 2)
=> 8
(cycle-start (make-context :cycle 3/2) 2)
=> 3
```

### degrade-by

`(x p &key (salt 0) repeat-each-pass)`

Return the events of P whose random value is at least X: each event is
dropped with probability X. The random value is (rand-at seed pass t SALT) at
the midpoint t of the event's whole (its part, if continuous). With
REPEAT-EACH-PASS every pass keeps what pass 0 keeps. P is made a pattern by
TO-PATTERN.

Examples:

```lisp
(mapcar #'event-value (query (degrade-by 1/2 (seq 1 2 3 4 5 6 7 8)) 0 4))
=> (1 2 4 6 8)
(mapcar #'event-value
        (query (degrade-by 1/2 (seq 1 2 3 4 5 6 7 8)) 0 4 (make-context :pass 1)))
=> (1 2 3 4 5 6)
(mapcar #'event-value
        (query (degrade-by 1/2 (seq 1 2 3 4 5 6 7 8) :repeat-each-pass t)
               0 4 (make-context :pass 1)))
=> (1 2 4 6 8)
```

### density-at

`(tl pos &key (pass 0) (default nil default-p))`

Return the density value at POS on TL. Signals TIMELINE-ERROR unless
DEFAULT is given when unset.

Examples:

```lisp
(let ((tl (make-timeline)))
  (timeline-set tl :density (bar 1) 1/2)
  (density-at tl (bar 1)))
=> 1/2
```

### derive-timeline

`(parent &key name (ratio 1) (meter nil meter-p) (tempo nil tempo-p) (beat-unit nil beat-unit-p))`

Create a new TIMELINE derived from PARENT with speed RATIO (exact positive
rational; child-beats = parent-beats * RATIO). Unset lanes (including :METER,
:TEMPO, and :BEAT-UNIT unless explicitly passed) inherit from PARENT; for :METER
and :TEMPO, the child inherits the parent's scaled entries only up to its first
own entry for that lane (whether set at creation or later), and from that entry
onward only the child's entries apply. As-written (bar n) entries resolve
against the resulting merged map.

Examples:

```lisp
(let* ((p (make-timeline :name :main))
       (c (derive-timeline p :name :poly :ratio 3/2)))
  (convert-position p c 2))
=> 3
```

### eduppu

`(offset pattern &key (unit :beats))`

Offset PATTERN relative to sam by OFFSET, a signed exact rational (positive
is anagata, after sam; negative is atita, before sam). UNIT is :BEATS (default)
or :NADAI. With :UNIT :NADAI, OFFSET is measured in nadai subdivisions: on an
endless pattern each sam uses its own nadai, on a fixed LAND-ON target it uses
the nadai at that target, and on a phrase it uses the nadai at bar 1 beat 1
(defaulting to 4 when no timeline is in the query context).

Negative offsets are never clipped at beat 0 and drop phrase length; passing
the result to THEN (or PHRASE-LENGTH) signals PATTERN-ERROR stating that a
negative eduppu offset has no phrase length.

Examples:

```lisp
(mapcar #'event-whole-start (query (eduppu 1/2 (then (phrase :a 1) (phrase :b 1))) 0 4))
=> (1/2 3/2)
(mapcar #'event-whole-start (query (eduppu -1/2 (then (phrase :a 1) (phrase :b 1))) -2 4))
=> (-1/2 1/2)
```

### elapsed->position

`(tl elapsed)`

Convert monotonic ELAPSED beats on TL to (values POSITION-BEATS PASS).
When a loop (LS . LE) is active and ELAPSED >= LS, wraps POSITION-BEATS into
[LS, LE) and increments PASS from 0; otherwise returns (values ELAPSED 0).

Examples:

```lisp
(let ((tl (make-timeline)))
  (set-loop tl 4)
  (multiple-value-list (elapsed->position tl 20)))
=> (4 1)
```

### euclid

`(k n &key (rotate 0) (value (fields)))`

Return a pattern of K notes spread as evenly as possible over N equal
steps per cycle (Tidal's Bjorklund), each note one step long with the value
VALUE, by default the empty fields map, so merge fields into them, as in
(!> (euclid 3 8) (fields :freq 48)). ROTATE r starts the sequence at step r.
A negative K gives the complement of (euclid |K| N). K = 0 is silence. K, N
and ROTATE must be integers with N positive and |K| <= N, else PATTERN-ERROR
is signalled.

Examples:

```lisp
(mapcar #'event-whole-start (query (euclid 3 8) 0 4))
=> (0 3/2 3)
(mapcar #'event-whole-start (query (euclid 3 8 :rotate 2) 0 4))
=> (1/2 2 3)
(mapcar #'event-whole-start (query (euclid -3 8) 0 4))
=> (1/2 1 2 5/2 7/2)
(query (!> (euclid 3 8) (fields :freq 48)) 0 4)
=> (#<EVENT #<FIELDS :FREQ 48> whole [0, 1/2) part [0, 1/2)> #<EVENT #<FIELDS :FREQ 48> whole [3/2, 2) part [3/2, 2)> #<EVENT #<FIELDS :FREQ 48> whole [3, 7/2) part [3, 7/2)>)
(mapcar #'event-value (query (euclid 2 4 :value :hit) 0 4))
=> (:HIT :HIT)
(handler-case (euclid 5 4) (pattern-error () :signalled))
=> :SIGNALLED
```

### event-onset-p

`(e)`

Return true when the event E has a whole and the whole starts where the
part does. A fragment cut from the middle of a whole, and a continuous event,
are not onsets.

Examples:

```lisp
(mapcar #'event-onset-p (query (per-cycle :a) 0 2))
=> (T)
(mapcar #'event-onset-p (query (per-cycle :a) 2 6))
=> (NIL T)
```

### event-part-end

`(instance)`

Return the end of the event's part, a rational. The part lies inside the
span that was queried.

Examples:

```lisp
(event-part-end (first (query (seq :a :b) 0 1)))
=> 1
```

### event-part-start

`(instance)`

Return the start of the event's part, a rational.

Examples:

```lisp
(event-part-start (second (query (seq :a :b) 0 4)))
=> 2
```

### event-value

`(instance)`

Return the value of the event.

Examples:

```lisp
(event-value (first (query (seq :a :b) 0 4)))
=> :A
```

### event-whole-end

`(instance)`

Return the end of the event's whole, or nil when it is continuous.

Examples:

```lisp
(event-whole-end (first (query (seq :a :b) 0 4)))
=> 2
```

### event-whole-start

`(instance)`

Return the start of the event's whole, or nil when it is continuous.

Examples:

```lisp
(event-whole-start (first (query (seq :a :b) 0 4)))
=> 0
(event-whole-start (make-event :part-start 0 :part-end 1 :value 1))
=> NIL
```

### every-n

`(n fn p &key (offset 0))`

Return P with FN applied to it in the cycles c (numbered from 0) where
(mod (- c OFFSET) N) is 0. FN is called once, with P (a phrase without its
length, so FN works cycle by cycle), and its result is made a pattern by
TO-PATTERN; a phrase keeps its length. N must be a positive integer and OFFSET
an integer, else PATTERN-ERROR is signalled.

Examples:

```lisp
(mapcar #'event-value (query (every-n 2 #'rev (seq 1 2)) 0 12))
=> (2 1 1 2 2 1)
(mapcar #'event-value (query (every-n 2 #'rev (seq 1 2) :offset 1) 0 12))
=> (1 2 2 1 1 2)
```

### expand-tuples

`(p)`

Return P with each tuple value turned into one event per element, with
the same whole and part. A fields value with tuple fields gives as many events
as its longest tuple, event i taking element i (wrapping) of each tuple field.
Other values pass through. P is made a pattern by TO-PATTERN. A phrase keeps
its length.

Examples:

```lisp
(mapcar #'event-value (query (expand-tuples (per-cycle (tuple 60 64 67))) 0 4))
=> (60 64 67)
(mapcar #'event-value
        (query (expand-tuples (per-cycle (fields :note (tuple 60 64) :amp 1))) 0 4))
=> (#<FIELDS :NOTE 60 :AMP 1> #<FIELDS :NOTE 64 :AMP 1>)
```

### fast

`(factor p)`

Return P sped up by FACTOR about 0 beats. FACTOR is a rational >= 0 (0 gives
silence) or a pattern of them, applied with an inner PFLATMAP. A negative FACTOR
signals BAD-SPAN, a float TIME-NOT-RATIONAL. By a number, a phrase's length is
divided by FACTOR; by a pattern, the result is endless.

Examples:

```lisp
(mapcar #'event-part-start (query (fast 2 (seq :a :b)) 0 4))
=> (0 1 2 3)
(mapcar #'event-value (query (fast 2 (seq :a :b)) 0 4))
=> (:A :B :A :B)
(phrase-length (fast 2 (phrase (seq :a :b) 4)))
=> 2
```

### field

`(f key &optional default)`

Return the value of KEY in the fields map F, or DEFAULT (nil when not
given) when F has no such key.

Examples:

```lisp
(field (fields :note 60) :note)
=> 60
(field (fields :note 60) :amp :none)
=> :NONE
```

### fields

`(&rest key-value-pairs)`

Return a fields map from alternating keyword keys and values. An odd
number of arguments, a key that is not a keyword or a repeated key signals
FIELDS-ERROR. A non-empty list as a value becomes a tuple, as for
CHECK-VALUE, so (fields :note '(60 64)) plays as a chord.

Examples:

```lisp
(fields :note 60 :amp 1/2)
=> #<FIELDS :NOTE 60 :AMP 1/2>
(fields :note '(60 64))
=> #<FIELDS :NOTE #<TUPLE 60 64>>
(handler-case (fields :a 1 :a 2) (fields-error () :signalled))
=> :SIGNALLED
```

### fields-keys

`(f)`

Return the keys of the fields map F as a fresh list, in insertion order.

Examples:

```lisp
(fields-keys (fields :note 60 :amp 1/2))
=> (:NOTE :AMP)
```

### fields-p

`(object)`

Return true when the argument is a fields map.

Examples:

```lisp
(fields-p (fields :a 1))
=> T
(fields-p 3)
=> NIL
```

### fit

`(length phrase)`

Return PHRASE with time scaled so that it lasts LENGTH beats, a positive
rational, as a phrase of that length.

Examples:

```lisp
(let ((p (fit 2 (phrase (seq :a :b) 4))))
  (list (phrase-length p)
        (mapcar #'event-part-start (query p 0 4))))
=> (2 (0 1))
```

### groove-at

`(tl pos &key (pass 0) (default nil))`

Return the GROOVE template at POS on TL, or DEFAULT (nil) when unset.

Examples:

```lisp
(groove-at (make-timeline) (bar 1))
=> NIL
```

### groove-offsets

`(instance)`

The simple-vector of rational microtiming offsets in beats for GROOVE.

Examples:

```lisp
(groove-offsets (make-groove 1/2 '(0 1/16)))
=> #(0 1/16)
```

### groove-p

`(object)`

Return T when OBJECT is a GROOVE template, else NIL.

Examples:

```lisp
(groove-p (make-groove 1/2 '(0 1/16)))
=> T
```

### groove-subdivision

`(instance)`

The subdivision duration in beats of GROOVE.

Examples:

```lisp
(groove-subdivision (make-groove 1/2 '(0 1/16)))
=> 1/2
```

### groove-velocities

`(instance)`

The simple-vector of velocity multipliers for GROOVE, or NIL.

Examples:

```lisp
(groove-velocities (make-groove 1/2 '(0 1/16) '(1 3/4)))
=> #(1 3/4)
```

### harmony-at

`(tl pos &key (pass 0))`

Return the harmony value at POS on TL. Signals TIMELINE-ERROR if unset.

Examples:

```lisp
(let ((tl (make-timeline)))
  (timeline-set tl :harmony (bar 1) :cmaj)
  (harmony-at tl (bar 1)))
=> :CMAJ
```

### intensity-at

`(tl pos &key (pass 0) (default nil default-p))`

Return the intensity value at POS on TL. Signals TIMELINE-ERROR unless
DEFAULT is given when unset.

Examples:

```lisp
(let ((tl (make-timeline)))
  (timeline-set tl :intensity 0 1/2)
  (intensity-at tl 0))
=> 1/2
```

### irand

`(n &key (salt 0) repeat-each-pass)`

Return a continuous pattern of random integers in [0, N), the floor of N
times RAND's values. N must be a positive integer, else PATTERN-ERROR is
signalled. SALT and REPEAT-EACH-PASS are as for RAND.

Examples:

```lisp
(mapcar #'event-value (query (segment 4 (irand 8)) 0 4))
=> (0 7 6 4)
(handler-case (irand 0) (pattern-error () :signalled))
=> :SIGNALLED
```

### join

`(pp &key (mode :inner))`

Return the pattern of patterns PP flattened: PFLATMAP with the identity
function, so MODE is as for PFLATMAP (:inner, :outer, :squeeze or :mix).

Examples:

```lisp
(query (join (per-cycle (seq :a :b))) 0 4)
=> (#<EVENT :A whole [0, 2) part [0, 2)> #<EVENT :B whole [2, 4) part [2, 4)>)
```

### key-signature-at

`(tl pos &key (pass 0))`

Return the key signature (signed number of sharps/flats) at POS on TL from
the :KEY-SIGNATURE lane if set, else derived from a 7-note diatonic 12-EDO
mode on :MODE or :SCALE, else NIL.

Examples:

```lisp
(let ((tl (make-timeline)))
  (timeline-set tl :mode (bar 1) (nami-scales:mode :major :g4))
  (key-signature-at tl (bar 1)))
=> 1
```

### korvai

`(purvanga uttaranga &key target (align :last-onset))`

Concatenate finite phrases PURVANGA and UTTARANGA (typically a TIHAI) with
THEN. Without TARGET, returns a finite phrase of their combined length. With
TARGET, lands the korvai via LAND-ON using ALIGN (default :LAST-ONSET).

Examples:

```lisp
(phrase-length (korvai (phrase :a 2) (tihai (phrase :dha 1) :gap 1/2)))
=> 6
(event-whole-start
 (car (last (query (korvai (phrase :a 2)
                           (tihai (then (phrase :ta 1/2) (phrase :dha 1/2)) :gap 1/2)
                           :target (beats 8))
                   0 10))))
=> 8
```

### land-on

`(target phrase &key (align :end))`

Place finite PHRASE so that it lands on TARGET: :SAM, a (bar n [beat])
position, or an exact rational (beats b). (bar ...) and :SAM targets resolve at
query time against the context's timeline (signalling PATTERN-ERROR if no
timeline is present). With :SAM, lands on the first sam (bar beat 1) at or
after (context-swap-beats ctx) + anchor.

ALIGN is :END (default), landing the phrase's end (PHRASE-LENGTH) on TARGET,
or :LAST-ONSET, landing the onset of the phrase's last discrete event on
TARGET. Drops phrase length on the returned pattern so live playback does not
re-shift a positioned phrase. Note that a (LAND-ON :SAM ...) built dynamically
inside a PFLATMAP function cannot be checked against PLAY-PATTERN's
:FROM-START T before it is queried.

Examples:

```lisp
(mapcar #'event-whole-start (query (land-on (beats 16) (then (phrase :a 1) (phrase :b 1) (phrase :c 1))) 12 18))
=> (13 14 15)
(mapcar #'event-whole-start (query (land-on (beats 16) (then (phrase :a 1) (phrase :b 1) (phrase :c 1)) :align :last-onset) 12 18))
=> (14 15 16)
(let ((ctx (make-context :timeline (make-timeline) :swap-beats 4)))
  (mapcar #'event-whole-start (query (land-on :sam (then (phrase :a 1) (phrase :b 1) (phrase :c 1))) 4 12 ctx)))
=> (5 6 7)
```

### lane

`(name &key (default nil default-p))`

Return a continuous pattern reading lane NAME from the query context's
timeline at each sample time. Signals TIMELINE-ERROR when queried without a
timeline, or when NAME is unset and no DEFAULT is given.

Examples:

```lisp
(let ((tl (make-timeline)))
  (timeline-set tl :intensity 0 0 :kind :ramp :curve :linear)
  (timeline-set tl :intensity 4 1)
  (mapcar #'event-value (query (with-timeline tl (segment 2 (lane :intensity))) 0 4)))
=> (1/4 3/4)
```

### lane-at

`(tl lane pos &key (pass 0) (seed 0) (salt 0) (default nil default-p))`

Read LANE at POS (BAR-POS or exact rational beats) on TL (a TIMELINE or
TIMELINE-SNAPSHOT). PASS is the loop pass number (default 0). SEED and SALT
are passed to :PATTERN lane queries. Walks derived parents if unset locally.
If still unset, returns DEFAULT when provided, else signals TIMELINE-ERROR
naming timeline, lane, bar and beat.

Examples:

```lisp
(let ((tl (make-timeline)))
  (timeline-set tl :section (bar 1) :verse)
  (lane-at tl :section (bar 1)))
=> :VERSE
```

### linger

`(fraction p &key over)`

Return P with the first FRACTION of each cycle repeated to fill it; a
negative FRACTION takes from the end instead. FRACTION is a nonzero rational or
a pattern of them (applied with an inner PFLATMAP); 0 signals BAD-SPAN and a
float signals TIME-NOT-RATIONAL.

When |FRACTION| <= 1, each cycle (or each OVER-beat span from 0 beats) repeats
its first (or last) |FRACTION|; on a phrase of length L without OVER, [0, L) is
lingered whole keeping length L, and with OVER (a divisor of L) each OVER-beat
span is lingered in place keeping length L.

When |FRACTION| > 1 with m = (ceiling |FRACTION|): on an endless pattern without
OVER, each m-cycle span repeats its first (or last) |FRACTION| cycles, measured
cycle-aware across meter changes (whole cycles at their own lengths plus the
fractional part of the next or previous cycle); with OVER, each (m * OVER)-beat
span repeats its first (or last) |FRACTION| * OVER beats. On a phrase of length
L without OVER, the result is a phrase of length m * L playing the first (or
last) |FRACTION| phrase-lengths wrapping within [0, L) repeated to fill. On a
phrase of length L with OVER, m OVER-beat spans are grouped in place keeping
length L, with a short final group clipped to L (OVER need not divide L). When
FRACTION is a pattern, the result is endless. A whole that reaches past the
repeated part keeps its extent.

Examples:

```lisp
(mapcar #'event-value (query (linger 1/4 (seq 1 2 3 4 5 6 7 8)) 0 4))
=> (1 2 1 2 1 2 1 2)
(mapcar #'event-value (query (linger -1/2 (seq 1 2 3 4)) 0 4))
=> (3 4 3 4)
(mapcar #'event-value (query (linger 3/2 (cat (seq 1 2) (seq 3 4))) 0 8))
=> (1 2 3 1)
(mapcar #'event-value (query (linger (cat 1/2 -1/2) (seq 1 2 3 4)) 0 8))
=> (1 2 1 2 3 4 3 4)
(handler-case (linger 0 (seq 1)) (bad-span () :signalled))
=> :SIGNALLED
```

### loop-phrase

`(phrase)`

Return an infinite pattern repeating PHRASE every PHRASE-LENGTH beats
from 0 beats, and before it.

Examples:

```lisp
(let ((p (loop-phrase (phrase (seq :a :b) 4))))
  (list (mapcar #'event-value (query p 0 8))
        (mapcar #'event-value (query p -4 0))))
=> ((:A :B :A :B) (:A :B))
```

### make-context

`(&key (cycle 4 cycle-p) (seed 0) (pass 0) loop (salt 0) timeline swing part (swap-beats 0))`

Return a query context. CYCLE is a positive rational number of beats, :BAR
(default when TIMELINE is given), or :FREE; SEED an integer; PASS an integer
>= 0; LOOP nil or a cons of rationals (start . end) with start < end; SALT an
integer (default 0); TIMELINE a TIMELINE or TIMELINE-SNAPSHOT (captured as
an immutable snapshot); SWING an optional player-level swing spec; PART an
optional keyword naming the part for timeline :SWING lookup; and SWAP-BEATS an
exact rational beat position (default 0) where a phrase starts playing.
Defaults without TIMELINE are a 4-beat cycle, seed 0, pass 0, no loop, salt 0,
no timeline, no swing, no part, and swap-beats 0.

Examples:

```lisp
(context-cycle (make-context :cycle 2))
=> 2
(context-cycle (make-context :timeline (make-timeline)))
=> :BAR
(handler-case (make-context :cycle 0) (bad-span () :signalled))
=> :SIGNALLED
```

### make-cue

`(name action &key data)`

Create a pure-data CUE with NAME, ACTION, and optional DATA. Functions are
rejected via CHECK-VALUE so timeline queries stay pure.

Examples:

```lisp
(cue-name (make-cue :drop :scene :data :b))
=> :DROP
```

### make-event

`(&key whole-start whole-end part-start part-end value swung)`

Return an event made from the keywords :WHOLE-START, :WHOLE-END,
:PART-START, :PART-END and :VALUE. The whole bounds are nil for a continuous
event. The arguments are not checked. QUERY returns events of this type.

Examples:

```lisp
(make-event :whole-start 0 :whole-end 1 :part-start 0 :part-end 1/2 :value :a)
=> #<EVENT :A whole [0, 1) part [0, 1/2)>
(make-event :part-start 0 :part-end 1 :value 0.5)
=> #<EVENT 0.5 continuous part [0, 1)>
```

### make-groove

`(subdivision offsets &optional velocities)`

Create a GROOVE template with SUBDIVISION (positive rational beats),
OFFSETS (non-empty sequence of rational beat offsets), and optional VELOCITIES
(sequence of real multipliers matching OFFSETS in length).

Examples:

```lisp
(groove-subdivision (make-groove 1/4 '(0 1/32)))
=> 1/4
```

### make-meter

`(numerator denominator &key grouping angas name (beat-unit 1/4))`

Return a METER for NUMERATOR/DENOMINATOR (positive integers). GROUPING is a
list of positive integers summing to NUMERATOR (defaulting to compound threes
for compound meters like 6/8, else ones). ANGAS is a list of anga kinds
(:LAGHU, :DRUTAM, :ANUDRUTAM, :GROUP) matching GROUPING in length. NAME is an
optional name (symbol, string, or list). BEAT-UNIT is the rational note-value
of one beat (default 1/4).

Examples:

```lisp
(meter-bar-length (make-meter 7 8 :grouping '(2 2 3)))
=> 7/2
```

### make-pattern

`(fn &optional meta)`

Return a pattern from the query function FN, (lambda (start end ctx emit)).
FN calls EMIT, (lambda (ws we ps pe value)), once per event, with the whole
(WS, WE; nil and nil for a continuous event), the part (PS, PE), which lies
inside [START, END), and the value. A function as a value signals
FIELDS-ERROR. META is a plist, readable with PATTERN-META. The pattern is
unordered, so DO-EVENTS buffers and sorts its events. Events emitted from a
custom query function lose the WITH-SWING mark, so wrap the result in
WITH-SWING rather than emitting swung events by hand.

Examples:

```lisp
(query (make-pattern
        (lambda (start end ctx emit)
          (declare (ignore ctx))
          (funcall emit 0 1 start (min end 1) :hit)))
       0 1/2)
=> (#<EVENT :HIT whole [0, 1) part [0, 1/2)>)
```

### make-timeline

`(&key name (meter (quote (4 4)) meter-p) (tempo 120 tempo-p) (beat-unit 1/4 beat-unit-p) parent (ratio 1))`

Return a new TIMELINE with optional NAME. Defaults: METER 4/4, TEMPO 120 bpm,
BEAT-UNIT 1/4 (quarter note), no parent (RATIO 1), no swing, no loop, and no
default :HARMONY or :SCALE. When PARENT is given, :METER, :TEMPO, and :BEAT-UNIT
inherit from PARENT unless explicitly provided.

Examples:

```lisp
(tempo-at (make-timeline) 0)
=> 120
(meter-bar-length (meter-at (make-timeline :meter '(7 8)) 0))
=> 7/2
```

### map-cycles

`(fn ctx start end)`

Call (FN n s e) for each cycle piece of [START, END) in CTX, in order. N is
the cycle's index (numbered from 0); S and E are the piece's bounds, the part
of the cycle inside the span. START and END must be rationals. Return nil.

Examples:

```lisp
(let ((pieces '()))
  (map-cycles (lambda (n s e) (push (list n s e) pieces)) (make-context) 2 9)
  (nreverse pieces))
=> ((0 2 4) (1 4 8) (2 8 9))
```

### map-fields

`(fn f)`

Return a fields map with the keys of the fields map F and, for each, the
value (FN key value), a list becoming a tuple as for CHECK-VALUE.

Examples:

```lisp
(map-fields (lambda (key value) (declare (ignore key)) (* value 2))
            (fields :a 1 :b 2))
=> #<FIELDS :A 2 :B 4>
```

### markov

`(structure table &key start (region-start 0) (salt 0) repeat-each-pass)`

Return a Markov chain over the onsets of STRUCTURE: the first event has
the state START as its value, and the state after each is chosen at random
from the current state's choices. TABLE is an alist (state . choices) with
non-empty choice lists; states are compared with VALUE=. START defaults to the
first key of TABLE. A TABLE that is not such an alist signals PATTERN-ERROR,
and so does a state missing from TABLE, when the pattern is queried.
REGION-START, SALT and REPEAT-EACH-PASS are as for UNFOLD.

Examples:

```lisp
(mapcar #'event-value
        (query (markov (seq 1 2 3 4) '((:a :b) (:b :a :c) (:c :a))) 0 8))
=> (:A :B :A :B :C :A :B :A)
(mapcar #'event-value
        (query (markov (seq 1 2 3 4) '((:a :b) (:b :a :c) (:c :a)) :start :b)
               0 8))
=> (:B :A :B :C :A :B :A :B)
(handler-case (query (markov (seq 1 2) '((:a :z))) 0 4)
  (pattern-error () :signalled))
=> :SIGNALLED
```

### merge-fields

`(a b)`

Return a fields map of the keys of the fields map A in order, then the new
keys of the fields map B; on a collision B's value wins and keeps A's position.
Neither argument is changed.

Examples:

```lisp
(merge-fields (fields :a 1 :b 2) (fields :b 3 :c 4))
=> #<FIELDS :A 1 :B 3 :C 4>
```

### merge-patterns

`(structure &rest ps)`

Return the patterns PS merged as fields, left to right, with the given
STRUCTURE (:left, :right or :both, as in COMBINE) at each step. Later fields
win. A value of nil counts as an empty fields map; any other value that is
not a fields map signals FIELDS-ERROR when queried. No patterns give SILENCE.

Examples:

```lisp
(query (merge-patterns :left (fields :a 1) (seq (fields :a 5) (fields :b 6)))
       0 4)
=> (#<EVENT #<FIELDS :A 5> whole [0, 4) part [0, 2)> #<EVENT #<FIELDS :A 1 :B 6> whole [0, 4) part [2, 4)>)
(query (merge-patterns :right (fields :a 1) (seq (fields :a 5) (fields :a 6)))
       0 4)
=> (#<EVENT #<FIELDS :A 5> whole [0, 2) part [0, 2)> #<EVENT #<FIELDS :A 6> whole [2, 4) part [2, 4)>)
(query (merge-patterns :left) 0 4)
=> NIL
```

### meter

`(spec &key grouping beat-unit)`

Coerce SPEC to a METER. SPEC may be an existing METER, a (NUMERATOR
DENOMINATOR) list, or a named tala keyword (:ADI, :RUPAKA, :MISRA-CHAPU, etc.).
Optional GROUPING and BEAT-UNIT override the meter's defaults.

Examples:

```lisp
(meter-bar-length (meter '(7 8) :grouping '(2 2 3)))
=> 7/2
(meter-grouping (meter :adi))
=> (4 2 2)
```

### meter-anga-at

`(meter beat-in-bar)`

Return (values ANGA-INDEX BEAT-IN-ANGA ANGA-KIND) for 1-based BEAT-IN-BAR
within METER. ANGA-INDEX is 1-based, BEAT-IN-ANGA is a 1-based rational within
that anga, and ANGA-KIND is :LAGHU, :DRUTAM, :ANUDRUTAM, or :GROUP.

Examples:

```lisp
(multiple-value-list (meter-anga-at (tala :adi) 5))
=> (2 1 :DRUTAM)
(multiple-value-list (meter-anga-at (tala :adi) 11/2))
=> (2 3/2 :DRUTAM)
```

### meter-angas

`(instance)`

The list of anga kinds (:LAGHU, :DRUTAM, :ANUDRUTAM, or :GROUP) for each
group in METER.

Examples:

```lisp
(meter-angas (tala :adi))
=> (:LAGHU :DRUTAM :DRUTAM)
```

### meter-at

`(tl pos)`

Return the METER active at POS on TL.

Examples:

```lisp
(meter-bar-length (meter-at (make-timeline) (bar 1)))
=> 4
```

### meter-bar-length

`(meter)`

Return the length of one bar of METER in beats, an exact rational:
NUMERATOR * ((1 / DENOMINATOR) / BEAT-UNIT).

Examples:

```lisp
(meter-bar-length (make-meter 6 8))
=> 3
(meter-bar-length (make-meter 7 8 :grouping '(2 2 3)))
=> 7/2
```

### meter-beat-unit

`(instance)`

The note-value of one beat for METER as a positive rational (default 1/4,
a quarter note).

Examples:

```lisp
(meter-beat-unit (make-meter 4 4))
=> 1/4
```

### meter-denominator

`(instance)`

The denominator of METER, a positive integer.

Examples:

```lisp
(meter-denominator (make-meter 7 8))
=> 8
```

### meter-grouping

`(instance)`

The additive grouping of METER as a list of positive integers summing to
its numerator.

Examples:

```lisp
(meter-grouping (make-meter 7 8 :grouping '(2 2 3)))
=> (2 2 3)
```

### meter-metric-weight

`(meter beat-in-bar)`

Return the default metric weight (exact rational in [0, 1]) for 1-based
BEAT-IN-BAR in METER, derived from its additive grouping: 1 on beat 1 (downbeat),
3/4 on group starts, 1/2 on other pulse beats, and 1/4 on subdivisions.

Examples:

```lisp
(mapcar (lambda (b) (meter-metric-weight (tala :adi) b)) '(1 2 5 3/2))
=> (1 1/2 3/4 1/4)
```

### meter-name

`(instance)`

The optional name of METER (a symbol, string, list, or NIL).

Examples:

```lisp
(meter-name (tala :adi))
=> :ADI
```

### meter-numerator

`(instance)`

The numerator of METER, a positive integer.

Examples:

```lisp
(meter-numerator (make-meter 7 8))
=> 7
```

### meter-p

`(object)`

Return T when OBJECT is a METER, else NIL.

Examples:

```lisp
(meter-p (make-meter 4 4))
=> T
```

### metric-weight-at

`(tl pos &key (pass 0))`

Return the metric weight at POS on TL: the :METRIC-WEIGHT lane entry when
set, else derived from the active meter's grouping via METER-METRIC-WEIGHT.

Examples:

```lisp
(metric-weight-at (make-timeline) (bar 1 1))
=> 1
```

### nadai-at

`(tl pos &key (pass 0) (default 4))`

Return the integer nadai (gati) subdivision at POS on TL (default 4).

Examples:

```lisp
(let ((tl (make-timeline)))
  (timeline-set tl :nadai (bar 1) :tisra)
  (nadai-at tl (bar 1)))
=> 3
```

### nadai-subdivision

`(spec)`

Return the integer beat subdivision for nadai (gati) SPEC: :TISRA (3),
:CHATUSRA (4), :KHANDA (5), :MISRA (7), :SANKEERNA (9), or a positive integer.

Examples:

```lisp
(nadai-subdivision :tisra)
=> 3
(nadai-subdivision 5)
=> 5
```

### nudge

`(amount p)`

Return P with the field :nudge set to AMOUNT, a rational number of beats,
in every value. Every value must be a fields map, else FIELDS-ERROR is
signalled when the pattern is queried. A float AMOUNT signals
TIME-NOT-RATIONAL. The events of P do not move; the renderer applies the
nudge. A phrase keeps its length.

Examples:

```lisp
(query (nudge 1/8 (seq (fields :note 60) (fields :note 62))) 0 4)
=> (#<EVENT #<FIELDS :NOTE 60 :NUDGE 1/8> whole [0, 2) part [0, 2)> #<EVENT #<FIELDS :NOTE 62 :NUDGE 1/8> whole [2, 4) part [2, 4)>)
(handler-case (query (nudge 1/8 (seq 60)) 0 4) (fields-error () :signalled))
=> :SIGNALLED
```

### off

`(amount fn p)`

Return P stacked with (FN (shift AMOUNT P)): the copy moved later by
AMOUNT beats, a rational or a pattern of them, before FN is applied. FN is
called once, with the shifted pattern. Events of the shifted copy that began
before the query span show with their parts clipped to it. A phrase P keeps
its length, the copy cut at its end, unless AMOUNT is a pattern: then the
result is endless.

Examples:

```lisp
(query (off 1/2 #'identity (per-cycle :a)) 0 4)
=> (#<EVENT :A whole [-7/2, 1/2) part [0, 1/2)> #<EVENT :A whole [0, 4) part [0, 4)> #<EVENT :A whole [1/2, 9/2) part [1/2, 4)>)
(mapcar #'event-value
        (query (off 1 (lambda (p) (!+! p 10)) (seq 1 2)) 0 4))
=> (1 12 11 2 12)
```

### often

`(fn p &key (salt 0) repeat-each-pass)`

Return P with FN applied to each event with probability 3/4. This is
SOMETIMES-BY with X = 3/4.

Examples:

```lisp
(mapcar #'event-value
        (query (often (lambda (p) (!+! p 100)) (seq 1 2 3 4)) 0 4))
=> (101 2 3 104)
```

### palindrome

`(p &key over)`

Return the phrase P followed by (rev P), the whole phrase backwards, as a
phrase of twice the length; with OVER (a divisor of the phrase's length), even
OVER-beat spans play P and odd ones reverse in place, keeping the phrase's
length. An endless P plays P in even cycles (numbered from 0) and (rev P) in
odd ones, or alternates per OVER-beat span from 0 beats when OVER is given.
Cycle c plays source cycle c, so a pattern that varies by cycle plays its own
cycles in order.

Examples:

```lisp
(mapcar #'event-value (query (palindrome (seq 1 2 3)) 0 12))
=> (1 2 3 3 2 1 1 2 3)
(let ((p (palindrome (phrase (seq 1 2 3 4) 4))))
  (list (phrase-length p) (mapcar #'event-value (query p 0 8))))
=> (8 (1 2 3 4 4 3 2 1))
```

### par

`(&rest phrases)`

Return the phrases in parallel, as a phrase whose length is the longest.
At least one phrase is required, else PATTERN-ERROR is signalled; an argument
that is not a phrase signals it too.

Examples:

```lisp
(let ((p (par (phrase (per-cycle :a) 4) (phrase (per-cycle :b) 2))))
  (list (phrase-length p)
        (mapcar #'event-value (query p 0 8))
        (mapcar #'event-part-end (query p 0 8))))
=> (4 (:A :B) (4 2))
```

### pass-number

`nil`

Return a pattern with one event per cycle whose value is the pass of the
query context, and whose whole is the cycle.

Examples:

```lisp
(mapcar #'event-value (query (pass-number) 0 8 (make-context :pass 3)))
=> (3 3)
```

### pattern-meta

`(instance)`

Return the META plist the pattern was made with. A phrase keeps its
length there, under :LENGTH.

Examples:

```lisp
(pattern-meta (make-pattern (lambda (start end ctx emit)
                              (declare (ignore start end ctx emit)))
                            '(:name "x")))
=> (:NAME "x")
(pattern-meta (phrase (per-cycle 1) 4))
=> (:LENGTH 4)
```

### pattern-p

`(object)`

Return true when the argument is a pattern.

Examples:

```lisp
(pattern-p (per-cycle 1))
=> T
(pattern-p 1)
=> NIL
```

### per-cycle

`(value)`

Return a pattern with one event per cycle, with VALUE as its value and the
cycle as its whole. A function as VALUE signals FIELDS-ERROR. A non-empty
list VALUE becomes a tuple, as for CHECK-VALUE.

Examples:

```lisp
(query (per-cycle :x) 0 8)
=> (#<EVENT :X whole [0, 4) part [0, 4)> #<EVENT :X whole [4, 8) part [4, 8)>)
```

### perlin

`(&key (salt 0) repeat-each-pass)`

Return a continuous pattern of smooth noise in [0, 1): the random values
of RAND-AT at the cycle starts, joined within each cycle by the smoothstep
6x^5 - 15x^4 + 10x^3. SALT and REPEAT-EACH-PASS are as for RAND.

Examples:

```lisp
(mapcar #'event-value (query (segment 2 (perlin)) 0 4))
=> (0.15910161542911944d0 0.11185739841340488d0)
```

### pfilter

`(pred p)`

Return the events of P whose value satisfies the predicate PRED. P is made
a pattern by TO-PATTERN. A phrase keeps its length.

Examples:

```lisp
(mapcar #'event-value (query (pfilter #'evenp (seq 1 2 3 4)) 0 4))
=> (2 4)
```

### pfilter-onsets

`(p)`

Return the events of P that are onsets: they have a whole that starts where
the part does. P is made a pattern by TO-PATTERN. Fragments cut off by the
query span, and continuous events, are dropped. A phrase keeps its length.

Examples:

```lisp
(length (query (shift 1/4 (seq :a :b)) 0 4))
=> 3
(length (query (pfilter-onsets (shift 1/4 (seq :a :b))) 0 4))
=> 2
```

### pflatmap

`(p fn &key (mode :inner))`

The events of P with each value v replaced by the events of the pattern
(FN v) (a plain value is (per-cycle v); a function signals fields-error), joined as
in Tidal. MODE says whose wholes the result has:
  :inner   the inner patterns' (innerJoin);
  :outer   the outer events' (outerJoin); the inner pattern is sampled at the
           start of each outer whole;
  :squeeze each inner pattern's cycle is compressed into its outer event's
           whole (squeezeJoin);
  :mix     the intersection of the outer and inner wholes (unwrap).
Return a pattern. FN is called with each value of P; it returns a pattern or a
plain value. An unknown MODE signals an error.

Examples:

```lisp
(mapcar #'event-value (query (pflatmap (seq 1 2) (lambda (v) (seq v 10))) 0 4))
=> (1 10)
(mapcar #'event-value
        (query (pflatmap (seq 1 2) (lambda (v) (seq v 10)) :mode :squeeze) 0 4))
=> (1 10 2 10)
(mapcar #'event-part-end
        (query (pflatmap (seq 1 2) (lambda (v) (seq v 10)) :mode :squeeze) 0 4))
=> (1 2 3 4)
```

### phrase

`(p length)`

Return P as a finished piece of LENGTH beats (a rational > 0): every
event's whole and part are clipped to [0, LENGTH), and events outside are
dropped. The result is a pattern whose meta holds :LENGTH. P is made a pattern
by TO-PATTERN. A LENGTH that is not positive signals BAD-SPAN.

The length survives transformation. The ! operators, COMBINE, PMAP, AS-FIELD,
STRUCTURE-ONLY and NUDGE keep the length of the side whose structure is kept;
with structure from both sides, the shorter of two lengths, or the one there
is. FAST and SLOW by a number scale it, and SHIFT by a number changes it by
the amount (a negative amount cuts the start; with no length left, the result
is silence). REV reverses the whole phrase. The other transformations keep
the length, cutting at its end any event they move past it. A patterned
amount (FAST, SLOW, SHIFT, RATCHET, ROTATE, ROTATE-EACH, LINGER, ZOOM, OFF, SWING-BY, SEGMENT) makes the result
endless.

Examples:

```lisp
(query (phrase (seq :a :b) 3) 0 8)
=> (#<EVENT :A whole [0, 2) part [0, 2)> #<EVENT :B whole [2, 3) part [2, 3)>)
(pattern-meta (phrase (seq :a :b) 3))
=> (:LENGTH 3)
(phrase-length (fast 2 (!> (phrase (euclid 3 8) 4) (fields :note 60))))
=> 2
(pattern-meta (fast (seq 1 2) (phrase (seq :a :b) 4)))
=> NIL
```

### phrase-length

`(x)`

Return the length in beats of the phrase X. Signal PATTERN-ERROR when X is
not a phrase. Transformations keep or change the length; see PHRASE.

Examples:

```lisp
(phrase-length (phrase (seq :a :b) 3))
=> 3
(handler-case (phrase-length (per-cycle 1)) (pattern-error () :not-a-phrase))
=> :NOT-A-PHRASE
```

### pitch-env-at

`(tl pos &key (pass 0))`

Build a NAMI-SCALES:PITCH-ENV from TL's :SCALE, :MODE (falling back to
:SCALE when :SCALE holds a NAMI-SCALES:MODE), :HARMONY, and :TRANSPOSE lanes at
POS. Musical lanes have no silent default.

Examples:

```lisp
(let ((tl (make-timeline)))
  (timeline-set tl :scale (bar 1) (nami-scales:mode :major :c4))
  (nami-scales:pitch-env-p (pitch-env-at tl (bar 1))))
=> T
```

### pmap

`(fn p)`

Return P with each value replaced by (FN value). P is made a pattern by
TO-PATTERN. A function result signals FIELDS-ERROR. A phrase keeps its
length.

Examples:

```lisp
(mapcar #'event-value (query (pmap #'1+ (seq 1 2)) 0 4))
=> (2 3)
(phrase-length (pmap #'1+ (phrase (seq 1 2) 4)))
=> 4
```

### pmax

`(a b &key (structure :both))`

Return the larger of A and B with VALUE-OP. Arguments and STRUCTURE are as
for PMIN.

Examples:

```lisp
(mapcar #'event-value (query (pmax (seq 1 5) 3) 0 4))
=> (3 5)
```

### pmin

`(a b &key (structure :both))`

Return the smaller of A and B with VALUE-OP. Arguments and STRUCTURE are
as for COMBINE, with STRUCTURE defaulting to :both.

Examples:

```lisp
(mapcar #'event-value (query (pmin (seq 1 5) 3) 0 4))
=> (1 3)
```

### position->next-elapsed

`(tl target from)`

Return the smallest elapsed beats >= FROM on TL that lands at TARGET
(a BAR-POS or exact rational beats), or NIL if TARGET is unreachable (past FROM
with no loop wrapping it).

Examples:

```lisp
(let ((tl (make-timeline)))
  (set-loop tl 4)
  (position->next-elapsed tl 4 10))
=> 20
```

### query

`(pattern start end &optional (ctx (make-context)))`

Return the events of PATTERN over [START, END) as a list of events, sorted
stably by part start, then whole start (continuous events first). PATTERN is
made a pattern by TO-PATTERN. START and END are rationals with START < END,
else BAD-SPAN or TIME-NOT-RATIONAL is signalled. CTX defaults to
(make-context). An error that a pattern's function signals is wrapped as a
PATTERN-FUNCTION-ERROR; a PATTERN-ERROR passes through.

Examples:

```lisp
(query (seq :a :b) 0 4)
=> (#<EVENT :A whole [0, 2) part [0, 2)> #<EVENT :B whole [2, 4) part [2, 4)>)
(query (per-cycle :a) 1 2)
=> (#<EVENT :A whole [0, 4) part [1, 2)>)
```

### rand

`(&key (salt 0) repeat-each-pass)`

Return a continuous pattern of doubles in [0, 1): at the midpoint t of an
event's part, (rand-at seed pass t salt) with seed and pass from the query
context. Different SALT integers give independent streams. With
REPEAT-EACH-PASS every pass gives the values of pass 0. Continuous events have
no whole, so sample with SEGMENT to get discrete events.

Examples:

```lisp
(mapcar #'event-value (query (segment 4 (rand)) 0 4))
=> (0.10317913945866874d0 0.8886167603239759d0 0.8287423169902016d0 0.5007582906114377d0)
(mapcar #'event-value (query (segment 4 (rand :salt 1)) 0 4))
=> (0.8937437767178207d0 0.24878527083184787d0 0.36676417893306257d0 0.26708307505857287d0)
(mapcar #'event-value
        (query (segment 1 (rand)) 0 4 (make-context :pass 1)))
=> (0.1973699239902641d0)
(mapcar #'event-value
        (query (segment 1 (rand :repeat-each-pass t)) 0 4 (make-context :pass 1)))
=> (0.8331490949579212d0)
```

### rand-at

`(seed pass time salt &optional (context-salt 0))`

Return a double-float in [0, 1), a pure hash of the integers SEED, PASS,
SALT, optional CONTEXT-SALT (default 0), and the rational TIME. A nonzero
CONTEXT-SALT is mixed as an independent step so (context-salt 1, salt 0) differs
from (context-salt 0, salt 1), while 0 leaves the hash unchanged. A negative
integer counts as its two's complement. A TIME that is not a rational signals
TIME-NOT-RATIONAL. This is the source of every random value in the library.

Examples:

```lisp
(rand-at 0 0 0 0)
=> 0.16526896395580137d0
(rand-at 0 0 1/2 0)
=> 0.10317913945866874d0
(rand-at 1 0 1/2 0)
=> 0.2629632991874741d0
(rand-at 0 1 1/2 0)
=> 0.7565631994128048d0
(rand-at 0 0 1/2 7)
=> 0.874508862988583d0
(handler-case (rand-at 0 0 0.5 0) (time-not-rational () :signalled))
=> :SIGNALLED
```

### range

`(lo hi p)`

Return P scaled from [0, 1) to [LO, HI): p * (hi - lo) + lo. LO and HI are
numbers or patterns. With numbers, the structure of P is kept exactly and
continuous patterns stay continuous at every point (including a zero-width
query on a cycle boundary). With patterns, the structure comes from P.
Values that VALUE-OP does not accept signal FIELDS-ERROR when queried.

Examples:

```lisp
(mapcar #'event-value (query (segment 2 (range 10 20 saw)) 0 4))
=> (12.5d0 17.5d0)
(mapcar #'event-value (query (range 1 3 (seq 0 1/2)) 0 4))
=> (1 2)
```

### rarely

`(fn p &key (salt 0) repeat-each-pass)`

Return P with FN applied to each event with probability 1/4. This is
SOMETIMES-BY with X = 1/4.

Examples:

```lisp
(mapcar #'event-value
        (query (rarely (lambda (p) (!+! p 100)) (seq 1 2 3 4)) 0 4))
=> (101 2 3 4)
```

### ratchet

`(n p)`

Return P with each event repeated N times within its whole, as N equal
events. N is a positive integer or a pattern of them, applied with an inner
PFLATMAP; any other N signals PATTERN-ERROR. A continuous event is left as it
is. P is made a pattern by TO-PATTERN. A phrase keeps its length, unless N is
a pattern: then the result is endless.

Examples:

```lisp
(query (ratchet 2 (seq 1 2)) 0 4)
=> (#<EVENT 1 whole [0, 1) part [0, 1)> #<EVENT 1 whole [1, 2) part [1, 2)> #<EVENT 2 whole [2, 3) part [2, 3)> #<EVENT 2 whole [3, 4) part [3, 4)>)
(mapcar #'event-value (query (ratchet (seq 1 2) (seq :a :b)) 0 4))
=> (:A :B :B)
(query (ratchet 2 saw) 0 4)
=> (#<EVENT 0.5d0 continuous part [0, 4)>)
```

### register-at

`(tl pos &key part (pass 0) (default nil default-p))`

Return the register range at POS on TL (for PART if given and the lane holds
a plist). Signals TIMELINE-ERROR unless DEFAULT is given when unset.

Examples:

```lisp
(let ((tl (make-timeline)))
  (timeline-set tl :register (bar 1) '(:bass (36 60)))
  (register-at tl (bar 1) :part :bass))
=> (36 60)
```

### repeat-each-pass

`(p)`

Return P queried with pass 0, so every pass repeats the first. P is made a
pattern by TO-PATTERN. A phrase keeps its length.

Examples:

```lisp
(mapcar #'event-value (query (pass-number) 0 8 (make-context :pass 3)))
=> (3 3)
(mapcar #'event-value
        (query (repeat-each-pass (pass-number)) 0 8 (make-context :pass 3)))
=> (0 0)
```

### resolve-pitch-at

`(tl pos pitch &key (pass 0))`

Resolve symbolic PITCH (Hz, MIDI, note keyword, DEGREE, CHORD-TONE, etc.)
against TL at POS via PITCH-ENV-AT. Signals TIMELINE-ERROR (naming timeline,
lane, bar, and beat) when a required :MODE, :HARMONY, or :SCALE is missing.

Examples:

```lisp
(resolve-pitch-at (make-timeline) (bar 1) :a4)
=> 440.0d0
```

### resolve-swing

`(tl pos &key part pattern-swing player-swing (pass 0))`

Resolve swing across the 4-level hierarchy at POS on TL:
1. PATTERN-SWING, 2. PLAYER-SWING, 3. timeline PART entry, 4. timeline overall.
Any level may be a rational amount in [0, 1), (:AMOUNT s [:EVERY sub]),
(:SCALE factor [:EVERY sub]) scaling the level below it, or (:EVERY sub)
replacing the subdivision only. Returns (values AMOUNT EVERY).

Examples:

```lisp
(let ((tl (make-timeline)))
  (timeline-set tl :swing (bar 1) '(:amount 1/3 :every 1/2))
  (multiple-value-list (resolve-swing tl 0 :player-swing '(:scale 1/2))))
=> (1/6 1/2)
```

### rev

`(p &key over)`

Return P played backwards. A phrase is reversed whole and keeps its length;
with OVER, a positive rational number of beats dividing the phrase's length,
each OVER-beat span from 0 beats is reversed in place instead. An endless
pattern has each cycle reversed, mirrored about the middle of the cycle; with
OVER, each OVER-beat span from 0 beats is reversed instead. A non-divisor OVER on
a phrase signals PATTERN-ERROR, OVER not positive BAD-SPAN, and a float OVER
TIME-NOT-RATIONAL. P is made a pattern by TO-PATTERN.

Examples:

```lisp
(mapcar #'event-value (query (rev (seq 1 2 3)) 0 4))
=> (3 2 1)
(mapcar #'event-value (query (rev (seq 1 (seq 2 3))) 0 4))
=> (3 2 1)
(let ((p (rev (phrase (seq 1 2) 3))))
  (list (phrase-length p) (query p 0 4)))
=> (3 (#<EVENT 2 whole [0, 1) part [0, 1)> #<EVENT 1 whole [1, 3) part [1, 3)>))
(mapcar #'event-value (query (rev (slow 2 (seq 1 2 3 4))) 0 8))
=> (2 1 4 3)
(mapcar #'event-value (query (rev (slow 2 (seq 1 2 3 4)) :over 8) 0 8))
=> (4 3 2 1)
(mapcar #'event-value (query (rev (phrase (seq 1 2 3 4) 4) :over 2) 0 4))
=> (2 1 4 3)
(handler-case (rev (phrase (seq 1 2) 4) :over 3)
  (pattern-error () :signalled))
=> :SIGNALLED
```

### rhythm-tree

`(tree &key length (value (fields)))`

Return a pattern from the rhythm tree TREE, a list of elements, one cycle
long (or, with LENGTH, a phrase of LENGTH beats). Elements: a positive
integer n is a note of proportion n; a negative one a rest of proportion |n|;
(:tie n) extends the previous note by proportion n; (n (children...)) is a
group of proportion n, divided among its children. Notes have the value
VALUE, by default the empty fields map, so merge fields into them, as in
(!> (rhythm-tree '(1 -1 2)) (fields :freq 48)).
The tree is kept in the pattern's meta (see RHYTHM-TREE-OF). A bad element
signals RHYTHM-TREE-ERROR; ERROR-POSITION gives the element's path, a list of
indices.

Examples:

```lisp
(query (rhythm-tree '(1 -1 2)) 0 4)
=> (#<EVENT #<FIELDS> whole [0, 1) part [0, 1)> #<EVENT #<FIELDS> whole [2, 4) part [2, 4)>)
(query (rhythm-tree '(1 (:tie 1) 2)) 0 4)
=> (#<EVENT #<FIELDS> whole [0, 2) part [0, 2)> #<EVENT #<FIELDS> whole [2, 4) part [2, 4)>)
(query (rhythm-tree '(2 (1 (1 1)))) 0 4)
=> (#<EVENT #<FIELDS> whole [0, 8/3) part [0, 8/3)> #<EVENT #<FIELDS> whole [8/3, 10/3) part [8/3, 10/3)> #<EVENT #<FIELDS> whole [10/3, 4) part [10/3, 4)>)
(query (!> (rhythm-tree '(1 -1 2)) (fields :freq 48)) 0 4)
=> (#<EVENT #<FIELDS :FREQ 48> whole [0, 1) part [0, 1)> #<EVENT #<FIELDS :FREQ 48> whole [2, 4) part [2, 4)>)
(handler-case (rhythm-tree '(1 0)) (rhythm-tree-error (e) (error-position e)))
=> (1)
```

### rhythm-tree-of

`(pattern)`

Return the rhythm tree PATTERN was made from by RHYTHM-TREE, or nil when
it was made otherwise.

Examples:

```lisp
(rhythm-tree-of (rhythm-tree '(1 -1 2)))
=> (1 -1 2)
(rhythm-tree-of (seq 1 2))
=> NIL
```

### rotate

`(amount p &key over)`

Return P with every cycle shifted by AMOUNT of a cycle in the same direction
as ROTATE-EACH: positive AMOUNT starts later in the source pattern (moving
events earlier), negative starts earlier (moving events later). AMOUNT is a
rational or a pattern of them, applied with an inner PFLATMAP; a float signals
TIME-NOT-RATIONAL. Unlike SHIFT (which works in beats), ROTATE works in cycle
coordinates across meter changes: cycle c at fraction f reads from c + f + AMOUNT
with each cycle at its own bar length.

With OVER, a positive rational number of beats, each OVER-beat span from 0 beats
rotates by AMOUNT * OVER instead. On a phrase of length L without OVER, the
rotation wraps within [0, L) keeping length L; with OVER (a divisor of L), each
OVER-beat span wraps in place keeping length L. When AMOUNT is a pattern, the
result is endless.

Examples:

```lisp
(mapcar #'event-value (query (rotate 1/4 (seq 1 2 3 4)) 0 8))
=> (2 3 4 1 2 3 4 1)
(mapcar #'event-value (query (rotate -1/4 (seq 1 2 3 4)) 0 4))
=> (4 1 2 3)
(mapcar #'event-value (query (rotate (cat 1/4 -1/4) (seq 1 2 3 4)) 0 8))
=> (2 3 4 1 4 1 2 3)
(let ((p (rotate 1/4 (phrase (seq 1 2 3 4) 4))))
  (list (phrase-length p) (mapcar #'event-value (query p 0 4))))
=> (4 (2 3 4 1))
```

### rotate-each

`(n p &key over)`

Return P with cycle c (numbered from 0) starting (mod c |N|)/|N| of a cycle
later in the pattern (earlier when N is negative). N is a nonzero integer or a
pattern of them, applied with an inner PFLATMAP; 0 or any non-integer signals
PATTERN-ERROR. With OVER, a positive rational number of beats, each OVER-beat
span j from 0 beats shifts by (mod j |N|)/|N| of OVER instead. On a phrase of
length L without OVER, the phrase plays once per step with wrapping rotation,
yielding a phrase of length |N| * L; with OVER (a divisor of L), it splits the
phrase in place and keeps length L. When N is a pattern, the result is endless.

Examples:

```lisp
(mapcar #'event-value (query (rotate-each 4 (seq 1 2 3 4)) 0 16))
=> (1 2 3 4 2 3 4 1 3 4 1 2 4 1 2 3)
(mapcar #'event-value (query (rotate-each -4 (seq 1 2 3 4)) 0 16))
=> (1 2 3 4 4 1 2 3 3 4 1 2 2 3 4 1)
(mapcar #'event-value (query (rotate-each (cat 4 -4) (seq 1 2 3 4)) 0 8))
=> (1 2 3 4 4 1 2 3)
```

### scale-at

`(tl pos &key (pass 0))`

Return the scale (or mode) value at POS on TL. Signals TIMELINE-ERROR if unset.

Examples:

```lisp
(let ((tl (make-timeline)))
  (timeline-set tl :scale (bar 1) :ionian)
  (scale-at tl (bar 1)))
=> :IONIAN
```

### section-at

`(tl pos &key (pass 0) (default nil default-p))`

Return the section label at POS on TL. Signals TIMELINE-ERROR unless
DEFAULT is given when unset.

Examples:

```lisp
(let ((tl (make-timeline)))
  (timeline-set tl :section (bar 1) :intro)
  (section-at tl (bar 1)))
=> :INTRO
```

### segment

`(n p)`

Return P sampled N times per cycle, each sample at the midpoint of its
slot. The events have wholes, the slots, so a continuous P becomes discrete.
P is made a pattern by TO-PATTERN. A discrete P is sampled too: each slot
takes the value of P at its midpoint. A phrase keeps its length, the slots
cut at its end, unless N is a pattern: then the result is endless.

Examples:

```lisp
(query (segment 2 saw) 0 4)
=> (#<EVENT 0.25d0 whole [0, 2) part [0, 2)> #<EVENT 0.75d0 whole [2, 4) part [2, 4)>)
(mapcar #'event-value (query (segment 2 (seq 1 2 3)) 0 4))
=> (1 2 2 3)
```

### seq

`(&rest ps)`

Return the patterns PS in equal slots of each cycle. Child i of k plays its
own cycle n, mapped onto the i-th k-th of cycle n. Wholes that extend past the
slot keep their mapped extent; parts are clipped to the slot and the query.
Arguments that are not patterns are made so by TO-PATTERN. With no arguments
the result is silence; with one, that pattern.

Examples:

```lisp
(query (seq :a :b) 0 4)
=> (#<EVENT :A whole [0, 2) part [0, 2)> #<EVENT :B whole [2, 4) part [2, 4)>)
(mapcar #'event-part-start (query (seq :a :b :c) 0 4))
=> (0 4/3 8/3)
```

### set-loop

`(tl start &optional (end nil end-p))`

Set the loop region on TL and return TL. Loop bounds are stored as written
(bar or beat), so a later :METER change keeps (bar n) bounds.
- (set-loop tl nil): clear the loop.
- (set-loop tl n): loop bars 1 through N (i.e. [bar 1, bar N+1)).
- (set-loop tl start end): loop [START, END) where START and END are BAR-POS
  or exact rational beats with START < END.

Examples:

```lisp
(let ((tl (make-timeline)))
  (set-loop tl 4)
  (timeline-loop tl))
=> (0 . 16)
```

### shift

`(amount p)`

Return P moved later by AMOUNT beats (earlier when negative). AMOUNT is a
rational or a pattern of them, applied with an inner PFLATMAP. A float AMOUNT
signals TIME-NOT-RATIONAL. By a number, a phrase's length changes by AMOUNT:
a negative AMOUNT cuts the phrase's start, and when no length remains the
result is silence. By a pattern, the result is endless.

Examples:

```lisp
(query (shift 1 (per-cycle :a)) 0 4)
=> (#<EVENT :A whole [-3, 1) part [0, 1)> #<EVENT :A whole [1, 5) part [1, 4)>)
(mapcar #'event-part-start (query (shift -1 (seq :a :b)) 0 4))
=> (0 1 3)
(phrase-length (shift 1 (phrase (seq :a :b) 4)))
=> 5
(let ((p (shift -2 (phrase (seq :a :b) 4))))
  (list (phrase-length p) (query p 0 8)))
=> (2 (#<EVENT :B whole [0, 2) part [0, 2)>))
```

### slow

`(factor p)`

Return P slowed down by FACTOR about 0 beats. FACTOR is a rational >= 0 (0
gives silence) or a pattern of them, applied with an inner PFLATMAP. A negative
FACTOR signals BAD-SPAN, a float TIME-NOT-RATIONAL. By a number, a phrase's
length is multiplied by FACTOR; by a pattern, the result is endless.

Examples:

```lisp
(query (slow 2 (seq :a :b)) 0 8)
=> (#<EVENT :A whole [0, 4) part [0, 4)> #<EVENT :B whole [4, 8) part [4, 8)>)
(phrase-length (slow 2 (phrase (seq :a :b) 4)))
=> 8
```

### some-cycles-by

`(x fn p &key (salt 0) repeat-each-pass)`

Return P with FN applied to whole cycles: cycle n (numbered from 0) plays
(FN P) when (rand-at seed pass t SALT) at its start t is below X, and P
otherwise. FN is called once, with P (a phrase without its length, so FN works
cycle by cycle), and its result is made a pattern by TO-PATTERN; a phrase keeps
its length. With REPEAT-EACH-PASS every pass chooses as pass 0 does.

Examples:

```lisp
(mapcar #'event-value
        (query (some-cycles-by 1/4 (lambda (p) (!+! p 100)) (per-cycle 1)) 0 32))
=> (101 101 101 1 1 1 1 1)
```

### sometimes

`(fn p &key (salt 0) repeat-each-pass)`

Return P with FN applied to each event with probability 1/2. This is
SOMETIMES-BY with X = 1/2; SALT and REPEAT-EACH-PASS are as there.

Examples:

```lisp
(mapcar #'event-value
        (query (sometimes (lambda (p) (!+! p 100)) (seq 1 2 3 4)) 0 4))
=> (101 2 3 4)
```

### sometimes-by

`(x fn p &key (salt 0) repeat-each-pass)`

Return P with FN applied to the events chosen with probability X. FN is
called once, with the events that UNDEGRADE-BY X keeps, and returns a
pattern; the rest of P is kept as it is. SALT is as for DEGRADE-BY. With
REPEAT-EACH-PASS the whole result, FN's output included, repeats pass 0.

Examples:

```lisp
(mapcar #'event-value
        (query (sometimes-by 1/2 (lambda (p) (!+! p 100)) (seq 1 2 3 4)) 0 4))
=> (101 2 3 4)
(mapcar #'event-value
        (query (sometimes-by 9/10 (lambda (p) (!+! p 100)) (seq 1 2 3 4)) 0 4))
=> (101 102 103 104)
```

### stack

`(&rest ps)`

Return all of the patterns PS at once. Events whose parts start together
stay in argument order. With no arguments the result is silence; with one,
that pattern.

Examples:

```lisp
(mapcar #'event-value (query (stack :a :b) 0 4))
=> (:A :B)
(length (query (stack (seq :a :b) (seq :c :d)) 0 4))
=> 4
```

### steps

`(string &key length)`

Return a pattern from the step string STRING, one cycle long (or, with
LENGTH, a phrase of LENGTH beats), divided equally among its steps. `_` is a
rest; `-` extends the previous note by one step (after a group, or at the
start, it is a rest); spaces, tabs, newlines and `|` are ignored; `( ... )`
subdivides one step; digits with an optional `/digits` are a number; any other
character is the keyword of its upcased character. An unbalanced parenthesis,
a zero denominator or a STRING that is not a string signals STEP-STRING-ERROR;
ERROR-POSITION gives the character index of an unbalanced parenthesis. An
empty string gives silence.

Examples:

```lisp
(mapcar #'event-value (query (steps "1 2 3 4") 0 4))
=> (1 2 3 4)
(query (steps "1 _ 3 -") 0 4)
=> (#<EVENT 1 whole [0, 1) part [0, 1)> #<EVENT 3 whole [2, 4) part [2, 4)>)
(query (steps "1 (2 3)") 0 4)
=> (#<EVENT 1 whole [0, 2) part [0, 2)> #<EVENT 2 whole [2, 3) part [2, 3)> #<EVENT 3 whole [3, 4) part [3, 4)>)
(mapcar #'event-value (query (steps "a 1/2") 0 4))
=> (:A 1/2)
(query (steps "x x" :length 2) 0 8)
=> (#<EVENT :X whole [0, 1) part [0, 1)> #<EVENT :X whole [1, 2) part [1, 2)>)
(handler-case (steps "(1 2") (step-string-error (e) (error-position e)))
=> 0
```

### structure-only

`(p)`

Return P with every value replaced by an empty fields map, keeping its
structure, and a phrase's length.

Examples:

```lisp
(mapcar #'event-value (query (structure-only (seq 60 62)) 0 4))
=> (#<FIELDS> #<FIELDS>)
```

### superimpose

`(fn p)`

Return P stacked with (FN P). FN is called once, with P, and its result
is made a pattern by TO-PATTERN.

Examples:

```lisp
(mapcar #'event-value
        (query (superimpose (lambda (p) (!+! p 10)) (seq 1 2)) 0 4))
=> (1 11 2 12)
```

### swing-at

`(tl pos &key part (pass 0))`

Return (values AMOUNT EVERY) from TL's :SWING lane at POS (for PART when
given), or (values 0 NIL) when unset.

Examples:

```lisp
(let ((tl (make-timeline)))
  (timeline-set tl :swing (bar 1) '(:amount 1/3 :every 1/2))
  (multiple-value-list (swing-at tl 0)))
=> (1/3 1/2)
```

### swing-by

`(amount n p)`

Return P with time warped within each of N equal subdivisions of the cycle
using SWING-WARP. AMOUNT is an exact rational in [0, 1) or a pattern of them
(sampled at each subdivision start): 0 is straight, 1/3 puts the offbeat at
2/3 of the subdivision (triplet feel), and 1/2 puts it at 3/4. Both start and
end of every event's whole and part pass through the warp, so swung notes keep
no gaps and no overlaps. With a patterned AMOUNT, each end of an event's whole
is warped using the amount of the subdivision that end falls in, keeping parts
inside wholes and leaving no gaps; when a patterned AMOUNT produces simultaneous
values at a subdivision start, the first value is used and each event is
emitted once. N must be a positive integer. A phrase keeps its length unless
AMOUNT is a pattern, in which case the result is endless.

Unlike Tidal's swingBy (which shifts the second half by a fraction of the whole
subdivision), AMOUNT here is a fraction of the offbeat's own half-subdivision
slot (twice Tidal's unit).

Examples:

```lisp
(query (swing-by 1/3 4 (fast 2 (seq 60 62 64 67))) 0 2)
=> (#<EVENT 60 whole [0, 2/3) part [0, 2/3)> #<EVENT 62 whole [2/3, 1) part [2/3, 1)> #<EVENT 64 whole [1, 5/3) part [1, 5/3)> #<EVENT 67 whole [5/3, 2) part [5/3, 2)>)
```

### swing-unwarp

`(amount subdivision time)`

Return the unwarped time corresponding to warped TIME under SWING-WARP with
swing AMOUNT (in [0, 1)) and SUBDIVISION.

Examples:

```lisp
(swing-unwarp 1/3 1 2/3)
=> 1/2
(swing-unwarp 1/2 1 3/4)
=> 1/2
```

### swing-warp

`(amount subdivision time)`

Warp TIME within each SUBDIVISION-beat grid starting at 0 by swing AMOUNT
(an exact rational in [0, 1)). The first half of each subdivision is stretched
and the second half compressed so the midpoint moves to (1 + AMOUNT)/2 of
SUBDIVISION, while subdivision boundaries stay fixed.

Examples:

```lisp
(swing-warp 1/3 1 1/2)
=> 2/3
(swing-warp 1/2 1 1/2)
=> 3/4
```

### tala

`(family &optional jati)`

Return a METER for a Carnatic tala. FAMILY is one of the 7 Suladi Sapta
Talas (:DHRUVA, :MATYA, :RUPAKA, :JHAMPA, :TRIPUTA, :ATA, :EKA) paired with
JATI (:TISRA, :CHATUSRA, :KHANDA, :MISRA, :SANKEERNA; default :CHATUSRA), or a
named shortcut (:ADI, :RUPAKA, :MISRA-CHAPU, :KHANDA-CHAPU, :TISRA-CHAPU,
:SANKEERNA-CHAPU) when JATI is omitted.

Examples:

```lisp
(meter-grouping (tala :adi))
=> (4 2 2)
(meter-bar-length (tala :dhruva :misra))
=> 23
```

### tempo-at

`(tl pos)`

Return the tempo in BPM at POS on TL.

Examples:

```lisp
(tempo-at (make-timeline :tempo 96) 0)
=> 96
```

### then

`(&rest phrases)`

Return the phrases in sequence, each shifted by the sum of the lengths
before it, as a phrase whose length is the sum. At least one phrase is
required, else PATTERN-ERROR is signalled; an argument that is not a phrase
signals it too.

Examples:

```lisp
(let ((p (then (phrase (per-cycle :a) 4) (phrase (per-cycle :b) 2))))
  (list (phrase-length p)
        (mapcar #'event-value (query p 0 8))
        (mapcar #'event-part-start (query p 0 8))))
=> (6 (:A :B) (0 4))
```

### tihai

`(pala &key (gap 0 gap-p) (repeats 3) total-length target (align :last-onset))`

Build a tihai by repeating finite phrase PALA REPEATS times (default 3) with
GAP beats of silence between repetitions (default 0, a bedam tihai).

If TOTAL-LENGTH (a positive exact rational) is given without GAP, GAP is solved
as (TOTAL-LENGTH - REPEATS * L) / (REPEATS - 1), signalling BAD-SPAN if
negative. Giving both GAP and TOTAL-LENGTH signals PATTERN-ERROR unless they
agree: REPEATS * L + (REPEATS - 1) * GAP = TOTAL-LENGTH.

Without TARGET, returns a finite phrase of length REPEATS * L + (REPEATS - 1) * GAP.
With TARGET, lands the tihai via LAND-ON using ALIGN (default :LAST-ONSET, so
the final stroke strikes on TARGET).

Examples:

```lisp
(phrase-length (tihai (then (phrase :ta 1) (phrase :dha 1)) :gap 1/2))
=> 7
(mapcar #'event-whole-start
        (query (tihai (then (phrase :ta 1) (phrase :dha 1)) :total-length 8) 0 9))
=> (0 1 3 4 6 7)
```

### timecat

`(&rest weight-pattern-pairs)`

Return a pattern like SEQ, with slot widths proportional to the positive
rational weights: (timecat w1 p1 w2 p2 ...). A missing pattern, or a weight
that is not positive, signals PATTERN-ERROR or BAD-SPAN. With no arguments the
result is silence.

Examples:

```lisp
(mapcar #'event-part-end (query (timecat 3 :a 1 :b) 0 4))
=> (3 4)
(mapcar #'event-value (query (timecat 3 :a 1 :b) 0 4))
=> (:A :B)
```

### timeline-beat-unit

`(tl)`

Return the beat unit (note value of 1 beat, default 1/4) of TL.

Examples:

```lisp
(timeline-beat-unit (make-timeline))
=> 1/4
```

### timeline-clear

`(tl lane)`

Remove all entries in LANE on TL (keeping the bar 1 / 0-beats anchor for
:METER and :TEMPO on an independent timeline) and return TL. Clearing :METER
when it would leave an existing (bar n beat) entry past its bar's end signals
TIMELINE-ERROR naming the entry without applying the change.

Examples:

```lisp
(let ((tl (make-timeline)))
  (timeline-set tl :section (bar 1) :a)
  (timeline-clear tl :section)
  (lane-at tl :section (bar 1) :default :none))
=> :NONE
```

### timeline-loop

`(tl)`

Return the loop region of TL (a TIMELINE or TIMELINE-SNAPSHOT) as
(START-BEATS . END-BEATS), or NIL when no loop is active.

Examples:

```lisp
(timeline-loop (make-timeline))
=> NIL
```

### timeline-name

`(tl)`

Return the name of TL (a TIMELINE or TIMELINE-SNAPSHOT), or NIL.

Examples:

```lisp
(timeline-name (make-timeline :name :main))
=> :MAIN
```

### timeline-p

`(object)`

Return T when OBJECT is a TIMELINE, else NIL.

Examples:

```lisp
(timeline-p (make-timeline))
=> T
```

### timeline-parent

`(tl)`

Return the parent TIMELINE of TL, or NIL if TL is independent.

Examples:

```lisp
(timeline-parent (make-timeline))
=> NIL
```

### timeline-ratio

`(tl)`

Return the speed ratio of TL relative to its parent (1 if independent).

Examples:

```lisp
(timeline-ratio (make-timeline))
=> 1
```

### timeline-remove

`(tl lane pos)`

Remove the entry at POS in LANE on TL and return TL. Removing the anchor
entry at bar 1 of :METER or 0 beats of :TEMPO signals PATTERN-ERROR. Removing a
:METER entry that would leave an existing (bar n beat) entry past its bar's end
signals TIMELINE-ERROR naming the entry without applying the change.

Examples:

```lisp
(let ((tl (make-timeline)))
  (timeline-set tl :section (bar 1) :a)
  (timeline-set tl :section (bar 2) :b)
  (timeline-remove tl :section (bar 2))
  (lane-at tl :section (bar 2)))
=> :A
```

### timeline-set

`(tl lane pos value &key (kind :held) (curve :linear))`

Set LANE on TL at POS (a BAR-POS or exact rational beats) to VALUE and
return TL. KIND is :HELD (default), :RAMP (numeric; CURVE is :LINEAR, :EXP,
:SINE, :SMOOTHSTEP, or a positive real exponent), :COMPUTED (pure function
(lambda (snap beats pass) ...)), or :PATTERN (a pattern queried at beats).
Entries are stored as written (bar or beat), so a later :METER change keeps
(bar n) positions; a :METER change that would leave an existing (bar n beat)
entry past its bar's end signals TIMELINE-ERROR naming the entry without
applying the change. On a derived timeline, :METER and :TEMPO inherit the
parent's scaled entries only up to the child's first own entry for that lane,
and from that entry onward only the child's entries apply.

Examples:

```lisp
(let ((tl (make-timeline)))
  (timeline-set tl :section (bar 1) :intro)
  (lane-at tl :section 0))
=> :INTRO
```

### timeline-snapshot

`(tl-or-snap)`

Return an immutable TIMELINE-SNAPSHOT for TL-OR-SNAP. If TL-OR-SNAP is
already a snapshot, return it directly; if it is a TIMELINE, capture its
current snapshot (along with its parent's snapshot, if derived).

Examples:

```lisp
(timeline-snapshot-p (timeline-snapshot (make-timeline)))
=> T
```

### timeline-snapshot-p

`(object)`

Return T when OBJECT is an immutable TIMELINE-SNAPSHOT, else NIL.

Examples:

```lisp
(timeline-snapshot-p (timeline-snapshot (make-timeline)))
=> T
```

### timeline-snapshot-version

`(instance)`

The monotonic integer version of TIMELINE-SNAPSHOT.

Examples:

```lisp
(integerp (timeline-snapshot-version (timeline-snapshot (make-timeline))))
=> T
```

### timeline-version

`(tl)`

Return the monotonic version integer of TL.

Examples:

```lisp
(integerp (timeline-version (make-timeline)))
=> T
```

### to-pattern

`(x)`

Return X when it is a pattern, else (per-cycle X). A function signals
FIELDS-ERROR. A non-empty list becomes a tuple, so it plays as a chord; nil
stays nil, the empty fields map; a vector stays one array value. A list with
a pattern among its elements is instead the STACK of its elements made
patterns, so [60 (seq 62 64)] holds 60 for the cycle while the sequence plays
over it. Patterns are recognised only at the top level of a list, so a
pattern nested in an inner list is not stacked.

Examples:

```lisp
(mapcar #'event-value (query (to-pattern 5) 0 8))
=> (5 5)
(let ((p (per-cycle 1))) (eq p (to-pattern p)))
=> T
(event-value (first (query (to-pattern '(60 64 67)) 0 4)))
=> #<TUPLE 60 64 67>
(mapcar #'event-value (query (expand-tuples (to-pattern '(60 64 67))) 0 4))
=> (60 64 67)
(length (query (to-pattern (list (seq 1 2) 3)) 0 4))
=> 3
(event-value (first (query (to-pattern #(400 800)) 0 4)))
=> #(400 800)
```

### transpose-at

`(tl pos &key (pass 0) (default 0))`

Return the global transposition at POS on TL (default 0).

Examples:

```lisp
(transpose-at (make-timeline) (bar 1))
=> 0
```

### tuple

`(&rest values)`

Return a tuple of VALUES, in order.

Examples:

```lisp
(tuple 60 64 67)
=> #<TUPLE 60 64 67>
```

### tuple-length

`(tuple)`

Return the number of values in TUPLE.

Examples:

```lisp
(tuple-length (tuple 60 64 67))
=> 3
```

### tuple-p

`(object)`

Return true when the argument is a tuple.

Examples:

```lisp
(tuple-p (tuple 1))
=> T
(tuple-p (list 1))
=> NIL
```

### tuple-ref

`(tuple i)`

Return element I of TUPLE, an integer index that wraps modulo the length.
Signal PATTERN-ERROR for an empty tuple.

Examples:

```lisp
(tuple-ref (tuple 60 64 67) 1)
=> 64
(tuple-ref (tuple 60 64 67) 4)
=> 64
```

### tuple-values

`(tuple)`

Return the values of TUPLE as a fresh list.

Examples:

```lisp
(tuple-values (tuple 60 64 67))
=> (60 64 67)
```

### undegrade-by

`(x p &key (salt 0) repeat-each-pass)`

Return the events of P that DEGRADE-BY with the same X and SALT drops,
so the two together hold every event of P once. Arguments are as for
DEGRADE-BY.

Examples:

```lisp
(mapcar #'event-value (query (undegrade-by 1/2 (seq 1 2 3 4 5 6 7 8)) 0 4))
=> (3 5 7)
```

### unfold

`(structure init step &key (region-start 0) (salt 0) repeat-each-pass)`

Return a pattern that steps a state through the onsets of STRUCTURE, in
onset order from REGION-START, a rational in beats (the loop start under a
loop), starting from INIT. STEP is (lambda (state value r)) returning (values output new-state):
VALUE is the structure event's value and R is (rand-at seed pass onset SALT).
STEP must not mutate STATE: cached checkpoints share it. Each event's value
is the output at its onset, and every fragment of the event carries it;
simultaneous events are stepped in the structure's emission order, and
identical simultaneous events (same whole and value) are matched to their
outputs in that order. An event with no onset in the region (it starts before
it, or the structure never gives its onset fragment) yields nothing, except
that an onset-less fragment identical in whole and value to a real event
carries that event's output: the two can't be told apart. Renderers trigger
only on onsets, so this changes no sound.

Under a loop pass p continues from the end of pass p - 1; with
REPEAT-EACH-PASS every pass starts from INIT as pass 0. SALT must be an
integer. A continuous STRUCTURE, and under a loop a queried position outside
it, signal PATTERN-ERROR. A function as an output signals FIELDS-ERROR.
Results are cached, so querying again, or in another order, gives the same
events. The cache is bounded: within a pass it keeps a checkpoint at each
cycle for the 64 most recent cycles queried and at every 64th cycle before
them, so a query into older time replays at most 63 cycles within a pass.
Under a loop, passes before the previous one keep only their start state,
and only for the 64 most recent passes and every 64th pass before them; a
pass queried again is recomputed from the nearest kept start, at most 63
passes back.

Examples:

```lisp
(mapcar #'event-value
        (query (unfold (seq :x :x :x) 0
                       (lambda (state v r)
                         (declare (ignore v r))
                         (values state (+ state 1))))
               0 4))
=> (0 1 2)
(mapcar #'event-value
        (query (unfold (seq :x :x) 1
                       (lambda (state v r)
                         (declare (ignore v r))
                         (values (* state 10) (* state 10))))
               0 8))
=> (10 100 1000 10000)
(mapcar #'event-value
        (query (unfold (seq :x :x) 0
                       (lambda (state v r)
                         (declare (ignore v state))
                         (values (floor (* r 100)) 0)))
               0 4))
=> (16 83)
(mapcar #'event-value
        (query (unfold (seq :x :x) 0
                       (lambda (state v r)
                         (declare (ignore v state))
                         (values (floor (* r 100)) 0))
                       :repeat-each-pass t)
               0 4 (make-context :pass 1)))
=> (16 83)
(mapcar #'event-value
        (query (unfold (seq :x :x) 0
                       (lambda (state v r)
                         (declare (ignore v r))
                         (values state (+ state 1)))
                       :region-start 4)
               0 12))
=> (0 1 2 3)
```

### value-op

`(fn va vb)`

Apply the numeric function FN to the event values VA and VB and return
the result. Numbers: (FN va vb). Two tuples: elementwise, to the longer
length, the shorter wrapping. A tuple and a number: the number is broadcast.
Two fields maps: the union, with FN applied to the keys in both. Fields and a
number: FN applied to every numeric or tuple field, other fields kept. A
symbolic pitch (see NAMI-SCALES:PITCH+) plus or minus a number, or a number
plus a pitch, moves the pitch in its own unit: degrees, positions, steps or
cents. Anything else signals FIELDS-ERROR.

Examples:

```lisp
(value-op #'+ 1 2)
=> 3
(value-op #'+ (tuple 1 2 3) 10)
=> #<TUPLE 11 12 13>
(value-op #'* (tuple 1 2 3) (tuple 10 20))
=> #<TUPLE 10 40 30>
(value-op #'+ (fields :a 1 :b 2) (fields :b 10 :c 5))
=> #<FIELDS :A 1 :B 12 :C 5>
(value-op #'* (fields :a 2 :s :x) 3)
=> #<FIELDS :A 6 :S :X>
(handler-case (value-op #'+ :a 1) (fields-error () :signalled))
=> :SIGNALLED
(value-op #'+ (nami-scales:degree 0) 2)
=> #<DEGREE 2>
```

### value=

`(a b)`

Return true when A and B are equal as event values: numbers by eql (so 1
and 1.0 differ), strings by string=, fields maps by key set and value=
(insertion order is ignored), tuples elementwise, symbolic pitches by
NAMI-SCALES:PITCH=, otherwise eql.

Examples:

```lisp
(value= (fields :a 1 :b 2) (fields :b 2 :a 1))
=> T
(value= (tuple 1 2) (tuple 1 3))
=> NIL
(value= 1 1.0)
=> NIL
(value= (nami-scales:degree 2) (nami-scales:degree 2))
=> T
```

### walk

`(structure &key (start 0) (max-step 1) low high (region-start 0) (salt 0) repeat-each-pass)`

Return a random walk over the onsets of STRUCTURE: the first event has the
value START, and each later one differs from the one before by a random
integer in [-MAX-STEP, MAX-STEP], clamped to [LOW, HIGH] where given. START
must be a number, MAX-STEP a non-negative integer and LOW and HIGH real
numbers or nil, else PATTERN-ERROR is signalled. REGION-START, SALT and
REPEAT-EACH-PASS are as for UNFOLD.

Examples:

```lisp
(mapcar #'event-value (query (walk (seq 1 2 3 4)) 0 8))
=> (0 -1 -2 -1 0 -1 -2 -3)
(mapcar #'event-value
        (query (walk (seq 1 2 3 4) :start 60 :max-step 2 :low 58 :high 62) 0 8))
=> (60 58 58 60 62 60 59 58)
```

### when-cycle

`(pred fn p)`

Return P with FN applied to it in the cycles c (numbered from 0) where
(PRED c) is true. PRED takes the cycle number, an integer. FN is called once,
with P (a phrase without its length, so FN works cycle by cycle), and its
result is made a pattern by TO-PATTERN; a phrase keeps its length.

Examples:

```lisp
(mapcar #'event-value (query (when-cycle #'oddp #'rev (seq 1 2)) 0 12))
=> (1 2 2 1 1 2)
```

### whenmod

`(a b fn p)`

Return P with FN applied to it in the cycles c (numbered from 0) where
(mod c A) >= B. A must be a positive integer and B an integer, else
PATTERN-ERROR is signalled. FN is called once, with P (a phrase without its
length, so FN works cycle by cycle), and its result is made a pattern by
TO-PATTERN; a phrase keeps its length.

Examples:

```lisp
(mapcar #'event-value (query (whenmod 4 2 #'rev (seq 1 2)) 0 16))
=> (1 2 1 2 2 1 2 1)
```

### with-cycle

`(cycle p)`

Return P queried with the context's cycle replaced by CYCLE, a positive
rational number of beats, :bar (following the context's timeline), or :free.
P is made a pattern by TO-PATTERN. A bad CYCLE signals BAD-SPAN. A phrase
keeps its length.

Examples:

```lisp
(mapcar #'event-value (query (cycle-number) 0 8))
=> (0 1)
(mapcar #'event-value (query (with-cycle 2 (cycle-number)) 0 8))
=> (0 1 2 3)
```

### with-swing

`(swing-spec p &key part)`

Apply swing SWING-SPEC (resolved across the 4-level hierarchy against the
context's timeline, optional PART / context-part, and context-swing) to P using
SWING-WARP/SWING-UNWARP on each bar's grid (partial subdivisions at the end of
a bar stay straight). Marks emitted events as already warped so outer context
swing or nested WITH-SWING never double-warps them. When swing changes partway
through a held event, each end of its whole is warped with the swing active at
that end. A phrase keeps its length.

Examples:

```lisp
(mapcar #'event-whole-end
        (query (with-swing '(:amount 1/3 :every 1) (seq :a :b)) 0 1 (make-context :cycle 1)))
=> (2/3 1)
```

### with-timeline

`(tl p &key (cycle :bar cycle-p))`

Return P queried with TL's immutable TIMELINE-SNAPSHOT bound in the query
context. Each query captures a fresh snapshot at query start. CYCLE defaults
to :BAR unless an outer context already has :FREE or an explicit :CYCLE. A
phrase keeps its length.

Examples:

```lisp
(let ((tl (make-timeline)))
  (timeline-set tl :meter (bar 2) (meter '(7 8)))
  (mapcar #'event-whole-end (query (with-timeline tl (per-cycle :x)) 0 15/2)))
=> (4 15/2)
```

### within

`(start end fn p)`

Return P with FN applied to the events whose whole starts at a position
in the cycle within [START, END), given as fractions of a cycle (rationals);
the other events are unchanged. For a continuous event the part start counts.
FN is called once, with P (a phrase without its length, so FN works cycle by
cycle), and its result is made a pattern by TO-PATTERN; a phrase keeps its
length.

Examples:

```lisp
(mapcar #'event-value
        (query (within 1/2 1 (lambda (p) (!+! p 10)) (seq 1 2 3 4)) 0 4))
=> (1 2 13 14)
```

### zoom

`(s e p &key over)`

Return P with the window [S, E) of each cycle stretched to fill the cycle
(Tidal's zoom). S and E are rationals or patterns of them (applied with an
inner PFLATMAP) with S < E; S >= E signals BAD-SPAN and a float signals
TIME-NOT-RATIONAL.

On an endless pattern without OVER, [S, E) may reach into neighbouring cycles,
measured cycle-aware at their own lengths across meter changes. With OVER, a
positive rational number of beats, each OVER-beat span from 0 beats zooms its
[S, E) window in OVER-beat units instead. On a phrase of length L without OVER,
read positions wrap within [0, L) and length stays L; with OVER (a divisor of
L), each OVER-beat span zooms in place with reads wrapping within that span,
keeping length L. When S or E is a pattern, the result is endless.

Examples:

```lisp
(mapcar #'event-value (query (zoom 1/4 3/4 (seq 1 2 3 4)) 0 4))
=> (2 3)
(mapcar #'event-value (query (zoom (cat 0 1/2) (cat 1/2 1) (seq 1 2 3 4)) 0 8))
=> (1 2 3 4)
(let ((p (zoom 0 2 (phrase (seq 1 2) 4))))
  (list (phrase-length p) (mapcar #'event-value (query p 0 4))))
=> (4 (1 2 1 2))
(handler-case (zoom 1/2 1/2 (seq 1 2)) (bad-span () :signalled))
=> :SIGNALLED
```

## Macros

### do-events

`(((var) pattern start end &optional ctx) &body body)`

Run BODY with VAR bound to each event of PATTERN over [START, END), in
query order, and return nil. The syntax is
(do-events ((var) pattern start end [ctx]) body...); CTX defaults to
(make-context). The event is reused: it is valid only during BODY, so copy
what is needed out of it. Errors the pattern's functions signal are wrapped as
in QUERY; errors BODY signals are not.

Examples:

```lisp
(let ((seen '()))
  (do-events ((e) (seq :a :b) 0 4)
    (push (list (event-value e) (event-part-start e)) seen))
  (nreverse seen))
=> ((:A 0) (:B 2))
```

## Generic functions

### beats->seconds

`(object beats)`

Convert BEATS (an exact rational count of beats from the
start) to seconds on OBJECT (a TIMELINE, TIMELINE-SNAPSHOT, or TRANSPORT).

Examples:

```lisp
(beats->seconds (make-timeline :tempo 120) 2)
=> 1
```

### error-position

`(condition)`

Where the problem is, or nil. For a step-string-error, the 0-based
character index; for a rhythm-tree-error, the path of the bad element, as a
list of indices.

Examples:

```lisp
(handler-case (steps "(a b") (step-string-error (c) (error-position c)))
=> 0
(handler-case (rhythm-tree '(1 2 0)) (rhythm-tree-error (c) (error-position c)))
=> (2)
```

### offending-value

`(condition)`

The value that caused a pattern-error, or nil.

Examples:

```lisp
(handler-case (check-time 0.5) (pattern-error (c) (offending-value c)))
=> 0.5
```

### pattern-error-cause

`(condition)`

The original condition wrapped by a pattern-function-error.

Examples:

```lisp
(handler-case (query (pmap (lambda (x) (/ x 0)) (per-cycle 1)) 0 1)
  (pattern-function-error (c) (type-of (pattern-error-cause c))))
=> DIVISION-BY-ZERO
```

### pattern-error-context

`(condition)`

The query context of a pattern-error, or nil.

Examples:

```lisp
(handler-case (cycle-of (make-context :cycle :free) 1)
  (pattern-error (c) (context-cycle (pattern-error-context c))))
=> :FREE
```

### pattern-error-detail

`(condition)`

The detail text of a pattern-error: what went wrong, without the
pattern, span or value, which the other readers give.

Examples:

```lisp
(handler-case (error 'pattern-error :detail "boom" :value 3)
  (pattern-error (c) (pattern-error-detail c)))
=> "boom"
```

### pattern-error-end

`(condition)`

The end of the query span of a pattern-error, or nil.

Examples:

```lisp
(handler-case (query (per-cycle 1) 2 1) (pattern-error (c) (pattern-error-end c)))
=> 1
```

### pattern-error-pattern

`(condition)`

The pattern a pattern-error was signalled for, or nil.

Examples:

```lisp
(handler-case (query (pmap (lambda (x) (/ x 0)) (per-cycle 1)) 0 1)
  (pattern-error (c) (pattern-p (pattern-error-pattern c))))
=> T
(handler-case (check-time 0.5) (pattern-error (c) (pattern-error-pattern c)))
=> NIL
```

### pattern-error-start

`(condition)`

The start of the query span of a pattern-error, or nil.

Examples:

```lisp
(handler-case (query (per-cycle 1) 2 1) (pattern-error (c) (pattern-error-start c)))
=> 2
(handler-case (check-time 0.5) (pattern-error (c) (pattern-error-start c)))
=> NIL
```

### seconds->beats

`(object seconds)`

Convert SECONDS (an exact rational or real) to beats from the
start on OBJECT (a TIMELINE, TIMELINE-SNAPSHOT, or TRANSPORT).

Examples:

```lisp
(seconds->beats (make-timeline :tempo 120) 1)
=> 2
```

### timeline-error-bar

`(condition)`

The 1-based bar number associated with a TIMELINE-ERROR, or nil.

Examples:

```lisp
(handler-case (error 'timeline-error :detail "missing" :bar 3)
  (timeline-error (c) (timeline-error-bar c)))
=> 3
```

### timeline-error-beat

`(condition)`

The 1-based beat-in-bar associated with a TIMELINE-ERROR, or nil.

Examples:

```lisp
(handler-case (error 'timeline-error :detail "missing" :beat 3/2)
  (timeline-error (c) (timeline-error-beat c)))
=> 3/2
```

### timeline-error-lane

`(condition)`

The lane keyword associated with a TIMELINE-ERROR, or nil.

Examples:

```lisp
(handler-case (error 'timeline-error :detail "missing" :lane :harmony)
  (timeline-error (c) (timeline-error-lane c)))
=> :HARMONY
```

### timeline-error-timeline

`(condition)`

The timeline (or its name) associated with a TIMELINE-ERROR, or nil.

Examples:

```lisp
(handler-case (error 'timeline-error :detail "missing" :timeline :main)
  (timeline-error (c) (timeline-error-timeline c)))
=> :MAIN
```

## Variables and symbol macros

### cosine

A continuous cosine wave between 0 and 1: sine delayed by a quarter
cycle, as in Tidal.

Examples:

```lisp
(mapcar (lambda (e) (round (* 100 (event-value e))))
        (query (segment 4 cosine) 0 4))
=> (15 85 85 15)
```

### isaw

A continuous pattern falling from 1 to 0 over each cycle.

Examples:

```lisp
(mapcar #'event-value (query (segment 4 isaw) 0 4))
=> (0.875d0 0.625d0 0.375d0 0.125d0)
```

### saw

A continuous pattern rising from 0 to 1 over each cycle. An event's
value is the position at the midpoint of its part, in double-floats.

Examples:

```lisp
(mapcar #'event-value (query (segment 4 saw) 0 4))
=> (0.125d0 0.375d0 0.625d0 0.875d0)
(query saw 0 4)
=> (#<EVENT 0.5d0 continuous part [0, 4)>)
```

### silence

The pattern with no events. Querying it gives nil.

Examples:

```lisp
(query silence 0 4)
=> NIL
(mapcar #'event-value (query (seq :a silence :b) 0 4))
=> (:A :B)
```

### sine

A continuous sine wave between 0 and 1: 0.5 at the start of the cycle,
peaking at a quarter.

Examples:

```lisp
(mapcar (lambda (e) (round (* 100 (event-value e))))
        (query (segment 4 sine) 0 4))
=> (85 85 15 15)
```

### square

A continuous square wave: 0 in the first half of each cycle, 1 in the
second.

Examples:

```lisp
(mapcar #'event-value (query (segment 4 square) 0 4))
=> (0.0d0 0.0d0 1.0d0 1.0d0)
```

### tri

A continuous triangle wave: 0 rising to 1 at mid-cycle and back to 0.

Examples:

```lisp
(mapcar #'event-value (query (segment 4 tri) 0 4))
=> (0.25d0 0.75d0 0.75d0 0.25d0)
```

## Conditions

### bad-span

A span or time parameter was out of range: an empty or
reversed query span, a negative fast/slow factor, a bad cycle length or loop.
PATTERN-ERROR-START and PATTERN-ERROR-END hold the span when there is one.

Examples:

```lisp
(handler-case (query (per-cycle 1) 2 1) (bad-span (c) (pattern-error-start c)))
=> 2
(handler-case (fast -1 (per-cycle 1)) (bad-span (c) (offending-value c)))
=> -1
```

### fields-error

A fields map or an event value was malformed, for example a
function inside an event, an odd key-value list or a non-keyword key.

Examples:

```lisp
(handler-case (fields :a) (fields-error (c) (offending-value c)))
=> (:A)
(handler-case (per-cycle #'car) (fields-error () :signalled))
=> :SIGNALLED
```

### no-cycle

A cycle was asked of a context whose cycle is :free.
PATTERN-ERROR-CONTEXT holds that context.

Examples:

```lisp
(handler-case (cycle-of (make-context :cycle :free) 1)
  (no-cycle (c) (context-cycle (pattern-error-context c))))
=> :FREE
```

### pattern-error

The root of every error this library signals. Its readers
give the detail text, the pattern, the span, the context and the offending
value, each nil when not known. The report prints the detail, then the
pattern, span and value when known.

Examples:

```lisp
(handler-case (error 'pattern-error :detail "boom")
  (pattern-error (c) (princ-to-string c)))
=> "boom"
(handler-case (query (per-cycle 1) 2 1) (pattern-error () :signalled))
=> :SIGNALLED
```

### pattern-function-error

An error that is not a pattern-error was signalled by a
user function during a query. PATTERN-ERROR-CAUSE is the original condition;
the pattern, span and context are those of the query.

Examples:

```lisp
(handler-case (query (pmap (lambda (x) (/ x 0)) (per-cycle 1)) 0 1)
  (pattern-function-error (c) (type-of (pattern-error-cause c))))
=> DIVISION-BY-ZERO
```

### rhythm-tree-error

A rhythm tree could not be parsed or was malformed.
ERROR-POSITION is the path of the bad element, as a list of indices, or nil.

Examples:

```lisp
(handler-case (rhythm-tree '(1 2 0)) (rhythm-tree-error (c) (error-position c)))
=> (2)
```

### step-string-error

A step string could not be parsed. ERROR-POSITION is the
0-based character index of the problem, or nil.

Examples:

```lisp
(handler-case (steps "(a b") (step-string-error (c) (error-position c)))
=> 0
```

### time-not-rational

A time value was not an exact rational (a float, infinity,
NaN or a non-number). CHECK-TIME signals it; the detail suggests the rational
to use in place of a float.

Examples:

```lisp
(handler-case (check-time 0.5) (time-not-rational (c) (offending-value c)))
=> 0.5
```

### timeline-error

A timeline query failed, for example a missing :harmony or
:scale entry or an unset user lane without a :default. Readers give the
timeline, lane, 1-based bar and 1-based beat-in-bar.

Examples:

```lisp
(handler-case (error 'timeline-error :detail "missing harmony" :lane :harmony :bar 1 :beat 1)
  (timeline-error (c) (timeline-error-lane c)))
=> :HARMONY
```

## Classes and types

### fields

A fields map: an immutable ordered map from keyword keys to values. Make
one with the function FIELDS. Keys keep their insertion order.

Examples:

```lisp
(typep (fields :note 60) 'fields)
=> T
(typep (list :note 60) 'fields)
=> NIL
```

### meter

A musical meter (time signature, additive grouping, or Carnatic tala).

Examples:

```lisp
(meter-p (make-meter 4 4))
=> T
```

### timeline-snapshot

An immutable snapshot of a TIMELINE at a specific version.

Examples:

```lisp
(timeline-snapshot-p (timeline-snapshot (make-timeline)))
=> T
```

### tuple

A tuple: an immutable sequence of values, read as a chord by notation.
Make one with the function TUPLE.

Examples:

```lisp
(typep (tuple 60 64 67) 'tuple)
=> T
(typep (list 60 64 67) 'tuple)
=> NIL
```

---

Generated by lisp/patterns/tools/reference.lisp; do not edit.
