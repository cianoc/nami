;;;; Signals and seeded randomness.
;;;;
;;;; A signal is a continuous pattern: it has no whole, and emits one event
;;;; per cycle piece of the queried span, with the value at the piece's
;;;; midpoint. A zero-width query [t, t] (the internal sampling convention)
;;;; emits exactly one event, the value at t, even on a cycle boundary.
;;;; Randomness is a pure hash of (seed, pass, time, salt), so it does not
;;;; depend on the order or the splitting of queries.

(in-package #:nami-patterns)

;;; The hash

(defconstant +m64+ #xFFFFFFFFFFFFFFFF)

(declaim (inline mix64 hash-step))
(defun mix64 (z)
  "The splitmix64 finaliser."
  (declare (type (unsigned-byte 64) z))
  (setf z (logand (* (logxor z (ash z -30)) #xbf58476d1ce4e5b9) +m64+))
  (setf z (logand (* (logxor z (ash z -27)) #x94d049bb133111eb) +m64+))
  (logxor z (ash z -31)))

(defun hash-step (h x)
  (declare (type (unsigned-byte 64) h)
           (type integer x))
  (mix64 (logand (+ (logxor h (logand x +m64+)) #x9e3779b97f4a7c15) +m64+)))

(defun rand-at (seed pass time salt &optional (context-salt 0))
  "Return a double-float in [0, 1), a pure hash of the integers SEED, PASS,
SALT, optional CONTEXT-SALT (default 0), and the rational TIME. A nonzero
CONTEXT-SALT is mixed as an independent step so (context-salt 1, salt 0) differs
from (context-salt 0, salt 1), while 0 leaves the hash unchanged. A negative
integer counts as its two's complement. A TIME that is not a rational signals
TIME-NOT-RATIONAL. This is the source of every random value in the library.

Examples:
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
=> :SIGNALLED"
  (check-time time)
  (let ((h (mix64 (logand seed +m64+))))
    (setf h (hash-step h salt))
    (setf h (hash-step h pass))
    (setf h (hash-step h (numerator time)))
    (setf h (hash-step h (denominator time)))
    (unless (zerop context-salt)
      (setf h (hash-step h context-salt)))
    (* (ash h -11) (scale-float 1d0 -53))))

;;; Continuous patterns

(defun continuous (value-fn)
  "A continuous pattern whose value over a piece of a cycle is (VALUE-FN ctx
mid), MID being the piece's midpoint (the point itself for a zero-width
query). Emits in query order."
  (declare (type function value-fn))
  (%make-pattern
   (lambda (start end ctx emit)
     (if (= start end)
         (funcall emit nil nil start end (funcall value-fn ctx start))
         (map-cycles (lambda (n s e)
                       (declare (ignore n))
                       (funcall emit nil nil s e
                                (funcall value-fn ctx (/ (+ s e) 2))))
                     ctx start end)))
   nil t))

(defun cycle-position (ctx time)
  "The cycle number of TIME and its exact position within the cycle, [0, 1)."
  (let ((n (cycle-of ctx time)))
    (values n (/ (- time (cycle-start ctx n)) (cycle-length-of ctx n)))))

(defun signal-pattern (fn)
  "A signal: the continuous pattern of (FN x) at the position x in the cycle."
  (declare (type function fn))
  (continuous (lambda (ctx time)
                (funcall fn (nth-value 1 (cycle-position ctx time))))))

(defun %sine (x)
  (/ (+ 1d0 (sin (* 2 pi (coerce x 'double-float)))) 2))

(sb-ext:define-load-time-global +saw+
    (signal-pattern (lambda (x) (coerce x 'double-float))))
(sb-ext:define-load-time-global +isaw+
    (signal-pattern (lambda (x) (coerce (- 1 x) 'double-float))))
(sb-ext:define-load-time-global +sine+
    (signal-pattern #'%sine))
(sb-ext:define-load-time-global +cosine+
    ;; as in Tidal, sine delayed by a quarter cycle
    (signal-pattern (lambda (x) (%sine (- x 1/4)))))
(sb-ext:define-load-time-global +tri+
    (signal-pattern (lambda (x)
                      (coerce (if (< x 1/2) (* 2 x) (- 2 (* 2 x))) 'double-float))))
(sb-ext:define-load-time-global +square+
    (signal-pattern (lambda (x) (if (< x 1/2) 0d0 1d0))))

(define-symbol-macro saw +saw+)
(define-symbol-macro isaw +isaw+)
(define-symbol-macro sine +sine+)
(define-symbol-macro cosine +cosine+)
(define-symbol-macro tri +tri+)
(define-symbol-macro square +square+)

;;; Random patterns

(defun maybe-repeat (p repeat-each-pass)
  (if repeat-each-pass (repeat-each-pass p) p))

(defun rand (&key (salt 0) repeat-each-pass)
  "Return a continuous pattern of doubles in [0, 1): at the midpoint t of an
event's part, (rand-at seed pass t salt) with seed and pass from the query
context. Different SALT integers give independent streams. With
REPEAT-EACH-PASS every pass gives the values of pass 0. Continuous events have
no whole, so sample with SEGMENT to get discrete events.

Examples:
(mapcar #'event-value (query (segment 4 (rand)) 0 4))
=> (0.10317913945866874d0 0.8886167603239759d0 0.8287423169902016d0 0.5007582906114377d0)
(mapcar #'event-value (query (segment 4 (rand :salt 1)) 0 4))
=> (0.8937437767178207d0 0.24878527083184787d0 0.36676417893306257d0 0.26708307505857287d0)
(mapcar #'event-value
        (query (segment 1 (rand)) 0 4 (make-context :pass 1)))
=> (0.1973699239902641d0)
(mapcar #'event-value
        (query (segment 1 (rand :repeat-each-pass t)) 0 4 (make-context :pass 1)))
=> (0.8331490949579212d0)"
  (maybe-repeat
   (continuous (lambda (ctx time)
                 (rand-at (context-seed ctx) (context-pass ctx) time salt
                          (context-salt ctx))))
   repeat-each-pass))

(defun irand (n &key (salt 0) repeat-each-pass)
  "Return a continuous pattern of random integers in [0, N), the floor of N
times RAND's values. N must be a positive integer, else PATTERN-ERROR is
signalled. SALT and REPEAT-EACH-PASS are as for RAND.

Examples:
(mapcar #'event-value (query (segment 4 (irand 8)) 0 4))
=> (0 7 6 4)
(handler-case (irand 0) (pattern-error () :signalled))
=> :SIGNALLED"
  (unless (and (integerp n) (plusp n))
    (error 'pattern-error :value n :detail "irand needs a positive integer"))
  (pmap (lambda (r) (floor (* r n)))
        (rand :salt salt :repeat-each-pass repeat-each-pass)))

(defun choose (list &key (salt 0) repeat-each-pass)
  "Return a continuous pattern choosing at random among the values of LIST,
as RAND picks an index. An empty LIST signals PATTERN-ERROR, and a function in
LIST signals FIELDS-ERROR. SALT and REPEAT-EACH-PASS are as for RAND.

Examples:
(mapcar #'event-value (query (segment 4 (choose '(:a :b :c))) 0 4))
=> (:A :C :C :B)
(handler-case (choose '()) (pattern-error () :signalled))
=> :SIGNALLED"
  (let ((v (coerce list 'simple-vector)))
    (when (zerop (length v))
      (error 'pattern-error :value list :detail "choose needs a non-empty list"))
    (map-into v #'check-value v)
    (pmap (lambda (r) (svref v (floor (* r (length v)))))
          (rand :salt salt :repeat-each-pass repeat-each-pass))))

(defun smoothstep (x)
  (* x x x (+ (* x (- (* 6 x) 15)) 10)))

(defun perlin (&key (salt 0) repeat-each-pass)
  "Return a continuous pattern of smooth noise in [0, 1): the random values
of RAND-AT at the cycle starts, joined within each cycle by the smoothstep
6x^5 - 15x^4 + 10x^3. SALT and REPEAT-EACH-PASS are as for RAND.

Examples:
(mapcar #'event-value (query (segment 2 (perlin)) 0 4))
=> (0.15910161542911944d0 0.11185739841340488d0)"
  (maybe-repeat
   (continuous
    (lambda (ctx time)
      (multiple-value-bind (n x) (cycle-position ctx time)
        (let* ((seed (context-seed ctx))
               (pass (context-pass ctx))
               (csalt (context-salt ctx))
               (a (rand-at seed pass (cycle-start ctx n) salt csalt))
               (b (rand-at seed pass (cycle-start ctx (1+ n)) salt csalt)))
          (+ a (* (smoothstep (coerce x 'double-float)) (- b a)))))))
   repeat-each-pass))

;;; Sampling and ranges

(defun segment (n p)
  "Return P sampled N times per cycle, each sample at the midpoint of its
slot. The events have wholes, the slots, so a continuous P becomes discrete.
P is made a pattern by TO-PATTERN. A discrete P is sampled too: each slot
takes the value of P at its midpoint. A phrase keeps its length, the slots
cut at its end, unless N is a pattern: then the result is endless.

Examples:
(query (segment 2 saw) 0 4)
=> (#<EVENT 0.25d0 whole [0, 2) part [0, 2)> #<EVENT 0.75d0 whole [2, 4) part [2, 4)>)
(mapcar #'event-value (query (segment 2 (seq 1 2 3)) 0 4))
=> (1 2 2 3)"
  (let* ((p (to-pattern p))
         (result (combine (lambda (a b) (declare (ignore a)) b)
                          (fast n (per-cycle nil)) p :structure :left)))
    (if (pattern-p n) result (keep-length result p))))

(defun range (lo hi p)
  "Return P scaled from [0, 1) to [LO, HI): p * (hi - lo) + lo. LO and HI are
numbers or patterns. With numbers, the structure of P is kept exactly and
continuous patterns stay continuous at every point (including a zero-width
query on a cycle boundary). With patterns, the structure comes from P.
Values that VALUE-OP does not accept signal FIELDS-ERROR when queried.

Examples:
(mapcar #'event-value (query (segment 2 (range 10 20 saw)) 0 4))
=> (12.5d0 17.5d0)
(mapcar #'event-value (query (range 1 3 (seq 0 1/2)) 0 4))
=> (1 2)"
  (if (or (pattern-p lo) (pattern-p hi))
      (!+ (!* p (!-! hi lo)) lo)
      (let ((width (- hi lo)))
        (pmap (lambda (v) (value-op #'+ (value-op #'* v width) lo)) p))))

;;; Degrading

(defun degrade-where (keep-p p salt repeat-each-pass)
  "The events of P for which (KEEP-P r) is true, r being the hash at the
midpoint of the event's whole (its part, if continuous)."
  (let ((p (to-pattern p)))
    (maybe-repeat
     (%make-pattern
      (lambda (start end ctx emit)
        (let ((seed (context-seed ctx))
              (pass (context-pass ctx))
              (csalt (context-salt ctx)))
          (%query p start end ctx
                  (lambda (ws we ps pe v)
                    (when (funcall keep-p
                                   (rand-at seed pass (/ (+ (or ws ps) (or we pe)) 2)
                                            salt csalt))
                      (funcall emit ws we ps pe v))))))
      (preserve-meta p) (pattern-ordered p)
      (pattern-has-land-on-sam p)
      (pattern-may-contain-swing p))
     repeat-each-pass)))

(defun degrade-by (x p &key (salt 0) repeat-each-pass)
  "Return the events of P whose random value is at least X: each event is
dropped with probability X. The random value is (rand-at seed pass t SALT) at
the midpoint t of the event's whole (its part, if continuous). With
REPEAT-EACH-PASS every pass keeps what pass 0 keeps. P is made a pattern by
TO-PATTERN.

Examples:
(mapcar #'event-value (query (degrade-by 1/2 (seq 1 2 3 4 5 6 7 8)) 0 4))
=> (1 2 4 6 8)
(mapcar #'event-value
        (query (degrade-by 1/2 (seq 1 2 3 4 5 6 7 8)) 0 4 (make-context :pass 1)))
=> (1 2 3 4 5 6)
(mapcar #'event-value
        (query (degrade-by 1/2 (seq 1 2 3 4 5 6 7 8) :repeat-each-pass t)
               0 4 (make-context :pass 1)))
=> (1 2 4 6 8)"
  (degrade-where (lambda (r) (>= r x)) p salt repeat-each-pass))

(defun undegrade-by (x p &key (salt 0) repeat-each-pass)
  "Return the events of P that DEGRADE-BY with the same X and SALT drops,
so the two together hold every event of P once. Arguments are as for
DEGRADE-BY.

Examples:
(mapcar #'event-value (query (undegrade-by 1/2 (seq 1 2 3 4 5 6 7 8)) 0 4))
=> (3 5 7)"
  (degrade-where (lambda (r) (< r x)) p salt repeat-each-pass))

(defun sometimes-by (x fn p &key (salt 0) repeat-each-pass)
  "Return P with FN applied to the events chosen with probability X. FN is
called once, with the events that UNDEGRADE-BY X keeps, and returns a
pattern; the rest of P is kept as it is. SALT is as for DEGRADE-BY. With
REPEAT-EACH-PASS the whole result, FN's output included, repeats pass 0.

Examples:
(mapcar #'event-value
        (query (sometimes-by 1/2 (lambda (p) (!+! p 100)) (seq 1 2 3 4)) 0 4))
=> (101 2 3 4)
(mapcar #'event-value
        (query (sometimes-by 9/10 (lambda (p) (!+! p 100)) (seq 1 2 3 4)) 0 4))
=> (101 102 103 104)"
  (let ((p (to-pattern p)))
    (maybe-repeat (keep-length (stack (degrade-by x p :salt salt)
                                      (funcall fn (undegrade-by x p :salt salt)))
                               p)
                  repeat-each-pass)))

(defmacro define-sometimes (name x doc)
  `(defun ,name (fn p &key (salt 0) repeat-each-pass)
     ,doc
     (sometimes-by ,x fn p :salt salt :repeat-each-pass repeat-each-pass)))

(define-sometimes sometimes 1/2
  "Return P with FN applied to each event with probability 1/2. This is
SOMETIMES-BY with X = 1/2; SALT and REPEAT-EACH-PASS are as there.

Examples:
(mapcar #'event-value
        (query (sometimes (lambda (p) (!+! p 100)) (seq 1 2 3 4)) 0 4))
=> (101 2 3 4)")
(define-sometimes often 3/4
  "Return P with FN applied to each event with probability 3/4. This is
SOMETIMES-BY with X = 3/4.

Examples:
(mapcar #'event-value
        (query (often (lambda (p) (!+! p 100)) (seq 1 2 3 4)) 0 4))
=> (101 2 3 104)")
(define-sometimes rarely 1/4
  "Return P with FN applied to each event with probability 1/4. This is
SOMETIMES-BY with X = 1/4.

Examples:
(mapcar #'event-value
        (query (rarely (lambda (p) (!+! p 100)) (seq 1 2 3 4)) 0 4))
=> (101 2 3 4)")
(define-sometimes almost-never 1/10
  "Return P with FN applied to each event with probability 1/10. This is
SOMETIMES-BY with X = 1/10.

Examples:
(mapcar #'event-value
        (query (almost-never (lambda (p) (!+! p 100)) (seq 1 2 3 4)) 0 4))
=> (1 2 3 4)")
(define-sometimes almost-always 9/10
  "Return P with FN applied to each event with probability 9/10. This is
SOMETIMES-BY with X = 9/10.

Examples:
(mapcar #'event-value
        (query (almost-always (lambda (p) (!+! p 100)) (seq 1 2 3 4)) 0 4))
=> (101 102 103 104)")

(defun some-cycles-by (x fn p &key (salt 0) repeat-each-pass)
  "Return P with FN applied to whole cycles: cycle n (numbered from 0) plays
(FN P) when (rand-at seed pass t SALT) at its start t is below X, and P
otherwise. FN is called once, with P (a phrase without its length, so FN works
cycle by cycle), and its result is made a pattern by TO-PATTERN; a phrase keeps
its length. With REPEAT-EACH-PASS every pass chooses as pass 0 does.

Examples:
(mapcar #'event-value
        (query (some-cycles-by 1/4 (lambda (p) (!+! p 100)) (per-cycle 1)) 0 32))
=> (101 101 101 1 1 1 1 1)"
  (let* ((p (to-pattern p))
         (q (to-pattern (funcall fn (drop-length p)))))
    (maybe-repeat
     (keep-length
      (%make-pattern
       (lambda (start end ctx emit)
         (let ((seed (context-seed ctx))
               (pass (context-pass ctx))
               (csalt (context-salt ctx)))
           (map-cycles
            (lambda (n s e)
              (%query (if (< (rand-at seed pass (cycle-start ctx n) salt csalt) x) q p)
                      s e ctx emit))
            ctx start end)))
       nil (and (pattern-ordered p) (pattern-ordered q))
       (or (pattern-has-land-on-sam p) (pattern-has-land-on-sam q))
       (or (pattern-may-contain-swing p) (pattern-may-contain-swing q)))
      p)
     repeat-each-pass)))

(setf (documentation 'saw 'variable)
      "A continuous pattern rising from 0 to 1 over each cycle. An event's
value is the position at the midpoint of its part, in double-floats.

Examples:
(mapcar #'event-value (query (segment 4 saw) 0 4))
=> (0.125d0 0.375d0 0.625d0 0.875d0)
(query saw 0 4)
=> (#<EVENT 0.5d0 continuous part [0, 4)>)"
      (documentation 'isaw 'variable)
      "A continuous pattern falling from 1 to 0 over each cycle.

Examples:
(mapcar #'event-value (query (segment 4 isaw) 0 4))
=> (0.875d0 0.625d0 0.375d0 0.125d0)"
      (documentation 'sine 'variable)
      "A continuous sine wave between 0 and 1: 0.5 at the start of the cycle,
peaking at a quarter.

Examples:
(mapcar (lambda (e) (round (* 100 (event-value e))))
        (query (segment 4 sine) 0 4))
=> (85 85 15 15)"
      (documentation 'cosine 'variable)
      "A continuous cosine wave between 0 and 1: sine delayed by a quarter
cycle, as in Tidal.

Examples:
(mapcar (lambda (e) (round (* 100 (event-value e))))
        (query (segment 4 cosine) 0 4))
=> (15 85 85 15)"
      (documentation 'tri 'variable)
      "A continuous triangle wave: 0 rising to 1 at mid-cycle and back to 0.

Examples:
(mapcar #'event-value (query (segment 4 tri) 0 4))
=> (0.25d0 0.75d0 0.75d0 0.25d0)"
      (documentation 'square 'variable)
      "A continuous square wave: 0 in the first half of each cycle, 1 in the
second.

Examples:
(mapcar #'event-value (query (segment 4 square) 0 4))
=> (0.0d0 0.0d0 1.0d0 1.0d0)")
