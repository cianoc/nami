;;;; Tidal's transformations: rev, every-n, rotate-each, ratchet, linger, chunk, within,
;;;; swing-by, nudge and friends.
;;;;
;;;; Cycles are found only through the cycle API. A transformation that works
;;;; per cycle queries each cycle piece of the span separately, so a result
;;;; never depends on how the query was split. Most of these may emit out of
;;;; query order (reflection, repetition, merging two patterns), so they are
;;;; unordered unless the comment says otherwise.
;;;;
;;;; A function argument FN is called once, with the pattern, when the
;;;; transformation is built; its result goes through to-pattern.

(in-package #:nami-patterns)

;;; Helpers

(defun check-over (over length what)
  "Validate :OVER for WHAT: a positive rational number of beats, and when
LENGTH is non-nil, a divisor of LENGTH."
  (check-time over)
  (unless (plusp over)
    (error 'bad-span :value over
                     :detail (format nil "~A's :over must be a positive rational" what)))
  (when (and length (not (zerop (mod length over))))
    (error 'pattern-error :value over
                          :detail (format nil "~A's :over ~A must divide phrase length ~A"
                                          what over length)))
  over)

(defun each-over-piece (fn over start end)
  "Call (FN j from to s e) for each OVER-beat span [j*OVER, (j+1)*OVER)
intersecting [START, END), where FROM = j*OVER, TO = (j+1)*OVER, and [S, E)
is the clamped piece. A zero-width query calls FN once for the span containing
START."
  (if (= start end)
      (let* ((j (floor start over))
             (from (* j over)))
        (funcall fn j from (+ from over) start end))
      (loop for j = (floor start over) then (1+ j)
            for from = (* j over)
            for to = (+ from over)
            do (funcall fn j from to (max start from) (min end to))
            while (< to end))))

(defun each-cycle-piece (fn ctx start end)
  "Call (FN n s e) for each cycle piece of [START, END), like map-cycles. A
zero-width span gives one call, for the cycle containing START."
  (if (= start end)
      (funcall fn (cycle-of ctx start) start end)
      (map-cycles fn ctx start end)))

(defun check-count (n what)
  "N when it is a positive integer, else a pattern-error naming WHAT."
  (unless (and (integerp n) (plusp n))
    (error 'pattern-error :value n
                          :detail (format nil "~A needs a positive integer, got ~S"
                                          what n)))
  n)

(defun check-integer (n what)
  (unless (integerp n)
    (error 'pattern-error :value n
                          :detail (format nil "~A needs an integer, got ~S" what n)))
  n)

(defun choose-per-cycle (p q chooser)
  "A pattern that plays Q in the cycles where (CHOOSER n) is true, else P. A
cycle piece is queried whole, so wholes keep their extent. A phrase P keeps
its length."
  (keep-length
   (%make-pattern
    (lambda (start end ctx emit)
      (each-cycle-piece
       (lambda (n s e)
         (%query (if (funcall chooser n) q p) s e ctx emit))
       ctx start end))
    nil
    (and (pattern-ordered p) (pattern-ordered q))
    (or (pattern-has-land-on-sam p) (pattern-has-land-on-sam q))
    (or (pattern-may-contain-swing p) (pattern-may-contain-swing q)))
   p))

(defun with-source-shift (p amount start end ctx emit)
  "Query P over [START + AMOUNT, END + AMOUNT) and emit its events moved by
-AMOUNT."
  (flet ((on-ev (ws we ps pe v)
           (funcall emit
                    (and ws (- ws amount)) (and we (- we amount))
                    (- ps amount) (- pe amount) v)))
    (declare (dynamic-extent #'on-ev))
    (%query p (+ start amount) (+ end amount) ctx #'on-ev)))

(defun event-position (ctx ws ps)
  "(values n pos): the cycle containing an event's whole start (its part
start when it is continuous) and the position in it as a fraction of the
cycle."
  (let* ((time (or ws ps))
         (n (cycle-of ctx time))
         (cs (cycle-start ctx n)))
    (values n (/ (- time cs) (- (cycle-end ctx n) cs)))))

(defun select-by-position (p q pred)
  "The events of Q whose whole start (part start, if continuous) is in a cycle
n at position pos for which (PRED n pos) is true, and the other events of P.
A phrase P keeps its length."
  (keep-length
   (%make-pattern
    (lambda (start end ctx emit)
      (%query q start end ctx
              (lambda (ws we ps pe v)
                (multiple-value-bind (n pos) (event-position ctx ws ps)
                  (when (funcall pred n pos)
                    (funcall emit ws we ps pe v)))))
      (%query p start end ctx
              (lambda (ws we ps pe v)
                (multiple-value-bind (n pos) (event-position ctx ws ps)
                  (unless (funcall pred n pos)
                    (funcall emit ws we ps pe v))))))
    nil nil
    (or (pattern-has-land-on-sam p) (pattern-has-land-on-sam q))
    (or (pattern-may-contain-swing p) (pattern-may-contain-swing q)))
   p))

;;; Reflection and rotation

(defun mirrored (p sum s e ctx emit)
  "Query P over [SUM - E, SUM - S) and emit its events mirrored about SUM/2:
a time t becomes SUM - t, so a whole or part [a, b) becomes [SUM - b, SUM - a)."
  (%query p (- sum e) (- sum s) ctx
          (lambda (ws we ps pe v)
            (funcall emit
                     (and we (- sum we)) (and ws (- sum ws))
                     (- sum pe) (- sum ps) v))))

(defun rev (p &key over)
  "Return P played backwards. A phrase is reversed whole and keeps its length;
with OVER, a positive rational number of beats dividing the phrase's length,
each OVER-beat span from 0 beats is reversed in place instead. An endless
pattern has each cycle reversed, mirrored about the middle of the cycle; with
OVER, each OVER-beat span from 0 beats is reversed instead. A non-divisor OVER on
a phrase signals PATTERN-ERROR, OVER not positive BAD-SPAN, and a float OVER
TIME-NOT-RATIONAL. P is made a pattern by TO-PATTERN.

Examples:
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
=> :SIGNALLED"
  (let* ((p (to-pattern p))
         (length (pattern-length p)))
    (when over (check-over over length "rev"))
    (cond
      ((and length over)
       (%make-pattern
        (lambda (start end ctx emit)
          (let ((qs (max start 0))
                (qe (min end length)))
            (when (or (< qs qe) (and (= start end) (<= 0 start) (< start length)))
              (each-over-piece
               (lambda (j from to s e)
                 (declare (ignore j))
                 (mirrored p (+ from to) s e ctx emit))
               over qs qe))))
        (length-meta length) nil (pattern-has-land-on-sam p) (pattern-may-contain-swing p)))
      (length
       (%make-pattern
        (lambda (start end ctx emit)
          (let ((qs (max start 0))
                (qe (min end length)))
            (when (< qs qe)
              (mirrored p length qs qe ctx emit))))
        (length-meta length) nil (pattern-has-land-on-sam p) (pattern-may-contain-swing p)))
      (over
       (%make-pattern
        (lambda (start end ctx emit)
          (each-over-piece
           (lambda (j from to s e)
             (declare (ignore j))
             (mirrored p (+ from to) s e ctx emit))
           over start end))
        nil nil (pattern-has-land-on-sam p) (pattern-may-contain-swing p)))
      (t
       (%make-pattern
        (lambda (start end ctx emit)
          (each-cycle-piece
           (lambda (n s e)
             (mirrored p (+ (cycle-start ctx n) (cycle-end ctx n)) s e ctx emit))
           ctx start end))
        nil nil (pattern-has-land-on-sam p) (pattern-may-contain-swing p))))))

(defun wrap-rotate-span (p from len shift-amt s e ctx emit)
  "Query P within [FROM, FROM + LEN) rotated by SHIFT-AMT (0 <= SHIFT-AMT < LEN)
over [S, E) inside [FROM, FROM + LEN)."
  (if (zerop shift-amt)
      (%query p s e ctx emit)
      (let ((split (+ from (- len shift-amt))))
        (if (= s e)
            (if (< s split)
                (with-source-shift p shift-amt s e ctx emit)
                (with-source-shift p (- shift-amt len) s e ctx emit))
            (progn
              (when (< s split)
                (with-source-shift p shift-amt s (min e split) ctx emit))
              (when (< split e)
                (with-source-shift p (- shift-amt len) (max s split) e ctx emit)))))))

(defun zoom-span (p out-from out-to src-from src-to qs qe ctx emit)
  "Query P over the linear mapping of [QS, QE) inside [OUT-FROM, OUT-TO)
onto [SRC-FROM, SRC-TO), and map events back to [OUT-FROM, OUT-TO)."
  (let ((scale (/ (- src-to src-from) (- out-to out-from))))
    (flet ((in (t0) (+ src-from (* (- t0 out-from) scale)))
           (out (t0) (+ out-from (/ (- t0 src-from) scale))))
      (declare (inline in out))
      (%query p (in qs) (in qe) ctx
              (lambda (ws we ps pe v)
                (funcall emit
                         (and ws (out ws)) (and we (out we))
                         (out ps) (out pe) v))))))

(defun beat->cycle-coord (ctx beat)
  "Convert exact rational BEAT to its continuous cycle coordinate c + f in CTX,
where c = (cycle-of ctx beat) and f in [0, 1) is the fraction within cycle c."
  (let* ((c (cycle-of ctx beat))
         (cs (cycle-start ctx c))
         (clen (cycle-length-of ctx c)))
    (+ c (/ (- beat cs) clen))))

(defun cycle-coord->beat (ctx u)
  "Convert continuous cycle coordinate U to exact rational beats in CTX:
the exact inverse of BEAT->CYCLE-COORD."
  (multiple-value-bind (c f) (floor u)
    (+ (cycle-start ctx c) (* f (cycle-length-of ctx c)))))

(defun uniform-cycle-length-p (ctx)
  "True when every cycle in CTX has the same beat length (fixed cycle or a
timeline with no meter changes)."
  (or (not (eq (context-cycle ctx) :bar))
      (null (rest (timeline-snapshot-meter-segments (context-timeline ctx))))))

(defun rotate-cycle-span (p ctx c amount s e emit)
  "Query cycle C of P shifted by AMOUNT cycles in cycle coordinates over [S, E):
fraction f in cycle C reads source at cycle coordinate C + f + AMOUNT, with each
cycle at its own length. Every point (whole and part) is mapped through the
same cycle-coordinate bijection so cross-bar source events agree on their whole
and only the first piece is an onset."
  (if (uniform-cycle-length-p ctx)
      (with-source-shift p (* amount (cycle-length-of ctx c)) s e ctx emit)
      (let* ((u-s (+ (beat->cycle-coord ctx s) amount))
             (u-e (+ (beat->cycle-coord ctx e) amount))
             (src-s (cycle-coord->beat ctx u-s))
             (src-e (cycle-coord->beat ctx u-e)))
        (flet ((out (t-src)
                 (cycle-coord->beat ctx (- (beat->cycle-coord ctx t-src) amount))))
          (%query p src-s src-e ctx
                  (lambda (ws we ps pe v)
                    (funcall emit
                             (and ws (out ws)) (and we (out we))
                             (out ps) (out pe) v)))))))

(defun rotate (amount p &key over)
  "Return P with every cycle shifted by AMOUNT of a cycle in the same direction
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
(mapcar #'event-value (query (rotate 1/4 (seq 1 2 3 4)) 0 8))
=> (2 3 4 1 2 3 4 1)
(mapcar #'event-value (query (rotate -1/4 (seq 1 2 3 4)) 0 4))
=> (4 1 2 3)
(mapcar #'event-value (query (rotate (cat 1/4 -1/4) (seq 1 2 3 4)) 0 8))
=> (2 3 4 1 4 1 2 3)
(let ((p (rotate 1/4 (phrase (seq 1 2 3 4) 4))))
  (list (phrase-length p) (mapcar #'event-value (query p 0 4))))
=> (4 (2 3 4 1))"
  (let* ((p (to-pattern p))
         (length (pattern-length p)))
    (when over (check-over over length "rotate"))
    (when (pattern-p amount)
      (return-from rotate
        (pflatmap-inner (to-pattern amount) (lambda (a) (rotate a p :over over))
                        (pattern-has-land-on-sam p))))
    (check-time amount)
    (cond
      ((and length over)
       (let ((shift-amt (mod (* amount over) over)))
         (%make-pattern
          (lambda (start end ctx emit)
            (let ((qs (max start 0))
                  (qe (min end length)))
              (when (or (< qs qe) (and (= start end) (<= 0 start) (< start length)))
                (each-over-piece
                 (lambda (j from to s e)
                   (declare (ignore j to))
                   (wrap-rotate-span p from over shift-amt s e ctx emit))
                 over qs qe))))
          (length-meta length) nil (pattern-has-land-on-sam p) (pattern-may-contain-swing p))))
      (length
       (let ((shift-amt (mod (* amount length) length)))
         (%make-pattern
          (lambda (start end ctx emit)
            (let ((qs (max start 0))
                  (qe (min end length)))
              (when (or (< qs qe) (and (= start end) (<= 0 start) (< start length)))
                (wrap-rotate-span p 0 length shift-amt qs qe ctx emit))))
          (length-meta length) nil (pattern-has-land-on-sam p) (pattern-may-contain-swing p))))
      (over
       (let ((shift-amt (* amount over)))
         (%make-pattern
          (lambda (start end ctx emit)
            (each-over-piece
             (lambda (j from to s e)
               (declare (ignore j from to))
               (with-source-shift p shift-amt s e ctx emit))
             over start end))
          nil (pattern-ordered p) (pattern-has-land-on-sam p) (pattern-may-contain-swing p))))
      (t
       (%make-pattern
        (lambda (start end ctx emit)
          (each-cycle-piece
           (lambda (c s e)
             (rotate-cycle-span p ctx c amount s e emit))
           ctx start end))
        nil (pattern-ordered p) (pattern-has-land-on-sam p) (pattern-may-contain-swing p))))))

(defun rotate-each-by (n p direction what over)
  (check-count n what)
  (let* ((p (to-pattern p))
         (length (pattern-length p)))
    (when over (check-over over length what))
    (cond
      ((and length over)
       (%make-pattern
        (lambda (start end ctx emit)
          (let ((qs (max start 0))
                (qe (min end length)))
            (when (or (< qs qe) (and (= start end) (<= 0 start) (< start length)))
              (each-over-piece
               (lambda (j from to s e)
                 (declare (ignore to))
                 (let ((shift-amt (mod (* direction over (/ (mod j n) n)) over)))
                   (wrap-rotate-span p from over shift-amt s e ctx emit)))
               over qs qe))))
        (length-meta length) nil (pattern-has-land-on-sam p) (pattern-may-contain-swing p)))
      (length
       (let ((total (* n length)))
         (%make-pattern
          (lambda (start end ctx emit)
            (let ((qs (max start 0))
                  (qe (min end total)))
              (when (or (< qs qe) (and (= start end) (<= 0 start) (< start total)))
                (each-over-piece
                 (lambda (k from to s e)
                   (declare (ignore to))
                   (let* ((shift-amt (mod (* direction length (/ k n)) length))
                          (split (+ from (- length shift-amt)))
                          (base-shift (- from)))
                     (if (zerop shift-amt)
                         (with-source-shift p base-shift s e ctx emit)
                         (if (= s e)
                             (if (< s split)
                                 (with-source-shift p (+ base-shift shift-amt) s e ctx emit)
                                 (with-source-shift p (+ base-shift (- shift-amt length)) s e ctx emit))
                             (progn
                               (when (< s split)
                                 (with-source-shift p (+ base-shift shift-amt) s (min e split) ctx emit))
                               (when (< split e)
                                 (with-source-shift p (+ base-shift (- shift-amt length)) (max s split) e ctx emit)))))))
                 length qs qe))))
          (length-meta total) nil (pattern-has-land-on-sam p) (pattern-may-contain-swing p))))
      (over
       (%make-pattern
        (lambda (start end ctx emit)
          (each-over-piece
           (lambda (j from to s e)
             (declare (ignore from to))
             (with-source-shift p (* direction over (/ (mod j n) n)) s e ctx emit))
           over start end))
        nil (pattern-ordered p) (pattern-has-land-on-sam p) (pattern-may-contain-swing p)))
      (t
       (%make-pattern
        (lambda (start end ctx emit)
          (each-cycle-piece
           (lambda (c s e)
             (rotate-cycle-span p ctx c (* direction (/ (mod c n) n)) s e emit))
           ctx start end))
        nil (pattern-ordered p) (pattern-has-land-on-sam p) (pattern-may-contain-swing p))))))

(defun rotate-each (n p &key over)
  "Return P with cycle c (numbered from 0) starting (mod c |N|)/|N| of a cycle
later in the pattern (earlier when N is negative). N is a nonzero integer or a
pattern of them, applied with an inner PFLATMAP; 0 or any non-integer signals
PATTERN-ERROR. With OVER, a positive rational number of beats, each OVER-beat
span j from 0 beats shifts by (mod j |N|)/|N| of OVER instead. On a phrase of
length L without OVER, the phrase plays once per step with wrapping rotation,
yielding a phrase of length |N| * L; with OVER (a divisor of L), it splits the
phrase in place and keeps length L. When N is a pattern, the result is endless.

Examples:
(mapcar #'event-value (query (rotate-each 4 (seq 1 2 3 4)) 0 16))
=> (1 2 3 4 2 3 4 1 3 4 1 2 4 1 2 3)
(mapcar #'event-value (query (rotate-each -4 (seq 1 2 3 4)) 0 16))
=> (1 2 3 4 4 1 2 3 3 4 1 2 2 3 4 1)
(mapcar #'event-value (query (rotate-each (cat 4 -4) (seq 1 2 3 4)) 0 8))
=> (1 2 3 4 4 1 2 3)"
  (let ((p (to-pattern p)))
    (when over (check-over over (pattern-length p) "rotate-each"))
    (if (pattern-p n)
        (pflatmap-inner (to-pattern n) (lambda (k) (rotate-each k p :over over))
                        (pattern-has-land-on-sam p))
        (progn
          (unless (and (integerp n) (not (zerop n)))
            (error 'pattern-error :value n
                                  :detail (format nil "rotate-each needs a nonzero integer, got ~S" n)))
          (rotate-each-by (abs n) p (if (minusp n) -1 1) "rotate-each" over)))))

;;; Conditions on the cycle

(defun every-n (n fn p &key (offset 0))
  "Return P with FN applied to it in the cycles c (numbered from 0) where
(mod (- c OFFSET) N) is 0. FN is called once, with P (a phrase without its
length, so FN works cycle by cycle), and its result is made a pattern by
TO-PATTERN; a phrase keeps its length. N must be a positive integer and OFFSET
an integer, else PATTERN-ERROR is signalled.

Examples:
(mapcar #'event-value (query (every-n 2 #'rev (seq 1 2)) 0 12))
=> (2 1 1 2 2 1)
(mapcar #'event-value (query (every-n 2 #'rev (seq 1 2) :offset 1) 0 12))
=> (1 2 2 1 1 2)"
  (check-count n "every-n")
  (check-integer offset "every-n offset")
  (let ((p (to-pattern p)))
    (choose-per-cycle p (to-pattern (funcall fn (drop-length p)))
                      (lambda (c) (zerop (mod (- c offset) n))))))

(defun when-cycle (pred fn p)
  "Return P with FN applied to it in the cycles c (numbered from 0) where
(PRED c) is true. PRED takes the cycle number, an integer. FN is called once,
with P (a phrase without its length, so FN works cycle by cycle), and its
result is made a pattern by TO-PATTERN; a phrase keeps its length.

Examples:
(mapcar #'event-value (query (when-cycle #'oddp #'rev (seq 1 2)) 0 12))
=> (1 2 2 1 1 2)"
  (let ((p (to-pattern p)))
    (choose-per-cycle p (to-pattern (funcall fn (drop-length p))) pred)))

(defun whenmod (a b fn p)
  "Return P with FN applied to it in the cycles c (numbered from 0) where
(mod c A) >= B. A must be a positive integer and B an integer, else
PATTERN-ERROR is signalled. FN is called once, with P (a phrase without its
length, so FN works cycle by cycle), and its result is made a pattern by
TO-PATTERN; a phrase keeps its length.

Examples:
(mapcar #'event-value (query (whenmod 4 2 #'rev (seq 1 2)) 0 16))
=> (1 2 1 2 2 1 2 1)"
  (check-count a "whenmod")
  (check-integer b "whenmod")
  (let ((p (to-pattern p)))
    (choose-per-cycle p (to-pattern (funcall fn (drop-length p)))
                      (lambda (c) (>= (mod c a) b)))))

(defun palindrome (p &key over)
  "Return the phrase P followed by (rev P), the whole phrase backwards, as a
phrase of twice the length; with OVER (a divisor of the phrase's length), even
OVER-beat spans play P and odd ones reverse in place, keeping the phrase's
length. An endless P plays P in even cycles (numbered from 0) and (rev P) in
odd ones, or alternates per OVER-beat span from 0 beats when OVER is given.
Cycle c plays source cycle c, so a pattern that varies by cycle plays its own
cycles in order.

Examples:
(mapcar #'event-value (query (palindrome (seq 1 2 3)) 0 12))
=> (1 2 3 3 2 1 1 2 3)
(let ((p (palindrome (phrase (seq 1 2 3 4) 4))))
  (list (phrase-length p) (mapcar #'event-value (query p 0 8))))
=> (8 (1 2 3 4 4 3 2 1))"
  (let* ((p (to-pattern p))
         (length (pattern-length p)))
    (when over (check-over over length "palindrome"))
    (cond
      ((and length over)
       (%make-pattern
        (lambda (start end ctx emit)
          (let ((qs (max start 0))
                (qe (min end length)))
            (when (or (< qs qe) (and (= start end) (<= 0 start) (< start length)))
              (each-over-piece
               (lambda (j from to s e)
                 (if (oddp j)
                     (mirrored p (+ from to) s e ctx emit)
                     (%query p s e ctx emit)))
               over qs qe))))
        (length-meta length) nil (pattern-has-land-on-sam p) (pattern-may-contain-swing p)))
      (length
       (then p (rev p)))
      (over
       (%make-pattern
        (lambda (start end ctx emit)
          (each-over-piece
           (lambda (j from to s e)
             (if (oddp j)
                 (mirrored p (+ from to) s e ctx emit)
                 (%query p s e ctx emit)))
           over start end))
        nil nil (pattern-has-land-on-sam p) (pattern-may-contain-swing p)))
      (t
       (choose-per-cycle p (rev p) #'oddp)))))

;;; Layering

(defun superimpose (fn p)
  "Return P stacked with (FN P). FN is called once, with P, and its result
is made a pattern by TO-PATTERN.

Examples:
(mapcar #'event-value
        (query (superimpose (lambda (p) (!+! p 10)) (seq 1 2)) 0 4))
=> (1 11 2 12)"
  (let ((p (to-pattern p)))
    (keep-length (stack p (to-pattern (funcall fn p))) p)))

(defun off (amount fn p)
  "Return P stacked with (FN (shift AMOUNT P)): the copy moved later by
AMOUNT beats, a rational or a pattern of them, before FN is applied. FN is
called once, with the shifted pattern. Events of the shifted copy that began
before the query span show with their parts clipped to it. A phrase P keeps
its length, the copy cut at its end, unless AMOUNT is a pattern: then the
result is endless.

Examples:
(query (off 1/2 #'identity (per-cycle :a)) 0 4)
=> (#<EVENT :A whole [-7/2, 1/2) part [0, 1/2)> #<EVENT :A whole [0, 4) part [0, 4)> #<EVENT :A whole [1/2, 9/2) part [1/2, 4)>)
(mapcar #'event-value
        (query (off 1 (lambda (p) (!+! p 10)) (seq 1 2)) 0 4))
=> (1 12 11 2 12)"
  (let ((result (superimpose (lambda (q) (funcall fn (shift amount q))) p)))
    (if (pattern-p amount) (drop-length result) result)))

;;; Subdividing

(defun ratchet (n p)
  "Return P with each event repeated N times within its whole, as N equal
events. N is a positive integer or a pattern of them, applied with an inner
PFLATMAP; any other N signals PATTERN-ERROR. A continuous event is left as it
is. P is made a pattern by TO-PATTERN. A phrase keeps its length, unless N is
a pattern: then the result is endless.

Examples:
(query (ratchet 2 (seq 1 2)) 0 4)
=> (#<EVENT 1 whole [0, 1) part [0, 1)> #<EVENT 1 whole [1, 2) part [1, 2)> #<EVENT 2 whole [2, 3) part [2, 3)> #<EVENT 2 whole [3, 4) part [3, 4)>)
(mapcar #'event-value (query (ratchet (seq 1 2) (seq :a :b)) 0 4))
=> (:A :B :B)
(query (ratchet 2 saw) 0 4)
=> (#<EVENT 0.5d0 continuous part [0, 4)>)"
  (if (pattern-p n)
      (let ((p (to-pattern p)))
        (pflatmap-inner (to-pattern n) (lambda (k) (ratchet k p))
                        (pattern-has-land-on-sam p)))
      (ratchet-by n p)))

(defun ratchet-by (n p)
  (check-count n "ratchet")
  (let ((p (to-pattern p)))
    (if (= n 1)
        p
        (%make-pattern
         (lambda (start end ctx emit)
           (%query p start end ctx
                   (lambda (ws we ps pe v)
                     (if (null ws)
                         (funcall emit ws we ps pe v)
                         (let ((d (/ (- we ws) n)))
                           (dotimes (i n)
                             (let* ((sub-start (+ ws (* i d)))
                                    (sub-end (+ sub-start d))
                                    (lo (max ps sub-start))
                                    (hi (min pe sub-end)))
                               (when (or (< lo hi)
                                         (and (= ps pe) (<= sub-start ps)
                                              (< ps sub-end)))
                                 (funcall emit sub-start sub-end lo hi v)))))))))
         (preserve-meta p) nil (pattern-has-land-on-sam p) (pattern-may-contain-swing p)))))

(defun query-wrapped-phrase (p length start end ctx emit)
  "Query phrase P of length LENGTH repeated every LENGTH beats over [START, END)."
  (each-over-piece
   (lambda (k from to s e)
     (declare (ignore k to))
     (with-source-shift p (- from) s e ctx emit))
   length start end))

(defun with-wrapped-source-shift (p length amount start end ctx emit)
  "Query wrapped phrase P (period LENGTH) over [START + AMOUNT, END + AMOUNT)
and emit its events moved by -AMOUNT."
  (query-wrapped-phrase p length (+ start amount) (+ end amount) ctx
                        (lambda (ws we ps pe v)
                          (funcall emit
                                   (and ws (- ws amount)) (and we (- we amount))
                                   (- ps amount) (- pe amount) v))))

(defun linger-region (p cs from len s e ctx emit)
  "Repeat P's [FROM, FROM + LEN) starting at CS, querying over [S, E)."
  (if (= s e)
      (let* ((k (floor (- s cs) len))
             (rep-start (+ cs (* k len))))
        (with-source-shift p (- from rep-start) s e ctx emit))
      (loop for k = (floor (- s cs) len) then (1+ k)
            for rep-start = (+ cs (* k len))
            for rep-end = (+ rep-start len)
            do (with-source-shift p (- from rep-start)
                 (max s rep-start) (min e rep-end) ctx emit)
            while (< rep-end e))))

(defun linger-wrapped-region (p length cs from len s e ctx emit)
  "Repeat wrapped phrase P's [FROM, FROM + LEN) starting at CS, querying over [S, E)."
  (if (= s e)
      (let* ((k (floor (- s cs) len))
             (rep-start (+ cs (* k len))))
        (with-wrapped-source-shift p length (- from rep-start) s e ctx emit))
      (loop for k = (floor (- s cs) len) then (1+ k)
            for rep-start = (+ cs (* k len))
            for rep-end = (+ rep-start len)
            do (with-wrapped-source-shift p length (- from rep-start)
                 (max s rep-start) (min e rep-end) ctx emit)
            while (< rep-end e))))

(defun linger-span (p fraction cs ce s e ctx emit)
  "Repeat the first (or last, when FRACTION < 0) |FRACTION| of [CS, CE) to
fill [CS, CE), querying over [S, E)."
  (let* ((len (* (abs fraction) (- ce cs)))
         (from (if (minusp fraction) (- ce len) cs)))
    (linger-region p cs from len s e ctx emit)))

(defun each-cycle-group-piece (fn m ctx start end)
  "Call (FN c0 c1 cs ce s e) for each M-cycle group [g*M, (g+1)*M) intersecting
[START, END), where CS = (cycle-start ctx c0) and CE = (cycle-start ctx c1).
A zero-width query calls FN once for the group containing START."
  (if (= start end)
      (let* ((g (floor (cycle-of ctx start) m))
             (c0 (* g m))
             (c1 (+ c0 m)))
        (funcall fn c0 c1 (cycle-start ctx c0) (cycle-start ctx c1) start end))
      (loop for g = (floor (cycle-of ctx start) m) then (1+ g)
            for c0 = (* g m)
            for c1 = (+ c0 m)
            for cs = (cycle-start ctx c0)
            for ce = (cycle-start ctx c1)
            do (funcall fn c0 c1 cs ce (max start cs) (min end ce))
            while (< ce end))))

(defun linger (fraction p &key over)
  "Return P with the first FRACTION of each cycle repeated to fill it; a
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
(mapcar #'event-value (query (linger 1/4 (seq 1 2 3 4 5 6 7 8)) 0 4))
=> (1 2 1 2 1 2 1 2)
(mapcar #'event-value (query (linger -1/2 (seq 1 2 3 4)) 0 4))
=> (3 4 3 4)
(mapcar #'event-value (query (linger 3/2 (cat (seq 1 2) (seq 3 4))) 0 8))
=> (1 2 3 1)
(mapcar #'event-value (query (linger (cat 1/2 -1/2) (seq 1 2 3 4)) 0 8))
=> (1 2 1 2 3 4 3 4)
(handler-case (linger 0 (seq 1)) (bad-span () :signalled))
=> :SIGNALLED"
  (let ((p (to-pattern p)))
    (when (pattern-p fraction)
      (when over (check-over over (pattern-length p) "linger"))
      (return-from linger
        (pflatmap-inner (to-pattern fraction) (lambda (f) (linger f p :over over))
                        (pattern-has-land-on-sam p))))
    (check-time fraction)
    (when (zerop fraction)
      (error 'bad-span :value fraction
                       :detail "linger needs a nonzero rational"))
    (let* ((an (abs fraction))
           (m (ceiling an))
           (length (pattern-length p)))
      (when over
        (check-over over (if (<= an 1) length nil) "linger"))
      (cond
        ((and length over (<= an 1))
         (%make-pattern
          (lambda (start end ctx emit)
            (let ((qs (max start 0))
                  (qe (min end length)))
              (when (or (< qs qe) (and (= start end) (<= 0 start) (< start length)))
                (each-over-piece
                 (lambda (j from to s e)
                   (declare (ignore j))
                   (linger-span p fraction from to s e ctx emit))
                 over qs qe))))
          (length-meta length) nil (pattern-has-land-on-sam p) (pattern-may-contain-swing p)))
        ((and length over)
         (let ((group-len (* m over))
               (rep-len (* an over)))
           (%make-pattern
            (lambda (start end ctx emit)
              (let ((qs (max start 0))
                    (qe (min end length)))
                (when (or (< qs qe) (and (= start end) (<= 0 start) (< start length)))
                  (each-over-piece
                   (lambda (j gfrom gto s e)
                     (declare (ignore j))
                     (let* ((gto-eff (min gto length))
                            (eff-rep (min rep-len (- gto-eff gfrom)))
                            (src-from (if (minusp fraction) (- gto-eff eff-rep) gfrom)))
                       (linger-region p gfrom src-from eff-rep s e ctx emit)))
                   group-len qs qe))))
            (length-meta length) nil (pattern-has-land-on-sam p) (pattern-may-contain-swing p))))
        ((and length (<= an 1))
         (%make-pattern
          (lambda (start end ctx emit)
            (let ((qs (max start 0))
                  (qe (min end length)))
              (when (or (< qs qe) (and (= start end) (<= 0 start) (< start length)))
                (linger-span p fraction 0 length qs qe ctx emit))))
          (length-meta length) nil (pattern-has-land-on-sam p) (pattern-may-contain-swing p)))
        (length
         (let* ((total (* m length))
                (rep-len (* an length))
                (src-from (if (minusp fraction) (- total rep-len) 0)))
           (%make-pattern
            (lambda (start end ctx emit)
              (let ((qs (max start 0))
                    (qe (min end total)))
                (when (or (< qs qe) (and (= start end) (<= 0 start) (< start total)))
                  (linger-wrapped-region p length 0 src-from rep-len qs qe ctx emit))))
            (length-meta total) nil (pattern-has-land-on-sam p) (pattern-may-contain-swing p))))
        (over
         (let ((group-len (* m over))
               (rep-len (* an over)))
           (%make-pattern
            (lambda (start end ctx emit)
              (each-over-piece
               (lambda (j gfrom gto s e)
                 (declare (ignore j))
                 (let ((src-from (if (minusp fraction) (- gto rep-len) gfrom)))
                   (linger-region p gfrom src-from rep-len s e ctx emit)))
               group-len start end))
            nil nil (pattern-has-land-on-sam p) (pattern-may-contain-swing p))))
        ((<= an 1)
         (%make-pattern
          (lambda (start end ctx emit)
            (each-cycle-piece
             (lambda (n s e)
               (linger-span p fraction (cycle-start ctx n) (cycle-end ctx n) s e ctx emit))
             ctx start end))
          nil nil (pattern-has-land-on-sam p) (pattern-may-contain-swing p)))
        (t
         (multiple-value-bind (k frac) (floor an)
           (%make-pattern
            (lambda (start end ctx emit)
              (each-cycle-group-piece
               (lambda (c0 c1 cs ce s e)
                 (multiple-value-bind (from len)
                     (if (plusp fraction)
                         (let ((prefix-end
                                 (if (zerop frac)
                                     (cycle-start ctx (+ c0 k))
                                     (+ (cycle-start ctx (+ c0 k))
                                        (* frac (cycle-length-of ctx (+ c0 k)))))))
                           (values cs (- prefix-end cs)))
                         (let ((src-from
                                 (if (zerop frac)
                                     (cycle-start ctx (- c1 k))
                                     (- (cycle-end ctx (- c1 k 1))
                                        (* frac (cycle-length-of ctx (- c1 k 1)))))))
                           (values src-from (- ce src-from))))
                   (linger-region p cs from len s e ctx emit)))
               m ctx start end))
            nil nil (pattern-has-land-on-sam p) (pattern-may-contain-swing p))))))))

(defun zoom-cycle-point (ctx c frac)
  "Beat position of cycle fraction FRAC relative to cycle C, measured
cycle-aware across neighbouring cycles at their own lengths."
  (multiple-value-bind (k rem) (floor frac)
    (let ((tc (+ c k)))
      (+ (cycle-start ctx tc) (* rem (cycle-length-of ctx tc))))))

(defun query-wrapped-span (p span-from span-len start end ctx emit)
  "Query P's [SPAN-FROM, SPAN-FROM + SPAN-LEN) repeated every SPAN-LEN beats
over [START, END)."
  (let ((rel-start (- start span-from))
        (rel-end (- end span-from)))
    (each-over-piece
     (lambda (k from to r-s r-e)
       (declare (ignore k to))
       (with-source-shift p (- from) (+ r-s span-from) (+ r-e span-from) ctx emit))
     span-len rel-start rel-end)))

(defun zoom-wrapped-span (p span-from span-len s e qs qe ctx emit)
  "Query P's [SPAN-FROM, SPAN-FROM + SPAN-LEN) zoomed to [S, E) of that span
with read positions wrapping within [SPAN-FROM, SPAN-FROM + SPAN-LEN)."
  (let ((src-from (+ span-from (* s span-len)))
        (scale (- e s)))
    (flet ((in (t0) (+ src-from (* (- t0 span-from) scale)))
           (out (t0) (+ span-from (/ (- t0 src-from) scale))))
      (declare (inline in out))
      (query-wrapped-span p span-from span-len (in qs) (in qe) ctx
                          (lambda (ws we ps pe v)
                            (funcall emit
                                     (and ws (out ws)) (and we (out we))
                                     (out ps) (out pe) v))))))

(defun zoom (s e p &key over)
  "Return P with the window [S, E) of each cycle stretched to fill the cycle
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
(mapcar #'event-value (query (zoom 1/4 3/4 (seq 1 2 3 4)) 0 4))
=> (2 3)
(mapcar #'event-value (query (zoom (cat 0 1/2) (cat 1/2 1) (seq 1 2 3 4)) 0 8))
=> (1 2 3 4)
(let ((p (zoom 0 2 (phrase (seq 1 2) 4))))
  (list (phrase-length p) (mapcar #'event-value (query p 0 4))))
=> (4 (1 2 1 2))
(handler-case (zoom 1/2 1/2 (seq 1 2)) (bad-span () :signalled))
=> :SIGNALLED"
  (let* ((p (to-pattern p))
         (length (pattern-length p))
         (s-pat (pattern-p s))
         (e-pat (pattern-p e)))
    (when over (check-over over length "zoom"))
    (when (or s-pat e-pat)
      (unless s-pat (check-time s))
      (unless e-pat (check-time e))
      (return-from zoom
        (cond
          ((and s-pat e-pat)
           (pflatmap-inner (to-pattern s)
                           (lambda (sv)
                             (pflatmap-inner (to-pattern e)
                                             (lambda (ev) (zoom sv ev p :over over))
                                             (pattern-has-land-on-sam p)))
                           (or (pattern-has-land-on-sam e) (pattern-has-land-on-sam p))))
          (s-pat
           (pflatmap-inner (to-pattern s) (lambda (sv) (zoom sv e p :over over))
                           (pattern-has-land-on-sam p)))
          (t
           (pflatmap-inner (to-pattern e) (lambda (ev) (zoom s ev p :over over))
                           (pattern-has-land-on-sam p))))))
    (check-time s)
    (check-time e)
    (unless (< s e)
      (error 'bad-span :value (list s e)
                       :detail (format nil "zoom needs start < end, got ~S and ~S" s e)))
    (cond
      ((and length over)
       (%make-pattern
        (lambda (start end ctx emit)
          (let ((qs (max start 0))
                (qe (min end length)))
            (when (or (< qs qe) (and (= start end) (<= 0 start) (< start length)))
              (each-over-piece
               (lambda (j from to ps pe)
                 (declare (ignore j to))
                 (zoom-wrapped-span p from over s e ps pe ctx emit))
               over qs qe))))
        (length-meta length) nil (pattern-has-land-on-sam p) (pattern-may-contain-swing p)))
      (length
       (%make-pattern
        (lambda (start end ctx emit)
          (let ((qs (max start 0))
                (qe (min end length)))
            (when (or (< qs qe) (and (= start end) (<= 0 start) (< start length)))
              (zoom-wrapped-span p 0 length s e qs qe ctx emit))))
        (length-meta length) nil (pattern-has-land-on-sam p) (pattern-may-contain-swing p)))
      (over
       (%make-pattern
        (lambda (start end ctx emit)
          (each-over-piece
           (lambda (j from to ps pe)
             (declare (ignore j))
             (zoom-span p from to (+ from (* s over)) (+ from (* e over))
                        ps pe ctx emit))
           over start end))
        nil nil (pattern-has-land-on-sam p) (pattern-may-contain-swing p)))
      (t
       (%make-pattern
        (lambda (start end ctx emit)
          (each-cycle-piece
           (lambda (c ps pe)
             (if (= (- e s) 1)
                 (rotate-cycle-span p ctx c s ps pe emit)
                 (zoom-span p (cycle-start ctx c) (cycle-end ctx c)
                            (zoom-cycle-point ctx c s) (zoom-cycle-point ctx c e)
                            ps pe ctx emit)))
           ctx start end))
        nil nil (pattern-has-land-on-sam p) (pattern-may-contain-swing p))))))

;;; Applying a function to part of a cycle

(defun within (start end fn p)
  "Return P with FN applied to the events whose whole starts at a position
in the cycle within [START, END), given as fractions of a cycle (rationals);
the other events are unchanged. For a continuous event the part start counts.
FN is called once, with P (a phrase without its length, so FN works cycle by
cycle), and its result is made a pattern by TO-PATTERN; a phrase keeps its
length.

Examples:
(mapcar #'event-value
        (query (within 1/2 1 (lambda (p) (!+! p 10)) (seq 1 2 3 4)) 0 4))
=> (1 2 13 14)"
  (check-time start)
  (check-time end)
  (let ((p (to-pattern p)))
    (select-by-position p (to-pattern (funcall fn (drop-length p)))
                        (lambda (n pos)
                          (declare (ignore n))
                          (and (<= start pos) (< pos end))))))

(defun chunk (n fn p &key over)
  "Return P with FN applied, in cycle c (numbered from 0), to the (mod c N)-th
of N equal parts of the cycle, chosen by whole start. N must be a positive
integer, else PATTERN-ERROR is signalled. FN is called once, with P (a phrase
without its length, so FN works cycle by cycle), and its result is made a
pattern by TO-PATTERN. With OVER, a positive rational number of beats, each
OVER-beat span j from 0 beats applies FN to its (mod j N)-th part instead. On a
phrase of length L without OVER, the phrase plays once per step, yielding a
phrase of length N * L; with OVER (a divisor of L), it splits the phrase in
place and keeps length L.

Examples:
(mapcar #'event-value
        (query (chunk 4 (lambda (p) (!+! p 10)) (seq 1 2 3 4)) 0 16))
=> (11 2 3 4 1 12 3 4 1 2 13 4 1 2 3 14)"
  (check-count n "chunk")
  (let* ((p (to-pattern p))
         (length (pattern-length p))
         (q (to-pattern (funcall fn (drop-length p)))))
    (when over (check-over over length "chunk"))
    (cond
      ((and length over)
       (%make-pattern
        (lambda (start end ctx emit)
          (let ((qs (max start 0))
                (qe (min end length)))
            (when (or (< qs qe) (and (= start end) (<= 0 start) (< start length)))
              (flet ((chunk-idx (ws ps)
                       (let* ((time (or ws ps))
                              (j (floor time over))
                              (pos (/ (- time (* j over)) over)))
                         (values j (= (floor (* pos n)) (mod j n))))))
                (%query q qs qe ctx
                        (lambda (ws we ps pe v)
                          (when (nth-value 1 (chunk-idx ws ps))
                            (funcall emit ws we ps pe v))))
                (%query p qs qe ctx
                        (lambda (ws we ps pe v)
                          (unless (nth-value 1 (chunk-idx ws ps))
                            (funcall emit ws we ps pe v))))))))
        (length-meta length) nil
        (or (pattern-has-land-on-sam p) (pattern-has-land-on-sam q))
        (or (pattern-may-contain-swing p) (pattern-may-contain-swing q))))
      (length
       (let ((total (* n length)))
         (%make-pattern
          (lambda (start end ctx emit)
            (let ((qs (max start 0))
                  (qe (min end total)))
              (when (or (< qs qe) (and (= start end) (<= 0 start) (< start total)))
                (each-over-piece
                 (lambda (k from to s e)
                   (declare (ignore to))
                   (flet ((in-chunk-p (ws ps)
                            (let ((pos (/ (- (or ws ps) from) length)))
                              (= (floor (* pos n)) k))))
                     (with-source-shift q (- from) s e ctx
                                        (lambda (ws we ps pe v)
                                          (when (in-chunk-p ws ps)
                                            (funcall emit ws we ps pe v))))
                     (with-source-shift p (- from) s e ctx
                                        (lambda (ws we ps pe v)
                                          (unless (in-chunk-p ws ps)
                                            (funcall emit ws we ps pe v))))))
                 length qs qe))))
          (length-meta total) nil
          (or (pattern-has-land-on-sam p) (pattern-has-land-on-sam q))
          (or (pattern-may-contain-swing p) (pattern-may-contain-swing q)))))
      (over
       (%make-pattern
        (lambda (start end ctx emit)
          (flet ((in-chunk-p (ws ps)
                   (let* ((time (or ws ps))
                          (j (floor time over))
                          (pos (/ (- time (* j over)) over)))
                     (= (floor (* pos n)) (mod j n)))))
            (%query q start end ctx
                    (lambda (ws we ps pe v)
                      (when (in-chunk-p ws ps)
                        (funcall emit ws we ps pe v))))
            (%query p start end ctx
                    (lambda (ws we ps pe v)
                      (unless (in-chunk-p ws ps)
                        (funcall emit ws we ps pe v))))))
        nil nil
        (or (pattern-has-land-on-sam p) (pattern-has-land-on-sam q))
        (or (pattern-may-contain-swing p) (pattern-may-contain-swing q))))
      (t
       (select-by-position p q
                           (lambda (c pos)
                             (= (floor (* pos n)) (mod c n))))))))

(defun check-swing-amount (s)
  "Check that S is an exact rational in [0, 1)."
  (check-time s)
  (when (or (minusp s) (>= s 1))
    (error 'bad-span :value s
                     :detail (format nil "swing amount must be in [0, 1), got ~S" s)))
  s)

(defun check-swing-subdivision (sub)
  "Check that SUB is a positive exact rational."
  (check-time sub)
  (unless (plusp sub)
    (error 'bad-span :value sub
                     :detail (format nil "swing subdivision must be positive, got ~S" sub)))
  sub)

(defun swing-warp (amount subdivision time)
  "Warp TIME within each SUBDIVISION-beat grid starting at 0 by swing AMOUNT
(an exact rational in [0, 1)). The first half of each subdivision is stretched
and the second half compressed so the midpoint moves to (1 + AMOUNT)/2 of
SUBDIVISION, while subdivision boundaries stay fixed.

Examples:
(swing-warp 1/3 1 1/2)
=> 2/3
(swing-warp 1/2 1 1/2)
=> 3/4"
  (check-swing-amount amount)
  (check-swing-subdivision subdivision)
  (check-time time)
  (if (zerop amount)
      time
      (let* ((rem (mod time subdivision))
             (base (- time rem))
             (half (/ subdivision 2))
             (off (* (/ (+ 1 amount) 2) subdivision)))
        (if (< rem half)
            (+ base (* rem (+ 1 amount)))
            (+ base off (* (- rem half) (- 1 amount)))))))

(defun swing-unwarp (amount subdivision time)
  "Return the unwarped time corresponding to warped TIME under SWING-WARP with
swing AMOUNT (in [0, 1)) and SUBDIVISION.

Examples:
(swing-unwarp 1/3 1 2/3)
=> 1/2
(swing-unwarp 1/2 1 3/4)
=> 1/2"
  (check-swing-amount amount)
  (check-swing-subdivision subdivision)
  (check-time time)
  (if (zerop amount)
      time
      (let* ((rem (mod time subdivision))
             (base (- time rem))
             (half (/ subdivision 2))
             (off (* (/ (+ 1 amount) 2) subdivision)))
        (if (< rem off)
            (+ base (/ rem (+ 1 amount)))
            (+ base half (/ (- rem off) (- 1 amount)))))))

(defun sample-swing-amount-at (amount-pat n sub-start sub-end ctx)
  (declare (ignore n))
  (let ((found nil))
    (%query amount-pat sub-start sub-end ctx
            (lambda (ws we ps pe amt)
              (declare (ignore we))
              (when (and (null found) (or (null ws) (and (<= ps sub-start) (< sub-start pe))))
                (setf found amt))))
    found))

(defun warp-point-with-pattern (amount-pat n pt sub-start amt cs sub ctx)
  (let* ((wc (cycle-of ctx pt))
         (wcs (cycle-start ctx wc))
         (wce (cycle-end ctx wc))
         (wsub (/ (- wce wcs) n))
         (wj (floor (- pt wcs) wsub))
         (wsub-start (+ wcs (* wj wsub)))
         (wsub-end (+ wsub-start wsub))
         (wamt (if (and (eql wcs cs) (eql wsub-start sub-start))
                   amt
                   (let ((found (or (sample-swing-amount-at amount-pat n wsub-start wsub-end ctx) 0)))
                     (check-swing-amount found)
                     found))))
    (+ wcs (swing-warp wamt wsub (- pt wcs)))))

(defun warp-point-constant (amt n pt cs sub ctx)
  (let* ((wc (cycle-of ctx pt))
         (wcs (cycle-start ctx wc))
         (wce (cycle-end ctx wc))
         (wsub (if (eql wcs cs) sub (/ (- wce wcs) n))))
    (+ wcs (swing-warp amt wsub (- pt wcs)))))

(defun swing-subdivision (p amt sub cs s e ctx emit &optional amount-pat n sub-start)
  (check-swing-amount amt)
  (let ((us (+ cs (swing-unwarp amt sub (- s cs))))
        (ue (+ cs (swing-unwarp amt sub (- e cs)))))
    (%query p us ue ctx
            (lambda (ws we ps pe v)
              (funcall emit
                       (and ws (cond
                                 (amount-pat
                                  (warp-point-with-pattern amount-pat n ws sub-start amt cs sub ctx))
                                 (n
                                  (warp-point-constant amt n ws cs sub ctx))
                                 (t (+ cs (swing-warp amt sub (- ws cs))))))
                       (and we (cond
                                 (amount-pat
                                  (warp-point-with-pattern amount-pat n we sub-start amt cs sub ctx))
                                 (n
                                  (warp-point-constant amt n we cs sub ctx))
                                 (t (+ cs (swing-warp amt sub (- we cs))))))
                       (+ cs (swing-warp amt sub (- ps cs)))
                       (+ cs (swing-warp amt sub (- pe cs)))
                       v)))))

(defun swing-by (amount n p)
  "Return P with time warped within each of N equal subdivisions of the cycle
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
(query (swing-by 1/3 4 (fast 2 (seq 60 62 64 67))) 0 2)
=> (#<EVENT 60 whole [0, 2/3) part [0, 2/3)> #<EVENT 62 whole [2/3, 1) part [2/3, 1)> #<EVENT 64 whole [1, 5/3) part [1, 5/3)> #<EVENT 67 whole [5/3, 2) part [5/3, 2)>)"
  (check-count n "swing-by")
  (unless (pattern-p amount)
    (check-swing-amount amount))
  (let* ((p (to-pattern p))
         (result
           (%make-pattern
            (lambda (start end ctx emit)
              (each-cycle-piece
               (lambda (c s e)
                 (let* ((cs (cycle-start ctx c))
                        (ce (cycle-end ctx c))
                        (sub (/ (- ce cs) n)))
                   (if (= s e)
                       (let* ((j (floor (- s cs) sub))
                              (sub-start (+ cs (* j sub)))
                              (sub-end (+ sub-start sub)))
                         (if (pattern-p amount)
                             (let ((hit nil))
                               (%query amount sub-start sub-end ctx
                                       (lambda (ws we ps pe amt)
                                         (declare (ignore we))
                                         (when (and (not hit) (or (null ws) (and (<= ps sub-start) (< sub-start pe))))
                                           (setf hit t)
                                           (let ((*emit-swung* nil))
                                             (swing-subdivision p amt sub cs s e ctx emit amount n sub-start)))))
                               (unless hit
                                 (swing-subdivision p 0 sub cs s e ctx emit amount n sub-start)))
                             (swing-subdivision p amount sub cs s e ctx emit nil n)))
                       (loop for j = (floor (- s cs) sub) then (1+ j)
                             for sub-start = (+ cs (* j sub))
                             for sub-end = (+ sub-start sub)
                             for qs = (max s sub-start)
                             for qe = (min e sub-end)
                             while (< sub-start e)
                             do (if (pattern-p amount)
                                    (let ((hit nil))
                                      (%query amount sub-start sub-end ctx
                                              (lambda (ws we ps pe amt)
                                                (declare (ignore we))
                                                (when (and (not hit) (or (null ws) (and (<= ps sub-start) (< sub-start pe))))
                                                  (setf hit t)
                                                  (let ((*emit-swung* nil))
                                                    (swing-subdivision p amt sub cs qs qe ctx emit amount n sub-start)))))
                                      (unless hit
                                        (swing-subdivision p 0 sub cs qs qe ctx emit amount n sub-start)))
                                    (swing-subdivision p amount sub cs qs qe ctx emit nil n))))))
               ctx start end))
            nil nil
            (or (pattern-has-land-on-sam p) (pattern-has-land-on-sam-p amount))
            (or (pattern-may-contain-swing p) (pattern-may-contain-swing-p amount)))))
    (if (pattern-p amount) result (keep-length result p))))

;;; Fields

(defun nudge (amount p)
  "Return P with the field :nudge set to AMOUNT, a rational number of beats,
in every value. Every value must be a fields map, else FIELDS-ERROR is
signalled when the pattern is queried. A float AMOUNT signals
TIME-NOT-RATIONAL. The events of P do not move; the renderer applies the
nudge. A phrase keeps its length.

Examples:
(query (nudge 1/8 (seq (fields :note 60) (fields :note 62))) 0 4)
=> (#<EVENT #<FIELDS :NOTE 60 :NUDGE 1/8> whole [0, 2) part [0, 2)> #<EVENT #<FIELDS :NOTE 62 :NUDGE 1/8> whole [2, 4) part [2, 4)>)
(handler-case (query (nudge 1/8 (seq 60)) 0 4) (fields-error () :signalled))
=> :SIGNALLED"
  (check-time amount)
  (let ((nudge-fields (fields :nudge amount)))
    (pmap (lambda (v)
            (unless (fields-p v)
              (error 'fields-error :value v
                                   :detail "nudge needs fields values"))
            (merge-fields v nudge-fields))
          p)))
