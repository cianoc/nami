;;;; Tests for src/transform.lisp.

(in-package #:nami-patterns/tests)

(defun tvals (p start end &rest args)
  (mapcar #'fifth (apply #'evs p start end args)))

(defun abcd () (seq :a :b :c :d))

(defun to-z (q) (pmap (constantly :z) q))

(define-test rev
  :parent nami-patterns/tests
  (is equal '((0 1/3 0 1/3 :c) (1/3 2/3 1/3 2/3 :b) (2/3 1 2/3 1 :a))
      (evs (rev (seq :a :b :c)) 0 1)))

(define-test every-n
  :parent nami-patterns/tests
  (let ((p (every-n 3 (lambda (q) (fast 2 q)) (seq :a :b))))
    (is equal '((0 1/4 0 1/4 :a) (1/4 1/2 1/4 1/2 :b) (1/2 3/4 1/2 3/4 :a)
                (3/4 1 3/4 1 :b)
                (1 3/2 1 3/2 :a) (3/2 2 3/2 2 :b)
                (2 5/2 2 5/2 :a) (5/2 3 5/2 3 :b))
        (evs p 0 3)))
  (let ((p (every-n 3 (lambda (q) (fast 2 q)) (seq :a :b) :offset 1)))
    (is equal '((0 1/2 0 1/2 :a) (1/2 1 1/2 1 :b)
                (1 5/4 1 5/4 :a) (5/4 3/2 5/4 3/2 :b) (3/2 7/4 3/2 7/4 :a)
                (7/4 2 7/4 2 :b)
                (2 5/2 2 5/2 :a) (5/2 3 5/2 3 :b))
        (evs p 0 3))))

(define-test when-cycle
  :parent nami-patterns/tests
  (is equal '(:a :b :b :a :a :b)
      (tvals (when-cycle #'oddp #'rev (seq :a :b)) 0 3)))

(define-test whenmod
  :parent nami-patterns/tests
  (is equal '(:a :b :a :b :b :a :b :a)
      (tvals (whenmod 4 2 #'rev (seq :a :b)) 0 4)))

(define-test rotate
  :parent nami-patterns/tests
  (is equal '(:b :c :d :a :b :c :d :a) (tvals (rotate 1/4 (abcd)) 0 2))
  (is equal '(:d :a :b :c :d :a :b :c) (tvals (rotate -1/4 (abcd)) 0 2))
  (is equal '(:a :b :c :d) (tvals (rotate 0 (abcd)) 0 1))
  (fail (rotate 0.25 (abcd)) 'time-not-rational)
  (fail (rotate 1/4 (phrase (seq 1 2) 4) :over 3) 'pattern-error)
  (fail (rotate 1/4 (abcd) :over 0) 'bad-span)
  ;; Phrase without :over wraps within [0, L) keeping length L
  (let ((rp (rotate 1/4 (phrase (seq 1 2 3 4) 4))))
    (is eql 4 (phrase-length rp))
    (is equal '(2 3 4 1) (tvals rp 0 4 :cycle 4))
    (is equal '(2 3 4 1) (tvals rp -4 8 :cycle 4)))
  (let ((rnp (rotate -1/4 (phrase (seq 1 2 3 4) 4))))
    (is eql 4 (phrase-length rnp))
    (is equal '(4 1 2 3) (tvals rnp 0 4 :cycle 4)))
  ;; Phrase with :over wraps each span in place keeping length L
  (let ((rpo (rotate 1/2 (phrase (seq 1 2 3 4) 4) :over 2)))
    (is eql 4 (phrase-length rpo))
    (is equal '(2 1 4 3) (tvals rpo 0 4 :cycle 4)))
  ;; Patterned amount (including negative), drops phrase length
  (is equal '(2 3 4 1 4 1 2 3)
      (tvals (rotate (cat 1/4 -1/4) (seq 1 2 3 4)) 0 8 :cycle 4))
  (is eql nil (getf (pattern-meta (rotate (cat 1/4 -1/4) (phrase (seq 1 2 3 4) 4))) :length))
  (fail (query (rotate (cat 1/4 0.5) (abcd)) 0 8 (make-context :cycle 4)) 'time-not-rational)
  ;; Property checks: endless, phrase, with/without :over, negative, patterned
  (let ((ctx4 (make-context :cycle 4)))
    (check-query-properties :rotate-endless
                            (rotate 1/4 (seq 1 2 3 4)) ctx4 0 8 '(1/2 1 3 4 11/2 7))
    (check-query-properties :rotate-neg
                            (rotate -1/4 (seq 1 2 3 4)) ctx4 0 8 '(1/2 1 3 4 11/2 7))
    (check-query-properties :rotate-pat
                            (rotate (cat 1/4 -1/4) (seq 1 2 3 4)) ctx4 0 8 '(1 3/2 4 6))
    (check-query-properties :rotate-over
                            (rotate 1/2 (seq 1 2 3 4) :over 2) ctx4 0 8 '(1/2 2 5/2 4 6))
    (check-query-properties :rotate-phrase
                            (rotate 1/4 (phrase (seq 1 2 3 4) 4)) ctx4 0 4 '(1/2 1 3/2 3))
    (check-query-properties :rotate-phrase-neg
                            (rotate -1/4 (phrase (seq 1 2 3 4) 4)) ctx4 0 4 '(1/2 1 3/2 3))
    (check-query-properties :rotate-phrase-over
                            (rotate 1/2 (phrase (seq 1 2 3 4) 4) :over 2) ctx4 0 4 '(1/2 1 2 3)))
  ;; Meter changes (4/4 -> 2/4 and 4/4 -> 3/4): cycle-aware in cycle coordinates
  (let ((tl (make-timeline)))
    (timeline-set tl :meter (bar 2) (meter '(2 4)))
    (let ((ctx (make-context :timeline tl)))
      (check-query-properties :rotate-meter-2/4
                              (rotate 1/2 (seq :a :b :c :d)) ctx 0 6 '(1 2 4 9/2 5))
      (check-query-properties :rotate-meter-2/4-neg
                              (rotate -1/2 (seq :a :b :c :d)) ctx 0 6 '(1 2 4 9/2 5))
      (check-query-properties :rotate-meter-2/4-over
                              (rotate 1/2 (seq :a :b :c :d) :over 2) ctx 0 6 '(1 2 4 9/2 5))))
  (let ((tl (make-timeline)))
    (timeline-set tl :meter (bar 2) (meter '(3 4)))
    (let* ((ctx (make-context :timeline tl))
           (r (rotate 1/4 (seq :a :b :c :d)))
           (b1 (query r 0 4 ctx))
           (b2 (query r 4 7 ctx)))
      ;; Bar 1 [0, 4) is :b :c :d :a with every whole inside [0, 4)
      (is equal '(:b :c :d :a) (mapcar #'event-value b1))
      (is equal '((0 1) (1 2) (2 3) (3 4))
          (mapcar (lambda (e) (list (event-whole-start e) (event-whole-end e))) b1))
      ;; Bar 2 [4, 7) is :b :c :d :a with every whole inside [4, 7)
      (is equal '(:b :c :d :a) (mapcar #'event-value b2))
      (is equal '((4 19/4) (19/4 11/2) (11/2 25/4) (25/4 7))
          (mapcar (lambda (e) (list (event-whole-start e) (event-whole-end e))) b2))
      (check-query-properties :rotate-meter-3/4 r ctx 0 7 '(1 2 3 4 5 6))
      (check-query-properties :rotate-meter-3/4-neg
                              (rotate -1/4 (seq :a :b :c :d)) ctx 0 7 '(1 2 3 4 5 6)))))

(define-test rotate-each
  :parent nami-patterns/tests
  (is equal '(:a :b :c :d) (tvals (rotate-each 4 (abcd)) 0 1))
  (is equal '(:b :c :d :a) (tvals (rotate-each 4 (abcd)) 1 2))
  (is equal '(:d :a :b :c) (tvals (rotate-each -4 (abcd)) 1 2))
  ;; Zero and non-integers error
  (fail (rotate-each 0 (abcd)) 'pattern-error)
  (fail (rotate-each 1/2 (abcd)) 'pattern-error)
  ;; Patterned n (including negative), drops phrase length
  (let ((p (rotate-each (cat 4 -4) (seq 1 2 3 4))))
    (is equal '(1 2 3 4 4 1 2 3) (tvals p 0 8 :cycle 4)))
  (is eql nil (getf (pattern-meta (rotate-each (cat 2 -2) (phrase (seq 1 2 3 4) 4))) :length))
  (fail (query (rotate-each (cat 2 0) (abcd)) 0 8 (make-context :cycle 4)) 'pattern-error)
  ;; Property checks: endless, phrase, with/without :over, negative, patterned, meter change
  (let ((ctx4 (make-context :cycle 4)))
    (check-query-properties :rotate-each-endless
                            (rotate-each 4 (seq 1 2 3 4)) ctx4 0 16 '(1 3/2 4 7 11/2 12))
    (check-query-properties :rotate-each-neg
                            (rotate-each -4 (seq 1 2 3 4)) ctx4 0 16 '(1 5/2 4 7 12))
    (check-query-properties :rotate-each-pat
                            (rotate-each (cat 4 -4) (seq 1 2 3 4)) ctx4 0 8 '(1 3/2 4 11/2))
    (check-query-properties :rotate-each-over
                            (rotate-each 2 (seq 1 2 3 4) :over 2) ctx4 0 8 '(1/2 2 5/2 4 6))
    (check-query-properties :rotate-each-phrase
                            (rotate-each -4 (phrase (seq 1 2 3 4) 4)) ctx4 0 16 '(1 3/2 4 9 12))
    (check-query-properties :rotate-each-phrase-over
                            (rotate-each -2 (phrase (seq 1 2 3 4) 4) :over 2) ctx4 0 4 '(1/2 1 2 3)))
  ;; Meter change (4/4 -> 2/4 and 4/4 -> 3/4)
  (let ((tl (make-timeline)))
    (timeline-set tl :meter (bar 2) (meter '(2 4)))
    (let ((ctx (make-context :timeline tl)))
      (check-query-properties :rotate-each-meter
                              (rotate-each 2 (seq :a :b :c :d)) ctx 0 6 '(1 2 4 9/2 5))
      (check-query-properties :rotate-each-meter-neg
                              (rotate-each -2 (seq :a :b :c :d)) ctx 0 6 '(1 2 4 9/2 5))
      (check-query-properties :rotate-each-meter-over
                              (rotate-each 2 (seq :a :b :c :d) :over 2) ctx 0 6 '(1 2 4 9/2 5))))
  (let ((tl (make-timeline)))
    (timeline-set tl :meter (bar 2) (meter '(3 4)))
    (let ((ctx (make-context :timeline tl)))
      (check-query-properties :rotate-each-meter-3/4
                              (rotate-each 4 (seq :a :b :c :d)) ctx 0 7 '(1 2 4 5 6))
      (check-query-properties :rotate-each-meter-3/4-neg
                              (rotate-each -4 (seq :a :b :c :d)) ctx 0 7 '(1 2 4 5 6)))))

(define-test palindrome
  :parent nami-patterns/tests
  (is equal '(:a :b :c :c :b :a) (tvals (palindrome (seq :a :b :c)) 0 2)))

(define-test off
  :parent nami-patterns/tests
  (is equal '((-3/4 1/4 0 1/4 12) (0 1 0 1 0) (1/4 5/4 1/4 1 12))
      (evs (off 1/4 (lambda (q) (!+ q 12)) 0) 0 1)))

(define-test superimpose
  :parent nami-patterns/tests
  (is equal '(:a :z) (tvals (superimpose #'to-z :a) 0 1)))

(define-test ratchet
  :parent nami-patterns/tests
  (is equal '((0 1/4 0 1/4 :a) (1/4 1/2 1/4 1/2 :a)
              (1/2 3/4 1/2 3/4 :b) (3/4 1 3/4 1 :b))
      (evs (ratchet 2 (seq :a :b)) 0 1)))

(define-test linger
  :parent nami-patterns/tests
  ;; |n| <= 1 unchanged
  (is equal '((0 1/4 0 1/4 :a) (1/4 1/2 1/4 1/2 :a)
              (1/2 3/4 1/2 3/4 :a) (3/4 1 3/4 1 :a))
      (evs (linger 1/4 (abcd)) 0 1))
  (is equal '(:d :d :d :d) (tvals (linger -1/4 (abcd)) 0 1))
  (fail (linger 0 (abcd)) 'bad-span)
  (fail (linger 0.5 (abcd)) 'time-not-rational)
  ;; |n| > 1 endless (no :over): 3/2 plays 1.5 cycles then first 0.5 again every 2 cycles
  (let ((p (cat (seq :a :b) (seq :c :d))))
    (is equal '(:a :b :c :a :a :b :c :a)
        (tvals (linger 3/2 p) 0 16 :cycle 4))
    ;; Negative -3/2 takes last 1.5 cycles (:b :c :d) then repeats first 0.5 (:b)
    (is equal '(:b :c :d :b :b :c :d :b)
        (tvals (linger -3/2 p) 0 16 :cycle 4))
    ;; Exact integer 2 and -2 are identity over 2-cycle spans
    (is equal '(:a :b :c :d) (tvals (linger 2 p) 0 8 :cycle 4))
    (is equal '(:a :b :c :d) (tvals (linger -2 p) 0 8 :cycle 4)))
  ;; |n| > 1 endless with :over
  (is equal '(1 2 3 1 5 6 7 5)
      (tvals (linger 3/2 (seq 1 2 3 4 5 6 7 8) :over 1) 0 4 :cycle 4))
  (is equal '(2 3 4 2 6 7 8 6)
      (tvals (linger -3/2 (seq 1 2 3 4 5 6 7 8) :over 1) 0 4 :cycle 4))
  ;; |n| > 1 phrase of length L, no :over -> length ceiling(|n|)*L, wraps within [0, L)
  (let ((lp (linger 3/2 (phrase (seq :a :b :c :d) 4))))
    (is eql 8 (phrase-length lp))
    (is equal '(:a :b :c :d :a :b :a :b) (tvals lp 0 8 :cycle 4))
    (is equal '(:a :b :c :d :a :b :a :b) (tvals lp -4 12 :cycle 4)))
  (let ((lnp (linger -3/2 (phrase (seq :a :b :c :d) 4))))
    (is eql 8 (phrase-length lnp))
    (is equal '(:c :d :a :b :c :d :c :d) (tvals lnp 0 8 :cycle 4)))
  ;; |n| > 1 phrase of length L, with :over -> groups ceiling(|n|) spans in place, keeps length L,
  ;; short final group clipped to L so :over need not divide L
  (let ((lp (linger 3/2 (phrase (seq 1 2 3 4 5) 5) :over 2)))
    (is eql 5 (phrase-length lp))
    ;; Group 0 [0, 4) repeats [0, 3) -> 1 2 3 1; Group 1 [4, 8) clipped to [4, 5) -> 5
    (is equal '(1 2 3 1 5) (tvals lp 0 5 :cycle 5)))
  (let ((lnp (linger -3/2 (phrase (seq 1 2 3 4 5) 5) :over 2)))
    (is eql 5 (phrase-length lnp))
    ;; Group 0 [0, 4) repeats [1, 4) -> 2 3 4 2; Group 1 clipped to [4, 5) -> 5
    (is equal '(2 3 4 2 5) (tvals lnp 0 5 :cycle 5))
    (check-query-properties :linger-phrase-over-neg lnp (make-context :cycle 5) 0 5 '(1 3 4)))
  ;; Negative-time queries for |n| > 1 endless and :over
  (let ((p (cat (seq :a :b) (seq :c :d))))
    (is equal '(:a :b :c :a) (tvals (linger 3/2 p) -8 0 :cycle 4))
    (check-query-properties :linger-neg-time (linger 3/2 p) (make-context :cycle 4) -8 8 '(-6 -4 -2 0 4 6))
    (check-query-properties :linger-over-neg-time
                            (linger 3/2 (seq 1 2 3 4 5 6 7 8) :over 1)
                            (make-context :cycle 4) -4 4 '(-5/2 -2 0 3/2 2)))
  ;; |n| <= 1 phrase with non-divisor :over still errors
  (fail (linger 1/2 (phrase (seq 1 2) 5) :over 2) 'pattern-error)
  ;; Patterned fraction, drops phrase length, validates :over eagerly on phrase
  (is equal '(1 2 1 2 3 4 3 4)
      (tvals (linger (cat 1/2 -1/2) (seq 1 2 3 4)) 0 8 :cycle 4))
  (is eql nil (getf (pattern-meta (linger (cat 1/2 3/2) (phrase (seq 1 2 3 4) 4))) :length))
  (fail (linger (cat 1/2 3/2) (phrase (seq 1 2 3 4) 4) :over 3) 'pattern-error)
  (fail (query (linger (cat 1/2 0) (abcd)) 0 8 (make-context :cycle 4)) 'bad-span)
  ;; Cycle-aware meter changes (4/4 -> 3/4):
  ;; Bar 1 [0,4) has :a [0,2) :b [2,4); Bar 2 [4,7) has :c [4,11/2) :d [11/2,7).
  ;; linger 3/2: first 3/2 cycles = [0, 11/2) (5.5 beats), repeated in [0, 7) -> [11/2, 7) replays [0, 3/2) (:a).
  ;; linger -3/2: last 3/2 cycles = [2, 7) (5 beats), repeated in [0, 7) -> [0, 5) is :b :c :d, [5, 7) replays [2, 4) (:b).
  (let ((tl (make-timeline)))
    (timeline-set tl :meter (bar 2) (meter '(3 4)))
    (let* ((ctx (make-context :timeline tl))
           (src (cat (seq :a :b) (seq :c :d)))
           (pos (linger 3/2 src))
           (neg (linger -3/2 src)))
      (is equal '(:a :b :c :a) (mapcar #'event-value (query pos 0 7 ctx)))
      (is eql 11/2 (event-part-start (fourth (query pos 0 7 ctx))))
      (is equal '(:b :c :d :b) (mapcar #'event-value (query neg 0 7 ctx)))
      (is eql 5 (event-part-start (fourth (query neg 0 7 ctx))))
      (check-query-properties :linger-meter-pos pos ctx 0 7 '(1 2 4 5 11/2 6))
      (check-query-properties :linger-meter-neg neg ctx 0 7 '(1 2 7/2 4 5 6))))
  ;; :over across a meter change (4/4 -> 2/4)
  (let ((tl (make-timeline)))
    (timeline-set tl :meter (bar 2) (meter '(2 4)))
    (check-query-properties :linger-meter-over
                            (linger 3/2 (seq :a :b :c :d) :over 2)
                            (make-context :timeline tl) 0 8 '(1 3 4 5 7)))
  ;; Shared property helper: endless, phrase, with/without :over, patterned
  (let ((ctx4 (make-context :cycle 4)))
    (check-query-properties :linger-endless-frac
                            (linger 1/2 (seq 1 2 3 4)) ctx4 0 8 '(1/2 2 3 4 6))
    (check-query-properties :linger-endless-gt1
                            (linger 3/2 (cat (seq 1 2) (seq 3 4))) ctx4 0 16 '(2 4 6 8 10 14))
    (check-query-properties :linger-endless-neg-gt1
                            (linger -3/2 (cat (seq 1 2) (seq 3 4))) ctx4 0 16 '(2 4 6 8 10 14))
    (check-query-properties :linger-endless-over
                            (linger 3/2 (seq 1 2 3 4 5 6 7 8) :over 1) ctx4 0 4 '(1/2 3/2 2 7/2))
    (check-query-properties :linger-phrase-frac
                            (linger 1/2 (phrase (seq 1 2 3 4) 4)) ctx4 0 4 '(1 2 3))
    (check-query-properties :linger-phrase-gt1
                            (linger 3/2 (phrase (seq 1 2 3 4) 4)) ctx4 0 8 '(1 4 6 7))
    (check-query-properties :linger-phrase-neg-gt1
                            (linger -3/2 (phrase (seq 1 2 3 4) 4)) ctx4 0 8 '(1 2 6 7))
    (check-query-properties :linger-phrase-over
                            (linger 3/2 (phrase (seq 1 2 3 4 5) 5) :over 2)
                            (make-context :cycle 5) 0 5 '(1 3 4))
    (check-query-properties :linger-pat
                            (linger (cat 1/2 -1/2) (seq 1 2 3 4)) ctx4 0 8 '(1 2 4 6))))

(define-test zoom
  :parent nami-patterns/tests
  ;; Basic Tidal zoom: [1/4, 3/4) stretched to fill the cycle
  (is equal '((0 1/2 0 1/2 :b) (1/2 1 1/2 1 :c))
      (evs (zoom 1/4 3/4 (abcd)) 0 1))
  ;; Unrestricted s < e: s >= e errors; floats error
  (fail (zoom 1/2 1/2 (abcd)) 'bad-span)
  (fail (zoom 3/4 1/4 (abcd)) 'bad-span)
  (fail (zoom 0.25 3/4 (abcd)) 'time-not-rational)
  (fail (zoom 1/4 0.75 (abcd)) 'time-not-rational)
  (fail (zoom 1/4 3/4 (phrase (seq 1 2) 4) :over 3) 'pattern-error)
  (fail (zoom 1/4 3/4 (abcd) :over 0) 'bad-span)
  ;; Reaching into neighbouring cycles on endless pattern (s < 0, e > 1, s < e <= 0, 1 <= s < e)
  (let ((src (cat (seq :a :b) (seq :c :d))))
    ;; Cycle 0 zooms [0, 3/2) -> :a :b :c stretched into [0, 4)
    (is equal '(:a :b :c) (tvals (zoom 0 3/2 src) 0 4 :cycle 4))
    ;; Cycle 1 zooms [-1/2, 1/2) relative to cycle 1 -> :b (last half of cycle 0) and :c (first half of cycle 1)
    (is equal '(:b :c) (tvals (zoom -1/2 1/2 src) 4 8 :cycle 4))
    ;; s < e <= 0: cycle 1 zooms [-1, -1/2) -> :a (first half of cycle 0)
    (is equal '(:a) (tvals (zoom -1 -1/2 src) 4 8 :cycle 4))
    ;; 1 <= s < e: cycle 0 zooms [1, 3/2) -> :c (first half of cycle 1)
    (is equal '(:c) (tvals (zoom 1 3/2 src) 0 4 :cycle 4))
    ;; Negative-time queries
    (check-query-properties :zoom-neg-time (zoom 1/4 3/4 (abcd)) (make-context :cycle 4) -8 8 '(-6 -4 -1 0 2 4 6)))
  ;; Endless with :over
  (is equal '(2 3 6 7)
      (tvals (zoom 1/4 3/4 (seq 1 2 3 4 5 6 7 8) :over 2) 0 4 :cycle 4))
  ;; Phrase without :over: wraps within [0, L) keeping length L
  (let ((zp (zoom 1/4 3/4 (phrase (seq 1 2 3 4) 4))))
    (is eql 4 (phrase-length zp))
    (is equal '(2 3) (tvals zp 0 4 :cycle 4)))
  (let ((zp2 (zoom 0 2 (phrase (seq 1 2) 4))))
    (is eql 4 (phrase-length zp2))
    (is equal '(1 2 1 2) (tvals zp2 0 4 :cycle 4)))
  (let ((zpn (zoom -1/2 1/2 (phrase (seq 1 2 3 4) 4))))
    (is eql 4 (phrase-length zpn))
    (is equal '(3 4 1 2) (tvals zpn 0 4 :cycle 4)))
  ;; Phrase with :over: wraps each span in place keeping length L
  (let ((zpo (zoom 0 2 (phrase (seq 1 2 3 4) 4) :over 2)))
    (is eql 4 (phrase-length zpo))
    (is equal '(1 2 1 2 3 4 3 4) (tvals zpo 0 4 :cycle 4)))
  ;; Patterned s and e (one or both), drops phrase length
  (is equal '(1 2 3 4)
      (tvals (zoom (cat 0 1/2) (cat 1/2 1) (seq 1 2 3 4)) 0 8 :cycle 4))
  (is equal '(1 2 3 4 3 4)
      (tvals (zoom (cat 0 1/2) 1 (seq 1 2 3 4)) 0 8 :cycle 4))
  (is equal '(1 2 1 2 3 4)
      (tvals (zoom 0 (cat 1/2 1) (seq 1 2 3 4)) 0 8 :cycle 4))
  (is eql nil (getf (pattern-meta (zoom (cat 0 1/2) 1 (phrase (seq 1 2 3 4) 4))) :length))
  (fail (query (zoom (cat 0 3/4) 1/2 (abcd)) 0 8 (make-context :cycle 4)) 'bad-span)
  (fail (query (zoom (cat 0 0.5) 1 (abcd)) 0 8 (make-context :cycle 4)) 'time-not-rational)
  ;; Cycle-aware meter changes (4/4 -> 3/4):
  ;; Bar 1 [0, 4) has :a [0,2) :b [2,4); Bar 2 [4, 7) has :c [4,11/2) :d [11/2,7).
  ;; In bar 1, zoom 0 3/2 reads [0, 11/2) = :a (2 beats) + :b (2 beats) + :c (3/2 beats) = 11/2 beats total,
  ;; mapped linearly to [0, 4): :a -> [0, 16/11), :b -> [16/11, 32/11), :c -> [32/11, 4).
  (let ((tl (make-timeline)))
    (timeline-set tl :meter (bar 2) (meter '(3 4)))
    (let* ((ctx (make-context :timeline tl))
           (src (cat (seq :a :b) (seq :c :d)))
           (z (zoom 0 3/2 src))
           (es (query z 0 4 ctx)))
      (is equal '(:a :b :c) (mapcar #'event-value es))
      (is eql 16/11 (event-whole-end (first es)))
      (is eql 32/11 (event-whole-end (second es)))
      (is eql 4 (event-whole-end (third es)))
      (check-query-properties :zoom-meter z ctx 0 7 '(1 16/11 32/11 4 5 6))
      (check-query-properties :zoom-meter-neg
                              (zoom -1/2 1/2 src) ctx 0 7 '(1 2 4 5 6))))
  ;; :over across a meter change (4/4 -> 2/4)
  (let ((tl (make-timeline)))
    (timeline-set tl :meter (bar 2) (meter '(2 4)))
    (check-query-properties :zoom-meter-over
                            (zoom 1/2 1 (seq :a :b :c :d) :over 2)
                            (make-context :timeline tl) 0 6 '(1 2 4 5)))
  ;; Shared property helper: endless, phrase, with/without :over, negative, patterned
  (let ((ctx4 (make-context :cycle 4)))
    (check-query-properties :zoom-endless
                            (zoom 1/4 3/4 (seq 1 2 3 4)) ctx4 0 8 '(1 2 3 4 5 6))
    (check-query-properties :zoom-endless-wide
                            (zoom -1/2 3/2 (seq 1 2 3 4)) ctx4 0 8 '(1/2 2 4 11/2 7))
    (check-query-properties :zoom-over
                            (zoom 1/4 3/4 (seq 1 2 3 4 5 6 7 8) :over 2) ctx4 0 4 '(1/2 1 2 3))
    (check-query-properties :zoom-phrase
                            (zoom 1/4 3/4 (phrase (seq 1 2 3 4) 4)) ctx4 0 4 '(1 2 3))
    (check-query-properties :zoom-phrase-wrap
                            (zoom -1/2 3/2 (phrase (seq 1 2 3 4) 4)) ctx4 0 4 '(1/2 1 2 3))
    (check-query-properties :zoom-phrase-over
                            (zoom -1/2 3/2 (phrase (seq 1 2 3 4) 4) :over 2) ctx4 0 4 '(1/2 1 2 3))
    (check-query-properties :zoom-pat
                            (zoom (cat 0 1/2) (cat 1/2 1) (seq 1 2 3 4)) ctx4 0 8 '(1 2 4 6))))

(define-test chunk
  :parent nami-patterns/tests
  (let ((p (chunk 4 #'to-z (abcd))))
    (is equal '(:z :b :c :d) (tvals p 0 1))
    (is equal '(:a :z :c :d) (tvals p 1 2))))

(define-test within
  :parent nami-patterns/tests
  (is equal '(:a :b :z :z) (tvals (within 1/2 1 #'to-z (abcd)) 0 1))
  (is equal '(:z :z :c :d) (tvals (within 0 1/2 #'to-z (abcd)) 0 1)))

(define-test swing-warp-and-unwarp
  :parent nami-patterns/tests
  (dolist (amt '(0 1/3 1/2))
    (dolist (sub '(1/4 1 7/8))
      (dolist (x (list (- (* 2 sub)) (- (/ sub 4)) 0 (/ sub 4) (/ sub 2)
                       (* 3/4 sub) sub (* 5/4 sub)))
        (let ((w (swing-warp amt sub x)))
          (is eql x (swing-unwarp amt sub w))
          (true (rationalp w))))))
  ;; Boundaries stay fixed; midpoint moves to (1+s)/2 * sub.
  (is eql 0 (swing-warp 1/3 1 0))
  (is eql 2/3 (swing-warp 1/3 1 1/2))
  (is eql 1 (swing-warp 1/3 1 1))
  (is eql 3/4 (swing-warp 1/2 1 1/2))
  (is eql 1/2 (swing-warp 0 1 1/2))
  (is eql -1/3 (swing-warp 1/3 1 -1/2))
  ;; Invalid arguments
  (fail (swing-warp -1/4 1 0) 'bad-span)
  (fail (swing-warp 1 1 0) 'bad-span)
  (fail (swing-warp 1.5 1 0) 'time-not-rational)
  (fail (swing-warp 0.5 1 0) 'time-not-rational)
  (fail (swing-warp 1/3 0 0) 'bad-span)
  (fail (swing-warp 1/3 -1 0) 'bad-span)
  (fail (swing-warp 1/3 0.5 0) 'time-not-rational)
  (fail (swing-unwarp 1 1 0) 'bad-span)
  (fail (swing-unwarp 1/3 0 0) 'bad-span))

(define-test swing-by
  :parent nami-patterns/tests
  ;; Approved example: 4-beat cycle, 4 subdivisions -> sub = 1 beat.
  (is evs= '((0 2/3 0 2/3 60) (2/3 1 2/3 1 62)
             (1 5/3 1 5/3 64) (5/3 2 5/3 2 67))
      (evs (swing-by 1/3 4 (fast 2 (seq 60 62 64 67))) 0 2 :cycle 4))
  ;; Note spanning both halves of a subdivision: [1/4, 3/4) -> [1/3, 5/6)
  (let ((p (swing-by 1/3 1 (timecat 1/4 silence 1/2 :x 1/4 silence))))
    (is evs= '((1/3 5/6 1/3 5/6 :x)) (evs p 0 1 :cycle 1)))
  ;; Split consistency across partial-subdivision queries
  (let ((p (swing-by 1/3 4 (fast 2 (seq 60 62 64 67)))))
    (is evs= (evs p 0 4 :cycle 4)
        (defragment (loop for i from 0 below 32
                          append (evs p (/ i 8) (/ (1+ i) 8) :cycle 4))))
    (is evs= (evs p 0 1 :cycle 4)
        (defragment (append (evs p 0 1/2 :cycle 4)
                            (evs p 1/2 1 :cycle 4)))))
  ;; Amounts 0, 1/3, 1/2 and negative time
  (is evs= '((0 1/2 0 1/2 :a) (1/2 1 1/2 1 :b))
      (evs (swing-by 0 1 (seq :a :b)) 0 1 :cycle 1))
  (is evs= '((0 3/4 0 3/4 :a) (3/4 1 3/4 1 :b))
      (evs (swing-by 1/2 1 (seq :a :b)) 0 1 :cycle 1))
  (is evs= '((-1 -1/3 -1 -1/3 :a) (-1/3 0 -1/3 0 :b))
      (evs (swing-by 1/3 1 (seq :a :b)) -1 0 :cycle 1))
  ;; Patterned amount sampled per subdivision; drops phrase length
  (let ((p (swing-by (seq 0 1/2) 2 (seq :a :b :c :d))))
    (is eql nil (getf (pattern-meta p) :length))
    (is evs= '((0 1/4 0 1/4 :a) (1/4 1/2 1/4 1/2 :b)
               (1/2 7/8 1/2 7/8 :c) (7/8 1 7/8 1 :d))
        (evs p 0 1 :cycle 1)))
  ;; Phrase keeps length for scalar amount
  (is eql 4 (phrase-length (swing-by 1/3 4 (phrase (fast 8 :x) 4))))
  ;; Invalid amount / n
  (fail (query (swing-by -1/3 4 (per-cycle :x)) 0 4) 'bad-span)
  (fail (query (swing-by 1 4 (per-cycle :x)) 0 4) 'bad-span)
  (fail (query (swing-by 0.5 4 (per-cycle :x)) 0 4) 'time-not-rational)
  (fail (swing-by 1/3 0 (per-cycle :x)) 'pattern-error))

(define-test nudge
  :parent nami-patterns/tests
  (true (value= (fields :s :bd :nudge 1/16)
                (first (tvals (nudge 1/16 (fields :s :bd)) 0 1))))
  (fail (nudge 0.1 (fields :s :bd)) 'time-not-rational)
  (fail (query (nudge 1/16 :bd) 0 1) 'fields-error))

(define-test transforms-at-cycle-7/2
  :parent nami-patterns/tests
  (let ((es (evs (rotate-each 4 (abcd)) 7/2 7 :cycle 7/2)))
    (is equal '(7/2 35/8 21/4 49/8) (mapcar #'first es))
    (is equal '(:b :c :d :a) (mapcar #'fifth es)))
  (is equal '(0 7/4 0 7/4 :b)
      (first (evs (rev (seq :a :b)) 0 7/2 :cycle 7/2))))

(define-test negative-time
  :parent nami-patterns/tests
  (is equal '(:b :a) (tvals (rev (seq :a :b)) -1 0)))

(define-test zero-width-span-passes-through
  :parent nami-patterns/tests
  (let ((ctx (make-context :cycle 1)))
    (dolist (p (list (rev saw) (rotate 1/4 saw) (rotate -1/4 saw) (rotate 1/4 saw :over 2)
                     (rotate-each 4 saw) (rotate-each -4 saw) (linger 1/4 saw)
                     (linger -1/4 saw) (linger 3/2 saw) (linger -3/2 saw)
                     (zoom 1/4 3/4 saw) (zoom -1/2 3/2 saw) (zoom 1/4 3/4 saw :over 2)
                     (ratchet 2 saw) (every-n 2 #'rev saw)
                     (palindrome saw) (within 0 1/2 #'rev saw)
                     (chunk 2 #'rev saw) (superimpose #'rev saw)))
      (let ((vals '()))
        (nami-patterns::%query p 1/3 1/3 ctx
                               (lambda (ws we ps pe v)
                                 (declare (ignore ws we ps pe))
                                 (push v vals)))
        (true (plusp (length vals)))
        (true (every (lambda (v) (and (realp v) (<= 0 v 1))) vals))))))

(define-test unordered-transforms-sort
  :parent nami-patterns/tests
  (let ((got '()))
    (do-events ((e) (rev (seq :a :b :c)) 0 1 (make-context :cycle 1))
      (push (event-value e) got))
    (is equal '(:c :b :a) (nreverse got))))

(define-test transforms-split-consistency
  :parent nami-patterns/tests
  (dolist (cycle '(1 7/2))
    (dolist (p (list (rev (seq :a :b :c))
                     (rotate-each 4 (abcd))
                     (ratchet 3 (seq :a :b))
                     (ratchet (seq 2 3) (seq :a :b))
                     (linger 1/4 (abcd))
                     (chunk 4 #'to-z (abcd))
                     (swing-by 1/3 4 (fast 8 :x))))
      (let ((a (* 2 cycle)) (b (* 3 cycle)))
        (true (split-consistent-p p a b (+ a (* 2/5 cycle)) :cycle cycle))
        (true (split-consistent-p p a b (+ a (* 1/2 cycle)) :cycle cycle))))))

(define-test ratchet-takes-a-pattern
  :parent nami-patterns/tests
  ;; ratchet 2 in the first half of the cycle, ratchet 3 in the second
  (is equal '((0 1/4 0 1/4 :a) (1/4 1/2 1/4 1/2 :a)
              (1/2 2/3 1/2 2/3 :b) (2/3 5/6 2/3 5/6 :b) (5/6 1 5/6 1 :b)
              (1 5/4 1 5/4 :a) (5/4 3/2 5/4 3/2 :a)
              (3/2 5/3 3/2 5/3 :b) (5/3 11/6 5/3 11/6 :b) (11/6 2 11/6 2 :b))
      (evs (ratchet (seq 2 3) (seq :a :b)) 0 2 :cycle 1))
  (fail (query (ratchet (seq 2 -1) :a) 0 1 (make-context :cycle 1)) 'pattern-error))

(defun swing-note-starts (cycle end)
  "Whole starts of the events of the swung pattern over [0, END)."
  (mapcar #'first (evs (swing-by 1/3 4 (fast 8 :x)) 0 end :cycle cycle)))

(define-test swing-by-scales-with-the-cycle
  :parent nami-patterns/tests
  ;; cycle 4: slices are 1 beat, the swung note moves from 1/2 to 2/3
  (true (member 2/3 (swing-note-starts 4 2)))
  (true (not (member 1/2 (swing-note-starts 4 2))))
  ;; cycle 7/2: slices are 7/8 beat, notes are 7/16 apart; the swung note
  ;; moves from 7/16 to (2/3)*(7/8) = 7/12
  (true (member 7/12 (swing-note-starts 7/2 7/4)))
  (true (member (+ 7/8 7/12) (swing-note-starts 7/2 7/2)))
  ;; a later cycle gives the same offsets within it
  (true (member (+ 4 2/3) (mapcar #'first
                                   (evs (swing-by 1/3 4 (fast 8 :x)) 4 6 :cycle 4)))))

(define-test rev-phrase
  :parent nami-patterns/tests
  ;; The whole phrase is reversed, not each cycle, and keeps its length.
  (let ((p (rev (phrase (seq 1 2 3) 6))))
    (is eql 6 (phrase-length p))
    (is evs= '((0 2 0 2 3) (2 4 2 4 2) (4 6 4 6 1)) (evs p -4 12 :cycle 6)))
  (let ((p (rev (phrase (seq 1 2 3 4) 4))))
    (is equal '(4 3 2 1) (tvals p 0 4 :cycle 4))
    (is equal '(4 3 2 1) (tvals p -4 8 :cycle 4)))
  ;; A length that is not a whole number of cycles: mirrored about 3/2.
  (is evs= '((0 1 0 1 2) (1 3 1 3 1))
      (evs (rev (phrase (seq 1 2) 3)) 0 3 :cycle 4))
  ;; A split query gives the same events.
  (let ((p (rev (phrase (seq 1 2 3) 6))))
    (is evs= (evs p 0 6 :cycle 6)
        (defragment (append (evs p 0 1 :cycle 6) (evs p 1 5/2 :cycle 6)
                            (evs p 5/2 6 :cycle 6))))))

(define-test rev-over
  :parent nami-patterns/tests
  (let ((p (rev (slow 2 (seq 1 2 3 4)) :over 8)))
    (is eql nil (getf (pattern-meta p) :length))
    (is equal '(4 3 2 1) (tvals p 0 8 :cycle 4))
    (is equal '(4 3 2 1 4 3 2 1) (tvals p 8 24 :cycle 4))
    (is equal '(4 3 2 1) (tvals p -8 0 :cycle 4))
    (is evs= '((0 2 0 2 4) (2 4 2 4 3) (4 6 4 6 2) (6 8 6 8 1))
        (evs p 0 8 :cycle 4))
    (is evs= (evs p 0 8 :cycle 4)
        (defragment (append (evs p 0 3 :cycle 4) (evs p 3 8 :cycle 4)))))
  ;; Without :over, each cycle is reversed.
  (is equal '(2 1 4 3) (tvals (rev (slow 2 (seq 1 2 3 4))) 0 8 :cycle 4))
  ;; A span that is not a whole number of cycles.
  (is equal '(:c :b :a :f :e :d)
      (tvals (rev (seq :a :b :c :d :e :f) :over 1/2) 0 1))
  (fail (rev (seq 1 2) :over 0) 'bad-span)
  (fail (rev (seq 1 2) :over -1) 'bad-span)
  (fail (rev (seq 1 2) :over 1.5) 'time-not-rational))

(define-test rev-over-phrase-splits-in-place
  :parent nami-patterns/tests
  ;; :over on a phrase splits it in place and keeps its length.
  (let ((p (rev (phrase (seq 1 2 3 4) 4) :over 2)))
    (is eql 4 (phrase-length p))
    (is equal '(2 1 4 3) (tvals p 0 4 :cycle 4))
    (is evs= '((0 1 0 1 2) (1 2 1 2 1) (2 3 2 3 4) (3 4 3 4 3))
        (evs p -2 6 :cycle 4)))
  ;; Non-multiple :over on a phrase signals pattern-error.
  (fail (rev (phrase (seq 1 2) 4) :over 3) 'pattern-error)
  (fail (rev (phrase (seq 1 2) 4) :over 0) 'bad-span)
  (fail (rev (phrase (seq 1 2) 4) :over 1.5) 'time-not-rational))

(define-test over-on-cycle-dividers
  :parent nami-patterns/tests
  ;; linger :over on endless and phrase
  (is equal '(1 2 1 2 5 6 5 6)
      (tvals (linger 1/2 (seq 1 2 3 4 5 6 7 8) :over 2) 0 4 :cycle 4))
  (let ((lp (linger 1/2 (phrase (seq 1 2 3 4) 4) :over 2)))
    (is eql 4 (phrase-length lp))
    (is equal '(1 1 3 3) (tvals lp 0 4 :cycle 4)))
  (fail (linger 1/2 (phrase (seq 1 2) 4) :over 3) 'pattern-error)
  (fail (linger 1/2 (seq 1 2) :over 0) 'bad-span)
  (fail (linger 1/2 (seq 1 2) :over 1.5) 'time-not-rational)
  ;; rotate-each (positive/negative) :over on endless and phrase
  (is equal '(1 2 4 1)
      (tvals (rotate-each 2 (seq 1 2 3 4) :over 2) 0 4 :cycle 4))
  (is equal '(1 2 2 3)
      (tvals (rotate-each -2 (seq 1 2 3 4) :over 2) 0 4 :cycle 4))
  (let ((ip (rotate-each 2 (phrase (seq 1 2 3 4) 4) :over 2)))
    (is eql 4 (phrase-length ip))
    (is equal '(1 2 4 3) (tvals ip 0 4 :cycle 4)))
  (let ((ibp (rotate-each -2 (phrase (seq 1 2 3 4) 4) :over 2)))
    (is eql 4 (phrase-length ibp))
    (is equal '(1 2 4 3) (tvals ibp 0 4 :cycle 4)))
  (fail (rotate-each 2 (phrase (seq 1 2) 4) :over 3) 'pattern-error)
  (fail (rotate-each -2 (phrase (seq 1 2) 4) :over 3) 'pattern-error)
  ;; chunk :over on endless and phrase
  (is equal '(11 2 3 14)
      (tvals (chunk 2 (lambda (q) (!+! q 10)) (seq 1 2 3 4) :over 2) 0 4 :cycle 4))
  (let ((cp (chunk 2 (lambda (q) (!+! q 10)) (phrase (seq 1 2 3 4) 4) :over 2)))
    (is eql 4 (phrase-length cp))
    (is equal '(11 2 3 14) (tvals cp 0 4 :cycle 4)))
  (fail (chunk 2 #'rev (phrase (seq 1 2) 4) :over 3) 'pattern-error)
  ;; palindrome :over on endless and phrase
  (is equal '(1 2 4 3)
      (tvals (palindrome (seq 1 2 3 4) :over 2) 0 4 :cycle 4))
  (let ((pp (palindrome (phrase (seq 1 2 3 4) 4) :over 2)))
    (is eql 4 (phrase-length pp))
    (is equal '(1 2 4 3) (tvals pp 0 4 :cycle 4)))
  (fail (palindrome (phrase (seq 1 2) 4) :over 3) 'pattern-error)
  ;; :over with n=3 queried over 0..16 exercises (mod j n) wrap and phrase direction
  (is equal '(1 2 3 2 3 1 3 1 2 1 2 3)
      (tvals (rotate-each 3 (seq 1 2 3) :over 4) 0 16 :cycle 4))
  (is equal '(1 2 3 3 1 2 2 3 1 1 2 3)
      (tvals (rotate-each -3 (seq 1 2 3) :over 4) 0 16 :cycle 4))
  (let ((ip3 (rotate-each 3 (phrase (seq 1 2 3) 12) :over 4)))
    (is eql 12 (phrase-length ip3))
    (is equal '(1 2 3 2 3 1 3 1 2) (tvals ip3 0 16 :cycle 4)))
  (let ((ibp3 (rotate-each -3 (phrase (seq 1 2 3) 12) :over 4)))
    (is eql 12 (phrase-length ibp3))
    (is equal '(1 2 3 3 1 2 2 3 1) (tvals ibp3 0 16 :cycle 4)))
  (let ((cp3 (chunk 3 (lambda (q) (!+! q 10)) (phrase (seq 1 2 3) 12) :over 4)))
    (is eql 12 (phrase-length cp3))
    (is equal '(11 2 3 1 12 3 1 2 13) (tvals cp3 0 16 :cycle 4)))
  ;; Split consistency and zero-width queries across all 6 :over functions
  (let ((ctx (make-context :cycle 4)))
    (dolist (p (list (rev (seq 1 2 3 4) :over 2)
                     (linger 1/2 (seq 1 2 3 4) :over 2)
                     (rotate-each 2 (seq 1 2 3 4) :over 2)
                     (rotate-each -2 (seq 1 2 3 4) :over 2)
                     (chunk 2 (lambda (q) (!+! q 10)) (seq 1 2 3 4) :over 2)
                     (palindrome (seq 1 2 3 4) :over 2)))
      (true (split-consistent-p p 0 4 3/2 :cycle 4)))
    (dolist (p (list (rev saw :over 2)
                     (linger 1/2 saw :over 2)
                     (rotate-each 2 saw :over 2)
                     (rotate-each -2 saw :over 2)
                     (chunk 2 #'rev saw :over 2)
                     (palindrome saw :over 2)))
      (let ((vals '()))
        (nami-patterns::%query p 1/3 1/3 ctx
                               (lambda (ws we ps pe v)
                                 (declare (ignore ws we ps pe))
                                 (push v vals)))
        (true (plusp (length vals)))
        (true (every (lambda (v) (and (realp v) (<= 0 v 1))) vals))))))

(define-test swing-by-patterned-whole-consistency
  :parent nami-patterns/tests
  (let* ((p (swing-by (seq 0 1/2) 2 (seq :a :b :c)))
         (es1 (query p 0 1 (make-context :cycle 1)))
         (bs1 (remove-if-not (lambda (e) (eq (event-value e) :b)) es1))
         (c1 (find :c es1 :key #'event-value))
         (es4 (query p 0 4 (make-context :cycle 4)))
         (bs4 (remove-if-not (lambda (e) (eq (event-value e) :b)) es4))
         (c4 (find :c es4 :key #'event-value)))
    ;; At :cycle 1, :b's whole [1/3, 2/3) has start in sub 0 (amt 0 -> 1/3) and end in sub 1 (amt 1/2 -> 3/4)
    (is eql 2 (length bs1))
    (dolist (b bs1)
      (is eql 1/3 (event-whole-start b))
      (is eql 3/4 (event-whole-end b)))
    (is eql (event-whole-end (first bs1)) (event-whole-start c1))
    (dolist (e es1)
      (true (<= (event-whole-start e) (event-part-start e) (event-part-end e) (event-whole-end e))))
    (is evs= (defragment (evs p 0 1 :cycle 1))
        (defragment (append (evs p 0 1/2 :cycle 1) (evs p 1/2 1 :cycle 1))))
    ;; At :cycle 4, :b's whole is [4/3, 3) with no gap before :c at 3
    (is eql 2 (length bs4))
    (dolist (b bs4)
      (is eql 4/3 (event-whole-start b))
      (is eql 3 (event-whole-end b)))
    (is eql (event-whole-end (first bs4)) (event-whole-start c4))
    (dolist (e es4)
      (true (<= (event-whole-start e) (event-part-start e) (event-part-end e) (event-whole-end e))))
    (true (split-consistent-p p 0 4 2 :cycle 4))))

(define-test swing-by-constant-across-meter-change
  :parent nami-patterns/tests
  (let ((tl (make-timeline)))
    (timeline-set tl :meter (bar 2) (meter '(3 4)))
    (let* ((ctx (make-context :timeline tl))
           ;; Note :b is held across the 4/4 -> 3/4 barline at 4 beats
           (p (swing-by 1/3 2 (slow 2 (seq :a :b :c))))
           (es (query p 0 7 ctx))
           (bs (remove-if-not (lambda (e) (eq (event-value e) :b)) es))
           (a-ev (find :a es :key #'event-value)))
      ;; :a ends before barline 4 (26/9) and must not run past it
      (is eql 26/9 (event-whole-end a-ev))
      ;; :b has fragments on both sides of 4 beats, all sharing the same whole [26/9, 97/18)
      (is eql 2 (length bs))
      (is eql 26/9 (event-whole-start (first bs)))
      (is eql 97/18 (event-whole-end (first bs)))
      (true (< (event-whole-end (first bs)) 7))
      (is eql (event-whole-start (first bs)) (event-whole-start (second bs)))
      (is eql (event-whole-end (first bs)) (event-whole-end (second bs)))
      (dolist (e es)
        (true (<= (event-whole-start e) (event-part-start e) (event-part-end e) (event-whole-end e))))
      ;; Split query at the barline matches the whole query
      (flet ((sig (xs)
               (defragment (mapcar (lambda (e)
                                     (list (event-whole-start e) (event-whole-end e)
                                           (event-part-start e) (event-part-end e)
                                           (event-value e)))
                                   xs))))
        (is equal (sig es)
            (sig (append (query p 0 4 ctx) (query p 4 7 ctx))))))))

(define-test swing-by-gap-in-amount-is-straight
  :parent nami-patterns/tests
  ;; Gap (silence) in swing amount pattern means 0 (straight), not dropped events
  (let* ((p (swing-by (seq 1/3 silence) 2 (fast 2 (seq :a :b))))
         (es (query p 0 4 (make-context :cycle 4))))
    (is equal '(:a :b :a :b) (mapcar #'event-value es))
    ;; Subdivision 0 [0, 2) swung by 1/3 -> :b at 4/3; subdivision 1 [2, 4) straight -> :b at 3
    (is eql 4/3 (event-whole-start (second es)))
    (is eql 3 (event-whole-start (fourth es)))))

(define-test swing-by-note-held-across-gap
  :parent nami-patterns/tests
  ;; Note starting in swung subdivision 0 [0, 2) and held across gap [2, 4) into [4, 6)
  (let* ((p (swing-by (seq 1/3 silence) 2 (shift 1 (per-cycle :x))))
         (ctx (make-context :cycle 4))
         (es (query p 0 8 ctx)))
    (true (>= (length es) 2))
    ;; Every fragment of the held note [1, 5) must share whole [4/3, 16/3)
    (let ((first-notes (remove-if-not (lambda (e) (and (<= 4/3 (event-part-start e))
                                                       (< (event-part-start e) 16/3)))
                                      es)))
      (true (>= (length first-notes) 2))
      (dolist (e first-notes)
        (is eql 4/3 (event-whole-start e))
        (is eql 16/3 (event-whole-end e))
        (true (<= (event-whole-start e) (event-part-start e) (event-part-end e) (event-whole-end e)))))
    ;; Note whose end falls inside the gap: [1, 3) -> whole [4/3, 3)
    (let* ((p2 (swing-by (seq 1/3 silence) 2 (shift 1 (fast 2 (per-cycle :x)))))
           (es2 (query p2 0 4 ctx))
           (frags (remove-if-not (lambda (e) (and (<= 4/3 (event-part-start e))
                                                  (< (event-part-start e) 3)))
                                 es2)))
      (is eql 2 (length frags))
      (dolist (e frags)
        (is eql 4/3 (event-whole-start e))
        (is eql 3 (event-whole-end e))
        (true (<= (event-whole-start e) (event-part-start e) (event-part-end e) (event-whole-end e)))))
    ;; Zero-width query at 3 inside the gap must still get whole [4/3, 16/3)
    (let ((z '()))
      (nami-patterns::%query p 3 3 ctx
                             (lambda (ws we ps pe v)
                               (declare (ignore v))
                               (push (list ws we ps pe) z)))
      (is eql 1 (length z))
      (is equal '(4/3 16/3 3 3) (first z)))))

(define-test swing-by-simultaneous-amounts
  :parent nami-patterns/tests
  (let ((ctx (make-context :cycle 4)))
    ;; Simultaneous amounts use the first amount (1/3) everywhere and emit each fragment once
    (let* ((p (swing-by (stack 1/3 1/5) 2 (fast 2 (seq :a :b))))
           (es (query p 0 4 ctx)))
      (is eql 4 (length es))
      (is equal '(:a :b :a :b) (mapcar #'event-value es))
      (is eql 4/3 (event-whole-start (second es)))
      (is eql 10/3 (event-whole-start (fourth es))))
    ;; Held note across subdivisions has one whole [4/3, 16/3) and no duplicates
    (let* ((p2 (swing-by (stack 1/3 1/5) 2 (shift 1 (per-cycle :x))))
           (es2 (query p2 0 8 ctx))
           (frags (remove-if-not (lambda (e) (and (<= 4/3 (event-part-start e))
                                                  (< (event-part-start e) 16/3)))
                                 es2)))
      (is eql 3 (length frags))
      (dolist (e frags)
        (is eql 4/3 (event-whole-start e))
        (is eql 16/3 (event-whole-end e)))
      ;; Zero-width query at 3 must emit 1 event (fails if (not hit) guard is removed)
      (let ((z '()))
        (nami-patterns::%query p2 3 3 ctx
                               (lambda (ws we ps pe v)
                                 (declare (ignore v))
                                 (push (list ws we ps pe) z)))
        (is eql 1 (length z))
        (is equal '(4/3 16/3 3 3) (first z))))))

(define-test swing-split-invariance
  :parent nami-patterns/tests
  (labels ((ev-tuples (es)
           (mapcar (lambda (e)
                     (list (event-whole-start e) (event-whole-end e)
                           (event-part-start e) (event-part-end e)
                           (event-value e)))
                   es))
         (check-case (label p ctx a b splits &optional zw-strict-splits)
           (let ((whole (defragment (ev-tuples (query p a b ctx)))))
             (dolist (m splits)
               (let ((split (defragment (append (ev-tuples (query p a m ctx))
                                                (ev-tuples (query p m b ctx))))))
                 (is equal whole split "~A split at ~S" label m))
               (let ((zw '())
                     (expected (loop for e in whole
                                     when (and (<= (third e) m) (< m (fourth e)))
                                     collect (list (first e) (second e) (fifth e)))))
                 (nami-patterns::%query p m m ctx
                                        (lambda (ws we ps pe v)
                                          (is eql m ps "~A zero-width ps at ~S" label m)
                                          (is eql m pe "~A zero-width pe at ~S" label m)
                                          (push (list ws we v) zw)))
                 (setf zw (nreverse zw))
                 (dolist (z zw)
                   (true (member z expected :test #'equal) "~A zero-width ~S in expected at ~S" label z m))
                 (when (member m zw-strict-splits :test #'eql)
                   (is equal expected zw "~A zero-width at ~S" label m)))))))
    ;; 1. Constant swing-by
    (check-case :constant-swing-by
                (swing-by 1/3 2 (shift 1/2 (seq :a :b :c)))
                (make-context :cycle 4) 0 8 '(1/2 4/3 2 3 4 16/3 6))
    ;; 2. with-swing changing :every and amount between bars
    (let ((tl (make-timeline)))
      (timeline-set tl :swing (bar 1) '(:amount 1/3 :every 3/2))
      (timeline-set tl :swing (bar 2) '(:amount 1/2 :every 1))
      (let ((p (with-timeline tl (with-swing nil (seq :a :b :c :d)))))
        (check-case :with-swing-change p (make-context) 0 8 '(7/6 3/2 3 4 9/2 5 6))
        (check-case :with-swing-subspan p (make-context) 3 5 '(4 9/2))))
    ;; 3. Meter change (4/4 -> 3/4)
    (let ((tl (make-timeline)))
      (timeline-set tl :meter (bar 2) (meter '(3 4)))
      (check-case :meter-change
                  (swing-by 1/3 2 (slow 2 (seq :a :b :c)))
                  (make-context :timeline tl) 0 7 '(1 2 26/9 4 9/2 97/18 6)))
    ;; 4. Gaps in swing amount
    (check-case :swing-gaps
                (swing-by (seq 1/3 silence) 2 (shift 1 (per-cycle :x)))
                (make-context :cycle 4) 0 8 '(1 4/3 2 3 4 16/3) '(1 2 3))
    ;; 5. Stacked (simultaneous) swing amounts
    (check-case :stacked-amounts
                (swing-by (stack 1/3 1/5) 2 (shift 1 (per-cycle :x)))
                (make-context :cycle 4) 0 8 '(1 4/3 2 3 4 16/3) '(1 2 3))))

(define-test rotate-integer-and-cross-bar-meter-change
  :parent nami-patterns/tests
  ;; Integer rotate (1 and -1) across a 4/4 -> 3/4 meter change.
  (let ((tl (make-timeline :meter '(4 4))))
    (timeline-set tl :meter (bar 2) (meter '(3 4)))
    (let* ((ctx (make-context :timeline tl))
           (src (cat (seq :a1 :a2) (seq :b1 :b2) (seq :c1 :c2)))
           (r1 (rotate 1 src))
           (rm1 (rotate -1 src)))
      ;; Bar 1 [0, 4) of (rotate 1 src) plays bar 2's :b1 :b2 scaled to [0, 4).
      (is equal '(:b1 :b2) (mapcar #'event-value (query r1 0 4 ctx)))
      (is equal '((0 2) (2 4))
          (mapcar (lambda (e) (list (event-whole-start e) (event-whole-end e)))
                  (query r1 0 4 ctx)))
      ;; Bar 2 [4, 7) plays bar 3's :c1 :c2 scaled to [4, 7).
      (is equal '(:c1 :c2) (mapcar #'event-value (query r1 4 7 ctx)))
      ;; (rotate -1 src) bar 2 [4, 7) plays bar 1's :a1 :a2 scaled to [4, 7).
      (is equal '(:a1 :a2) (mapcar #'event-value (query rm1 4 7 ctx)))
      (check-query-properties :rotate-int-pos r1 ctx 0 7 '(1 2 4 5 6))
      (check-query-properties :rotate-int-neg rm1 ctx 0 7 '(1 2 4 5 6))))
  ;; Cross-bar source events under rotate and zoom across a 4/4 -> 3/4 meter change:
  ;; every piece of a cross-bar note agrees on the same whole and only the first is an onset.
  (let ((tl (make-timeline :meter '(4 4))))
    (timeline-set tl :meter (bar 2) (meter '(3 4)))
    (let* ((ctx (make-context :timeline tl))
           ;; Source events cross bar lines: [1, 5) crosses bar 1->2, [5, 8) crosses bar 2->3.
           (cross (shift 1 (per-cycle :x)))
           (r-half (rotate 1/2 cross))
           (r-qtr (rotate 1/4 cross))
           (r-neg (rotate -1/4 cross))
           (r-int (rotate 1 cross))
           (z-unit (zoom 1/2 3/2 cross)))
      ;; For each transform, check that across [0, 7) the event crossing bar 1->2
      ;; has identical wholes on both pieces and only ONE onset.
      (dolist (pair (list (cons :r-half r-half)
                          (cons :r-qtr r-qtr)
                          (cons :r-neg r-neg)
                          (cons :r-int r-int)
                          (cons :z-unit z-unit)))
        (let* ((label (car pair))
               (pat (cdr pair))
               (raw (query pat 0 7 ctx))
               (defrag (defragment (mapcar #'event->tuple raw)))
               (onsets (remove-if-not #'event-onset-p raw))
               (defrag-onsets (remove-if-not (lambda (e) (and (first e) (eql (first e) (third e))))
                                             defrag)))
          ;; Same number of onsets before and after defragmenting (no duplicate onset at bar line).
          (is = (length defrag-onsets) (length onsets) "~A duplicate onset" label)
          (check-query-properties label pat ctx 0 7 '(1 2 3 4 5 6)))))))
