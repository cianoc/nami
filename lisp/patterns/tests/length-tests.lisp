;;;; Tests for a phrase's length through transformations (design doc,
;;;; "Phrase length").

(in-package #:nami-patterns/tests)

(defun len (p)
  "The :length in P's meta, or nil when P is endless."
  (getf (pattern-meta p) :length))

(defun inside-length-p (p)
  "True when every event of the phrase P over [-8, 16) has its part, and its
whole when it has one, inside [0, length)."
  (let ((l (len p)))
    (every (lambda (e)
             (destructuring-bind (ws we ps pe v) e
               (declare (ignore v))
               (and (<= 0 ps) (<= pe l)
                    (or (null ws) (and (<= 0 ws) (<= we l))))))
           (evs p -8 16 :cycle 4))))

(defun p4 (&rest values)
  "A 4-beat phrase of VALUES in sequence (1 2 3 4 by default)."
  (phrase (apply #'seq (or values '(1 2 3 4))) 4))

;;; The ! operators, a value and a pattern of the right kind for each family.

(defparameter *bang-families*
  ;; (left right both value)
  `((!> >! !>! ,(fields :a 1))
    (!< <! !<! ,(fields :a 1))
    (!+ +! !+! 1)
    (!- -! !-! 1)
    (!* *! !*! 1)
    (!/ /! !/! 1)
    (!% %! !%! 1)))

(define-test bang-operators-keep-length
  :parent nami-patterns/tests
  (dolist (family *bang-families*)
    (destructuring-bind (left right both v) family
      (let ((a4 (phrase (seq v v) 4))
            (b2 (phrase (per-cycle v) 2))
            (endless (per-cycle v)))
        (flet ((op (name &rest args) (apply (symbol-function name) args)))
          ;; Left structure: the left side's length, or none.
          (is eql 4 (len (op left a4 endless)) "~A left" left)
          (is eql 4 (len (op left a4 b2)) "~A left of two" left)
          (is eql nil (len (op left endless b2)) "~A endless left" left)
          ;; Right structure: the right side's.
          (is eql 2 (len (op right a4 b2)) "~A right" right)
          (is eql 4 (len (op right endless a4)) "~A right of endless" right)
          (is eql nil (len (op right a4 endless)) "~A endless right" right)
          ;; Both: the shorter, or the one there is.
          (is eql 2 (len (op both a4 b2)) "~A both" both)
          (is eql 2 (len (op both b2 a4)) "~A both, swapped" both)
          (is eql 4 (len (op both a4 endless)) "~A both, left only" both)
          (is eql 2 (len (op both endless b2)) "~A both, right only" both)
          (is eql nil (len (op both endless endless)) "~A both endless" both)
          ;; Folds apply the rule step by step.
          (is eql 4 (len (op left a4 b2 endless)) "~A fold" left)
          (is eql 2 (len (op right a4 endless b2)) "~A fold" right)
          (is eql nil (len (op right a4 b2 endless)) "~A fold" right)
          (is eql 2 (len (op both a4 endless b2)) "~A fold" both)
          (true (inside-length-p (op both a4 b2)))
          (true (inside-length-p (op left a4 endless))))))))

(define-test bang-keeps-phrase-events
  :parent nami-patterns/tests
  (let ((p (!> (phrase (seq (fields :n 1) (fields :n 2)) 4) (fields :amp 1))))
    (is eql 4 (len p))
    (is equal '(0 2) (onsets (evs p 0 16 :cycle 4))))
  (let ((p (!+! (p4) (phrase (per-cycle 10) 2))))
    (is evs= '((0 1 0 1 11) (1 2 1 2 12)) (evs p -4 8 :cycle 4))))

(define-test value-functions-keep-length
  :parent nami-patterns/tests
  (is eql 4 (len (pmap #'1+ (p4))))
  (is eql 4 (len (as-field :note (p4))))
  (is eql 4 (len (structure-only (p4))))
  (is eql 4 (len (nudge 1/8 (as-field :note (p4)))))
  (is eql nil (len (pmap #'1+ (seq 1 2))))
  (is equal '(2 3 4 5) (mapcar #'fifth (evs (pmap #'1+ (p4)) 0 8 :cycle 4))))

(define-test fast-slow-scale-length
  :parent nami-patterns/tests
  (let ((f (fast 2 (p4))))
    (is eql 2 (len f))
    (is equal '(0 1/2 1 3/2) (onsets (evs f -4 8 :cycle 4)))
    (true (inside-length-p f)))
  (let ((s (slow 2 (p4))))
    (is eql 8 (len s))
    (is equal '(0 2 4 6) (onsets (evs s -4 16 :cycle 4))))
  (is eql 12 (len (slow 3 (p4))))
  (is eql 4/3 (len (fast 3 (p4))))
  (is eql 4 (len (fast 1 (p4)))))

(define-test shift-changes-length
  :parent nami-patterns/tests
  (let ((p (shift 1 (p4))))
    (is eql 5 (len p))
    (is equal '(1 2 3 4) (onsets (evs p -4 8 :cycle 4)))
    (true (inside-length-p p)))
  ;; A negative shift cuts the start.
  (let ((p (shift -1 (p4))))
    (is eql 3 (len p))
    (is evs= '((0 1 0 1 2) (1 2 1 2 3) (2 3 2 3 4)) (evs p -4 8 :cycle 4)))
  (let ((p (shift -1/2 (p4))))
    (is eql 7/2 (len p))
    (is evs= '((0 1/2 0 1/2 1) (1/2 3/2 1/2 3/2 2)) (evs p -4 3/2 :cycle 4))
    (true (inside-length-p p)))
  ;; No length left: silence.
  (dolist (amount '(-4 -5 -17/2))
    (let ((p (shift amount (p4))))
      (is eql nil (len p) "shift ~A" amount)
      (is equal '() (evs p -16 16 :cycle 4) "shift ~A" amount))))

(define-test patterned-amount-drops-length
  :parent nami-patterns/tests
  (is eql nil (len (fast (seq 1 2) (p4))))
  (is eql nil (len (slow (seq 1 2) (p4))))
  (is eql nil (len (shift (seq 0 1) (p4))))
  (is eql nil (len (ratchet (seq 1 2) (p4))))
  (is eql nil (len (segment (seq 1 2) (p4))))
  (is eql nil (len (off (seq 0 1) #'identity (p4))))
  (is eql nil (len (swing-by (seq 1/3 1/4) 4 (p4)))))

(defun keepers ()
  "Every other one-pattern transformation, applied to a 4-beat phrase."
  (let ((p (p4))
        (f (phrase (seq (fields :n 1) (fields :n 2)) 4))
        (add10 (lambda (q) (!+! q 10))))
    (list (list 'rev (rev p))
          (list 'every-n (every-n 2 (lambda (q) (slow 2 q)) p))
          (list 'when-cycle (when-cycle #'oddp (lambda (q) (shift 3 q)) p))
          (list 'whenmod (whenmod 2 1 #'rev p))
          (list 'superimpose (superimpose (lambda (q) (shift 1 q)) p))
          (list 'off (off 1 add10 p))
          (list 'ratchet (ratchet 2 p))
          (list 'linger (linger 1/4 p))
          (list 'within (within 0 1/2 (lambda (q) (shift 1 q)) p))
          (list 'swing-by (swing-by 1/3 4 p))
          (list 'nudge (nudge 1/8 f))
          (list 'degrade-by (degrade-by 1/2 p))
          (list 'undegrade-by (undegrade-by 1/2 p))
          (list 'sometimes-by (sometimes-by 1/2 add10 p))
          (list 'sometimes (sometimes add10 p))
          (list 'often (often add10 p))
          (list 'rarely (rarely add10 p))
          (list 'almost-never (almost-never add10 p))
          (list 'almost-always (almost-always add10 p))
          (list 'some-cycles-by (some-cycles-by 1/2 add10 p))
          (list 'segment (segment 3 (phrase saw 4)))
          (list 'range (range 1 2 p))
          (list 'range-patterned (range (seq 1 2) 3 p))
          (list 'expand-tuples (expand-tuples (phrase (per-cycle (tuple 1 2)) 4)))
          (list 'pfilter (pfilter #'evenp p))
          (list 'pfilter-onsets (pfilter-onsets p))
          (list 'with-cycle (with-cycle 2 p))
          (list 'repeat-each-pass (repeat-each-pass p))
          (list 'counter (counter p))
          (list 'walk (walk p))
          (list 'markov (markov p '((:a :b) (:b :a))))
          (list 'unfold (unfold p 0 (lambda (s v r) (declare (ignore v r))
                                      (values s (1+ s)))))
          (list 'combine (combine #'+ p 1))
          (list 'merge-patterns (merge-patterns :left f (fields :amp 1)))
          (list 'pmin (pmin p 2))
          (list 'pmax (pmax p 2)))))

(define-test other-transformations-keep-length
  :parent nami-patterns/tests
  (loop for (name p) in (keepers)
        do (is eql 4 (len p) "~A keeps the length" name)
           (true (inside-length-p p) "~A's events lie inside the length" name)))

(define-test moved-events-are-clipped
  :parent nami-patterns/tests
  ;; off's copy of the last note, at 4 beats, is past the length.
  (is evs= '((0 1 0 1 1) (1 2 1 2 2) (1 2 1 2 11) (2 3 2 3 3) (2 3 2 3 12)
             (3 4 3 4 4) (3 4 3 4 13))
      (evs (off 1 (lambda (q) (!+! q 10)) (p4)) -4 8 :cycle 4))
  ;; every-n's slowed copy is cut at the length.
  (is evs= '((0 2 0 2 1) (2 4 2 4 2))
      (evs (every-n 1 (lambda (q) (slow 2 q)) (p4)) -4 8 :cycle 4)))

;;; Bar-by-bar functions on a phrase (design doc, "Bar-by-bar functions stay
;;; bar by bar on a phrase").

(defun two-bars ()
  "A two-bar (8-beat) phrase: 1 2 in bar 0, 3 4 in bar 1."
  (phrase (slow 2 (seq 1 2 3 4)) 8))

(defun bar-values (p from to)
  "The values of P's events over [FROM, TO), by onset."
  (mapcar #'event-value
          (sort (query p from to) #'< :key #'event-part-start)))

(define-test palindrome-on-a-phrase
  :parent nami-patterns/tests
  (let ((p (palindrome (two-bars))))
    (is eql 16 (len p))
    (is equal '(1 2 3 4 4 3 2 1) (bar-values p 0 16))
    (is equal '(1 2 3 4 4 3 2 1) (bar-values p -8 24))
    (true (inside-length-p p)))
  ;; An endless pattern stays per cycle.
  (is equal '(1 2 2 1 1 2) (bar-values (palindrome (seq 1 2)) 0 12)))

(define-test cycle-choosers-see-bars
  :parent nami-patterns/tests
  (flet ((check (name p expected)
           (is eql 8 (len p) "~A keeps the length" name)
           (is equal expected (bar-values p 0 16) "~A works bar by bar" name)
           (true (inside-length-p p) "~A stays inside the length" name)))
    (check 'every-n (every-n 2 #'rev (two-bars)) '(2 1 3 4))
    (check 'whenmod (whenmod 2 1 #'rev (two-bars)) '(1 2 4 3))
    (check 'when-cycle (when-cycle #'oddp #'rev (two-bars)) '(1 2 4 3))
    (check 'within (within 0 1/2 #'rev (two-bars)) '(2 2 4 4))
    (check 'some-cycles-by (some-cycles-by 1 #'rev (two-bars)) '(2 1 4 3)))
  ;; rotate-each (positive/negative) and chunk on a phrase of length L play once per step -> |n| * L.
  (let* ((p (phrase (seq 1 2 3 4) 4))
         (ip (rotate-each 4 p))
         (ibp (rotate-each -4 p))
         (cp (chunk 4 (lambda (q) (!+! q 10)) p)))
    (is eql 16 (len ip))
    (is eql 16 (len ibp))
    (is eql 16 (len cp))
    (true (inside-length-p ip))
    (true (inside-length-p ibp))
    (true (inside-length-p cp))
    (is equal '(1 2 3 4 2 3 4 1 3 4 1 2 4 1 2 3) (bar-values ip 0 16))
    (is equal '(1 2 3 4 4 1 2 3 3 4 1 2 2 3 4 1) (bar-values ibp 0 16))
    (is equal '(11 2 3 4 1 12 3 4 1 2 13 4 1 2 3 14) (bar-values cp 0 16)))
  ;; The function sees an endless view: it is not a phrase.
  (let (seen)
    (every-n 1 (lambda (q) (setf seen (len q)) q) (two-bars))
    (is eql nil seen)))
