(in-package #:nami-patterns/tests)

(defun onsets (events)
  "The whole starts of the events that are onsets."
  (loop for e in events
        when (and (first e) (eql (first e) (third e)))
          collect (first e)))

(define-test seq-thirds
  :parent nami-patterns/tests
  (is evs= '((0 1/3 0 1/3 :a) (1/3 2/3 1/3 2/3 :b) (2/3 1 2/3 1 :c))
      (evs (seq :a :b :c) 0 1)))

(define-test seq-at-cycle-7/2
  :parent nami-patterns/tests
  (is equal '(0 7/8 7/4 21/8)
      (onsets (evs (seq :a :b :c :d) 0 7/2 :cycle 7/2))))

(define-test seq-nested
  :parent nami-patterns/tests
  (is evs= '((0 1/2 0 1/2 :a) (1/2 3/4 1/2 3/4 :b) (3/4 1 3/4 1 :c))
      (evs (seq :a (seq :b :c)) 0 1)))

(define-test seq-edges
  :parent nami-patterns/tests
  (is evs= '() (evs (seq) 0 1))
  (is evs= '((0 1 0 1 :a)) (evs (seq :a) 0 1))
  ;; a whole extending past its slot keeps its mapped extent, the part is clipped
  (is evs= '((-1/4 1/4 0 1/4 :a) (1/4 3/4 1/4 1/2 :a) (1/2 1 1/2 1 :b))
      (evs (seq (shift 1/2 :a) :b) 0 1)))

(define-test cat-tidal-indexing
  :parent nami-patterns/tests
  (is evs= '((0 1 0 1 0) (1 2 1 2 0) (2 3 2 3 1) (3 4 3 4 1))
      (evs (cat (cycle-number) (cycle-number)) 0 4)))

(define-test cat-alternates
  :parent nami-patterns/tests
  (is equal '(:a :b :a) (mapcar #'fifth (evs (cat :a :b) 0 3)))
  (is equal '(:b :a) (mapcar #'fifth (evs (cat :a :b) -1 1))))

(define-test timecat-weights
  :parent nami-patterns/tests
  (is evs= '((0 1/4 0 1/4 :a) (1/4 1 1/4 1 :b))
      (evs (timecat 1 :a 3 :b) 0 1))
  (fail (timecat 1 :a 2) 'pattern-error)
  (fail (timecat 0 :a 1 :b) 'bad-span)
  (fail (timecat 1.5 :a) 'time-not-rational))

(define-test stack-order
  :parent nami-patterns/tests
  (is evs= '((0 1 0 1 :a) (0 1/2 0 1/2 :b) (1/2 1 1/2 1 :c))
      (evs (stack :a (seq :b :c)) 0 1))
  (is evs= '() (evs (stack) 0 1)))

(define-test phrase-bounds
  :parent nami-patterns/tests
  (is evs= '((0 1/2 0 1/2 :a) (1/2 1 1/2 1 :b) (1 3/2 1 3/2 :a))
      (evs (phrase (seq :a :b) 3/2) -1 3))
  (is evs= '((0 1 1/2 1 :a)) (evs (phrase (per-cycle :a) 1) 1/2 5 :cycle 2))
  (is eql 3/2 (phrase-length (phrase (seq :a :b) 3/2)))
  (true (pattern-p (phrase :a 1)))
  (fail (phrase :a 0) 'bad-span)
  (fail (phrase :a 1.5) 'time-not-rational))

(define-test phrase-clips-whole
  :parent nami-patterns/tests
  (is evs= '((0 1/2 1/4 1/2 :a))
      (evs (phrase (shift -1/2 :a) 1/2) 1/4 1)))

(define-test then-par-fit
  :parent nami-patterns/tests
  (let ((th (then (phrase :a 1) (phrase :b 2))))
    (is eql 3 (phrase-length th))
    (is evs= '((0 1 0 1 :a) (1 2 1 2 :b) (2 3 2 3 :b)) (evs th 0 3)))
  (is eql 2 (phrase-length (par (phrase :a 1) (phrase :b 2))))
  (is evs= '((0 1 0 1 :a) (0 1 0 1 :b) (1 2 1 2 :b))
      (evs (par (phrase :a 1) (phrase :b 2)) 0 2))
  (let ((f (fit 4 (phrase (seq :a :b) 2))))
    (is eql 4 (phrase-length f))
    (is equal '(0 1 2 3) (onsets (evs f 0 4)))))

(define-test phrase-functions-reject-non-phrases
  :parent nami-patterns/tests
  (fail (then (phrase :a 1) (per-cycle :b)) 'pattern-error)
  (fail (par :a (phrase :b 1)) 'pattern-error)
  (fail (fit 2 (per-cycle :a)) 'pattern-error)
  (fail (loop-phrase (per-cycle :a)) 'pattern-error)
  (fail (phrase-length 3) 'pattern-error)
  (fail (then) 'pattern-error))

(define-test loop-phrase-repeats
  :parent nami-patterns/tests
  (is equal '(-3/4 -1/4 0 1/2 3/4 5/4)
      (onsets (evs (loop-phrase (then (phrase :a 1/2) (phrase :b 1/4)))
                   -3/4 3/2))))

(define-test far-future-exact
  :parent nami-patterns/tests
  (let ((es (evs (fast 13 (seq :a :b :c :d :e :f :g)) 1000000 1000001)))
    (is = 91 (length es))
    (true (every (lambda (e)
                   (every (lambda (x) (and (rationalp x) (zerop (mod 91 (denominator x)))))
                          (subseq e 0 4)))
                 es))))

(define-test seq-cat-do-events-match-query
  :parent nami-patterns/tests
  (dolist (cycle '(1 7/2))
    (dolist (p (list (seq :a (seq :b :c) (stack :d :e)) (cat :a (seq :b :c) :d)
                     (stack (seq :a :b) (cat :c :d))
                     (seq (slow 2 :a) :b)
                     (seq (shift 1/3 :a) :b)
                     (timecat 1 (shift 1/7 :a) 2 :b)))
      (let ((via-do '()))
        (do-events ((e) p 0 5 (make-context :cycle cycle))
          (push (list (event-whole-start e) (event-whole-end e)
                      (event-part-start e) (event-part-end e) (event-value e))
                via-do))
        (is evs= (evs p 0 5 :cycle cycle) (nreverse via-do))))))

(define-test split-consistency
  :parent nami-patterns/tests
  (dolist (cycle '(1 7/2))
    (dolist (p (list (seq :a :b :c)
                     (seq :a (seq :b :c))
                     (seq (shift 1/3 :a) :b)
                     (cat (cycle-number) :b (seq :c :d))
                     (timecat 1 :a 3 :b)
                     (stack :a (seq :b :c))
                     (loop-phrase (then (phrase :a 1/2) (phrase :b 1/4)))))
      (true (split-consistent-p p 0 7 5/7 :cycle cycle))
      (true (split-consistent-p p -3 5 5/7 :cycle cycle)))))
