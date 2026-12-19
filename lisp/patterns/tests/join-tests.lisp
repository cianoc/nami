;;;; Tests for src/join.lisp.

(in-package #:nami-patterns/tests)

(define-test patterned-fast
  :parent nami-patterns/tests
  (is equal '((0 1/2 0 1/2 :a) (1/2 3/4 1/2 3/4 :a) (3/4 1 3/4 1 :b))
      (evs (fast (seq 1 2) (seq :a :b)) 0 1)))

(define-test patterned-slow-and-shift
  :parent nami-patterns/tests
  (is equal '((0 1 0 1 :a) (1 2 1 2 :b))
      (evs (slow (per-cycle 2) (seq :a :b)) 0 2))
  (is equal '((-1/2 1/2 0 1/2 :a) (1/2 3/2 1/2 1 :a))
      (evs (shift (seq 1/2 1/2) :a) 0 1))
  (fail (evs (fast (seq 0.5) :a) 0 1) 'time-not-rational))

(define-test squeeze
  :parent nami-patterns/tests
  (is equal '((0 1/4 0 1/4 :a) (1/4 1/2 1/4 1/2 :b) (1/2 1 1/2 1 :c))
      (evs (pflatmap (seq 1 2) (lambda (n) (if (= n 1) (seq :a :b) :c)) :mode :squeeze)
           0 1)))

(define-test outer-keeps-outer-wholes
  :parent nami-patterns/tests
  (is equal '((0 1/2 0 1/2 :a) (1/2 1 1/2 1 :b))
      (evs (pflatmap (seq 1 2) (lambda (n) (declare (ignore n)) (seq :a :b)) :mode :outer)
           0 1)))

(define-test inner-keeps-inner-wholes
  :parent nami-patterns/tests
  (is equal '((0 2 0 1 :a))
      (evs (pflatmap (per-cycle 1) (lambda (n) (declare (ignore n)) (slow 2 :a)) :mode :inner)
           0 1)))

(define-test mix-intersects-wholes
  :parent nami-patterns/tests
  (is equal '((0 1/2 0 1/2 :a) (1/2 1 1/2 1 :a))
      (evs (pflatmap (seq 1 2) (lambda (n) (declare (ignore n)) (slow 2 :a)) :mode :mix)
           0 1)))

(define-test join-flattens
  :parent nami-patterns/tests
  ;; the inner patterns' wholes are whole cycles, cut by the outer parts
  (is equal '((0 1 0 1/2 :a) (0 1 1/2 1 :b))
      (evs (join (pmap #'per-cycle (seq :a :b))) 0 1))
  (is equal '((0 1/2 0 1/2 :a) (1/2 1 1/2 1 :b))
      (evs (join (pmap #'per-cycle (seq :a :b)) :mode :squeeze) 0 1)))

(define-test pflatmap-rejects-functions-as-values
  :parent nami-patterns/tests
  (dolist (mode '(:inner :outer :squeeze :mix))
    (fail (evs (pflatmap (per-cycle 1) (lambda (n) (declare (ignore n)) #'identity) :mode mode) 0 1)
          'fields-error)))

(define-test join-split-consistency
  :parent nami-patterns/tests
  (dolist (cycle '(1 7/2))
    (dolist (p (list (fast (seq 1 2) (seq :a :b))
                     (pflatmap (seq 1 2) (lambda (n) (if (= n 1) (seq :a :b) :c)) :mode :squeeze)
                     (pflatmap (seq 1 2) (lambda (n) (declare (ignore n)) (slow 2 :a)) :mode :mix)
                     (pflatmap (seq 1 2) (lambda (n) (declare (ignore n)) (seq :a :b)) :mode :outer)))
      (true (split-consistent-p p 0 1 2/5 :cycle cycle))
      (true (split-consistent-p p 0 3 4/3 :cycle cycle))
      (true (split-consistent-p p -2 4 5/7 :cycle cycle)))))

(defun midpoint-signal ()
  (make-pattern (lambda (start end ctx emit)
                  (declare (ignore ctx))
                  (funcall emit nil nil start end (/ (+ start end) 2)))))

(define-test outer-samples-signals-at-whole-start
  :parent nami-patterns/tests
  (let ((sig (midpoint-signal)))
    (is equal '((0 1/2 0 1/2 0) (1/2 1 1/2 1 1/2))
        (evs (pflatmap (seq 1 2) (lambda (n) (declare (ignore n)) sig) :mode :outer) 0 1))))

(define-test outer-inner-whole-starts-early-and-fragments
  :parent nami-patterns/tests
  (is equal '((0 1/2 0 1/2 :a) (1/2 1 1/2 1 :a))
      (evs (pflatmap (seq 1 2) (lambda (n) (declare (ignore n)) (slow 2 (seq :a :b)))
                 :mode :outer)
           0 1))
  (is equal '((0 1/2 1/4 1/2 :a) (1/2 1 1/2 3/4 :b))
      (evs (pflatmap (seq 1 2) (lambda (n) (declare (ignore n)) (seq :a :b :c)) :mode :outer)
           1/4 3/4)))

(define-test patterned-arguments-edge-values
  :parent nami-patterns/tests
  (is equal '((1/2 1 1/2 1 :b))
      (evs (fast (seq 0 1) (seq :a :b)) 0 1))
  (fail (evs (fast (seq 1 -1) :a) 0 1) 'bad-span)
  (fail (evs (shift (seq :a) :a) 0 1) 'time-not-rational))

(define-test squeeze-at-cycle-7/2
  :parent nami-patterns/tests
  (is equal '((0 7/8 0 7/8 :a) (7/8 7/4 7/8 7/4 :b) (7/4 7/2 7/4 7/2 :c))
      (evs (pflatmap (seq 1 2) (lambda (n) (if (= n 1) (seq :a :b) :c)) :mode :squeeze)
           0 7/2 :cycle 7/2)))
