(in-package #:nami-patterns/tests)

(defun wholes (events)
  (mapcar (lambda (e) (list (first e) (second e))) events))

(defun error-position-of (thunk condition)
  (handler-case (progn (funcall thunk) :no-error)
    (condition (c) (if (typep c condition) (error-position c) c))))

(defun euclid-string (k n &rest args)
  "The onsets of (euclid k n ...) as an x/. string of n steps."
  (let ((on (mapcar #'first (evs (apply #'euclid k n args) 0 1)))
        (s (make-string n :initial-element #\.)))
    (dolist (o on s) (setf (char s (* o n)) #\x))))

(define-test steps-basic
  :parent nami-patterns/tests
  (is evs= '((0 1/2 0 1/2 :x) (1/2 3/4 1/2 3/4 :x))
      (evs (steps "x-x_") 0 1)))

(define-test steps-bars-and-spaces
  :parent nami-patterns/tests
  (is evs= '((0 1/4 0 1/4 :x) (1/4 3/8 1/4 3/8 :x)
             (1/2 7/8 1/2 7/8 :x) (7/8 1 7/8 1 :x))
      (evs (steps "x-x_ |x--x") 0 1)))

(define-test steps-groups
  :parent nami-patterns/tests
  (is equal '((0 1/2) (1/2 3/4) (3/4 1)) (wholes (evs (steps "x(xx)") 0 1)))
  (is equal '((0 1/4) (1/4 1/2)) (wholes (evs (steps "(xx)-") 0 1)))
  (is equal '((1/2 1)) (wholes (evs (steps "-x") 0 1)))
  ;; a tie inside a group extends within the group
  (is equal '((0 1/2) (1/2 1)) (wholes (evs (steps "x(x-)") 0 1))))

(define-test steps-values
  :parent nami-patterns/tests
  (is equal '(1 2 3/4 :o) (mapcar #'fifth (evs (steps "1 2 3/4 o") 0 1)))
  (is equal '(12) (mapcar #'fifth (evs (steps "12") 0 1))))

(define-test steps-length
  :parent nami-patterns/tests
  (is = 2 (phrase-length (steps "x-x_" :length 2)))
  (dolist (cycle '(1 7/2 4))
    (is equal '((0 1) (1 3/2))
        (wholes (evs (steps "x-x_" :length 2) 0 2 :cycle cycle)))))

(define-test steps-errors
  :parent nami-patterns/tests
  (is eql 1 (error-position-of (lambda () (steps "x(x")) 'step-string-error))
  (is eql 0 (error-position-of (lambda () (steps ")")) 'step-string-error))
  (is eql 1 (error-position-of (lambda () (steps "x((x)")) 'step-string-error))
  (is evs= '() (evs (steps "") 0 1))
  ;; a zero-width span must not error (internal protocol)
  (finish (nami-patterns::%query (steps "x-x") 1/2 1/2 (make-context)
                                 (lambda (&rest args) (declare (ignore args))))))

(define-test tree-basic
  :parent nami-patterns/tests
  (is equal '((0 1/4) (1/4 1/2) (1/2 2/3) (2/3 5/6) (5/6 1))
      (wholes (evs (rhythm-tree '(1 1 (2 (1 1 1)))) 0 1)))
  (is equal '((0 1/4) (1/2 1)) (wholes (evs (rhythm-tree '(1 -1 2)) 0 1)))
  (is equal '((0 1/2) (1/2 1))
      (wholes (evs (rhythm-tree '(1 (:tie 1) 2)) 0 1))))

(define-test tree-meta
  :parent nami-patterns/tests
  (is equal '(1 2) (rhythm-tree-of (rhythm-tree '(1 2))))
  (let ((p (rhythm-tree '(1 2) :length 3)))
    (is equal '(1 2) (rhythm-tree-of p))
    (is = 3 (phrase-length p))
    (is equal '((0 1) (1 3)) (wholes (evs p 0 3)))))

(define-test tree-errors
  :parent nami-patterns/tests
  (fail (rhythm-tree '(0 1)) 'rhythm-tree-error)
  (fail (rhythm-tree '(1.5)) 'rhythm-tree-error)
  (fail (rhythm-tree '((:tie 1) 1)) 'rhythm-tree-error)
  (is equal '(2 1)
      (error-position-of (lambda () (rhythm-tree '(1 1 (2 (1 0))))) 'rhythm-tree-error))
  (is equal '(0)
      (error-position-of (lambda () (rhythm-tree '(0 1))) 'rhythm-tree-error)))

(define-test euclid-tidal
  :parent nami-patterns/tests
  (is string= "x..x..x." (euclid-string 3 8))
  (is string= "x.xx.xx." (euclid-string 5 8))
  (is string= "x.x.." (euclid-string 2 5))
  (is string= "x.x.x.." (euclid-string 3 7))
  (is string= "x..x.x..x.x." (euclid-string 5 12))
  (is string= "x..x.x.x..x.x.x." (euclid-string 7 16))
  (is string= "x..x..x..x..x..." (euclid-string 5 16)))

(define-test euclid-rotate-invert
  :parent nami-patterns/tests
  (is equal '(1/8 1/2 3/4) (mapcar #'first (evs (euclid 3 8 :rotate 2) 0 1)))
  (is equal '(1/8 1/4 1/2 5/8 7/8) (mapcar #'first (evs (euclid -3 8) 0 1)))
  (is equal '() (evs (euclid 0 8) 0 1))
  (fail (euclid 9 8) 'pattern-error)
  (fail (euclid 1 0) 'pattern-error)
  (is equal '(:k :k) (mapcar #'fifth (evs (euclid 2 4 :value :k) 0 1))))

(define-test rhythm-at-cycle-7/2
  :parent nami-patterns/tests
  (is equal '((0 7/4) (7/4 21/8)) (wholes (evs (steps "x-x_") 0 7/2 :cycle 7/2))))

(define-test rhythm-split-consistency
  :parent nami-patterns/tests
  (dolist (cycle '(1 7/2))
    (dolist (p (list (steps "x-x_ (xx)") (rhythm-tree '(1 -1 (2 (1 1 1))))
                     (euclid 5 8) (steps "x-x_" :length 2)))
      (true (split-consistent-p p 0 3 7/5 :cycle cycle))
      (true (split-consistent-p p 1/3 5/2 17/12 :cycle cycle)))))

(define-test euclid-notes-are-empty-fields
  :parent nami-patterns/tests
  (let ((events (query (!> (euclid 3 8) (fields :freq 48)) 0 4)))
    (is equal '(0 3/2 3) (mapcar #'event-whole-start events))
    (is = 3 (length events))
    (dolist (e events)
      (true (value= (fields :freq 48) (event-value e)))))
  (true (value= (fields) (event-value (first (query (euclid 3 8) 0 1)))))
  (is equal '(:hit :hit) (mapcar #'event-value (query (euclid 2 4 :value :hit) 0 4))))

(define-test rhythm-tree-notes-are-empty-fields
  :parent nami-patterns/tests
  (let ((events (query (!> (rhythm-tree '(1 -1 2)) (fields :freq 48)) 0 4)))
    (is equal '(0 2) (mapcar #'event-whole-start events))
    (dolist (e events)
      (true (value= (fields :freq 48) (event-value e)))))
  (true (value= (fields) (event-value (first (query (rhythm-tree '(1)) 0 1)))))
  (is equal '(:hit) (mapcar #'event-value (query (rhythm-tree '(1) :value :hit) 0 1))))

(define-test steps-notes-stay-x-and-do-not-merge
  :parent nami-patterns/tests
  (is equal '(:x :x) (mapcar #'event-value (query (steps "x _ x") 0 4)))
  (let ((c (handler-case (query (!> (steps "x _ x") (fields :freq 48)) 0 4)
             (fields-error (c) c))))
    (true (typep c 'fields-error))
    (true (search "structure-only" (princ-to-string c)))))
