;;;; Tests for src/combine.lisp.

(in-package #:nami-patterns/tests)

(defun values-of (p &optional (start 0) (end 1))
  (mapcar #'fifth (evs p start end)))

(defun values= (a b)
  (and (= (length a) (length b)) (every #'value= a b)))

(define-test left-structure
  :parent nami-patterns/tests
  ;; A combiner's list result is a tuple (P1c Task 3).
  (true (evs= (list (list 0 1/2 0 1/3 (tuple 1 10)) (list 0 1/2 1/3 1/2 (tuple 1 20))
                    (list 1/2 1 1/2 2/3 (tuple 2 20)) (list 1/2 1 2/3 1 (tuple 2 30)))
              (evs (combine #'list (seq 1 2) (seq 10 20 30) :structure :left) 0 1))))

(define-test right-structure
  :parent nami-patterns/tests
  (true (evs= (list (list 0 1/3 0 1/3 (tuple 1 10)) (list 1/3 2/3 1/3 1/2 (tuple 1 20))
                    (list 1/3 2/3 1/2 2/3 (tuple 2 20)) (list 2/3 1 2/3 1 (tuple 2 30)))
              (evs (combine #'list (seq 1 2) (seq 10 20 30) :structure :right) 0 1))))

(define-test both-structure
  :parent nami-patterns/tests
  (is equal '((0 1/3 0 1/3 11) (1/3 1/2 1/3 1/2 21)
              (1/2 2/3 1/2 2/3 22) (2/3 1 2/3 1 32))
      (evs (!+! (seq 1 2) (seq 10 20 30)) 0 1)))

(define-test merge-fields-left
  :parent nami-patterns/tests
  (let ((es (evs (!> (seq (fields :s :bd) (fields :s :sn)) (fields :freq 440)) 0 1)))
    (is = 2 (length es))
    (is equal '(0 1/2 0 1/2) (subseq (first es) 0 4))
    (is equal '(1/2 1 1/2 1) (subseq (second es) 0 4))
    (true (value= (fields :s :bd :freq 440) (fifth (first es))))
    (true (value= (fields :s :sn :freq 440) (fifth (second es)))))
  (true (value= (fields :a 2)
                (first (values-of (!> (fields :a 1) (fields :a 2))))))
  (true (value= (fields :a 1 :b 2)
                (first (values-of (!> nil (fields :a 1) (fields :b 2))))))
  (true (value= (fields :a 1)
                (first (values-of (merge-patterns :both (fields :a 1) nil))))))

(define-test merge-rejects-non-fields
  :parent nami-patterns/tests
  (fail (query (!> :x (fields :a 1)) 0 1) 'fields-error)
  (fail (query (!> (fields :a 1) 3) 0 1) 'fields-error))

(define-test arithmetic-on-numbers
  :parent nami-patterns/tests
  (is equal '(7) (values-of (!+! 3 4)))
  (is equal '(-1) (values-of (!-! 3 4)))
  (is equal '(12) (values-of (!*! 3 4)))
  (is equal '(3/4) (values-of (!/! 3 4)))
  (is equal '(3) (values-of (pmin 3 4)))
  (is equal '(4) (values-of (pmax 3 4)))
  (is equal '(5 2) (values-of (pmin (seq 5 2) 9 :structure :left)))
  (fail (query (!+! :a 1) 0 1) 'fields-error))

(define-test arithmetic-on-fields
  :parent nami-patterns/tests
  (true (value= (fields :n 11 :s :bd)
                (first (values-of (!+! (fields :n 1 :s :bd) (fields :n 10))))))
  (true (value= (fields :n 1 :s :bd :x 2)
                (first (values-of (!*! (fields :n 1 :s :bd) (fields :n 1 :x 2))))))
  (true (value= (fields :amp 1 :s :bd)
                (first (values-of (!*! (fields :amp 1/2 :s :bd) 2)))))
  (true (value= (fields :amp 3/2 :s :bd)
                (first (values-of (!-! 2 (fields :amp 1/2 :s :bd)))))))

(define-test tuple-broadcast
  :parent nami-patterns/tests
  (true (value= (tuple 60 76 84)
                (first (values-of (!+! (tuple 60 64) (tuple 0 12 24))))))
  (true (value= (tuple 72 76 79)
                (first (values-of (!+! (tuple 60 64 67) 12)))))
  (true (value= (tuple 72 76 79)
                (first (values-of (!+! 12 (tuple 60 64 67)))))))

(define-test expand-tuples
  :parent nami-patterns/tests
  (is equal '((0 1 0 1 60) (0 1 0 1 64) (0 1 0 1 67))
      (evs (expand-tuples (tuple 60 64 67)) 0 1))
  (true (values= (list (fields :note 60 :amp 1/10) (fields :note 64 :amp 1/5)
                       (fields :note 67 :amp 1/10))
                 (values-of (expand-tuples (fields :note (tuple 60 64 67)
                                                   :amp (tuple 1/10 1/5))))))
  (is equal '(1 2 3 4)
      (values-of (expand-tuples (seq (tuple 1 (tuple 2 3)) 4)))))

(define-test as-field-and-structure
  :parent nami-patterns/tests
  (true (values= (list (fields :s :bd) (fields :s :sn))
                 (values-of (as-field :s (seq :bd :sn)))))
  (let ((es (evs (structure-only (seq :a :b)) 0 1)))
    (is = 2 (length es))
    (true (every (lambda (e) (value= (fields) (fifth e))) es))
    (is equal '((0 1/2 0 1/2) (1/2 1 1/2 1))
        (mapcar (lambda (e) (subseq e 0 4)) es))))

(define-test continuous-sides
  :parent nami-patterns/tests
  ;; a continuous event has no whole; :both takes the other side's whole
  (let ((cont (make-pattern (lambda (start end ctx emit)
                              (declare (ignore ctx))
                              (funcall emit nil nil start end 5)))))
    (is equal '((0 1 0 1 6)) (evs (!+! (per-cycle 1) cont) 0 1))
    (is equal '((nil nil 0 1 6)) (evs (!+ cont 1) 0 1))
    (is equal '((0 1 0 1 6)) (evs (+! cont 1) 0 1))))

(define-test combine-split-consistency
  :parent nami-patterns/tests
  (dolist (cycle '(1 7/2))
    (dolist (structure '(:left :right :both))
      (let ((p (combine (lambda (x y) (+ (* 100 x) y)) (seq 1 2) (seq 10 20 30) :structure structure)))
        (true (split-consistent-p p 0 1 2/5 :cycle cycle))
        (true (split-consistent-p p 0 3 4/3 :cycle cycle))
        (true (split-consistent-p p -2 4 5/7 :cycle cycle))))))

(define-test combine-do-events-matches-query
  :parent nami-patterns/tests
  ;; b's events overlap several of a's events, and the other way round
  (dolist (cycle '(1 7/2))
    (dolist (structure '(:left :right :both))
      (let ((p (combine (lambda (x y) (+ (* 100 x) y)) (seq 1 (seq 2 3) 4) (seq 10 20 30 40 50) :structure structure))
            (ctx (make-context :cycle cycle))
            (from-do '()))
        (do-events ((e) p 0 2 ctx)
          (push (list (event-whole-start e) (event-whole-end e)
                      (event-part-start e) (event-part-end e) (event-value e))
                from-do))
        (true (evs= (evs p 0 2 :cycle cycle) (nreverse from-do)))))))

;;; The ! operators

(defun events= (a b)
  (and (= (length a) (length b))
       (every (lambda (x y) (and (equal (subseq x 0 4) (subseq y 0 4))
                                 (value= (fifth x) (fifth y))))
              a b)))

(define-test bang-structure
  :parent nami-patterns/tests
  (let ((a (seq 1 2)) (b (seq 10 20 30)))
    (flet ((same (op structure)
             (is equal
                 (evs (combine #'+ a b :structure structure) 0 4)
                 (evs (funcall op a b) 0 4))))
      (same '!+ :left)
      (same '+! :right)
      (same '!+! :both))
    (is equal '((0 1/2 0 1/3 11) (0 1/2 1/3 1/2 21)
              (1/2 1 1/2 2/3 22) (1/2 1 2/3 1 32))
        (evs (!+ a b) 0 1))))

(define-test bang-merges
  :parent nami-patterns/tests
  (let ((a (fields :a 1)) (b (fields :a 2)))
    (true (value= (fields :a 2) (first (values-of (!> a b)))))
    (true (value= (fields :a 1) (first (values-of (!< a b)))))
    (true (value= (fields :a 2) (first (values-of (>! a b)))))
    (true (value= (fields :a 1) (first (values-of (<! a b)))))
    (true (value= (fields :a 2) (first (values-of (!>! a b)))))
    (true (value= (fields :a 1) (first (values-of (!<! a b))))))
  ;; fields merge, not replace
  (true (value= (fields :a 1 :b 3)
                (first (values-of (!> (fields :a 1) (fields :b 3))))))
  (true (value= (fields :a 1 :b 3)
                (first (values-of (!< (fields :b 3) (fields :a 1))))))
  ;; the structure side
  (let ((l (seq (fields :a 1) (fields :a 2))) (r (seq (fields :b 1) (fields :b 2) (fields :b 3))))
    (true (events= (evs (merge-patterns :left l r) 0 1) (evs (!> l r) 0 1)))
    (true (events= (evs (merge-patterns :right l r) 0 1) (evs (>! l r) 0 1)))
    (true (events= (evs (merge-patterns :both l r) 0 1) (evs (!>! l r) 0 1)))
    (is equal (mapcar (lambda (e) (subseq e 0 4)) (evs (!< l r) 0 1))
        (mapcar (lambda (e) (subseq e 0 4)) (evs (!> l r) 0 1)))
    (is equal (mapcar (lambda (e) (subseq e 0 4)) (evs (<! l r) 0 1))
        (mapcar (lambda (e) (subseq e 0 4)) (evs (>! l r) 0 1)))
    (is equal (mapcar (lambda (e) (subseq e 0 4)) (evs (!<! l r) 0 1))
        (mapcar (lambda (e) (subseq e 0 4)) (evs (!>! l r) 0 1)))))

;; keys on both sides, several events: the left side must win on :a
(define-test bang-left-wins
  :parent nami-patterns/tests
  (let ((l (seq (fields :a 1 :b 1) (fields :a 2 :b 2)))
        (r (seq (fields :a 10 :c 3) (fields :a 20 :c 4) (fields :a 30 :c 5))))
    (flet ((check (expected pattern)
             (let ((es (evs pattern 0 1)))
               (is = (length expected) (length es))
               (loop for (ws we ps pe v) in expected
                     for e in es
                     do (is equal (list ws we ps pe) (subseq e 0 4))
                        (true (value= v (fifth e)))))))
      (check (list (list 0 1/2 0 1/3 (fields :a 1 :b 1 :c 3))
                   (list 0 1/2 1/3 1/2 (fields :a 1 :b 1 :c 4))
                   (list 1/2 1 1/2 2/3 (fields :a 2 :b 2 :c 4))
                   (list 1/2 1 2/3 1 (fields :a 2 :b 2 :c 5)))
             (!< l r))
      (check (list (list 0 1/3 0 1/3 (fields :a 1 :b 1 :c 3))
                   (list 1/3 2/3 1/3 1/2 (fields :a 1 :b 1 :c 4))
                   (list 1/3 2/3 1/2 2/3 (fields :a 2 :b 2 :c 4))
                   (list 2/3 1 2/3 1 (fields :a 2 :b 2 :c 5)))
             (<! l r))
      (check (list (list 0 1/3 0 1/3 (fields :a 1 :b 1 :c 3))
                   (list 1/3 1/2 1/3 1/2 (fields :a 1 :b 1 :c 4))
                   (list 1/2 2/3 1/2 2/3 (fields :a 2 :b 2 :c 4))
                   (list 2/3 1 2/3 1 (fields :a 2 :b 2 :c 5)))
             (!<! l r))
      ;; and the right side wins on :a for the mirror operators
      (check (list (list 0 1/2 0 1/3 (fields :a 10 :b 1 :c 3))
                   (list 0 1/2 1/3 1/2 (fields :a 20 :b 1 :c 4))
                   (list 1/2 1 1/2 2/3 (fields :a 20 :b 2 :c 4))
                   (list 1/2 1 2/3 1 (fields :a 30 :b 2 :c 5)))
             (!> l r)))))

(define-test bang-arithmetic-family
  :parent nami-patterns/tests
  (is equal '(3 1) (values-of (!% (seq 7 9) 4) 0 1))
  (is equal '(11) (values-of (!+! 1 10)))
  (is equal '(-9) (values-of (!-! 1 10)))
  (is equal '(10) (values-of (!*! 1 10)))
  (is equal '(1/10) (values-of (!/! 1 10)))
  (is equal '(1) (values-of (!%! 1 10)))
  (is equal '(-9) (values-of (-! 1 10)))
  (is equal '(-9) (values-of (!- 1 10)))
  (is equal '(10) (values-of (*! 1 10)))
  (is equal '(10) (values-of (!* 1 10)))
  (is equal '(1/10) (values-of (/! 1 10)))
  (is equal '(1/10) (values-of (!/ 1 10)))
  (is equal '(1) (values-of (%! 1 10)))
  (is equal '(1) (values-of (!% 1 10))))

(define-test bang-fold
  :parent nami-patterns/tests
  (is equal
      (evs (!+ (!+ 1 (seq 10 20)) 100) 0 4)
      (evs (!+ 1 (seq 10 20) 100) 0 4))
  (is equal
      (evs (+! (+! 1 (seq 10 20)) 100) 0 4)
      (evs (+! 1 (seq 10 20) 100) 0 4))
  (is equal
      (evs (!+! (!+! 1 (seq 10 20)) 100) 0 4)
      (evs (!+! 1 (seq 10 20) 100) 0 4))
  (is equal '(111 121) (values-of (!+ 1 (seq 10 20) 100)))
  (true (value= (fields :a 1 :b 2 :c 3)
                (first (values-of (!> (fields :a 1) (fields :b 2) (fields :c 3)))))))

(define-test bang-arity
  :parent nami-patterns/tests
  (fail (!+ 1) 'pattern-error)
  (fail (!>) 'pattern-error)
  (fail (+!) 'pattern-error)
  (fail (!>! (fields :a 1)) 'pattern-error))

(define-test old-operators-removed
  :parent nami-patterns/tests
  (dolist (name '("<>" "P+" "P-" "P*" "P/"))
    (multiple-value-bind (sym status) (find-symbol name :nami-patterns)
      (declare (ignore sym))
      (false (eq status :external)))))

(define-test pitch-arithmetic-in-patterns
  :parent nami-patterns/tests
  (flet ((vals (p) (mapcar #'event-value (query p 0 4))))
    (let ((r (vals (!+ (seq (nami-scales:degree 0) (nami-scales:degree 2)) 2))))
      (true (value= (nami-scales:degree 2) (first r)))
      (true (value= (nami-scales:degree 4) (second r))))
    (true (value= (nami-scales:degree 1) (first (vals (+! 1 (nami-scales:degree 0))))))
    (true (value= (nami-scales:midi 58) (first (vals (!- (nami-scales:midi 60) 2)))))
    (let ((chord (first (vals (!+ (list (nami-scales:degree 0) (nami-scales:degree 2)) 1)))))
      (true (value= (tuple (nami-scales:degree 1) (nami-scales:degree 3)) chord)))
    (fail (vals (!+ :c4 1)) 'fields-error)
    (fail (vals (!* (nami-scales:degree 1) 2)) 'fields-error)
    (fail (vals (-! 1 (nami-scales:degree 0))) 'fields-error)
    (fail (vals (!+ (nami-scales:degree 0) (nami-scales:degree 1))) 'fields-error)
    (fail (vals (!+ (nami-scales:hz 300) 1)) 'fields-error)))
