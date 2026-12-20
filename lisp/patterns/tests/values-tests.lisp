(in-package #:nami-patterns/tests)

(define-test fields-basics
  :parent nami-patterns/tests
  (let ((f (fields :a 1 :b 2)))
    (is eql 2 (field f :b))
    (is eq :none (field f :z :none)))
  (fail (fields :a 1 :a 2) 'fields-error)
  (let ((m (merge-fields (fields :a 1 :b 2) (fields :b 3 :c 4))))
    (true (value= m (fields :a 1 :b 3 :c 4)))
    (is equal '(:a :b :c) (fields-keys m))))

(define-test value=-is-exact
  :parent nami-patterns/tests
  (false (value= 1 1.0))
  (true (value= 1/2 1/2))
  (true (value= (fields :a 1 :b 2) (fields :b 2 :a 1))))

(define-test tuple-wrap
  :parent nami-patterns/tests
  (is eql 2 (tuple-ref (tuple 1 2 3) 4)))

(define-test event-onset
  :parent nami-patterns/tests
  (false (event-onset-p (make-event :whole-start 0 :whole-end 1
                                    :part-start 1/2 :part-end 1 :value :x)))
  (true (event-onset-p (make-event :whole-start 0 :whole-end 1
                                   :part-start 0 :part-end 1/2 :value :x))))

;;; Lists play as chords, vectors stay one value (P1c Task 3)

(defun vals (pattern start end)
  (mapcar #'event-value (query pattern start end)))

(defun sorted-onsets (pattern start end)
  "Lists (ws we value) of PATTERN's events, sorted by onset, then value."
  (sort (mapcar (lambda (e) (list (event-whole-start e) (event-whole-end e)
                                  (event-value e)))
                (query pattern start end))
        (lambda (a b) (or (< (first a) (first b))
                          (and (= (first a) (first b)) (< (third a) (third b)))))))

(define-test list-is-a-tuple
  :parent nami-patterns/tests
  (true (value= (tuple 60 64 67)
                (event-value (first (query (per-cycle '(60 64 67)) 0 4)))))
  (true (tuple-p (field (fields :note '(60 64)) :note)))
  (true (value= (tuple 60 64) (field (fields :note '(60 64)) :note)))
  (true (tuple-p (field (map-fields (lambda (k v) (declare (ignore k v)) '(1 2))
                                    (fields :a 0))
                        :a)))
  (is equal '(60 64) (vals (expand-tuples (per-cycle '(60 64))) 0 4))
  (let ((vs (vals (pmap (lambda (v) (list v (+ v 7))) (seq 60 62)) 0 4)))
    (true (every #'tuple-p vs))
    (true (value= (tuple 62 69) (second vs))))
  (let ((v (event-value (first (query (per-cycle '((60 64) 67)) 0 4)))))
    (true (tuple-p v))
    (true (value= (tuple (tuple 60 64) 67) v)))
  (is eq nil (event-value (first (query (per-cycle nil) 0 4))))
  (true (value= (fields :a 1)
                (event-value (first (query (merge-patterns :left (fields :a 1) nil)
                                           0 4)))))
  (let ((v #(400 800)))
    (is eq v (event-value (first (query (per-cycle v) 0 4))))
    (is eq v (event-value (first (query (expand-tuples (per-cycle v)) 0 4))))))

(define-test list-in-other-callers
  :parent nami-patterns/tests
  (true (tuple-p (event-value (first (query (euclid 1 2 :value '(1 2)) 0 2)))))
  (true (every #'tuple-p (vals (choose '((1 2) (3 4))) 0 4)))
  (dolist (structure '(:both :left :right))
    (true (tuple-p (event-value (first (query (combine (lambda (a b) (list a b))
                                                       (per-cycle 1) (per-cycle 2)
                                                       :structure structure)
                                              0 1)))))))

(define-test list-with-patterns
  :parent nami-patterns/tests
  (true (evs= (evs (stack (seq 1 2) 3) 0 4)
              (evs (to-pattern (list (seq 1 2) 3)) 0 4)))
  (is equal '((0 4 60) (0 2 62) (2 4 64))
      (sorted-onsets (to-pattern (list 60 (seq 62 64))) 0 4))
  (is equal (sorted-onsets (expand-tuples (stack (per-cycle (tuple 60 64)) (seq 62 65))) 0 4)
      (sorted-onsets (expand-tuples (to-pattern (list 60 64 (seq 62 65)))) 0 4)))

(define-test check-value-examples
  :parent nami-patterns/tests
  ;; CHECK-VALUE is internal, so the doc-test runner skips its examples.
  (is eql 60 (nami-patterns::check-value 60))
  (is equal "#<TUPLE 60 64 67>" (prin1-to-string (nami-patterns::check-value '(60 64 67))))
  (is equal "#<TUPLE #<TUPLE 60 64> 67>" (prin1-to-string (nami-patterns::check-value '((60 64) 67))))
  (is eq nil (nami-patterns::check-value nil))
  (is equalp #(400 800) (nami-patterns::check-value #(400 800)))
  (fail (nami-patterns::check-value #'car) 'fields-error)
  (fail (nami-patterns::check-value (list* 1 2 3)) 'fields-error)
  (fail (nami-patterns::check-value (list 1 #'car)) 'fields-error))

(define-test pitch-values
  :parent nami-patterns/tests
  (true (value= (nami-scales:degree 2) (nami-scales:degree 2)))
  (false (value= (nami-scales:degree 2) (nami-scales:degree 3)))
  (true (value= (tuple (nami-scales:degree 0) :c4) (tuple (nami-scales:degree 0) :c4)))
  (is eq :c4 (event-value (first (query (per-cycle :c4) 0 4))))
  (true (value= (nami-scales:midi 60) (event-value (first (query (per-cycle (nami-scales:midi 60)) 0 4))))))
