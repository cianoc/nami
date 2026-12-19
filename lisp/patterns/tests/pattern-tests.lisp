(in-package #:nami-patterns/tests)

(define-test per-cycle-whole-cycles
  :parent nami-patterns/tests
  (is evs= '((0 1 0 1 :a) (1 2 1 2 :a)) (evs (per-cycle :a) 0 2))
  (is evs= '((0 1 1/2 1 :a) (1 2 1 3/2 :a)) (evs (per-cycle :a) 1/2 3/2))
  (is evs= '((0 4 0 4 :a) (4 8 4 8 :a)) (evs (per-cycle :a) 0 8 :cycle 4)))

(define-test per-cycle-negative-time
  :parent nami-patterns/tests
  (is evs= '((-1 0 -1 0 :a)) (evs (per-cycle :a) -1 0)))

(define-test removed-old-names
  :parent nami-patterns/tests
  (dolist (name '("PURE" "PLY" "BIND" "ITER" "ITER-BACK" "FASTCAT"))
    (multiple-value-bind (sym status) (find-symbol name :nami-patterns)
      (false (eq status :external) "~A should not be exported" name)
      (false (and sym (fboundp sym)) "~A should not be fbound" name))))

(define-test fast-slow-shift
  :parent nami-patterns/tests
  (is evs= '((0 1/2 0 1/2 :a) (1/2 1 1/2 1 :a)) (evs (fast 2 :a) 0 1))
  (is evs= '((0 2 0 2 :a)) (evs (slow 2 :a) 0 2))
  (is evs= '((-3/4 1/4 0 1/4 :a) (1/4 5/4 1/4 1 :a)) (evs (shift 1/4 :a) 0 1)))

(define-test fast-slow-zero-and-negative
  :parent nami-patterns/tests
  (is evs= '() (evs (fast 0 :a) 0 4))
  (is evs= '() (evs (slow 0 :a) 0 4))
  (is evs= '() (evs silence 0 4))
  (fail (fast -1 :a) 'bad-span)
  (fail (slow -1 :a) 'bad-span))

(define-test time-args-must-be-rational
  :parent nami-patterns/tests
  (fail (query (fast 1.5 :a) 0 1) 'time-not-rational)
  (fail (shift 0.25 :a) 'time-not-rational)
  (fail (query (per-cycle :a) 0 1.0) 'time-not-rational)
  (fail (query (per-cycle :a) 1 1) 'bad-span))

(define-test with-cycle-overrides
  :parent nami-patterns/tests
  (is evs= '((0 5 0 5 :a) (5 10 5 10 :a)) (evs (with-cycle 5 :a) 0 10 :cycle 4))
  (fail (query (with-cycle :free :a) 0 1) 'no-cycle))

(define-test cycle-and-pass-number
  :parent nami-patterns/tests
  (is evs= '((0 7/2 0 3 0)) (evs (cycle-number) 0 3 :cycle 7/2))
  (is evs= '((0 1 0 1 3)) (evs (pass-number) 0 1 :pass 3))
  (is evs= '((0 1 0 1 0)) (evs (repeat-each-pass (pass-number)) 0 1 :pass 3)))

(define-test pure-query
  :parent nami-patterns/tests
  (let ((p (shift 1/3 (fast 3 :a))))
    (is evs= (evs p -1 5/2) (evs p -1 5/2))))

(define-test pmap-and-pfilter
  :parent nami-patterns/tests
  (is evs= '((0 1/2 0 1/2 2) (1/2 1 1/2 1 2)) (evs (pmap #'1+ (fast 2 1)) 0 1))
  (is evs= '((1 2 1 2 1)) (evs (pfilter #'oddp (cycle-number)) 0 3))
  (is evs= '((1 2 1 2 :a)) (evs (pfilter-onsets :a) 1/2 2)))

(define-test split-consistency
  :parent nami-patterns/tests
  (dolist (cycle '(1 7/2))
    (true (split-consistent-p (fast 3 :a) 0 2 5/7 :cycle cycle))
    (true (split-consistent-p (shift 1/3 (slow 3/2 :a)) -1 4 1/5 :cycle cycle))))

;;; Two simultaneous events, so a split query interleaves their fragments:
;;; this exercises the helper's join by lookup, not by adjacency.
(define-test split-consistency-simultaneous
  :parent nami-patterns/tests
  (let ((p (make-pattern
            (lambda (start end ctx emit)
              (declare (ignore ctx))
              (let ((ps (max start 0)) (pe (min end 1)))
                (when (< ps pe)
                  (funcall emit 0 1 ps pe :a)
                  (funcall emit 0 1 ps pe :b)))))))
    (true (split-consistent-p p 0 1 1/2 :cycle 1))))

(define-test make-pattern-rejects-function-values
  :parent nami-patterns/tests
  (fail (query (make-pattern (lambda (start end ctx emit)
                               (declare (ignore ctx))
                               (funcall emit 0 1 start end #'car)))
               0 1)
        'fields-error)
  (true (evs= '((0 1 0 1 :a))
              (evs (make-pattern (lambda (start end ctx emit)
                                   (declare (ignore ctx))
                                   (funcall emit 0 1 start end :a)))
                   0 1))))

(define-test user-function-errors-are-wrapped
  :parent nami-patterns/tests
  (let ((c (handler-case (query (pmap (lambda (v) (declare (ignore v)) (error "boom")) :a)
                                0 1)
             (pattern-function-error (c) c))))
    (true (typep c 'pattern-function-error))
    (is string= "boom" (princ-to-string (pattern-error-cause c)))
    (is eql 0 (pattern-error-start c))
    (is eql 1 (pattern-error-end c))))

(define-test errors-are-wrapped-once
  :parent nami-patterns/tests
  (let ((c (handler-case
               (query (fast 2 (shift 1/2 (pmap (lambda (v) (declare (ignore v)) (error "boom"))
                                               :a)))
                      0 1)
             (pattern-function-error (c) c))))
    (true (typep (pattern-error-cause c) 'simple-error))))

(define-test do-events-body-errors-are-not-wrapped
  :parent nami-patterns/tests
  (fail (do-events ((e) :a 0 1) (declare (ignore e)) (error "body"))
      'simple-error)
  (false (handler-case (do-events ((e) :a 0 1) (declare (ignore e)) (error "body"))
           (pattern-function-error () t)
           (error () nil))))

(define-test functions-are-not-values
  :parent nami-patterns/tests
  (fail (to-pattern #'car) 'fields-error)
  (let ((p (per-cycle :a)))
    (is eq p (to-pattern p))))

(defun do-events-list (pattern start end &optional (ctx (make-context :cycle 1)))
  (let ((out '()))
    (do-events ((e) pattern start end ctx)
      (push (list (event-whole-start e) (event-whole-end e)
                  (event-part-start e) (event-part-end e) (event-value e))
            out))
    (nreverse out)))

(define-test do-events-matches-query
  :parent nami-patterns/tests
  (is evs= (evs (fast 3 :a) 0 2) (do-events-list (fast 3 :a) 0 2)))

;;; A pattern that emits out of order: do-events must sort like query.
(define-test query-sorts-out-of-order-emission
  :parent nami-patterns/tests
  (let ((p (make-pattern
            (lambda (start end ctx emit)
              (declare (ignore ctx))
              (let ((ps (max start 1/2)) (pe (min end 1)))
                (when (< ps pe) (funcall emit 1/2 1 ps pe :late)))
              (let ((ps (max start 0)) (pe (min end 1)))
                (when (< ps pe) (funcall emit 0 1 ps pe :whole)))
              (let ((ps (max start 0)) (pe (min end 1/2)))
                (when (< ps pe) (funcall emit nil nil ps pe :signal)))))))
    (is evs= '((nil nil 0 1/2 :signal) (0 1 0 1 :whole) (1/2 1 1/2 1 :late))
        (evs p 0 1))
    (is evs= (evs p 0 1) (do-events-list p 0 1))
    ;; nested do-events over an out-of-order pattern
    (let ((pairs '()))
      (do-events ((a) p 0 1 (make-context :cycle 1))
        (let ((va (event-value a)))
          (do-events ((b) p 0 1 (make-context :cycle 1))
            (push (cons va (event-value b)) pairs))))
      (is = 9 (length pairs))
      (is equal '(:signal . :signal) (first (last pairs))))))
