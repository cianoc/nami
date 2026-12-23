(in-package #:nami-patterns/tests)

(defun report-of (thunk)
  (handler-case (progn (funcall thunk) nil)
    (error (c) (princ-to-string c))))

(define-test check-time-accepts-rationals
  :parent nami-patterns/tests
  (is eql 3/4 (check-time 3/4))
  (fail (check-time 0.5) 'time-not-rational)
  (fail (check-time 1d0) 'time-not-rational))

(define-test float-time-suggests-exact
  :parent nami-patterns/tests
  (true (search "use 1/2, not 0.5" (report-of (lambda () (check-time 0.5)))))
  (true (search "use 1/10, not 0.1" (report-of (lambda () (check-time 0.1)))))
  (true (search "got :A" (report-of (lambda () (check-time :a))))))

(define-test cycle-api
  :parent nami-patterns/tests
  (let ((ctx (make-context :cycle 4)))
    (is eql 0 (cycle-of ctx 7/2))
    (is eql 2 (cycle-of ctx 8))
    (is eql -1 (cycle-of ctx -1/2))
    (is eql 8 (cycle-start ctx 2))
    (is eql 12 (cycle-end ctx 2)))
  (is eql 2 (cycle-of (make-context :cycle 7/2) 7)))

(defun cycle-pieces (cycle start end)
  (let ((out '()))
    (map-cycles (lambda (n s e) (push (list n s e) out))
                (make-context :cycle cycle) start end)
    (nreverse out)))

(define-test map-cycles-splits
  :parent nami-patterns/tests
  (is equal '((0 0 4) (1 4 8) (2 8 9)) (cycle-pieces 4 0 9))
  (is equal '((-1 -1 0) (0 0 1)) (cycle-pieces 1 -1 1)))

(define-test free-cycle
  :parent nami-patterns/tests
  (fail (cycle-of (make-context :cycle :free) 0) 'no-cycle)
  (fail (make-context :cycle 0.5) 'time-not-rational)
  (fail (make-context :cycle 0) 'bad-span))

(define-test non-finite-floats-are-not-times
  :parent nami-patterns/tests
  (fail (check-time sb-ext:double-float-positive-infinity) 'time-not-rational)
  (fail (check-time sb-ext:double-float-negative-infinity) 'time-not-rational)
  (fail (check-time sb-ext:single-float-positive-infinity) 'time-not-rational)
  (let ((nan (sb-kernel:make-double-float #x7ff80000 0)))
    (fail (check-time nan) 'time-not-rational)))

(define-test cycle-index-must-be-an-integer
  :parent nami-patterns/tests
  (let ((ctx (make-context :cycle 4)))
    (fail (cycle-start ctx 1/2) 'pattern-error)
    (fail (cycle-end ctx 0.5) 'pattern-error)
    (fail (cycle-start ctx :a) 'pattern-error)))
