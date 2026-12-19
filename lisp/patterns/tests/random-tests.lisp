;;;; Tests for src/random.lisp.

(in-package #:nami-patterns/tests)

(defun seg-values (n p &key (end 1) (cycle 1) (seed 0) (pass 0))
  (mapcar #'fifth (evs (segment n p) 0 end :cycle cycle :seed seed :pass pass)))

(defun sample-at (p time &key (cycle 1))
  "The events of the zero-width internal query [TIME, TIME]."
  (let ((out '()))
    (nami-patterns::%query p time time (make-context :cycle cycle)
                           (lambda (ws we ps pe v) (push (list ws we ps pe v) out)))
    (nreverse out)))

(define-test rand-at-golden
  :parent nami-patterns/tests
  (is = 0.16526896395580137d0 (rand-at 0 0 0 0))
  (is = 0.10317913945866874d0 (rand-at 0 0 1/2 0))
  (is = 0.2629632991874741d0 (rand-at 1 0 1/2 0))
  (is = 0.7565631994128048d0 (rand-at 0 1 1/2 0))
  (is = 0.8937437767178207d0 (rand-at 0 0 1/2 1))
  (is = 0.7294369002100157d0 (rand-at 0 0 -3/4 0))
  (is = 0.6831857765762931d0 (rand-at 42 3 17/3 7))
  (let ((sum 0d0))
    (dotimes (i 100000)
      (incf sum (rand-at 0 0 (/ i 7) 0)))
    (true (< (abs (- (/ sum 100000) 0.5d0)) 0.005d0))))

(define-test signals-sampled-at-midpoints
  :parent nami-patterns/tests
  (is equal '(0.125d0 0.375d0 0.625d0 0.875d0) (seg-values 4 saw))
  (is equal '(0.875d0 0.625d0 0.375d0 0.125d0) (seg-values 4 isaw))
  (is equal '(0.25d0 0.75d0 0.75d0 0.25d0) (seg-values 4 tri))
  (is equal '(0d0 0d0 1d0 1d0) (seg-values 4 square))
  (true (< (abs (- (first (seg-values 4 sine))
                   (/ (+ 1 (sin (/ pi 4))) 2)))
           1d-12))
  ;; cosine is sine a quarter cycle later (Tidal's definition)
  (true (< (abs (- (second (seg-values 4 cosine))
                   (first (seg-values 4 sine))))
           1d-12))
  (is equal '(0.125d0 0.375d0 0.625d0 0.875d0) (seg-values 4 saw :end 4 :cycle 4))
  (is equal '((0 1 0 1 0.125d0) (1 2 1 2 0.375d0) (2 3 2 3 0.625d0) (3 4 3 4 0.875d0))
      (evs (segment 4 saw) 0 4 :cycle 4))
  ;; a signal is one continuous event per cycle piece
  (is equal '((nil nil 0 1 0.5d0) (nil nil 1 3/2 0.25d0))
      (evs saw 0 3/2)))

(define-test signals-zero-width-sampling
  :parent nami-patterns/tests
  (dolist (cycle '(1 4))
    (dolist (sig (list saw isaw sine cosine tri square (rand) (perlin)))
      (dolist (tm '(0 1 1/8))
        (is = 1 (length (sample-at sig tm :cycle cycle)))
        (let ((e (first (sample-at sig tm :cycle cycle))))
          (is equal (list nil nil tm tm) (subseq e 0 4))))))
  (is equal '((nil nil 0 0 0d0)) (sample-at saw 0))
  (is equal '((nil nil 1 1 0d0)) (sample-at saw 1))
  (is equal '((nil nil 1/8 1/8 0.125d0)) (sample-at saw 1/8))
  (is equal '((nil nil 0 0 1d0)) (sample-at isaw 0))
  (is = (rand-at 0 0 1 0) (fifth (first (sample-at (rand) 1)))))

(define-test rand-follows-seed-pass-salt
  :parent nami-patterns/tests
  (is = 0.10317913945866874d0 (first (seg-values 1 (rand))))
  (is = 0.2629632991874741d0 (first (seg-values 1 (rand) :seed 1)))
  (is = 0.7565631994128048d0 (first (seg-values 1 (rand) :pass 1)))
  (is = 0.10317913945866874d0
      (first (seg-values 1 (rand :repeat-each-pass t) :pass 1)))
  (is = 0.8937437767178207d0 (first (seg-values 1 (rand :salt 1)))))

(define-test random-is-query-order-free
  :parent nami-patterns/tests
  (let ((p (degrade-by 1/2 (fast 16 :x))))
    (true (evs-same-set-p (evs p 0 4)
                          (append (evs p 2 4) (evs p 0 2))))))

(define-test degrade-matches-hash
  :parent nami-patterns/tests
  (let* ((p (fast 16 :x))
         (kept (mapcar #'first (evs (degrade-by 1/2 p) 0 1)))
         (dropped (mapcar #'first (evs (undegrade-by 1/2 p) 0 1)))
         (expected (loop for k below 16
                         for onset = (/ k 16)
                         when (>= (rand-at 0 0 (+ onset 1/32) 0) 1/2)
                           collect onset)))
    (is equal expected kept)
    (true (plusp (length kept)))
    (true (plusp (length dropped)))
    (is equal (loop for k below 16 collect (/ k 16))
        (sort (append kept (copy-list dropped)) #'<))))

(define-test sometimes-by
  :parent nami-patterns/tests
  (let* ((p (fast 16 :x))
         (s (sometimes-by 1/2 (lambda (q) (pmap (constantly :y) q)) p))
         (events (evs s 0 1))
         (ys (sort (mapcar #'first (remove :x events :key #'fifth)) #'<)))
    (is = 16 (length events))
    (is equal (mapcar #'first (evs (undegrade-by 1/2 p) 0 1)) ys)
    (true (plusp (length ys)))
    (true (< (length ys) 16))
    ;; the named family are fixed probabilities
    (is evs= (evs (sometimes-by 1/4 #'identity p) 0 1) (evs (rarely #'identity p) 0 1))
    (is = 16 (length (evs (often (lambda (q) (pmap (constantly :y) q)) p) 0 1)))))

(define-test sometimes-by-freezes-whole-result
  :parent nami-patterns/tests
  (let* ((p (fast 16 :x))
         (fn (lambda (q) (degrade-by 3/10 q :salt 5))))
    (dolist (maker (list (lambda (r) (sometimes-by 1/2 fn p :repeat-each-pass r))
                         (lambda (r) (sometimes fn p :repeat-each-pass r))
                         (lambda (r) (almost-always fn p :repeat-each-pass r))))
      (let ((frozen (funcall maker t))
            (free (funcall maker nil)))
        (true (evs= (evs frozen 0 1 :pass 0) (evs frozen 0 1 :pass 1)))
        (true (evs= (evs frozen 0 1 :pass 0) (evs frozen 0 1 :pass 3)))
        (false (evs= (evs free 0 1 :pass 0) (evs free 0 1 :pass 1)))))))

(define-test some-cycles-by-selects-whole-cycles
  :parent nami-patterns/tests
  (let* ((p (fast 4 :x))
         (s (some-cycles-by 1/2 (lambda (q) (pmap (constantly :y) q)) p)))
    (dotimes (n 12)
      (let* ((vals (mapcar #'fifth (evs s n (1+ n))))
             (hit (< (rand-at 0 0 n 0) 1/2)))
        (is equal (make-list 4 :initial-element (if hit :y :x)) vals)))
    (true (split-consistent-p s 0 4 5/3))))

(define-test perlin-formula
  :parent nami-patterns/tests
  (let* ((a (rand-at 0 0 0 0))
         (b (rand-at 0 0 1 0))
         (x 1/8)
         (sx (+ (* 6 (expt x 5)) (* -15 (expt x 4)) (* 10 (expt x 3)))))
    (true (< (abs (- (first (seg-values 4 (perlin)))
                     (+ a (* (coerce sx 'double-float) (- b a)))))
             1d-12)))
  ;; cycle 7/2: cycle 0 is [0, 7/2), a piece [0, 1) has midpoint 1/2
  (let* ((a (rand-at 0 0 0 0))
         (b (rand-at 0 0 7/2 0))
         (x (/ 1/2 7/2))
         (sx (+ (* 6 (expt x 5)) (* -15 (expt x 4)) (* 10 (expt x 3))))
         (v (fifth (first (evs (perlin) 0 1 :cycle 7/2)))))
    (true (< (abs (- v (+ a (* (coerce sx 'double-float) (- b a))))) 1d-12))))

(define-test irand-and-choose
  :parent nami-patterns/tests
  (let ((ints (seg-values 64 (irand 8)))
        (picks (seg-values 64 (choose '(:a :b)))))
    (true (every (lambda (v) (and (integerp v) (<= 0 v 7))) ints))
    (true (every (lambda (v) (member v '(:a :b))) picks))
    (true (member :a picks))
    (true (member :b picks))))

(define-test range-scales
  :parent nami-patterns/tests
  (is equal '(10.5d0 11.5d0 12.5d0 13.5d0) (seg-values 4 (range 10 14 saw)))
  (is equal '((nil nil 1 1 10d0)) (sample-at (range 10 14 saw) 1))
  (is equal '(10.5d0 11.5d0 12.5d0 13.5d0)
      (seg-values 4 (range (per-cycle 10) (per-cycle 14) saw))))

(define-test random-split-consistency
  :parent nami-patterns/tests
  (dolist (cycle '(1 7/2))
    (dolist (p (list (degrade-by 1/2 (fast 16 :x)) (segment 4 saw) (segment 4 (perlin))))
      (true (split-consistent-p p 0 4 3/2 :cycle cycle))
      (true (split-consistent-p p 1 4 5/3 :cycle cycle))
      (true (split-consistent-p p 7/2 9 5 :cycle cycle)))))

(define-test rand-at-checks-time
  :parent nami-patterns/tests
  (fail (rand-at 0 0 0.5 0) 'time-not-rational)
  (fail (rand-at 0 0 :a 0) 'time-not-rational))

(define-test context-salt-mixing
  :parent nami-patterns/tests
  ;; Default salt is 0, non-integer signals pattern-error, context-with keeps/updates :salt.
  (is eql 0 (context-salt (make-context)))
  (is eql 7 (context-salt (make-context :salt 7)))
  (is eql 7 (context-salt (context-with (make-context :salt 7) :cycle 2)))
  (is eql 9 (context-salt (context-with (make-context :salt 7) :salt 9)))
  (fail (make-context :salt 1.5) 'pattern-error)
  (fail (make-context :salt :bad) 'pattern-error)
  ;; salt = 0 matches omitting context-salt.
  (is eql (rand-at 0 0 1/2 0) (rand-at 0 0 1/2 0 0))
  (is equal (mapcar #'event-value (query (choose '(:a :b :c :d)) 0 4 (make-context :seed 1)))
      (mapcar #'event-value (query (choose '(:a :b :c :d)) 0 4 (make-context :seed 1 :salt 0))))
  ;; (player-salt 1, fn-salt 0) differs from (player-salt 0, fn-salt 1) across all random fns.
  (let ((c0 (make-context :salt 0))
        (c1 (make-context :salt 1)))
    (false (eql (rand-at 0 0 1/2 0 1) (rand-at 0 0 1/2 1 0)))
    (false (equal (mapcar #'event-value (query (segment 8 (rand)) 0 4 c1))
                  (mapcar #'event-value (query (segment 8 (rand :salt 1)) 0 4 c0))))
    (false (equal (mapcar #'event-value (query (segment 16 (irand 1000)) 0 4 c1))
                  (mapcar #'event-value (query (segment 16 (irand 1000 :salt 1)) 0 4 c0))))
    (false (equal (mapcar #'event-value (query (segment 16 (choose '(:a :b :c :d :e :f :g :h))) 0 4 c1))
                  (mapcar #'event-value (query (segment 16 (choose '(:a :b :c :d :e :f :g :h) :salt 1)) 0 4 c0))))
    (false (equal (mapcar #'event-value (query (segment 8 (perlin)) 0 4 c1))
                  (mapcar #'event-value (query (segment 8 (perlin :salt 1)) 0 4 c0))))
    (false (equal (mapcar #'event-value (query (degrade-by 1/2 (fast 16 :x)) 0 4 c1))
                  (mapcar #'event-value (query (degrade-by 1/2 (fast 16 :x) :salt 1) 0 4 c0))))
    (false (equal (mapcar #'event-value (query (sometimes-by 1/2 (lambda (p) (!+! p 100)) (fast 16 1)) 0 4 c1))
                  (mapcar #'event-value (query (sometimes-by 1/2 (lambda (p) (!+! p 100)) (fast 16 1) :salt 1) 0 4 c0))))
    (false (equal (mapcar #'event-value (query (some-cycles-by 1/2 (lambda (p) (!+! p 100)) (per-cycle 1)) 0 32 c1))
                  (mapcar #'event-value (query (some-cycles-by 1/2 (lambda (p) (!+! p 100)) (per-cycle 1) :salt 1) 0 32 c0))))))
