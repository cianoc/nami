;;;; Tests for src/generators.lisp.

(in-package #:nami-patterns/tests)

(defun gen-values (p start end &rest ctx-args)
  (mapcar #'fifth (apply #'evs p start end ctx-args)))

(defun signals-pattern-error-p (thunk)
  (handler-case (progn (funcall thunk) nil)
    (pattern-error () t)))

(defun counting-unfold (structure)
  "An unfold of STRUCTURE that counts like counter. Returns the pattern and
a function giving the number of step calls so far."
  (let ((calls 0))
    (values (unfold structure 0
                    (lambda (state value r)
                      (declare (ignore value r))
                      (incf calls)
                      (values state (1+ state))))
            (lambda () calls))))

(define-test counter-counts
  :parent nami-patterns/tests
  (is equal '(0 1 2 3 4 5) (gen-values (counter (seq :x :x :x)) 0 2))
  (let ((c (counter (seq :x :x :x))))
    (is equal '(3 4 5) (gen-values c 1 2))
    (is equal '(0 1 2 3 4 5) (gen-values c 0 2)))
  (is equal '(10 13 16) (gen-values (counter (seq :x :x :x) :from 10 :by 3) 0 1))
  ;; a zero-width span emits nothing and does not error
  (let ((out '()))
    (nami-patterns::%query (counter (seq :x :x)) 1/2 1/2 (make-context :cycle 1)
                           (lambda (&rest e) (push e out)))
    (is eq nil out)))

(define-test counter-fragments
  :parent nami-patterns/tests
  ;; a fragment carries its whole's output; the event is counted once
  (let ((c (counter (slow 2 (seq :x :x :x)))))
    (is evs= '((2/3 4/3 2/3 1 1) (2/3 4/3 1 4/3 1))
        (append (evs c 2/3 1) (evs c 1 4/3)))
    (is equal '(0 1 2 3 4) (gen-values c 0 3))))

(define-test counter-before-start
  :parent nami-patterns/tests
  (let ((es (evs (counter (seq :x :x) :region-start 1) 0 2)))
    (is equal '(0 1) (mapcar #'fifth es))
    (true (every (lambda (e) (<= 1 (first e))) es)))
  ;; an event that starts before the region start yields nothing
  (is eq nil (gen-values (counter (slow 2 :x) :region-start 1) 0 2))
  (true (signals-pattern-error-p
         (lambda () (counter (seq :x) :region-start 0.5)))))

(define-test counter-passes
  :parent nami-patterns/tests
  (is equal '(4 5 6 7)
      (gen-values (counter (seq :x :x)) 0 2 :loop '(0 . 2) :pass 1))
  (is equal '(0 1 2 3)
      (gen-values (counter (seq :x :x) :repeat-each-pass t) 0 2
                  :loop '(0 . 2) :pass 1))
  ;; a later pass first, then an earlier one, on the same pattern
  (let ((c (counter (seq :x :x))))
    (is equal '(14 15) (gen-values c 1 2 :loop '(0 . 2) :pass 3))
    (is equal '(4 5 6 7) (gen-values c 0 2 :loop '(0 . 2) :pass 1))))

(define-test outside-loop
  :parent nami-patterns/tests
  (true (signals-pattern-error-p
         (lambda () (evs (counter (seq :x :x)) 2 3 :loop '(0 . 2)))))
  (true (signals-pattern-error-p
         (lambda () (evs (counter (seq :x :x)) -1 1 :loop '(0 . 2))))))

(define-test continuous-structure
  :parent nami-patterns/tests
  (true (signals-pattern-error-p (lambda () (evs (counter saw) 0 1)))))

(define-test walk-bounded
  :parent nami-patterns/tests
  (let* ((mk (lambda () (walk (fast 16 :x) :start 0 :max-step 2 :low -5 :high 5)))
         (es (evs (funcall mk) 0 4))
         (vs (mapcar #'fifth es)))
    (is = 64 (length vs))
    (is eql 0 (first vs))
    (true (every (lambda (v) (<= -5 v 5)) vs))
    (true (every (lambda (a b) (<= (abs (- b a)) 2)) vs (rest vs)))
    ;; not constant: the walk moves
    (true (remove 0 vs))
    (let ((w (funcall mk)))
      (let* ((late (evs w 2 4))
             (early (evs w 0 2)))
        (is evs= es (append early late))))))

(define-test markov-follows-table
  :parent nami-patterns/tests
  (let* ((table '((:a :b :c) (:b :a) (:c :a :a :b)))
         (vs (gen-values (markov (fast 8 :x) table :start :a) 0 4)))
    (is = 32 (length vs))
    (is eq :a (first vs))
    (true (every (lambda (a b) (member b (cdr (assoc a table)))) vs (rest vs)))
    ;; :start defaults to the first table key
    (is eq :a (first (gen-values (markov (fast 8 :x) table) 0 1))))
  (true (signals-pattern-error-p
         (lambda () (evs (markov (fast 8 :x) '((:a :b))) 0 1)))))

(define-test checkpoints-limit-replay
  :parent nami-patterns/tests
  (multiple-value-bind (p calls) (counting-unfold (seq :x :x :x))
    (evs p 0 1000)
    (let ((before (funcall calls)))
      (is equal '(1500 1501 1502) (gen-values p 500 501))
      (true (<= (- (funcall calls) before) 3)))))

(define-test far-future
  :parent nami-patterns/tests
  (is equal '(300000 300001 300002)
      (gen-values (counter (seq :x :x :x)) 100000 100001))
  (multiple-value-bind (p calls) (counting-unfold (seq :x :x :x))
    (is equal '(300000 300001 300002) (gen-values p 100000 100001))
    (let ((before (funcall calls)))
      (is equal '(300003 300004 300005) (gen-values p 100001 100002))
      (true (<= (- (funcall calls) before) 3)))))

(define-test checkpoints-free-cycle
  :parent nami-patterns/tests
  ;; with :free the grid is every 16 beats; values match a cycle-length query
  (let ((p (counter (with-cycle 1 (seq :x :x)))))
    (is equal '(80 81) (gen-values p 40 41 :cycle :free))
    (is equal '(0 1 2 3) (gen-values p 0 2 :cycle :free))))

(define-test concurrent-queries
  :parent nami-patterns/tests
  (let* ((w (walk (fast 4 :x) :max-step 2))
         (threads (loop repeat 4
                        collect (sb-thread:make-thread (lambda () (evs w 0 200)))))
         (results (mapcar #'sb-thread:join-thread threads)))
    (is = 800 (length (first results)))
    (true (every (lambda (r) (evs= (first results) r)) (rest results)))))

(define-test generator-split-consistency
  :parent nami-patterns/tests
  (dolist (cycle '(1 7/2))
    (let ((c (counter (seq :x :x :x)))
          (w (walk (fast 16 :x) :start 0 :max-step 2 :low -5 :high 5)))
      (true (split-consistent-p c 0 8 5/3 :cycle cycle))
      (true (split-consistent-p c 1 9 13/3 :cycle cycle))
      (true (split-consistent-p w 0 4 3/2 :cycle cycle))
      (true (split-consistent-p w 1 8 7/3 :cycle cycle)))))

(define-test onset-less-events
  :parent nami-patterns/tests
  ;; The [1, 2) fragment has whole [0, 2), but cycle 0 holds the fast-2
  ;; event [0, 1): the event has no onset fragment, so it yields nothing.
  (flet ((mk () (counter (every-n 2 (lambda (p) (fast 2 p)) (slow 2 :x)))))
    (is eq nil (evs (mk) 1 2))
    (is evs= '((0 1 0 1 0)) (evs (mk) 0 2))
    (is evs= '((0 1 0 1 0) (2 3 2 3 1)) (evs (mk) 0 4))
    (let ((c (mk)))
      (true (split-consistent-p c 0 4 1 :cycle 1))
      (true (split-consistent-p c 0 4 3/2 :cycle 1))
      (true (split-consistent-p c 1 4 5/2 :cycle 1)))))

(define-test warm-slices-make-no-steps
  :parent nami-patterns/tests
  (multiple-value-bind (p calls) (counting-unfold (fast 16 :x))
    (let ((whole (evs p 0 1))
          (before (funcall calls)))
      (is = 16 before)
      (is evs= whole
          (loop for i from 0 below 16
                append (evs p (/ i 16) (/ (1+ i) 16))))
      (is = 0 (- (funcall calls) before)))))

(define-test fresh-mid-cycle-query
  :parent nami-patterns/tests
  (is evs= '((14/3 35/6 5 35/6 4) (35/6 7 35/6 6 5))
      (evs (counter (seq :x :x :x)) 5 6 :cycle 7/2))
  ;; a fresh walk queried mid-cycle first agrees with a warm one
  (let ((fresh (walk (fast 4 :x) :max-step 2))
        (warm (walk (fast 4 :x) :max-step 2)))
    (evs warm 0 6 :cycle 7/2)
    (let ((mid (evs fresh 5 6 :cycle 7/2)))
      (is evs= (evs warm 5 6 :cycle 7/2) mid)
      (is evs= (evs warm 0 6 :cycle 7/2) (evs fresh 0 6 :cycle 7/2)))))

(define-test seed-isolation
  :parent nami-patterns/tests
  (let* ((mk (lambda () (walk (fast 16 :x) :max-step 3)))
         (w (funcall mk))
         (s0 (evs w 0 4 :seed 0))
         (s1 (evs w 0 4 :seed 1)))
    (false (evs= s0 s1))
    (is evs= s0 (evs w 0 4 :seed 0))
    (is evs= s1 (evs (funcall mk) 0 4 :seed 1))
    (is evs= s0 (evs (funcall mk) 0 4 :seed 0))))

(define-test lock-released-after-step-error
  :parent nami-patterns/tests
  (let* ((boom t)
         (p (unfold (seq :x :x) 0
                    (lambda (state value r)
                      (declare (ignore value r))
                      (when boom (error "boom"))
                      (values state (1+ state))))))
    (true (signals-pattern-error-p (lambda () (evs p 0 2))))
    (setf boom nil)
    (is equal '(0 1 2 3) (gen-values p 0 2))
    (let ((thread (sb-thread:make-thread (lambda () (gen-values p 2 3)))))
      (is equal '(4 5) (sb-thread:join-thread thread :timeout 10 :default :timeout)))))

(define-test repeat-each-pass-warm
  :parent nami-patterns/tests
  (let ((w (walk (fast 4 :x) :max-step 2 :repeat-each-pass t)))
    (let ((p0 (evs w 0 4 :loop '(0 . 4) :pass 0)))
      (is evs= p0 (evs w 0 4 :loop '(0 . 4) :pass 3))
      (is evs= p0 (evs w 0 4 :loop '(0 . 4) :pass 0)))
    (let ((p0 (evs w 0 4 :pass 0)))
      (is evs= p0 (evs w 0 4 :pass 3)))))

(define-test generator-error-context
  :parent nami-patterns/tests
  (let ((c (handler-case (evs (markov (fast 8 :x) '((:a :b))) 0 1)
             (pattern-error (c) c))))
    (true (typep c 'pattern-error))
    (is eql 1/8 (pattern-error-start c))
    (true (pattern-error-context c)))
  (let ((c (handler-case (evs (counter saw) 0 1) (pattern-error (c) c))))
    (true (pattern-error-context c))
    (is eql 0 (pattern-error-start c))))

(define-test cold-high-pass
  :parent nami-patterns/tests
  ;; counter (seq :x :x) over the loop (0 . 2) at cycle 1: pass p starts at 4p
  (is equal '(40000 40001)
      (gen-values (counter (seq :x :x)) 0 1 :loop '(0 . 2) :pass 10000))
  (let ((c (counter (seq :x :x))))
    (is equal '(40002 40003) (gen-values c 1 2 :loop '(0 . 2) :pass 10000))
    (is equal '(20000 20001 20002 20003)
        (gen-values c 0 2 :loop '(0 . 2) :pass 5000))
    (is equal '(40004 40005) (gen-values c 0 1 :loop '(0 . 2) :pass 10001))))

(define-test onset-less-matching-real-event
  :parent nami-patterns/tests
  ;; Both stacked events have whole [0, 2) and value :x at part start 1, but
  ;; only the plain (slow 2 :x) one has an onset in cycle 0. The onset-less
  ;; fragment can't be told apart from it, so it carries the same output
  ;; (ruled behaviour); renderers trigger only on onsets.
  (flet ((slow-first () (counter (stack (slow 2 :x)
                                        (every-n 2 (lambda (p) (fast 2 p)) (slow 2 :x)))))
         (slow-last () (counter (stack (every-n 2 (lambda (p) (fast 2 p)) (slow 2 :x))
                                       (slow 2 :x)))))
    (is evs= '((0 2 1 2 0) (0 2 1 2 0)) (evs (slow-first) 1 2))
    (is evs= '((0 2 0 2 0) (0 1 0 1 1) (0 2 1 2 0)) (evs (slow-first) 0 2))
    (is evs= '((0 2 1 2 1) (0 2 1 2 1)) (evs (slow-last) 1 2))
    ;; the real onset at 0 beats is kept in either order
    (is evs= '((0 1 0 1 0) (0 2 0 2 1) (0 2 1 2 1)) (evs (slow-last) 0 2))
    (dolist (mk (list #'slow-first #'slow-last))
      (let ((c (funcall mk)))
        (dolist (mid '(1 3/2))
          (true (split-consistent-p c 0 2 mid :cycle 1)))
        (dolist (mid '(1 3/2 5/2))
          (true (split-consistent-p c 0 4 mid :cycle 1)))
        (true (split-consistent-p c 1 4 5/2 :cycle 1))))))

(define-test unfold-rejects-function-outputs
  :parent nami-patterns/tests
  (fail (query (unfold (seq :x :x) 0
                       (lambda (state value r)
                         (declare (ignore value r))
                         (values #'car state)))
               0 1 (make-context :cycle 1))
        'fields-error))

(define-test generator-cache-size-grows
  :parent nami-patterns/tests
  ;; The total lives in a weak table: collect the dead generators of earlier
  ;; tests first, and keep G reachable to the last read.
  (sb-ext:gc :full t)
  (let* ((before (nami-patterns::%generator-cache-size))
         (g (counter (seq :a :b))))
    (query g 0 8)
    (let ((small (nami-patterns::%generator-cache-size)))
      (true (> small before))
      (query g 8 80)
      (true (> (nami-patterns::%generator-cache-size) small))
      ;; looping adds passes, and each pass stores its own states
      (let ((one (nami-patterns::%generator-cache-size)))
        (query g 0 8 (make-context :loop '(0 . 8) :pass 0))
        (query g 0 8 (make-context :loop '(0 . 8) :pass 3))
        (true (> (nami-patterns::%generator-cache-size) one))))
    (true (pattern-p g))))

;;; The bounded checkpoint cache (design doc, "Generators"; bound approved
;;; 2026-12-06).

(defun find-unfolding (structure)
  "The live unfolding whose structure is STRUCTURE (a pattern), or nil."
  (let ((found nil))
    (maphash (lambda (u v)
               (declare (ignore v))
               (when (eq (nami-patterns::unfolding-structure u) structure)
                 (setf found u)))
             nami-patterns::*unfoldings*)
    found))

(defun unfolding-pass (u pass)
  "The cached pass PASS of U's only run."
  (let ((runs (nami-patterns::unfolding-runs u)))
    (assert (= 1 (hash-table-count runs)))
    (block nil
      (maphash (lambda (k run)
                 (declare (ignore k))
                 (return (gethash pass (nami-patterns::unfold-run-passes run))))
               runs))))

(defun check-recompute-exact (repeat)
  "The body of CACHE-BOUND-RECOMPUTE-EXACT, with REPEAT as :repeat-each-pass."
  (flet ((mk (structure)
           (walk structure :start 0 :max-step 3 :repeat-each-pass repeat)))
    ;; Free-running, at pass 2 so per-pass seeding takes part: cycle 5, after
    ;; querying cycle by cycle up to cycle 300, is older than the dense window.
    (let* ((s (fast 4 :x))
           (w (mk s))
           (fresh (evs (mk (fast 4 :x)) 5 6 :seed 7 :pass 2)))
      (dotimes (k 300) (evs w k (1+ k) :seed 7 :pass 2))
      (let ((pd (unfolding-pass (find-unfolding s) (if repeat 0 2)))
            (first-time (evs w 5 6 :seed 7 :pass 2)))
        (is equalp fresh first-time)
        (true (> (nami-patterns::unfold-pass-base pd) 5))
        ;; force more eviction: play far ahead, then query cycle 5 again
        (loop for k from 300 below 600 do (evs w k (1+ k) :seed 7 :pass 2))
        (true (> (nami-patterns::unfold-pass-base pd) 500))
        (is equalp first-time (evs w 5 6 :seed 7 :pass 2))
        ;; a span over many evicted cycles, across a sparse checkpoint
        (is equalp (evs (mk (fast 4 :x)) 60 70 :seed 7 :pass 2)
            (evs w 60 70 :seed 7 :pass 2))))
    ;; Looped: a 16-cycle loop, passes 0-3 played cycle by cycle, then pass 0.
    (let* ((s (fast 4 :x))
           (w (mk s))
           (loop '(0 . 16))
           (fresh (evs (mk (fast 4 :x)) 0 16 :seed 7 :pass 0 :loop loop))
           ;; a cold query of pass 1 never trims or recomputes a pass
           (fresh1 (evs (mk (fast 4 :x)) 0 16 :seed 7 :pass 1 :loop loop)))
      (dotimes (p 4)
        (dotimes (k 16) (evs w k (1+ k) :seed 7 :pass p :loop loop)))
      (let* ((u (find-unfolding s))
             (first-time (evs w 0 16 :seed 7 :pass 0 :loop loop))
             (pass1 (evs w 0 16 :seed 7 :pass 1 :loop loop)))
        (is equalp fresh first-time)
        (is equalp fresh1 pass1)
        (if repeat
            ;; every pass is pass 0: one pass is cached, and pass 1 repeats it
            (progn (is equalp first-time pass1)
                   (is = 1 (hash-table-count
                            (nami-patterns::unfold-run-passes
                             (nami-patterns::unfolding-last-run u)))))
            ;; the passes really differ, so the comparison discriminates
            (false (equalp (mapcar #'fifth first-time) (mapcar #'fifth pass1))))
        ;; force eviction: play passes 4-6, then query pass 0 again
        (loop for p from 4 to 6
              do (dotimes (k 16) (evs w k (1+ k) :seed 7 :pass p :loop loop)))
        (unless repeat
          (let ((pd0 (unfolding-pass u 0)))
            (true (null (nami-patterns::unfold-pass-states pd0)))
            (true (nami-patterns::unfold-pass-start-p pd0))
            (is = 1 (nami-patterns::pass-cache-size pd0))))
        (is equalp first-time (evs w 0 16 :seed 7 :pass 0 :loop loop))
        (is equalp pass1 (evs w 0 16 :seed 7 :pass 1 :loop loop))))))

(define-test cache-bound-recompute-exact
  :parent nami-patterns/tests
  (check-recompute-exact nil)
  (check-recompute-exact t))

(define-test cache-bound-holds
  :parent nami-patterns/tests
  ;; The total lives in a weak table: collect the dead generators of earlier
  ;; tests first, and keep G reachable to the last read.
  (sb-ext:gc :full t)
  (let ((before (nami-patterns::%generator-cache-size))
        (g (walk (fast 4 :x) :max-step 2)))
    (dotimes (k 3600) (evs g k (1+ k)))
    (let ((size (- (nami-patterns::%generator-cache-size) before)))
      ;; Eviction runs before a fill that adds segments, once the dense window
      ;; holds 64 + 16 segments, and keeps the 64 newest; each query here adds
      ;; one segment. So the window ends with at most 80 segments and 81
      ;; checkpoints (one after the newest segment), and the sparse vector
      ;; holds the states at the multiples of 64 below its base (< 3600): at
      ;; most ceiling(3600/64) = 57. 81 + 57 = 138 = 64 + 3600/64 + 17.75.
      (true (<= size (+ 64 16 1 (ceiling 3600 64))))
      ;; the dense window is there
      (true (> size 64)))
    (true (pattern-p g))))

(defun check-long-loop-exact (repeat)
  "The body of CACHE-BOUND-LONG-LOOP, with REPEAT as :repeat-each-pass."
  (let* ((loop '(0 . 401/2))            ; 201 segments, the last [200, 401/2)
         (mk (lambda (structure)
               (walk structure :start 0 :max-step 3 :repeat-each-pass repeat)))
         (s (fast 4 :x))
         (w (funcall mk s))
         (spans '((5 6) (60 70) (200 401/2))))
    (flet ((play (p)
             (dotimes (k 200) (evs w k (1+ k) :seed 7 :pass p :loop loop))
             (evs w 200 401/2 :seed 7 :pass p :loop loop))
           (fresh (p a b)
             (evs (funcall mk (fast 4 :x)) a b :seed 7 :pass p :loop loop))
           (again (p a b) (evs w a b :seed 7 :pass p :loop loop)))
      ;; The first query is of pass 3, so the run's context is pass 3's and a
      ;; pass refilled with the wrong context would differ.
      (evs w 0 1 :seed 7 :pass 3 :loop loop)
      (play 0)
      (unless repeat (play 1))
      (let* ((u (find-unfolding s))
             (tested (if repeat 0 1))
             (pd (unfolding-pass u tested)))
        ;; the pass under test evicted inside the pass
        (true (> (nami-patterns::unfold-pass-base pd) 5))
        (true (nami-patterns::unfold-pass-sparse pd))
        (dolist (span spans)
          (is equalp (fresh tested (first span) (second span))
              (again tested (first span) (second span))))
        (unless repeat
          ;; pass 0 evicted inside the pass, then was trimmed when pass 1
          ;; was queried (pass 3 is the top): refilled from its start
          (let ((pd0 (unfolding-pass u 0)))
            (true (null (nami-patterns::unfold-pass-states pd0)))
            (dolist (span spans)
              (is equalp (fresh 0 (first span) (second span))
                  (again 0 (first span) (second span)))))
          ;; the passes differ, so the comparisons discriminate
          (false (equalp (mapcar #'fifth (again 0 0 401/2))
                         (mapcar #'fifth (again 1 0 401/2)))))))))

(define-test cache-bound-long-loop
  :parent nami-patterns/tests
  (check-long-loop-exact nil)
  (check-long-loop-exact t))

(defun check-dropped-pass-exact (repeat)
  "The body of CACHE-BOUND-DROPPED-PASS, with REPEAT as :repeat-each-pass."
  (let* ((loop '(0 . 2))
         (mk (lambda (structure)
               (walk structure :start 0 :max-step 3 :repeat-each-pass repeat)))
         (s (fast 4 :x))
         (w (funcall mk s))
         (fresh70 (evs (funcall mk (fast 4 :x)) 0 2 :seed 7 :pass 70 :loop loop))
         (fresh71 (evs (funcall mk (fast 4 :x)) 0 2 :seed 7 :pass 71 :loop loop)))
    (loop for p from 0 to 160 do (evs w 0 2 :seed 7 :pass p :loop loop))
    (let ((u (find-unfolding s)))
      ;; pass 70 is older than the 64 most recent and not a multiple of 64:
      ;; dropped, so it is recomputed from pass 64's start
      (unless repeat (false (unfolding-pass u 70)))
      (let ((first-time (evs w 0 2 :seed 7 :pass 70 :loop loop)))
        (is equalp fresh70 first-time)
        (if repeat
            (is equalp first-time fresh71)
            (false (equalp (mapcar #'fifth first-time) (mapcar #'fifth fresh71))))
        ;; force eviction: play on to pass 230, then query pass 70 again
        (loop for p from 161 to 230 do (evs w 0 2 :seed 7 :pass p :loop loop))
        (unless repeat
          (false (unfolding-pass u 70))
          (false (unfolding-pass u 100))
          (true (unfolding-pass u 64))
          (true (unfolding-pass u 128))
          (true (unfolding-pass u 180))
          ;; bounded: 64 recent starts, the multiples of 64, the full passes
          ;; and the amortisation slack
          (true (<= (hash-table-count
                     (nami-patterns::unfold-run-passes
                      (nami-patterns::unfolding-last-run u)))
                    (+ 64 3 (floor 230 64) 1 16))))
        (is equalp first-time (evs w 0 2 :seed 7 :pass 70 :loop loop))
        (is equalp fresh71 (evs w 0 2 :seed 7 :pass 71 :loop loop))))))

(define-test cache-bound-dropped-pass
  :parent nami-patterns/tests
  (check-dropped-pass-exact nil)
  (check-dropped-pass-exact t))

(define-test generators-respect-context-salt
  :parent nami-patterns/tests
  (let ((c0 (make-context :seed 7 :salt 0))
        (c1 (make-context :seed 7 :salt 1)))
    (dolist (p (list (walk (fast 16 :x))
                     (markov (fast 16 :x) '((0 0 1 2) (1 0 1 2) (2 0 1 2)) :start 0)
                     (unfold (fast 16 :x) 0 (lambda (s v r) (declare (ignore v)) (values r (+ s r))))))
      (let ((a (mapcar #'event-value (query p 0 4 c0)))
            (b (mapcar #'event-value (query p 0 4 c1))))
        (false (equal a b))
        ;; Re-querying c0 and c1 stays deterministic (run cache keys on salt).
        (is equal a (mapcar #'event-value (query p 0 4 c0)))
        (is equal b (mapcar #'event-value (query p 0 4 c1)))))
    ;; (player-salt 1, fn-salt 0) differs from (player-salt 0, fn-salt 1).
    (false (equal (mapcar #'event-value (query (walk (fast 16 :x) :salt 0) 0 4 c1))
                  (mapcar #'event-value (query (walk (fast 16 :x) :salt 1) 0 4 c0))))))

(define-test unfolding-runs-evicts-stale-timeline-versions
  :parent nami-patterns/tests
  (let* ((tl (make-timeline :name :evict))
         (inner (seq :a :b :c :d))
         (w (walk inner)))
    (dotimes (i 200)
      (timeline-set tl :intensity 0 i)
      (query w 0 4 (make-context :timeline tl)))
    (let ((u (find-unfolding inner)))
      (true (not (null u)))
      (true (<= (hash-table-count (nami-patterns::unfolding-runs u)) 5)))))
