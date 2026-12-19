(in-package #:nami-patterns/tests)

(define-test context-timeline-and-cycle-choice
  :parent nami-patterns/tests
  (let* ((tl (make-timeline :name :ctx-tl))
         (c-no (make-context))
         (c-tl (make-context :timeline tl))
         (c-fixed (make-context :timeline tl :cycle (beats 3))))
    (is eql 4 (context-cycle c-no))
    (is eql nil (context-timeline c-no))
    (is eq :bar (context-cycle c-tl))
    (true (timeline-snapshot-p (context-timeline c-tl)))
    (is eql 3 (context-cycle c-fixed))
    (true (timeline-snapshot-p (context-timeline c-fixed)))
    ;; :cycle :bar without a timeline signals pattern-error
    (fail (make-context :cycle :bar) 'pattern-error)
    ;; Mutating tl after make-context does not mutate the captured snapshot
    (timeline-set tl :section (bar 1) :new)
    (fail (lane-at (context-timeline c-tl) :section 0) 'timeline-error)))

(define-test mid-query-snapshot-isolation
  :parent nami-patterns/tests
  (let ((tl (make-timeline :name :mid)))
    (timeline-set tl :intensity 0 10)
    (let ((p (with-timeline tl
               (pmap (lambda (v)
                       (timeline-set tl :intensity 0 999)
                       v)
                     (segment 2 (lane :intensity))))))
      (is equal '(10 10 10 10) (mapcar #'event-value (query p 0 8)))
      (is eql 999 (lane-at tl :intensity 0)))))

(define-test variable-length-bar-cycles
  :parent nami-patterns/tests
  ;; Bar 1 = 4/4 ([0, 4)), Bar 2 = 7/8 ([4, 15/2))
  (let ((tl (make-timeline :name :var)))
    (timeline-set tl :meter (bar 2) (meter '(7 8)))
    (let ((ctx (make-context :timeline tl)))
      ;; cycle-number: cycle 0 = [0, 4), cycle 1 = [4, 15/2)
      (is equal '((0 4 0 4 0) (4 15/2 4 15/2 1))
          (mapcar (lambda (e)
                    (list (event-whole-start e) (event-whole-end e)
                          (event-part-start e) (event-part-end e)
                          (event-value e)))
                  (query (cycle-number) 0 15/2 ctx)))
      ;; seq divides each bar proportionally: 4 steps -> 1 beat in bar 1, 7/8 beat in bar 2
      (let ((es (query (seq 1 2 3 4) 0 15/2 ctx)))
        (is eql 8 (length es))
        (is eql 1 (- (event-whole-end (first es)) (event-whole-start (first es))))
        (is eql 7/8 (- (event-whole-end (fifth es)) (event-whole-start (fifth es)))))
      ;; steps, euclid, rev, rotate-each, saw
      (is equal '(4 3 2 1 4 3 2 1)
          (mapcar #'event-value (query (rev (seq 1 2 3 4)) 0 15/2 ctx)))
      (is equal '(1 2 3 4 2 3 4 1)
          (mapcar #'event-value (query (rotate-each 4 (seq 1 2 3 4)) 0 15/2 ctx)))
      (is eql 3 (length (query (euclid 3 8) 0 4 ctx)))
      (is eql 3 (length (query (euclid 3 8) 4 15/2 ctx)))
      (let ((s1 (query (steps "x-x-") 0 4 ctx))
            (s2 (query (steps "x-x-") 4 15/2 ctx)))
        (is eql 2 (length s1))
        (is eql 2 (length s2))
        (is eql 2 (- (event-whole-end (first s1)) (event-whole-start (first s1))))
        (is eql 7/4 (- (event-whole-end (first s2)) (event-whole-start (first s2)))))
      (is eql 0.5d0 (event-value (first (query saw 4 15/2 ctx))))
      ;; cat scales child cycle m linearly into target bar n
      (let ((ce (query (cat (seq 1 2) (seq 3 4)) 0 15/2 ctx)))
        (is eql 0 (event-whole-start (first ce)))
        (is eql 2 (event-whole-end (first ce)))
        (is eql 4 (event-whole-start (third ce)))
        (is eql 23/4 (event-whole-end (third ce)))
        (is eql 23/4 (event-whole-start (fourth ce)))
        (is eql 15/2 (event-whole-end (fourth ce)))
        (is equal '(1 2 3 4) (mapcar #'event-value ce)))
      ;; Split consistency across the 4/4 -> 7/8 bar boundary
      (let ((p (cat (seq 1 2) (seq 3 4))))
        (flet ((sig (es)
                 (defragment
                  (mapcar (lambda (e)
                            (list (event-whole-start e) (event-whole-end e)
                                  (event-part-start e) (event-part-end e)
                                  (event-value e)))
                          es))))
          (is equal (sig (query p 0 15/2 ctx))
              (sig (append (query p 0 5 ctx) (query p 5 15/2 ctx))))))
      ;; Fixed grid with (with-cycle (beats 4) p) ignores the 7/8 meter change
      (let ((fe (query (with-cycle (beats 4) (seq 1 2 3 4)) 0 8 ctx)))
        (is eql 8 (length fe))
        (is eql 4 (event-whole-start (fifth fe)))
        (is eql 5 (event-whole-end (fifth fe)))))))

(define-test unfold-cache-invalidates-on-timeline-change
  :parent nami-patterns/tests
  (let ((tl (make-timeline :name :gen))
        (w (walk (seq :a :b :c :d))))
    (let ((v1 (mapcar #'event-value (query w 0 8 (make-context :timeline tl)))))
      ;; Mutate timeline meter at bar 2 -> new snapshot version
      (timeline-set tl :meter (bar 2) (meter '(7 8)))
      (let ((v2 (mapcar #'event-value (query w 0 15/2 (make-context :timeline tl)))))
        ;; Re-querying stays deterministic on both snapshots
        (is equal v2 (mapcar #'event-value (query w 0 15/2 (make-context :timeline tl))))
        ;; Wait: bar 1+2 still has 4+4=8 onsets; verify changing timeline doesn't corrupt cache
        ;; Now test with a pattern that changes onset count (e.g. fast 2 in bar 2 or different timeline)
        ;; Distinct timelines with the same :name and version do not collide in unfolding-runs
        (let* ((tl-a (make-timeline :name :same :meter '(4 4)))
               (tl-b (make-timeline :name :same :meter '(7 8)))
               (ea (query w 4 6 (make-context :timeline tl-a)))
               (eb (query w 4 6 (make-context :timeline tl-b))))
          (is eql 4 (event-whole-start (first ea)))
          (is eql 7/2 (event-whole-start (first eb))))
        (is equal v1 (mapcar #'event-value (query w 0 8 (make-context :timeline (make-timeline :name :gen)))))))))

(define-test lane-pattern-queries
  :parent nami-patterns/tests
  (let ((tl (make-timeline :name :lanes)))
    (timeline-set tl :intensity 0 0 :kind :ramp :curve :linear)
    (timeline-set tl :intensity 4 1)
    (timeline-set tl :kick-sample (bar 1) :bd1)
    (let ((p (with-timeline tl
               (!> (as-field :s (lane :kick-sample))
                   (as-field :amp (segment 2 (lane :intensity)))))))
      (let ((es (query p 0 4)))
        (is eql 2 (length es))
        (is eq :bd1 (field (event-value (first es)) :s))
        (is eql 1/4 (field (event-value (first es)) :amp))
        (is eql 3/4 (field (event-value (second es)) :amp))))
    ;; Error when queried without a timeline
    (fail (query (lane :intensity) 0 4 (make-context)) 'timeline-error)))

(define-test with-timeline-freezes-across-cat-and-stack
  :parent nami-patterns/tests
  ;; (cat x x) where x edits tl mid-query
  (let ((tl (make-timeline)))
    (timeline-set tl :x 0 10)
    (let* ((x (with-timeline tl
                (pmap (lambda (v)
                        (timeline-set tl :x 0 999)
                        v)
                      (segment 1 (lane :x)))))
           (p (cat x x)))
      (is equal '(10 10) (mapcar #'event-value (query p 0 8)))))
  ;; (stack x y) where x edits tl mid-query
  (let ((tl (make-timeline)))
    (timeline-set tl :x 0 10)
    (let ((p (stack (with-timeline tl
                      (pmap (lambda (v)
                              (timeline-set tl :x 0 999)
                              v)
                            (segment 1 (lane :x))))
                    (with-timeline tl (segment 1 (lane :x))))))
      (is equal '(10 10) (mapcar #'event-value (query p 0 4)))))
  ;; apply-groove across (cat g g) where first branch mutates tl's :groove lane
  (let ((tl (make-timeline)))
    (timeline-set tl :groove 0 (make-groove 2 '(0 1/16)))
    (let* ((g (apply-groove tl
                            (pmap (lambda (v)
                                    (timeline-set tl :groove 0 (make-groove 2 '(0 1/4)))
                                    v)
                                  (fast 2 (fields :a 1)))))
           (p (cat g g)))
      (is equal '(0 33/16 4 97/16) (mapcar #'event-part-start (query p 0 8))))))

(define-test with-timeline-keeps-explicit-outer-cycle
  :parent nami-patterns/tests
  (let ((tl (make-timeline :name :outer)))
    (timeline-set tl :meter (bar 2) (meter '(7 8)))
    ;; Explicit numeric outer cycle (with-cycle 4 ...) must not be overridden to :bar
    (let* ((p (with-cycle 4 (with-timeline tl (seq 1 2 3 4))))
           (es (query p 0 8)))
      (is eql 8 (length es))
      (is eql 4 (event-whole-start (fifth es)))
      (is eql 5 (event-whole-end (fifth es))))))

(define-test context-with-preserves-cycle-explicit
  :parent nami-patterns/tests
  (let ((tl (make-timeline :name :cw))
        (p (per-cycle :x)))
    (timeline-set tl :meter (bar 2) (meter '(7 8)))
    ;; With explicit outer (with-cycle 4 ...), both pass 0 and pass 1 must use 4-beat cycles
    (let ((pat (with-cycle 4 (degrade-by 0 (with-timeline tl p) :repeat-each-pass t))))
      (dolist (pass '(0 1))
        (let ((es (query pat 0 8 (make-context :pass pass))))
          (is equal '(4 8) (mapcar #'event-whole-end es)))))
    ;; Without with-cycle, both pass 0 and pass 1 must use :bar (4/4 then 7/8)
    (let ((pat (degrade-by 0 (with-timeline tl p) :repeat-each-pass t)))
      (dolist (pass '(0 1))
        (let ((es (query pat 0 15/2 (make-context :pass pass))))
          (is equal '(4 15/2) (mapcar #'event-whole-end es)))))))

(define-test concurrent-timeline-versions-do-not-thrash-generator-cache
  :parent nami-patterns/tests
  (let* ((steps 0)
         (tl (make-timeline :name :thrash))
         (snap1 (timeline-snapshot tl)))
    (timeline-set tl :section (bar 1) :a)
    (let* ((snap2 (timeline-snapshot tl))
           (ctx1 (make-context :timeline snap1))
           (ctx2 (make-context :timeline snap2))
           (g (unfold (per-cycle :x) 0
                      (lambda (s time ctx)
                        (declare (ignore time ctx))
                        (incf steps)
                        (values s (1+ s))))))
      ;; First query on each snapshot computes 2 steps each (4 total).
      (is equal '(0 1) (mapcar #'event-value (query g 0 8 ctx1)))
      (is equal '(0 1) (mapcar #'event-value (query g 0 8 ctx2)))
      (is = 4 steps)
      ;; Re-querying both snapshots alternately must hit both cached runs (0 extra steps).
      (is equal '(0 1) (mapcar #'event-value (query g 0 8 ctx1)))
      (is equal '(0 1) (mapcar #'event-value (query g 0 8 ctx2)))
      (is = 4 steps)))
  ;; Derived timeline whose parent mutates >4 times evicts oldest parent versions, keeping newest.
  (let* ((steps 0)
         (parent (make-timeline :name :parent))
         (child (derive-timeline parent :name :child))
         (g (unfold (per-cycle :x) 0
                    (lambda (s time ctx)
                      (declare (ignore time ctx))
                      (incf steps)
                      (values s (1+ s)))))
         (snaps (loop for i from 1 to 6
                      do (timeline-set parent :section (bar 1) i)
                      collect (timeline-snapshot child))))
    (dolist (s snaps)
      (query g 0 8 (make-context :timeline s)))
    (let ((after-fill steps))
      ;; Newest snapshot (6th) must still be cached (0 extra steps).
      (query g 0 8 (make-context :timeline (sixth snaps)))
      (is = after-fill steps)
      ;; Oldest snapshot (1st) was evicted (>4 versions), so re-querying it recomputes.
      (query g 0 8 (make-context :timeline (first snaps)))
      (true (> steps after-fill)))))

(define-test sample-pattern-at-freezes-with-timeline-outside-query
  :parent nami-patterns/tests
  (let ((tl1 (make-timeline :name :tl1))
        (tl2 (make-timeline :name :tl2)))
    (timeline-set tl2 :v (bar 1) 42)
    (timeline-set tl1 :p (bar 1) (with-timeline tl2 (lane :v)) :kind :pattern)
    (is eql 42 (lane-at tl1 :p 0))))
