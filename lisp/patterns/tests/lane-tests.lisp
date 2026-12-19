(in-package #:nami-patterns/tests)

(define-test lane-entry-kinds
  :parent nami-patterns/tests
  ;; :held (default)
  (let ((tl (make-timeline :name :main)))
    (timeline-set tl :section (bar 1) :intro)
    (timeline-set tl :section (bar 3) :verse)
    (is eq :intro (lane-at tl :section 0))
    (is eq :intro (lane-at tl :section 7))
    (is eq :verse (lane-at tl :section (bar 3)))
    (is eq :verse (lane-at tl :section (bar 10)))
    ;; :ramp (:linear, :exp, :sine, :smoothstep, numeric curve)
    (timeline-set tl :intensity 0 0 :kind :ramp :curve :linear)
    (timeline-set tl :intensity 4 1)
    (is eql 1/2 (lane-at tl :intensity 2))
    (is eql 1 (lane-at tl :intensity 4))
    (timeline-set tl :exp-lane 0 1 :kind :ramp :curve :exp)
    (timeline-set tl :exp-lane 4 16)
    (true (< (abs (- (lane-at tl :exp-lane 2) 4d0)) 1d-12))
    (dolist (curve '(:sine :smoothstep 2))
      (timeline-set tl :curved 0 0 :kind :ramp :curve curve)
      (timeline-set tl :curved 4 1)
      (let ((v (lane-at tl :curved 2)))
        (true (and (>= v 0) (<= v 1)))))
    ;; Non-numeric :ramp signals pattern-error
    (fail (timeline-set tl :bad 0 :not-a-number :kind :ramp) 'pattern-error)
    ;; :computed (pure function (snap beats pass); returning a function signals fields-error)
    (timeline-set tl :vel 0 (lambda (snap beats pass)
                              (declare (ignore snap))
                              (+ beats pass))
                  :kind :computed)
    (is eql 5 (lane-at tl :vel 2 :pass 3))
    (timeline-set tl :bad-fn 0 (lambda (snap beats pass)
                                 (declare (ignore snap beats pass))
                                 (lambda (x) x))
                  :kind :computed)
    (fail (lane-at tl :bad-fn 0) 'fields-error)
    (fail (query (with-timeline tl (segment 1 (lane :bad-fn))) 0 4) 'fields-error)
    ;; :pattern (queried at beats with pass)
    (timeline-set tl :accent 0 (seq 10 20 30 40) :kind :pattern)
    (is eql 10 (lane-at tl :accent 0))
    (is eql 20 (lane-at tl :accent 1))
    (is eql 40 (lane-at tl :accent 3))))

(define-test lane-remove-clear-and-errors
  :parent nami-patterns/tests
  (let ((tl (make-timeline :name :song)))
    ;; Missing :harmony / :scale / unset user lane signals timeline-error naming timeline, lane, bar, beat
    (handler-case (progn (harmony-at tl (bar 2 3/2)) (fail "expected timeline-error"))
      (timeline-error (c)
        (is eq :song (timeline-error-timeline c))
        (is eq :harmony (timeline-error-lane c))
        (is eql 2 (timeline-error-bar c))
        (is eql 3/2 (timeline-error-beat c))))
    (fail (scale-at tl (bar 1)) 'timeline-error)
    (fail (lane-at tl :kick-sample (bar 1)) 'timeline-error)
    ;; :default overrides error
    (is eq :fallback (lane-at tl :kick-sample (bar 1) :default :fallback))
    (is eql nil (lane-at tl :kick-sample (bar 1) :default nil))
    ;; Remove & clear
    (timeline-set tl :kick-sample (bar 1) :k1)
    (timeline-set tl :kick-sample (bar 3) :k2)
    (is eq :k2 (lane-at tl :kick-sample (bar 3)))
    (timeline-remove tl :kick-sample (bar 3))
    (is eq :k1 (lane-at tl :kick-sample (bar 3)))
    (timeline-clear tl :kick-sample)
    (fail (lane-at tl :kick-sample (bar 1)) 'timeline-error)
    ;; Built-in helpers: harmony-at, scale-at, nadai-at
    (is eql 4 (nadai-at tl (bar 1)))
    (let ((cmaj (nami-scales:find-scale :12-edo-a440))
          (ch (nami-scales:chord :cmaj)))
      (timeline-set tl :harmony (bar 1) ch)
      (timeline-set tl :scale (bar 1) cmaj)
      (timeline-set tl :nadai (bar 1) :tisra)
      (is eq ch (harmony-at tl (bar 1)))
      (is eq cmaj (scale-at tl (bar 1)))
      (is eql 3 (nadai-at tl (bar 1))))
    ;; Removing bar 1 :meter or 0 beats :tempo is rejected
    (fail (timeline-remove tl :meter (bar 1)) 'pattern-error)
    (fail (timeline-remove tl :tempo 0) 'pattern-error)))

(define-test snapshot-isolation
  :parent nami-patterns/tests
  (let ((tl (make-timeline :name :iso)))
    (timeline-set tl :intensity 0 10)
    (let ((snap (timeline-snapshot tl)))
      ;; Mutating tl after capturing snap does not affect snap
      (timeline-set tl :intensity 0 99)
      (is eql 10 (lane-at snap :intensity 0))
      (is eql 99 (lane-at tl :intensity 0)))
    ;; Mutating tl inside a :computed lane cannot mix versions within one snap
    (timeline-set tl :mutator 0 (lambda (s beat pass)
                                  (declare (ignore beat pass))
                                  (timeline-set tl :intensity 0 777)
                                  (lane-at s :intensity 0))
                  :kind :computed)
    (let ((snap (timeline-snapshot tl)))
      (is eql 99 (lane-at snap :mutator 0))
      (is eql 777 (lane-at tl :intensity 0)))))

(define-test derived-timelines-and-convert-position
  :parent nami-patterns/tests
  (let* ((parent (make-timeline :name :parent :tempo 120))
         (child (derive-timeline parent :name :child :ratio 3/2)))
    (is eq parent (timeline-parent child))
    (is eql 3/2 (timeline-ratio child))
    ;; Inherit parent lanes scaled by ratio: parent 2 beats = child 3 beats
    (timeline-set parent :section 0 :a)
    (timeline-set parent :section 2 :b)
    (is eq :a (lane-at child :section 2))
    (is eq :b (lane-at child :section 3))
    ;; Local override shadows without mutating parent
    (timeline-set child :section 3 :child-b)
    (is eq :child-b (lane-at child :section 3))
    (is eq :b (lane-at parent :section 2))
    ;; Derived snapshot freezes parent snapshot too
    (let ((csnap (timeline-snapshot child)))
      (timeline-set parent :section 0 :mutated-a)
      (is eq :a (lane-at csnap :section 0)))
    ;; convert-position across derived timelines (exact rational), including snapshot-to-timeline
    (is eql 3 (convert-position parent child 2))
    (is eql 2 (convert-position child parent 3))
    (is eql 3 (convert-position (timeline-snapshot parent) child 2))
    (is eql 2 (convert-position (timeline-snapshot child) parent 3))
    ;; convert-position across independent timelines (via beats->seconds / seconds->beats)
    (let ((t1 (make-timeline :tempo 120))
          (t2 (make-timeline :tempo 60)))
      ;; 4 beats at 120 bpm = 2s = 2 beats at 60 bpm
      (is eql 2 (convert-position t1 t2 4))
      (is eql 4 (convert-position t2 t1 2)))))

(define-test pattern-lane-uses-snapshot-and-bar-cycle
  :parent nami-patterns/tests
  (let ((tl (make-timeline :meter '(7 8))))
    (timeline-set tl :p 0 (seq 1 2 3 4 5 6 7) :kind :pattern)
    ;; 7/8 bar = 7/2 beats: 7/2 beats wraps back to 1; 1/2 beats is step 2
    (is eql 1 (lane-at tl :p 7/2))
    (is eql 2 (lane-at tl :p 1/2))
    ;; :pattern lane reading (lane :x) sees the same timeline snapshot
    (timeline-set tl :x 0 5)
    (timeline-set tl :q 0 (segment 1 (lane :x)) :kind :pattern)
    (is eql 5 (lane-at tl :q 0))))

(define-test derived-timeline-inherits-meter-and-tempo
  :parent nami-patterns/tests
  (let* ((p (make-timeline :name :p :tempo 120))
         (c (derive-timeline p :name :c :ratio 3/2)))
    ;; Inherited meter from parent (scaled by ratio 3/2: 7/2 * 3/2 = 21/4)
    (timeline-set p :meter (bar 1) (meter '(7 8)))
    (is eql 21/4 (meter-bar-length (meter-at c 0)))
    ;; Inherited tempo scaled by ratio, and beats->seconds agrees with convert-position
    (is eql 180 (tempo-at c 0))
    (is eql (beats->seconds p 2) (beats->seconds c 3))
    (is eql 3 (seconds->beats c (beats->seconds p 2)))
    ;; Local override stops inheriting that lane
    (timeline-set c :tempo 0 90)
    (is eql 90 (tempo-at c 0))
    (is eql 2 (beats->seconds c 3))
    ;; Parent meter still inherited (scaled)
    (is eql 21/4 (meter-bar-length (meter-at c 0)))))

(define-test computed-lane-preserves-lists
  :parent nami-patterns/tests
  (let ((tl (make-timeline)))
    (timeline-set tl :register 0 (lambda (s b p) (declare (ignore s b p)) '(:bass (36 60))) :kind :computed)
    (is equal '(36 60) (register-at tl 0 :part :bass))
    (timeline-set tl :improper 0 (lambda (s b p) (declare (ignore s b p)) '(1 . 2)) :kind :computed)
    (timeline-set tl :nested-fn 0 (lambda (s b p) (declare (ignore s b p)) (list 1 #'car)) :kind :computed)
    (fail (lane-at tl :improper 0) 'fields-error)
    (fail (lane-at tl :nested-fn 0) 'fields-error)))

(define-test derived-timeline-meter-set-preserves-parent-map
  :parent nami-patterns/tests
  (let* ((p (make-timeline :name :p))
         (c (derive-timeline p :name :c :ratio 3/2)))
    (is eql 6 (bar->beats c (bar 2)))
    (timeline-set c :meter (bar 3) (meter '(3 4)))
    (is eql 6 (bar->beats c (bar 2)))
    (is eql 12 (bar->beats c (bar 3)))
    (is eql 15 (bar->beats c (bar 4))))
  ;; Parent with a meter change at bar 2 before child sets bar 4
  (let* ((p (make-timeline :name :p2))
         (c (derive-timeline p :name :c2 :ratio 3/2)))
    (timeline-set p :meter (bar 2) '(7 8))
    (timeline-set c :meter (bar 4) '(3 4))
    (is eql 6 (bar->beats c (bar 2)))
    (is eql 45/4 (bar->beats c (bar 3)))
    (is eql 33/2 (bar->beats c (bar 4)))))

(define-test derived-timeline-tempo-set-preserves-parent-map-and-convert-position
  :parent nami-patterns/tests
  (let* ((p (make-timeline :name :p :tempo 120))
         (c (derive-timeline p :name :c :ratio 3/2)))
    (timeline-set p :tempo 8 60)
    (timeline-set c :tempo 3 150)
    ;; Child inherits parent tempo only up to its first own entry (beat 3); from 3 onward child owns tempo.
    (is eql 180 (tempo-at c 0))
    (is eql 150 (tempo-at c 3))
    (is eql 150 (tempo-at c 12)))
  ;; convert-position agrees with child's own tempo when locally overridden
  (let* ((p (make-timeline :name :p :tempo 120))
         (c (derive-timeline p :name :c :ratio 3/2)))
    (timeline-set c :tempo 0 60)
    (is eql 2 (convert-position p c 4))
    (is eql 4 (convert-position c p 2))))

(define-test pattern-lane-respects-seed-and-salt
  :parent nami-patterns/tests
  (let ((tl (make-timeline)))
    (timeline-set tl :r 0 (rand) :kind :pattern)
    (let ((p (with-timeline tl (segment 4 (lane :r)))))
      (let ((s0 (mapcar #'event-value (query p 0 4 (make-context :seed 0))))
            (s9 (mapcar #'event-value (query p 0 4 (make-context :seed 9))))
            (k9 (mapcar #'event-value (query p 0 4 (make-context :seed 0 :salt 9)))))
        (false (equal s0 s9))
        (false (equal s0 k9))))))

(define-test entries-and-loops-stored-as-written
  :parent nami-patterns/tests
  ;; Lane entries written as (bar n) track later :meter changes; beat-written entries stay fixed.
  (let ((tl (make-timeline :meter '(4 4) :tempo 120)))
    (timeline-set tl :section (bar 1) :a)
    (timeline-set tl :section (bar 3) :b)       ; initially beat 8
    (timeline-set tl :marker 8 :at-beat-8)      ; explicitly beat 8
    (timeline-set tl :tempo (bar 3) 90)         ; initially beat 8
    (timeline-set tl :cue (bar 3) (make-cue :c1 :go))
    (set-loop tl 2)                             ; bars 1..2 -> initially (0 . 8)
    (is eql :b (lane-at tl :section 8))
    (is eql 90 (tempo-at tl 8))
    (is equal '(0 . 8) (timeline-loop tl))
    ;; Change bar 2 from 4/4 to 3/4 -> bar 3 moves from beat 8 to beat 7!
    (timeline-set tl :meter (bar 2) (meter '(3 4)))
    (is eql 7 (bar->beats tl (bar 3)))
    (is eql :b (lane-at tl :section (bar 3)))
    (is eql :b (lane-at tl :section 7))
    (is eql :a (lane-at tl :section 13/2))
    ;; Beat-written entry stayed at beat 8 (now bar 3 beat 2)
    (is eql nil (lane-at tl :marker 7 :default nil))
    (is eql :at-beat-8 (lane-at tl :marker 8))
    ;; Tempo entry at (bar 3) moved to beat 7
    (is eql 120 (tempo-at tl 13/2))
    (is eql 90 (tempo-at tl 7))
    ;; Cue at (bar 3) moved to beat 7
    (is equal '(7) (mapcar #'car (cues-in tl 6 8)))
    ;; Loop (bars 1..2) updated from (0 . 8) to (0 . 7)
    (is equal '(0 . 7) (timeline-loop tl))
    ;; Explicit bar-range loop also tracks meter changes
    (set-loop tl (bar 2) (bar 4))               ; bar 2 = 4, bar 4 = 10
    (is equal '(4 . 10) (timeline-loop tl))
    (timeline-set tl :meter (bar 2) (meter '(5 4))) ; bar 2 = 4, bar 4 = 14
    (is equal '(4 . 14) (timeline-loop tl))
    ;; Beat-written loop stays fixed across meter changes
    (set-loop tl 2 6)
    (timeline-set tl :meter (bar 2) (meter '(3 4)))
    (is equal '(2 . 6) (timeline-loop tl))))

(define-test derived-timeline-merges-parent-changes-and-resolves-as-written
  :parent nami-patterns/tests
  ;; Parent :meter and :tempo changes made AFTER child sets local :meter/:tempo reach child.
  (let* ((p (make-timeline :name :p :meter '(4 4) :tempo 120))
         (c (derive-timeline p :name :c :ratio 3/2)))
    ;; Child sets local meter at bar 4 (5/4) and local tempo at bar 4 (100),
    ;; plus an as-written :section at (bar 5) and a 4-bar loop.
    (timeline-set c :meter (bar 4) (meter '(5 4)))
    (timeline-set c :tempo (bar 4) 100)
    (timeline-set c :section (bar 5) :bridge)
    (set-loop c 4)
    ;; Initially: bars 1..3 inherit parent 4/4 scaled by 3/2 = 6 beats each; bar 4 = 5 beats.
    ;; Bar 4 starts at 18, bar 5 starts at 23.
    (is eql 18 (bar->beats c (bar 4)))
    (is eql 23 (bar->beats c (bar 5)))
    (is eql :bridge (lane-at c :section (bar 5)))
    (is eql :bridge (lane-at c :section 23))
    (is eql 100 (tempo-at c 18))
    (is equal '(0 . 23) (timeline-loop c))
    ;; Now parent changes meter at bar 2 to 3/4 (3 * 3/2 = 9/2 beats on child)
    ;; and tempo at beat 4 to 80 (child beat 6, bpm 120)!
    (timeline-set p :meter (bar 2) (meter '(3 4)))
    (timeline-set p :tempo 4 80)
    ;; Child's merged meter map: bar 1 = 6, bar 2 = 9/2, bar 3 = 9/2, bar 4 = 5 (child local!).
    ;; Bar 4 starts at 6 + 9/2 + 9/2 = 15; bar 5 starts at 15 + 5 = 20!
    (is eql 15 (bar->beats c (bar 4)))
    (is eql 20 (bar->beats c (bar 5)))
    ;; Child's as-written (bar 5) :section resolved against the merged meter map -> beat 20!
    (is eql :bridge (lane-at c :section (bar 5)))
    (is eql :bridge (lane-at c :section 20))
    (is eql nil (lane-at c :section 19 :default nil))
    ;; Child's as-written (bar 4) :tempo resolved against the merged meter map -> beat 15!
    ;; Parent's later tempo change at parent beat 4 (= child beat 6, bpm 120) also reached child!
    (is eql 180 (tempo-at c 0))
    (is eql 120 (tempo-at c 6))
    (is eql 100 (tempo-at c 15))
    ;; Child's 4-bar loop updated to (0 . 20)
    (is equal '(0 . 20) (timeline-loop c))
    ;; Removing child's local :meter at bar 4 lets parent's 3/4 re-emerge at bar 4!
    (timeline-remove c :meter (bar 4))
    (is eql 39/2 (bar->beats c (bar 5)))
    (is eql :bridge (lane-at c :section 39/2))))

(define-test task5-review-edge-cases
  :parent nami-patterns/tests
  ;; 1. Derived tempo ramp: parent's trailing :ramp survives when child adds a later local tempo.
  (let* ((p (make-timeline :name :p :tempo 120))
         (c (derive-timeline p :name :c :ratio 1)))
    (timeline-set p :tempo 0 120 :kind :ramp :curve :linear)
    (timeline-set c :tempo 8 180)
    (is eql 150 (tempo-at c 4)))
  ;; 2. timeline-set :meter rejects shrinking a bar past a stored (bar n beat) entry;
  ;; removing the entry first allows the meter change.
  (let ((tl (make-timeline :meter '(4 4))))
    (timeline-set tl :section (bar 2 4) :late)
    (fail (timeline-set tl :meter (bar 2) (meter '(3 4))) 'timeline-error)
    (timeline-remove tl :section (bar 2 4))
    (timeline-set tl :meter (bar 2) (meter '(3 4)))
    (is eql :none (lane-at tl :section (bar 2 1) :default :none)))
  ;; 3. timeline-clear on :tempo retains the active beat-0 entry written as (bar 1).
  (let ((tl (make-timeline :tempo 120)))
    (timeline-set tl :tempo (bar 1) 140)
    (timeline-set tl :tempo (bar 3) 90)
    (timeline-clear tl :tempo)
    (is eql 140 (tempo-at tl 0))
    (is eql 140 (tempo-at tl (bar 3))))
  ;; 4. Deduplicated resolved beats: ramp targets the newer entry when meter change causes collision.
  (let ((tl (make-timeline :meter '(4 4))))
    (timeline-set tl :x 0 0 :kind :ramp :curve :linear)
    (timeline-set tl :x 3 10)
    (timeline-set tl :x (bar 2) 20)
    ;; Change bar 1 to 3/4 -> (bar 2) moves to beat 3, shadowing the older beat-3 entry (10).
    (timeline-set tl :meter (bar 1) (meter '(3 4)))
    (is eql 10 (lane-at tl :x 3/2))
    (is eql 20 (lane-at tl :x 3))))

(define-test derived-meter-scaling-anga-and-metric-weight
  :parent nami-patterns/tests
  ;; Adi tala (4+2+2 = 8 beats) derived with ratio 2 (16 child beats/bar):
  ;; anga-at across child beats 0, 2, 4, 6, 8, 10, 12, 14 -> (1 1 1 1 2 2 3 3)
  (let* ((p (make-timeline :name :adi-p :meter :adi))
         (c (derive-timeline p :name :adi-c :ratio 2)))
    (is eql 16 (meter-bar-length (meter-at c 0)))
    (is equal '(1 1 1 1 2 2 3 3)
        (loop for b from 0 below 16 by 2 collect (anga-at c b)))
    (is equal '(1 1/2 1/2 1/2 3/4 1/2 3/4 1/2)
        (loop for b from 0 below 16 by 2 collect (metric-weight-at c b)))
    ;; With a local meter at bar 2 (3/4, unscaled), bar 1 keeps scaled Adi and bar 2 uses 3/4
    (timeline-set c :meter (bar 2) (meter '(3 4)))
    (is eql 16 (meter-bar-length (meter-at c (bar 1))))
    (is eql 3 (meter-bar-length (meter-at c (bar 2))))
    (is equal '(1 2 3)
        (loop for b from 16 below 19 collect (anga-at c b)))
    (is equal '(1 3/4 3/4)
        (loop for b from 16 below 19 collect (metric-weight-at c b)))))

(define-test derived-child-independence
  :parent nami-patterns/tests
  ;; A :meter '(7 8) child stays 7/8 after parent changes to 3/4.
  (let* ((p (make-timeline :name :p-ind :meter '(4 4)))
         (c (derive-timeline p :name :c-ind :meter '(7 8))))
    (timeline-set p :meter (bar 1) (meter '(3 4)))
    (timeline-set p :meter (bar 2) (meter '(5 4)))
    (is eql 7/2 (meter-bar-length (meter-at c (bar 1))))
    (is eql 7/2 (meter-bar-length (meter-at c (bar 2))))
    (is eql 7/2 (meter-bar-length (meter-at c (bar 3)))))
  ;; A :tempo 90 child stays 90 after parent changes tempo.
  (let* ((p (make-timeline :name :pt-ind :tempo 120))
         (c (derive-timeline p :name :ct-ind :tempo 90)))
    (timeline-set p :tempo 0 60)
    (timeline-set p :tempo 4 150)
    (is eql 90 (tempo-at c 0))
    (is eql 90 (tempo-at c 4))
    (is eql 90 (tempo-at c 8)))
  ;; A child with no own meter still follows parent edits.
  (let* ((p (make-timeline :name :p-fol :meter '(4 4)))
         (c (derive-timeline p :name :c-fol :ratio 2)))
    (timeline-set p :meter (bar 2) (meter '(3 4)))
    (is eql 8 (meter-bar-length (meter-at c (bar 1))))
    (is eql 6 (meter-bar-length (meter-at c (bar 2)))))
  ;; A child setting its first own entry at bar 3 / beat 6 inherits parent ONLY before it.
  (let* ((p (make-timeline :name :p-cut :meter '(4 4) :tempo 120))
         (c (derive-timeline p :name :c-cut :ratio 3/2)))
    (timeline-set c :meter (bar 3) (meter '(5 4)))
    (timeline-set p :meter (bar 2) (meter '(3 4)))
    (timeline-set p :meter (bar 4) (meter '(7 8)))
    ;; Bar 1 = 6, bar 2 = 9/2 (from parent), bar 3 = 5, bar 4 = 5 (parent's bar 4 ignored!)
    (is eql 6 (meter-bar-length (meter-at c (bar 1))))
    (is eql 9/2 (meter-bar-length (meter-at c (bar 2))))
    (is eql 5 (meter-bar-length (meter-at c (bar 3))))
    (is eql 5 (meter-bar-length (meter-at c (bar 4))))
    (timeline-set c :tempo 6 100)
    (timeline-set p :tempo 2 80)  ; child beat 3 (< 6): inherited (80 * 3/2 = 120)
    (timeline-set p :tempo 8 60)  ; child beat 12 (>= 6): ignored!
    (is eql 180 (tempo-at c 0))
    (is eql 120 (tempo-at c 3))
    (is eql 100 (tempo-at c 6))
    (is eql 100 (tempo-at c 12))))

(define-test meter-change-rejects-entry-past-bar-end
  :parent nami-patterns/tests
  (let ((tl (make-timeline :name :shrink :meter '(4 4))))
    (timeline-set tl :section (bar 2 4) :late)
    (let ((err (handler-case
                   (progn (timeline-set tl :meter (bar 2) (meter '(3 4))) nil)
                 (timeline-error (c) c))))
      (true (typep err 'timeline-error))
      (is eq :section (timeline-error-lane err))
      (is eql 2 (timeline-error-bar err))
      (is eql 4 (timeline-error-beat err)))
    ;; Meter change was NOT applied: bar 2 is still 4/4 and :section is intact.
    (is eql 4 (meter-bar-length (meter-at tl (bar 2))))
    (is eql :late (lane-at tl :section (bar 2 4)))))

(define-test meter-remove-and-clear-reject-entry-past-bar-end
  :parent nami-patterns/tests
  ;; timeline-remove on :meter reverting bar 2 from 5/4 to 4/4 rejects (bar 2 5).
  (let ((tl (make-timeline :name :rem-shrink :meter '(4 4))))
    (timeline-set tl :meter (bar 2) (meter '(5 4)))
    (timeline-set tl :section (bar 2 5) :beat5)
    (let ((err (handler-case
                   (progn (timeline-remove tl :meter (bar 2)) nil)
                 (timeline-error (c) c))))
      (true (typep err 'timeline-error))
      (is eq :rem-shrink (timeline-error-timeline err))
      (is eq :section (timeline-error-lane err))
      (is eql 2 (timeline-error-bar err))
      (is eql 5 (timeline-error-beat err)))
    ;; Change was NOT applied.
    (is eql 5 (meter-bar-length (meter-at tl (bar 2))))
    (is eql :beat5 (lane-at tl :section (bar 2 5)))
    ;; timeline-clear on :meter also rejects (bar 2 5) without applying.
    (let ((err (handler-case
                   (progn (timeline-clear tl :meter) nil)
                 (timeline-error (c) c))))
      (true (typep err 'timeline-error))
      (is eq :rem-shrink (timeline-error-timeline err))
      (is eq :section (timeline-error-lane err))
      (is eql 2 (timeline-error-bar err))
      (is eql 5 (timeline-error-beat err)))
    (is eql 5 (meter-bar-length (meter-at tl (bar 2))))
    (is eql :beat5 (lane-at tl :section (bar 2 5))))
  ;; Derived child removing or clearing its own local meter when parent bar is shorter.
  (let* ((p (make-timeline :name :p-short :meter '(3 4)))
         (c (derive-timeline p :name :c-wide :meter '(5 4))))
    (timeline-set c :section (bar 1 5) :beat5)
    (let ((err (handler-case
                   (progn (timeline-remove c :meter (bar 1)) nil)
                 (timeline-error (c) c))))
      (true (typep err 'timeline-error))
      (is eq :c-wide (timeline-error-timeline err))
      (is eq :section (timeline-error-lane err))
      (is eql 1 (timeline-error-bar err))
      (is eql 5 (timeline-error-beat err)))
    (is eql 5 (meter-bar-length (meter-at c (bar 1))))
    (let ((err (handler-case
                   (progn (timeline-clear c :meter) nil)
                 (timeline-error (c) c))))
      (true (typep err 'timeline-error))
      (is eq :c-wide (timeline-error-timeline err))
      (is eq :section (timeline-error-lane err))
      (is eql 1 (timeline-error-bar err))
      (is eql 5 (timeline-error-beat err)))
    (is eql 5 (meter-bar-length (meter-at c (bar 1))))))

(define-test derived-snapshot-rejects-child-entry-past-bar-end
  :parent nami-patterns/tests
  ;; Parent shortens 4/4 -> 3/4; child (ratio 1) has entry at (bar 1 4).
  (let* ((p (make-timeline :name :p-der :meter '(4 4)))
         (c (derive-timeline p :name :c-der :ratio 1)))
    (timeline-set c :section (bar 1 4) :late)
    (timeline-set p :meter (bar 1) (meter '(3 4)))
    (let ((err (handler-case
                   (progn (timeline-snapshot c) nil)
                 (timeline-error (e) e))))
      (true (typep err 'timeline-error))
      (is eq :c-der (timeline-error-timeline err))
      (is eq :section (timeline-error-lane err))
      (is eql 1 (timeline-error-bar err))
      (is eql 4 (timeline-error-beat err)))
    ;; Removing the offending entry from the child recovers cleanly.
    (timeline-remove c :section (bar 1 4))
    (is eql 3 (meter-bar-length (meter-at c (bar 1)))))
  ;; Parent 4/4 -> 3/4 with ratio 2 (child bar 8 -> 6) and child entry at (bar 1 7).
  (let* ((p (make-timeline :name :p-r2 :meter '(4 4)))
         (c (derive-timeline p :name :c-r2 :ratio 2)))
    (timeline-set c :section (bar 1 7) :b7)
    (timeline-set p :meter (bar 1) (meter '(3 4)))
    (let ((err (handler-case
                   (progn (lane-at c :section (bar 1 1)) nil)
                 (timeline-error (e) e))))
      (true (typep err 'timeline-error))
      (is eq :c-r2 (timeline-error-timeline err))
      (is eq :section (timeline-error-lane err))
      (is eql 1 (timeline-error-bar err))
      (is eql 7 (timeline-error-beat err)))
    ;; Setting a local meter on the child also recovers cleanly.
    (timeline-set c :meter (bar 1) (meter '(8 4)))
    (is eql :b7 (lane-at c :section (bar 1 7))))
  ;; Parent 5/4 at bar 2 removed back to 4/4 pushes child's (bar 2 5) past bar end.
  (let* ((p (make-timeline :name :p-54 :meter '(4 4)))
         (c (derive-timeline p :name :c-54 :ratio 1)))
    (timeline-set p :meter (bar 2) (meter '(5 4)))
    (timeline-set c :section (bar 2 5) :b5)
    (timeline-remove p :meter (bar 2))
    (let ((err (handler-case
                   (progn (timeline-snapshot c) nil)
                 (timeline-error (e) e))))
      (true (typep err 'timeline-error))
      (is eq :c-54 (timeline-error-timeline err))
      (is eq :section (timeline-error-lane err))
      (is eql 2 (timeline-error-bar err))
      (is eql 5 (timeline-error-beat err)))))
