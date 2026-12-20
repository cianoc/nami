(in-package #:nami-patterns/tests)

(define-test timeline-loops-and-elapsed
  :parent nami-patterns/tests
  (let ((tl (make-timeline :name :looped)))
    (is eql nil (timeline-loop tl))
    ;; Without loop: elapsed->position returns (values elapsed 0)
    (is equal '(10 0) (multiple-value-list (elapsed->position tl 10)))
    (is equal 10 (position->next-elapsed tl 10 4))
    (is eql nil (position->next-elapsed tl 2 4))
    ;; (set-loop tl 4) -> bars 1..4 = [0, 16)
    (set-loop tl 4)
    (is equal '(0 . 16) (timeline-loop tl))
    (is equal '(0 . 16) (timeline-loop (timeline-snapshot tl)))
    ;; (set-loop tl (bar 5) (bar 9)) -> [16, 32)
    (set-loop tl (bar 5) (bar 9))
    (is equal '(16 . 32) (timeline-loop tl))
    ;; elapsed->position inside and before loop
    (is equal '(8 0) (multiple-value-list (elapsed->position tl 8)))
    (is equal '(16 0) (multiple-value-list (elapsed->position tl 16)))
    (is equal '(20 0) (multiple-value-list (elapsed->position tl 20)))
    (is equal '(16 1) (multiple-value-list (elapsed->position tl 32)))
    (is equal '(33/2 2) (multiple-value-list (elapsed->position tl (+ 48 1/2))))
    ;; position->next-elapsed
    (is eql 20 (position->next-elapsed tl 20 16))
    (is eql 36 (position->next-elapsed tl 20 21))
    (is eql 36 (position->next-elapsed tl 20 36))
    ;; Unreachable target >= (cdr loop) returns nil; target before loop returns nil if from > target
    (is eql nil (position->next-elapsed tl 32 16))
    (is eql nil (position->next-elapsed tl 40 0))
    (is eql 4 (position->next-elapsed tl 4 0))
    (is eql nil (position->next-elapsed tl 4 8))
    ;; Across meter change: bar 1 = 4/4 (4), bar 2 = 7/8 (7/2) -> 2-bar loop = [0, 15/2)
    (let ((tm (make-timeline)))
      (timeline-set tm :meter (bar 2) (meter '(7 8)))
      (set-loop tm 2)
      (is equal '(0 . 15/2) (timeline-loop tm))
      (is equal '(1/2 2) (multiple-value-list (elapsed->position tm 31/2))))
    ;; Clear and invalid loops
    (set-loop tl nil)
    (is eql nil (timeline-loop tl))
    (fail (set-loop tl 0) 'bad-span)
    (fail (set-loop tl -2) 'bad-span)
    (fail (set-loop tl (bar 5) (bar 5)) 'bad-span)
    (fail (set-loop tl (bar 5) (bar 3)) 'bad-span)
    (fail (set-loop tl 1.5) 'time-not-rational)))

(define-test four-level-swing-resolution
  :parent nami-patterns/tests
  (let ((tl (make-timeline :name :swung)))
    ;; No swing set -> (values 0 nil)
    (is equal '(0 nil) (multiple-value-list (resolve-swing tl 0)))
    ;; Level 4: timeline overall
    (timeline-set tl :swing (bar 1) '(:amount 1/3 :every 1/2))
    (is equal '(1/3 1/2) (multiple-value-list (swing-at tl 0)))
    (is equal '(1/3 1/2) (multiple-value-list (resolve-swing tl 0)))
    ;; Level 3: timeline per-part (:drums 1/2, :bass (:scale 1/2))
    (timeline-set tl :swing (bar 2) '(:drums (:amount 1/2 :every 1/4)
                                       :bass (:scale 1/2)
                                       :default (:amount 1/3 :every 1/2)))
    (is equal '(1/2 1/4) (multiple-value-list (resolve-swing tl (bar 2) :part :drums)))
    (is equal '(1/6 1/2) (multiple-value-list (resolve-swing tl (bar 2) :part :bass)))
    (is equal '(1/3 1/2) (multiple-value-list (resolve-swing tl (bar 2) :part :keys)))
    ;; Level 2: player-swing overrides and scales Level 3/4
    (is equal '(1/4 1/2) (multiple-value-list
                           (resolve-swing tl (bar 2) :part :drums :player-swing '(:amount 1/4 :every 1/2))))
    (is equal '(1/4 1/4) (multiple-value-list
                           (resolve-swing tl (bar 2) :part :drums :player-swing '(:scale 1/2))))
    ;; Level 1: pattern-swing overrides and scales Level 2
    (is equal '(1/8 1/4) (multiple-value-list
                           (resolve-swing tl (bar 2) :part :drums
                                                     :player-swing '(:scale 1/2)
                                                     :pattern-swing '(:scale 1/2))))
    (is equal '(1/3 1) (multiple-value-list
                         (resolve-swing tl (bar 2) :part :drums
                                                   :player-swing 1/4
                                                   :pattern-swing '(:amount 1/3 :every 1))))
    ;; with-swing warps pattern using resolved swing and preserves phrase length
    (let* ((p (with-swing '(:amount 1/3 :every 1) (seq :a :b)))
           (ph (with-swing '(:amount 1/3 :every 1) (phrase (seq :a :b) 1))))
      (is evs= '((0 2/3 0 2/3 :a) (2/3 1 2/3 1 :b)) (evs p 0 1 :cycle 1))
      (is eql 1 (phrase-length ph))
      (is evs= (evs p 0 1 :cycle 1)
          (defragment (append (evs p 0 1/2 :cycle 1) (evs p 1/2 1 :cycle 1)))))
    ;; Zero-width query & multi-subdivision with-swing
    (let ((p2 (with-swing '(:amount 1/3 :every 1/2) (fast 4 (seq :a :b :c :d)))))
      (is evs= (evs p2 0 1 :cycle 1)
          (defragment (append (evs p2 0 1/3 :cycle 1) (evs p2 1/3 1 :cycle 1)))))
    (let ((n 0))
      (nami-patterns::%query (with-swing 1/3 saw) 1/3 1/3 (make-context :cycle 1)
                             (lambda (&rest args) (declare (ignore args)) (incf n)))
      (true (plusp n)))
    ;; Scale when amt = 0, :scale with :every, invalid specs
    (let ((tl0 (make-timeline)))
      (is equal '(0 1/2) (multiple-value-list
                          (resolve-swing tl0 0 :player-swing '(:scale 1/2 :every 1/2))))
      (fail (resolve-swing tl0 0 :player-swing '(:scale -1/2)) 'bad-span)
      (fail (resolve-swing tl0 0 :player-swing 0.5) 'time-not-rational)
      (fail (resolve-swing tl0 0 :player-swing 1) 'bad-span)
      (fail (resolve-swing tl0 0 :player-swing '(:amount 1/2 :every 0)) 'bad-span)
      (timeline-set tl0 :swing 0 2/3)
      (fail (resolve-swing tl0 0 :player-swing '(:scale 2)) 'bad-span))))

(define-test standard-lanes-and-helpers
  :parent nami-patterns/tests
  (let ((tl (make-timeline :name :std :meter (meter '(7 8) :grouping '(2 2 3)))))
    ;; :section, :intensity, :density, :transpose, :register
    (timeline-set tl :section (bar 1) :verse)
    (is eq :verse (section-at tl (bar 1)))
    (timeline-set tl :intensity 0 0 :kind :ramp :curve :linear)
    (timeline-set tl :intensity 4 1)
    (is eql 1/2 (intensity-at tl 2))
    (timeline-set tl :density (bar 1) 3/4)
    (is eql 3/4 (density-at tl (bar 1)))
    (is eql 0 (transpose-at tl (bar 1)))
    (timeline-set tl :transpose (bar 1) 2)
    (is eql 2 (transpose-at tl (bar 1)))
    (timeline-set tl :register (bar 1) '(:bass (36 60) :lead (60 84)))
    (is equal '(36 60) (register-at tl (bar 1) :part :bass))
    (is equal '(:bass (36 60) :lead (60 84)) (register-at tl (bar 1)))
    ;; :metric-weight defaults from meter grouping, overridable
    (is eql 1 (metric-weight-at tl (bar 1 1)))
    (is eql 3/4 (metric-weight-at tl (bar 1 2)))
    (timeline-set tl :metric-weight (bar 1 2) 1/8)
    (is eql 1/8 (metric-weight-at tl (bar 1 2)))
    ;; :key-signature explicit, derived from diatonic mode, nil for non-diatonic
    (is eql nil (key-signature-at tl (bar 1)))
    (timeline-set tl :mode (bar 1) (nami-scales:mode :major :g4))
    (is eql 1 (key-signature-at tl (bar 1)))
    (timeline-set tl :mode (bar 2) (nami-scales:mode :dorian :d4))
    (is eql 0 (key-signature-at tl (bar 2)))
    (timeline-set tl :mode (bar 3) (nami-scales:mode :major-pentatonic :c4))
    (is eql nil (key-signature-at tl (bar 3)))
    (timeline-set tl :key-signature (bar 3) -2)
    (is eql -2 (key-signature-at tl (bar 3)))))

(define-test groove-and-cue-lanes
  :parent nami-patterns/tests
  ;; Groove: microtiming + velocity
  (let* ((tl (make-timeline))
         (gr (make-groove 1/2 '(0 1/16) '(1 3/4))))
    (true (groove-p gr))
    (is eql 1/2 (groove-subdivision gr))
    (is equalp #(0 1/16) (groove-offsets gr))
    (is equalp #(1 3/4) (groove-velocities gr))
    (timeline-set tl :groove (bar 1) gr)
    (is eq gr (groove-at tl 0))
    (let* ((p (apply-groove tl (seq (fields :note 60 :velocity 1)
                                    (fields :note 62 :velocity 1))))
           (es (query p 0 1 (make-context :cycle 1))))
      ;; :groove is set at bar 1 (0 beats), so no pre-0 groove shifts into [0, 1)
      (is eql 0 (event-whole-start (first es)))
      (is eql 1/2 (event-whole-end (first es)))
      (is eql 1 (field (event-value (first es)) :velocity))
      (is eql 9/16 (event-whole-start (second es)))
      (is eql 17/16 (event-whole-end (second es)))
      (is eql 3/4 (field (event-value (second es)) :velocity)))
    ;; Direct groove object & validation errors
    (is eql 9/16 (event-whole-start (third (query (apply-groove gr (seq :a :b)) 0 1 (make-context :cycle 1)))))
    (fail (make-groove 1/2 '()) 'pattern-error)
    (fail (make-groove 1/2 '(0 0.5)) 'time-not-rational)
    (fail (make-groove 1/2 '(0 1/4) '(1)) 'pattern-error))
  ;; Cue: pure data only, rejects functions, never invokes actions on query
  (let* ((tl (make-timeline))
         (c1 (make-cue :drop :start-player :data '(:player :drums)))
         (c2 (make-cue :fill :scene :data :b)))
    (true (cue-p c1))
    (is eq :drop (cue-name c1))
    (is eq :start-player (cue-action c1))
    (is equal '(:player :drums) (cue-data c1))
    (fail (make-cue :bad (lambda () (error "must not run"))) 'fields-error)
    (timeline-set tl :cue 4 c1)
    (timeline-set tl :cue 8 c2)
    (is eq c1 (cue-at tl 4))
    (is equal (list (cons 4 c1) (cons 8 c2)) (cues-in tl 0 12))))

(define-test apply-groove-split-consistency
  :parent nami-patterns/tests
  (dolist (offs '((0 1/16) (-1/16 0) (-1/16 1/16)))
    (let* ((gr (make-groove 1/2 offs))
           (p (apply-groove gr (seq :a :b))))
      (dolist (split '(1/2 17/32 15/16))
        (is evs= (evs p 0 1 :cycle 1)
            (defragment (append (evs p 0 split :cycle 1)
                                (evs p split 1 :cycle 1)))))
      ;; Shifted parts are always clipped to [start, end)
      (dolist (span '((0 1) (1/2 1) (0 17/32) (17/32 1) (1 33/32)))
        (destructuring-bind (s e) span
          (dolist (ev (query p s e (make-context :cycle 1)))
            (true (<= s (event-part-start ev)))
            (true (<= (event-part-end ev) e))))))))

(define-test groove-index-counts-from-bar-start
  :parent nami-patterns/tests
  (let ((tl (make-timeline :meter '(7 8))))
    (timeline-set tl :groove 0 (make-groove 1/2 '(0 1/16)))
    ;; Bar 2 starts at 7/2 beats; downbeat of bar 2 must get offset 0, so whole-start = 7/2
    (let ((ev (first (query (with-timeline tl (apply-groove tl (seq 1 2 3 4 5 6 7))) 7/2 7))))
      (is eql 7/2 (event-whole-start ev)))))

(define-test key-signature-from-root-spelling
  :parent nami-patterns/tests
  (let ((tl (make-timeline)))
    (timeline-set tl :mode 0 (nami-scales:mode :major :g-4))
    (is eql -6 (key-signature-at tl 0))
    (timeline-set tl :mode 0 (nami-scales:mode :major :f+4))
    (is eql 6 (key-signature-at tl 0))
    (timeline-set tl :mode 0 (nami-scales:mode :major :c+4))
    (is eql 7 (key-signature-at tl 0))
    (timeline-set tl :mode 0 (nami-scales:mode :major :d-4))
    (is eql -5 (key-signature-at tl 0))
    (timeline-set tl :mode 0 (nami-scales:mode :major :c-4))
    (is eql -7 (key-signature-at tl 0))
    (timeline-set tl :mode 0 (nami-scales:mode :major :b4))
    (is eql 5 (key-signature-at tl 0))))

(define-test swing-spec-and-computed-cue-nits
  :parent nami-patterns/tests
  (fail (resolve-swing nil 0 :pattern-swing '(:amount 1/3 :scale 2)) 'pattern-error)
  (let ((tl (make-timeline))
        (c1 (make-cue :drop :start)))
    (timeline-set tl :cue 4 (lambda (s b p) (declare (ignore s b p)) c1) :kind :computed)
    (is equal (list (cons 4 c1)) (cues-in tl 0 8))
    (timeline-set tl :cue 8 (lambda (s b p) (declare (ignore s b p)) #'car) :kind :computed)
    (fail (cues-in tl 0 12) 'fields-error)))

(define-test with-swing-across-swing-change
  :parent nami-patterns/tests
  (let ((tl (make-timeline)))
    (timeline-set tl :swing 0 '(:amount 0 :every 1))
    (timeline-set tl :swing 1 '(:amount 1/3 :every 1))
    (let* ((ctx (make-context :timeline tl :cycle 2))
           (p (with-swing nil (seq :a :b :c)))
           (es (query p 0 2 ctx))
           (bs (remove-if-not (lambda (e) (eq (event-value e) :b)) es)))
      ;; :b spans [2/3, 4/3): start in [0,1) (amt 0 -> 2/3), end in [1,2) (amt 1/3 -> 13/9)
      (is eql 2 (length bs))
      (dolist (b bs)
        (is eql 2/3 (event-whole-start b))
        (is eql 13/9 (event-whole-end b)))
      (dolist (e es)
        (true (<= (event-whole-start e) (event-part-start e) (event-part-end e) (event-whole-end e))))
      (flet ((sig (xs)
               (defragment (mapcar (lambda (e)
                                     (list (event-whole-start e) (event-whole-end e)
                                           (event-part-start e) (event-part-end e)
                                           (event-value e)))
                                   xs))))
        (is equal (sig es)
            (sig (append (query p 0 1 ctx) (query p 1 2 ctx))))))))

(define-test timeline-pitch-resolution
  :parent nami-patterns/tests
  (let ((tl (make-timeline :name :pitched)))
    ;; Missing mode/harmony signals timeline-error naming timeline, lane, bar and beat (FR6)
    (handler-case (progn (resolve-pitch-at tl (bar 2 3) (nami-scales:degree 0)) (fail "expected timeline-error"))
      (timeline-error (c)
        (is eq :pitched (timeline-error-timeline c))
        (is eq :mode (timeline-error-lane c))
        (is eql 2 (timeline-error-bar c))
        (is eql 3 (timeline-error-beat c))))
    (handler-case (progn (resolve-pitch-at tl (bar 2 3) (nami-scales:chord-tone :third)) (fail "expected timeline-error"))
      (timeline-error (c)
        (is eq :pitched (timeline-error-timeline c))
        (is eq :harmony (timeline-error-lane c))
        (is eql 2 (timeline-error-bar c))
        (is eql 3 (timeline-error-beat c))))
    ;; :a4 resolves in default 12-EDO A440 even without :scale lane
    (is eql 440.0d0 (resolve-pitch-at tl 0 :a4))
    ;; :scale holding a mode + :harmony + :transpose
    (timeline-set tl :scale (bar 1) (nami-scales:mode :major :c4))
    (timeline-set tl :harmony (bar 1) (nami-scales:chord :c :octave 4))
    (true (nami-scales:pitch-env-p (pitch-env-at tl (bar 1))))
    (is eql (nami-scales:resolve-pitch (nami-scales:degree 2)
                                       (nami-scales:make-pitch-env :mode (nami-scales:mode :major :c4)))
        (resolve-pitch-at tl (bar 1) (nami-scales:degree 2)))
    (is eql (nami-scales:resolve-pitch (nami-scales:chord-tone :third)
                                       (nami-scales:make-pitch-env :harmony (nami-scales:chord :c :octave 4)))
        (resolve-pitch-at tl (bar 1) (nami-scales:chord-tone :third)))
    ;; Explicit :mode lane overrides :scale's mode, and :transpose shifts pitch
    (timeline-set tl :mode (bar 2) (nami-scales:mode :dorian :d4))
    (timeline-set tl :transpose (bar 2) 12)
    (is eql 880.0d0 (resolve-pitch-at tl (bar 2) :a4))
    (is eql (nami-scales:resolve-pitch (nami-scales:ratio-pitch 3/2)
                                       (nami-scales:make-pitch-env :mode (nami-scales:mode :dorian :d4) :transpose 12))
        (resolve-pitch-at tl (bar 2) (nami-scales:ratio-pitch 3/2)))
    ;; Registered scale keyword (e.g. :just-c) works in :scale lane
    (let ((tj (make-timeline)))
      (timeline-set tj :scale (bar 1) :just-c)
      (is eql (nami-scales:resolve-pitch :g4 (nami-scales:make-pitch-env :scale :just-c))
          (resolve-pitch-at tj (bar 1) :g4)))))

(define-test with-swing-every-fallback-to-one
  :parent nami-patterns/tests
  (let ((tl (make-timeline)))
    (timeline-set tl :swing (bar 1) '(:amount 1/3 :every 2))
    (timeline-set tl :swing (bar 2) 1/3)
    (let ((p (with-timeline tl (with-swing nil (shift 1 (slow 3 (per-cycle :x)))))))
      (dolist (span '((0 12) (3 4) (4 12) (6 7)))
        (let* ((es (query p (first span) (second span)))
               (frags (remove-if-not (lambda (e) (<= 4/3 (event-part-start e))) es)))
          (true (>= (length frags) 1))
          (dolist (e frags)
            (is eql 4/3 (event-whole-start e))
            (is eql 13 (event-whole-end e))
            (true (<= (event-whole-start e) (event-part-start e) (event-part-end e) (event-whole-end e)))))))))

(define-test with-swing-splits-at-lane-change
  :parent nami-patterns/tests
  (let ((tl (make-timeline)))
    (timeline-set tl :swing (bar 1) '(:amount 1/3 :every 3/2))
    (timeline-set tl :swing (bar 2) '(:amount 1/2 :every 1))
    (let ((p (with-timeline tl (with-swing nil (seq :a :b :c :d)))))
      (dolist (span '((0 8) (3 5) (4 8)))
        (let* ((es (query p (first span) (second span)))
               (bar2-a (find-if (lambda (e) (and (eq (event-value e) :a)
                                                 (>= (event-part-start e) 4)))
                                es))
               (bar1-d (find-if (lambda (e) (and (eq (event-value e) :d)
                                                 (< (event-part-start e) 4)))
                                es)))
          (true bar2-a)
          (when bar2-a
            (is eql 4 (event-whole-start bar2-a))
            (is eql 5 (event-whole-end bar2-a))
            (is eql 4 (event-part-start bar2-a)))
          (when bar1-d
            (true (<= (event-part-end bar1-d) 4))
            (is eql 4 (event-whole-end bar1-d)))))
      (let* ((es48 (query p 4 8))
             (bar2-b (find :b es48 :key #'event-value)))
        (true bar2-b)
        (is eql 5 (event-whole-start bar2-b)))
      (let ((whole (query p 0 8))
            (split (append (query p 0 4) (query p 4 8))))
        (is equal (mapcar (lambda (e) (list (event-whole-start e) (event-whole-end e)
                                            (event-part-start e) (event-part-end e)
                                            (event-value e)))
                          whole)
            (mapcar (lambda (e) (list (event-whole-start e) (event-whole-end e)
                                      (event-part-start e) (event-part-end e)
                                      (event-value e)))
                    split))))))

(define-test swing-shared-property-helper
  :parent nami-patterns/tests
  ;; swing-by with constant amount, patterned amount, and meter change
  (let ((ctx4 (make-context :cycle 4)))
    (check-query-properties :swing-by-const
                            (swing-by 1/3 4 (fast 2 (seq :a :b :c :d)))
                            ctx4 0 8 '(1/3 1/2 2/3 1 5/3 2 4 14/3 6))
    (check-query-properties :swing-by-pat
                            (swing-by (cat 1/3 0) 4 (seq :a :b :c :d))
                            ctx4 0 8 '(1/2 2/3 1 2 4 5 6)))
  (let ((tl (make-timeline :meter '(4 4))))
    (timeline-set tl :meter (bar 2) (meter '(3 4)))
    (let ((ctx (make-context :timeline tl)))
      (check-query-properties :swing-by-meter
                              (swing-by 1/3 4 (seq :a :b :c :d))
                              ctx 0 7 '(1/2 2/3 1 2 4 9/2 5 6))))
  ;; with-swing: explicit :every, lane change, and NO :every (falls back to 1 beat)
  (let ((tl (make-timeline :meter '(4 4))))
    (timeline-set tl :swing (bar 1) 1/3) ; no :every!
    (let ((ctx (make-context :timeline tl)))
      (check-query-properties :with-swing-no-every-tl
                              (with-swing nil (fast 2 (seq :a :b :c :d)))
                              ctx 0 4 '(1/3 1/2 2/3 1 5/3 2 3))
      (check-query-properties :with-swing-no-every-pat
                              (with-swing 1/3 (fast 2 (seq :a :b :c :d)))
                              (make-context :cycle 4) 0 4 '(1/3 1/2 2/3 1 5/3 2 3))
      ;; Direct zero-width query on no-:every default (sub = 1):
      ;; continuous saw at warped point 2/3 unwarps with sub=1, amt=1/3 to 1/2 -> saw(1/2) = 1/8 on 4-beat bar.
      (let ((seen '()))
        (nami-patterns::%query (with-swing nil saw) 2/3 2/3 ctx
                               (lambda (ws we ps pe v)
                                 (push (list ws we ps pe v) seen)))
        (is = 1 (length seen))
        (is eql 2/3 (third (first seen)))
        (is eql 2/3 (fourth (first seen)))
        (is = 0.125d0 (fifth (first seen))))
      ;; And with no timeline, pattern-level (with-swing 1/3 saw) on zero-width at 2/3:
      (let ((seen '()))
        (nami-patterns::%query (with-swing 1/3 saw) 2/3 2/3 (make-context :cycle 1)
                               (lambda (ws we ps pe v)
                                 (push (list ws we ps pe v) seen)))
        (is = 1 (length seen))
        (is = 0.5d0 (fifth (first seen))))))
  (let ((tl (make-timeline :meter '(4 4))))
    (timeline-set tl :swing (bar 1) '(:amount 1/3 :every 1/2))
    (timeline-set tl :swing (bar 2) '(:amount 1/4 :every 1))
    (let ((ctx (make-context :timeline tl)))
      (check-query-properties :with-swing-lane-change
                              (with-swing nil (seq :a :b :c :d))
                              ctx 0 8 '(1/3 1/2 1 2 4 9/2 5 6)))))

(define-test context-swing-part-swap-beats
  :parent nami-patterns/tests
  (let ((c0 (make-context)))
    (is eql nil (context-swing c0))
    (is eql nil (context-part c0))
    (is eql 0 (context-swap-beats c0)))
  (let ((c1 (make-context :swing '(:amount 1/3 :every 1/2) :part :drums :swap-beats 15/2)))
    (is equal '(:amount 1/3 :every 1/2) (context-swing c1))
    (is eq :drums (context-part c1))
    (is eql 15/2 (context-swap-beats c1))
    ;; context-with preserves unchanged slots and updates given slots
    (let ((c2 (context-with c1 :pass 2)))
      (is equal '(:amount 1/3 :every 1/2) (context-swing c2))
      (is eq :drums (context-part c2))
      (is eql 15/2 (context-swap-beats c2))
      (is eql 2 (context-pass c2)))
    (let ((c3 (context-with c1 :swing 1/4 :part :bass :swap-beats 4)))
      (is eql 1/4 (context-swing c3))
      (is eq :bass (context-part c3))
      (is eql 4 (context-swap-beats c3))))
  ;; Validation errors
  (fail (make-context :swing 1) 'bad-span)
  (fail (make-context :swing 0.5) 'time-not-rational)
  (fail (make-context :swing '(:scale -1/2)) 'bad-span)
  (fail (make-context :swing '(:amount 1/3 :scale 2)) 'pattern-error)
  (fail (make-context :part "drums") 'pattern-error)
  (fail (make-context :swap-beats 1.5) 'time-not-rational))

(define-test four-level-swing-single-warp-combinators
  :parent nami-patterns/tests
  (flet ((sigs (p s e ctx)
           (mapcar (lambda (ev)
                     (list (event-whole-start ev) (event-whole-end ev)
                           (event-part-start ev) (event-part-end ev)
                           (event-value ev)))
                   (query p s e ctx))))
    ;; 1. 4-level swing resolution directly via query & do-events (no outer with-swing needed)
    (let ((tl (make-timeline :meter '(4 4))))
      (timeline-set tl :swing (bar 1) '(:default (:amount 1/3 :every 1)
                                         :bass (:scale 1/2)
                                         :hats (:amount 1/2 :every 1/2)))
      ;; Level 4 (overall = 1/3, every 1): offbeat at 1/2 -> 2/3
      (let* ((ctx4 (make-context :timeline tl :cycle 1))
             (es (query (seq :a :b) 0 1 ctx4))
             (do-es '()))
        (is equal '((0 2/3 0 2/3 :a) (2/3 1 2/3 1 :b)) (sigs (seq :a :b) 0 1 ctx4))
        (do-events ((ev) (seq :a :b) 0 1 ctx4)
          (push (list (event-whole-start ev) (event-whole-end ev) (event-value ev)) do-es))
        (is equal '((0 2/3 :a) (2/3 1 :b)) (nreverse do-es))
        (is eql 2 (length es)))
      ;; Level 3 (:bass scales 1/3 by 1/2 -> 1/6, every 1): offbeat at 1/2 -> 7/12
      (let ((ctx3 (make-context :timeline tl :cycle 1 :part :bass)))
        (is equal '((0 7/12 0 7/12 :a) (7/12 1 7/12 1 :b))
            (sigs (seq :a :b) 0 1 ctx3)))
      ;; Level 2 (player :swing scales :bass 1/6 by 1/2 -> 1/12, every 1): offbeat -> 13/24
      (let ((ctx2 (make-context :timeline tl :cycle 1 :part :bass :swing '(:scale 1/2))))
        (is equal '((0 13/24 0 13/24 :a) (13/24 1 13/24 1 :b))
            (sigs (seq :a :b) 0 1 ctx2))
        ;; Level 1 (pattern with-swing scales 1/12 by 2 -> 1/6): offbeat -> 7/12 (warped ONCE!)
        (is equal '((0 7/12 0 7/12 :a) (7/12 1 7/12 1 :b))
            (sigs (with-swing '(:scale 2) (seq :a :b)) 0 1 ctx2))
        ;; Level 1 (with-swing 0 ...) cancels swing completely (straight, not re-warped!)
        (is equal '((0 1/2 0 1/2 :a) (1/2 1 1/2 1 :b))
            (sigs (with-swing 0 (seq :a :b)) 0 1 ctx2))
        ;; Level 1 with :every only replaces every while keeping amount 1/12
        (is equal (sigs (with-swing '(:amount 1/12 :every 1/2) (fast 2 (seq :a :b))) 0 1 (make-context :cycle 1))
            (sigs (with-swing '(:every 1/2) (fast 2 (seq :a :b))) 0 1 ctx2))
        ;; Error when scaled amount >= 1
        (fail (query (with-swing '(:scale 12) (seq :a :b)) 0 1 ctx2) 'bad-span))
      ;; :every before :scale in plist works too
      (let ((ctx-rev (make-context :timeline tl :cycle 1 :swing '(:every 1/2 :scale 1/2))))
        (is equal (sigs (with-swing '(:amount 1/6 :every 1/2) (fast 2 (seq :a :b))) 0 1 (make-context :cycle 1))
            (sigs (fast 2 (seq :a :b)) 0 1 ctx-rev)))
      ;; Default every = 1 beat when amount > 0 and no every anywhere
      (let ((ctx-def (make-context :cycle 1 :swing 1/3)))
        (is equal '((0 2/3 0 2/3 :a) (2/3 1 2/3 1 :b))
            (sigs (seq :a :b) 0 1 ctx-def))))

    ;; 2. No-double-warp tests for EVERY listed combinator.
    ;; Compare querying (combinator (with-swing 1/3 ...)) under an ACTIVE outer player swing 1/2
    ;; against querying the exact same pattern with NO outer swing. If double-warped, they differ!
    (let* ((ctx-plain (make-context :cycle 1))
           (ctx-outer (make-context :cycle 1 :swing '(:amount 1/2 :every 1)))
           (sw (with-swing '(:amount 1/3 :every 1) (seq :a :b)))
           (sw-f (with-swing '(:amount 1/3 :every 1) (seq (fields :n 1) (fields :n 2))))
           (sw-ph (with-swing '(:amount 1/3 :every 1) (phrase (seq :a :b) 1))))
      ;; fast (constant & patterned)
      (is equal (sigs (fast 2 sw) 0 1 ctx-plain) (sigs (fast 2 sw) 0 1 ctx-outer))
      (is equal (sigs (fast (cat 1 2) sw) 0 2 ctx-plain) (sigs (fast (cat 1 2) sw) 0 2 ctx-outer))
      ;; slow (constant & patterned)
      (is equal (sigs (slow 2 sw) 0 2 ctx-plain) (sigs (slow 2 sw) 0 2 ctx-outer))
      (is equal (sigs (slow (cat 1 2) sw) 0 2 ctx-plain) (sigs (slow (cat 1 2) sw) 0 2 ctx-outer))
      ;; shift (constant & patterned)
      (is equal (sigs (shift 1/4 sw) 0 1 ctx-plain) (sigs (shift 1/4 sw) 0 1 ctx-outer))
      (is equal (sigs (shift (cat 0 1/4) sw) 0 2 ctx-plain) (sigs (shift (cat 0 1/4) sw) 0 2 ctx-outer))
      ;; rotate (constant & patterned)
      (is equal (sigs (rotate 1/4 sw) 0 1 ctx-plain) (sigs (rotate 1/4 sw) 0 1 ctx-outer))
      (is equal (sigs (rotate (cat 0 1/4) sw) 0 2 ctx-plain) (sigs (rotate (cat 0 1/4) sw) 0 2 ctx-outer))
      ;; rotate-each (constant & patterned)
      (is equal (sigs (rotate-each 2 sw) 0 2 ctx-plain) (sigs (rotate-each 2 sw) 0 2 ctx-outer))
      (is equal (sigs (rotate-each (cat 2 -2) sw) 0 2 ctx-plain) (sigs (rotate-each (cat 2 -2) sw) 0 2 ctx-outer))
      ;; zoom (constant & patterned)
      (is equal (sigs (zoom 0 1/2 sw) 0 1 ctx-plain) (sigs (zoom 0 1/2 sw) 0 1 ctx-outer))
      (is equal (sigs (zoom (cat 0 1/2) 1 sw) 0 2 ctx-plain) (sigs (zoom (cat 0 1/2) 1 sw) 0 2 ctx-outer))
      ;; linger (constant & patterned)
      (is equal (sigs (linger 1/2 sw) 0 1 ctx-plain) (sigs (linger 1/2 sw) 0 1 ctx-outer))
      (is equal (sigs (linger (cat 1/2 -1/2) sw) 0 2 ctx-plain) (sigs (linger (cat 1/2 -1/2) sw) 0 2 ctx-outer))
      ;; stack (all swung, and mixed swung + unswung)
      (let ((all-sw (stack sw (with-swing '(:amount 1/4 :every 1) (seq :c :d)))))
        (is equal (sigs all-sw 0 1 ctx-plain) (sigs all-sw 0 1 ctx-outer)))
      (let* ((mixed (stack sw (seq :c :d)))
             (es (sigs mixed 0 1 ctx-outer))
             (ab (remove-if-not (lambda (x) (member (fifth x) '(:a :b))) es))
             (cd (remove-if-not (lambda (x) (member (fifth x) '(:c :d))) es)))
        ;; :a/:b kept 1/3 swing (not double-warped!), :c/:d got outer 1/2 swing (offbeat at 3/4)
        (is equal '((0 2/3 0 2/3 :a) (2/3 1 2/3 1 :b)) ab)
        (is equal '((0 3/4 0 3/4 :c) (3/4 1 3/4 1 :d)) cd))
      ;; pmap
      (is equal (sigs (pmap #'identity sw) 0 1 ctx-plain) (sigs (pmap #'identity sw) 0 1 ctx-outer))
      ;; merges: !>, >!, !>!, combine, merge-patterns
      (let ((m1 (!> sw-f (fields :amp 1/2)))
            (m2 (>! (fields :amp 1/2) sw-f))
            (m3 (!>! sw-f (fields :amp 1/2)))
            (m4 (combine #'list sw (per-cycle 1) :structure :left))
            (m5 (combine #'list sw (per-cycle 1) :structure :both))
            (m6 (merge-patterns :left sw-f (fields :amp 1/2))))
        (is evs= (sigs m1 0 1 ctx-plain) (sigs m1 0 1 ctx-outer))
        (is evs= (sigs m2 0 1 ctx-plain) (sigs m2 0 1 ctx-outer))
        (is evs= (sigs m3 0 1 ctx-plain) (sigs m3 0 1 ctx-outer))
        (is evs= (sigs m4 0 1 ctx-plain) (sigs m4 0 1 ctx-outer))
        (is evs= (sigs m5 0 1 ctx-plain) (sigs m5 0 1 ctx-outer))
        (is evs= (sigs m6 0 1 ctx-plain) (sigs m6 0 1 ctx-outer)))
      ;; Dynamic pflatmap (with-swing constructed INSIDE the lambda at query time!)
      (let* ((pf-dyn (pflatmap (cat :swung :plain)
                               (lambda (k)
                                 (if (eq k :swung)
                                     (with-swing '(:amount 1/3 :every 1) (seq :a :b))
                                     (seq :c :d)))
                               :mode :inner))
             (es (sigs pf-dyn 0 2 ctx-outer)))
        ;; Cycle 0 (:swung) -> 1/3 swing (2/3), Cycle 1 (:plain) -> outer 1/2 swing (7/4)
        (is equal '((0 2/3 0 2/3 :a) (2/3 1 2/3 1 :b)
                    (1 7/4 1 7/4 :c) (7/4 2 7/4 2 :d))
            es))
      ;; Dynamic pflatmap with :mode :mix, :mode :outer, :mode :squeeze
      (let ((pf-mix (pflatmap (per-cycle :x)
                              (lambda (k) (declare (ignore k))
                                (with-swing '(:amount 1/3 :every 1) (seq :a :b)))
                              :mode :mix))
            (pf-sqz (pflatmap (per-cycle :x)
                              (lambda (k) (declare (ignore k))
                                (with-swing '(:amount 1/3 :every 1) (seq :a :b)))
                              :mode :squeeze))
            (pf-out (pflatmap (with-swing '(:amount 1/3 :every 1) (seq 1 2))
                              (lambda (k) (per-cycle (* k 10)))
                              :mode :outer)))
        (is equal (sigs pf-mix 0 1 ctx-plain) (sigs pf-mix 0 1 ctx-outer))
        (is equal (sigs pf-sqz 0 1 ctx-plain) (sigs pf-sqz 0 1 ctx-outer))
        (is equal (sigs pf-out 0 1 ctx-plain) (sigs pf-out 0 1 ctx-outer)))
      ;; Dynamic join (pattern of patterns with dynamically constructed / mixed with-swing!)
      (let* ((j-dyn (join (pmap (lambda (k)
                                  (if (eq k :swung)
                                      (with-swing '(:amount 1/3 :every 1) (seq :a :b))
                                      (seq :c :d)))
                                (cat :swung :plain))
                          :mode :inner))
             (es (sigs j-dyn 0 2 ctx-outer)))
        (is equal '((0 2/3 0 2/3 :a) (2/3 1 2/3 1 :b)
                    (1 7/4 1 7/4 :c) (7/4 2 7/4 2 :d))
            es))
      (let ((j-mix (join (per-cycle (with-swing '(:amount 1/3 :every 1) (seq :a :b))) :mode :mix))
            (j-sqz (join (per-cycle (with-swing '(:amount 1/3 :every 1) (seq :a :b))) :mode :squeeze)))
        (is equal (sigs j-mix 0 1 ctx-plain) (sigs j-mix 0 1 ctx-outer))
        (is equal (sigs j-sqz 0 1 ctx-plain) (sigs j-sqz 0 1 ctx-outer)))
      ;; Additional combinators: rev, palindrome, ratchet, every-n, when-cycle, whenmod,
      ;; within, off, superimpose, degrade-by, some-cycles-by, expand-tuples, phrase, land-on, eduppu
      (is equal (sigs (rev sw) 0 1 ctx-plain) (sigs (rev sw) 0 1 ctx-outer))
      (is equal (sigs (palindrome sw) 0 2 ctx-plain) (sigs (palindrome sw) 0 2 ctx-outer))
      (is equal (sigs (ratchet 2 sw) 0 1 ctx-plain) (sigs (ratchet 2 sw) 0 1 ctx-outer))
      (is equal (sigs (every-n 2 #'rev sw) 0 2 ctx-plain) (sigs (every-n 2 #'rev sw) 0 2 ctx-outer))
      (is equal (sigs (when-cycle #'oddp #'rev sw) 0 2 ctx-plain) (sigs (when-cycle #'oddp #'rev sw) 0 2 ctx-outer))
      (is equal (sigs (whenmod 2 1 #'rev sw) 0 2 ctx-plain) (sigs (whenmod 2 1 #'rev sw) 0 2 ctx-outer))
      (is equal (sigs (within 0 1/2 #'rev sw) 0 1 ctx-plain) (sigs (within 0 1/2 #'rev sw) 0 1 ctx-outer))
      (is equal (sigs (off 1/4 #'identity sw) 0 1 ctx-plain) (sigs (off 1/4 #'identity sw) 0 1 ctx-outer))
      (is equal (sigs (superimpose #'rev sw) 0 1 ctx-plain) (sigs (superimpose #'rev sw) 0 1 ctx-outer))
      (is equal (sigs (degrade-by 1/2 sw) 0 2 ctx-plain) (sigs (degrade-by 1/2 sw) 0 2 ctx-outer))
      (is equal (sigs (some-cycles-by 1/2 #'rev sw) 0 4 ctx-plain) (sigs (some-cycles-by 1/2 #'rev sw) 0 4 ctx-outer))
      (is equal (sigs (expand-tuples (with-swing '(:amount 1/3 :every 1) (seq '(1 2) 3))) 0 1 ctx-plain)
          (sigs (expand-tuples (with-swing '(:amount 1/3 :every 1) (seq '(1 2) 3))) 0 1 ctx-outer))
      (is equal (sigs sw-ph 0 1 ctx-plain) (sigs sw-ph 0 1 ctx-outer))
      (is equal (sigs (land-on (beats 4) sw-ph) 2 5 ctx-plain) (sigs (land-on (beats 4) sw-ph) 2 5 ctx-outer))
      (is equal (sigs (eduppu 1/4 sw-ph) 0 2 ctx-plain) (sigs (eduppu 1/4 sw-ph) 0 2 ctx-outer))
      ;; Nested with-swing does not double-warp
      (is equal (sigs sw 0 1 ctx-plain) (sigs (with-swing '(:amount 1/2 :every 1) sw) 0 1 ctx-plain)))))

(define-test mixed-stack-swing-query-properties
  :parent nami-patterns/tests
  (let ((tl (make-timeline :meter '(4 4))))
    (timeline-set tl :meter (bar 2) (meter '(7 8)))
    (timeline-set tl :swing (bar 1) '(:default (:amount 1/3 :every 1)
                                       :hats (:amount 1/2 :every 1/2)))
    (timeline-set tl :swing (bar 2) '(:default (:amount 1/4 :every 1/2)
                                       :hats (:amount 1/3 :every 1/2)))
    (let* ((ctx (make-context :timeline tl :swing '(:scale 1)))
           (mixed (stack (with-swing nil (fast 2 (seq :h1 :h2 :h3 :h4)) :part :hats)
                         (seq :k1 :k2 :k3 :k4)
                         (with-swing 0 (seq :c1 :c2))))
           (dyn-pf (pflatmap (cat :a :b)
                             (lambda (k)
                               (if (eq k :a)
                                   (with-swing nil (seq :x :y) :part :hats)
                                   (seq :z :w)))
                             :mode :inner))
           (dyn-join (join (cat (per-cycle (with-swing 1/3 (seq :p :q)))
                                (per-cycle (seq :r :s)))
                           :mode :inner)))
      (check-query-properties :mixed-stack-swing mixed ctx 0 15/2 '(1/3 1/2 2/3 1 5/3 2 4 9/2 5 6))
      (check-query-properties :dyn-pflatmap-swing dyn-pf ctx 0 15/2 '(1/2 2/3 1 2 4 9/2 5 6))
      (check-query-properties :dyn-join-swing dyn-join ctx 0 15/2 '(1/2 2/3 1 2 4 9/2 5 6)))))

(define-test cues-in-pass
  :parent nami-patterns/tests
  (let ((tl (make-timeline :name :cued)))
    (timeline-set tl :cue 4 (lambda (s b p)
                              (declare (ignore s b))
                              (make-cue :step :go :data p))
                  :kind :computed)
    (is eql 0 (cue-data (cdr (first (cues-in tl 0 8)))))
    (is eql 3 (cue-data (cdr (first (cues-in tl 0 8 :pass 3)))))
    ;; Derived timeline threads :pass to parent :computed cue
    (let ((child (derive-timeline tl :name :cued-child :ratio 2)))
      (let ((res (cues-in child 0 12 :pass 5)))
        (is eql 1 (length res))
        (is eql 8 (car (first res)))
        (is eql 5 (cue-data (cdr (first res))))))
    ;; Invalid :pass
    (fail (cues-in tl 0 8 :pass -1) 'pattern-error)
    (fail (cues-in tl 0 8 :pass 1/2) 'pattern-error)))

(define-test task2-review-regressions
  :parent nami-patterns/tests
  (flet ((sigs (p s e ctx)
           (mapcar (lambda (ev)
                     (list (event-whole-start ev) (event-whole-end ev)
                           (event-part-start ev) (event-part-end ev)
                           (event-value ev)))
                   (query p s e ctx))))
    ;; 1. with-swing over a :delegate preserves true Level 2 context-swing
    (let ((tl (make-timeline :meter '(4 4))))
      (timeline-set tl :swing (bar 1) '(:amount 2/3 :every 1))
      ;; Level 4 = 2/3, Level 2 (context) = (:scale 1/2) -> 1/3.
      ;; Outer with-swing (:scale 1/2) over mixed stack:
      ;;   - inner (with-swing '(:scale 2) (seq :a :b)) sees Level 2 = 1/3 -> 2/3 (offbeat 5/6)
      ;;   - unswung (seq :c :d) gets all 4 levels: 2/3 * 1/2 * 1/2 = 1/6 (offbeat 7/12)
      (let* ((ctx (make-context :timeline tl :cycle 1 :swing '(:scale 1/2)))
             (p (with-swing '(:scale 1/2)
                            (stack (with-swing '(:scale 2) (seq :a :b))
                                   (seq :c :d))))
             (es (sigs p 0 1 ctx))
             (ab (remove-if-not (lambda (x) (member (fifth x) '(:a :b))) es))
             (cd (remove-if-not (lambda (x) (member (fifth x) '(:c :d))) es)))
        (is equal '((0 5/6 0 5/6 :a) (5/6 1 5/6 1 :b)) ab)
        (is equal '((0 7/12 0 7/12 :c) (7/12 1 7/12 1 :d)) cd)))

    ;; 2. pflatmap :mode :squeeze does NOT double-warp unswung inner patterns
    (let* ((ctx (make-context :cycle 1 :swing '(:amount 1/2 :every 1)))
           (p (pflatmap (seq :x :y)
                        (lambda (v) (declare (ignore v)) (seq :a :b))
                        :mode :squeeze))
           (es (sigs p 0 1 ctx)))
      (is equal '((0 3/8 0 3/8 :a) (3/8 3/4 3/8 3/4 :b)
                  (3/4 7/8 3/4 7/8 :a) (7/8 1 7/8 1 :b))
          es)
      (check-query-properties :pflatmap-squeeze-swing p ctx 0 1 '(1/4 3/8 1/2 3/4 7/8)))

    ;; 3. pflatmap :mode :outer samples unswung inner in swung time at swung outer onset
    (let* ((ctx (make-context :cycle 1 :swing '(:amount 1/2 :every 1)))
           (p (pflatmap (seq :x :y)
                        (lambda (v) (declare (ignore v)) (seq :a :b :c :d))
                        :mode :outer))
           (es (sigs p 0 1 ctx)))
      (is equal '((0 3/4 0 3/4 :a) (3/4 1 3/4 1 :c)) es))

    ;; 4. Time-transforming combinators wrapping a :delegate swing unswung branches on outer beat grid
    (let* ((ctx (make-context :cycle 1 :swing '(:amount 1/2 :every 1)))
           (sw (with-swing '(:amount 1/3 :every 1) (seq :a :b))))
      ;; fast 2
      (let* ((mixed (fast 2 (stack sw (seq :c :d))))
             (es (sigs mixed 0 1 ctx))
             (cd (remove-if-not (lambda (x) (member (fifth x) '(:c :d))) es)))
        (is equal (sigs (fast 2 (seq :c :d)) 0 1 ctx) cd)
        (check-query-properties :fast-mixed-stack mixed ctx 0 1 '(1/4 3/8 1/2 3/4 7/8)))
      ;; shift 1/4
      (let* ((mixed (shift 1/4 (stack sw (seq :c :d))))
             (es (sigs mixed 0 1 ctx))
             (cd (remove-if-not (lambda (x) (member (fifth x) '(:c :d))) es)))
        (is equal (sigs (shift 1/4 (seq :c :d)) 0 1 ctx) cd))
      ;; rotate 1/4
      (let* ((mixed (rotate 1/4 (stack sw (seq :c :d))))
             (es (sigs mixed 0 1 ctx))
             (cd (remove-if-not (lambda (x) (member (fifth x) '(:c :d))) es)))
        (is equal (sigs (rotate 1/4 (seq :c :d)) 0 1 ctx) cd))
      ;; rev
      (let* ((mixed (rev (stack sw (seq :c :d))))
             (es (sigs mixed 0 1 ctx))
             (cd (remove-if-not (lambda (x) (member (fifth x) '(:c :d))) es)))
        (is equal (sigs (rev (seq :c :d)) 0 1 ctx) cd)))

    ;; 5. with-timeline combines timeline :swing with outer context :swing (:scale 1/2)
    (let ((tl (make-timeline :meter '(4 4))))
      (timeline-set tl :swing (bar 1) '(:amount 1/2 :every 1))
      ;; 1/2 * 1/2 = 1/4 -> offbeat at (1 + 1/4)/2 = 5/8
      (let ((ctx (make-context :cycle 1 :swing '(:scale 1/2))))
        (is equal '((0 5/8 0 5/8 :a) (5/8 1 5/8 1 :b))
            (sigs (with-timeline tl (seq :a :b) :cycle 1) 0 1 ctx))))

    ;; 6. chunk with :over dispatches context-swing-pending on mixed branches
    (let* ((ctx (make-context :cycle 1 :swing '(:amount 1/2 :every 1)))
           ;; chunk 2 :over 1 applies (with-swing 0 ...) to first half of cycle 0, leaves second half unswung
           (p (chunk 2 (lambda (q) (with-swing 0 q)) (seq :a :b :c :d) :over 1))
           (es (sigs p 0 1 ctx)))
      ;; First half [0, 1/2) comes from (with-swing 0 ...) -> :a [0, 1/4), :b [1/4, 1/2)
      ;; Second half [1/2, 1) comes from unswung p swung by outer 1/2 -> :c [3/4, 7/8), :d [7/8, 1)
      (is equal '((0 1/4 0 1/4 :a) (1/4 1/2 1/4 1/2 :b)
                  (3/4 7/8 3/4 7/8 :c) (7/8 1 7/8 1 :d))
          es))

    ;; 7. combine-driven (!>) takes swung mark from driving side without double-warping
    (let* ((ctx (make-context :cycle 1 :swing '(:amount 1/2 :every 1)))
           ;; Driving side: (with-swing 1/3 ...) -> [0, 2/3), [2/3, 1) (marked swung).
           ;; Secondary side: unswung (seq :amp 1, :amp 1/2) -> [0, 1/2), [1/2, 1).
           ;; Because the driving side is marked swung, outer swing does not re-warp it.
           (p (!> (with-swing '(:amount 1/3 :every 1) (seq (fields :n 1) (fields :n 2)))
                  (seq (fields :amp 1) (fields :amp 1/2))))
           (es (sigs p 0 1 ctx)))
      (is evs= (list (list 0 2/3 0 1/2 (fields :n 1 :amp 1))
                     (list 0 2/3 1/2 2/3 (fields :n 1 :amp 1/2))
                     (list 2/3 1 2/3 1 (fields :n 2 :amp 1/2)))
          es))

    ;; 8. parse-swing-level rejects (:scale ... :amount ...) when :scale comes first
    (fail (resolve-swing nil 0 :pattern-swing '(:scale 1/2 :amount 1/3)) 'pattern-error)
    (fail (make-context :swing '(:scale 1/2 :amount 1/3)) 'pattern-error)))

(define-test context-swing-non-affine-combinators
  :parent nami-patterns/tests
  ;; Fix 1: Context swing over mixed stacks under every combinator gives
  ;; exactly the result of warping unswung material once on the outer grid
  ;; while never double-warping the with-swing branch.
  (flet ((sigs (p s e ctx)
           (mapcar (lambda (ev)
                     (list (event-whole-start ev) (event-whole-end ev)
                           (event-part-start ev) (event-part-end ev)
                           (event-value ev)))
                   (query p s e ctx))))
    (let* ((ctx-plain (make-context :cycle 1))
           (ctx-outer (make-context :cycle 1 :swing '(:amount 1/2 :every 1)))
           (sw (with-swing '(:amount 1/3 :every 1) (seq :a :b)))
           (unsw (seq :c :d))
           (mixed (stack sw unsw)))
      (flet ((check-combinator (label fn s e splits &key (check-wholes t))
               (let* ((p-mixed (funcall fn mixed))
                      (p-sw (funcall fn sw))
                      (p-unsw (funcall fn unsw))
                      (got (sigs p-mixed s e ctx-outer))
                      (got-sw (remove-if-not (lambda (x) (member (fifth x) '(:a :b))) got))
                      (got-unsw (remove-if-not (lambda (x) (member (fifth x) '(:c :d))) got))
                      (exp-sw (remove-if-not (lambda (x) (member (fifth x) '(:a :b)))
                                             (sigs p-sw s e ctx-plain)))
                      (exp-unsw (remove-if-not (lambda (x) (member (fifth x) '(:c :d)))
                                               (sigs (with-swing '(:amount 1/2 :every 1) p-unsw) s e ctx-plain))))
                 (is equal exp-sw got-sw "~A: swung branch must not double-warp" label)
                 (is equal exp-unsw got-unsw "~A: unswung branch must match outer with-swing" label)
                 (check-query-properties label p-mixed ctx-outer s e splits :check-wholes check-wholes))))
        ;; Reviewer's ratchet 2 repro
        (check-combinator :ratchet-2 (lambda (p) (ratchet 2 p)) 0 1 '(1/4 1/3 3/8 1/2 2/3 3/4 7/8))
        ;; linger (cuts :a [0, 2/3) at 1/2 by design, so :check-wholes nil)
        (check-combinator :linger-1/2 (lambda (p) (linger 1/2 p)) 0 1 '(1/4 1/3 1/2 2/3 3/4) :check-wholes nil)
        ;; timecat
        (check-combinator :timecat (lambda (p) (timecat 1 p 1 :z)) 0 1 '(1/4 1/3 1/2 2/3 3/4))
        ;; squeeze join
        (check-combinator :squeeze-join
                          (lambda (p) (pflatmap (seq :x :y) (lambda (v) (declare (ignore v)) p) :mode :squeeze))
                          0 1 '(1/4 3/8 1/2 3/4 7/8))
        ;; swing-by
        (check-combinator :swing-by (lambda (p) (swing-by 1/4 2 p)) 0 1 '(1/4 1/2 2/3 3/4))
        ;; degrade-by & sometimes
        (check-combinator :degrade-by (lambda (p) (degrade-by 1/2 p)) 0 2 '(1/2 2/3 3/4 1 3/2))
        (check-combinator :sometimes (lambda (p) (sometimes (lambda (q) (fast 2 q)) p)) 0 2 '(1/4 1/2 2/3 3/4 1 3/2))
        ;; fast, shift, rotate, zoom, stack
        (check-combinator :fast-2 (lambda (p) (fast 2 p)) 0 1 '(1/4 3/8 1/2 3/4 7/8))
        (check-combinator :shift-1/4 (lambda (p) (shift 1/4 p)) 0 1 '(1/4 1/2 2/3 3/4))
        (check-combinator :rotate-1/4 (lambda (p) (rotate 1/4 p)) 0 1 '(1/4 1/2 2/3 3/4))
        (check-combinator :zoom-0-1/2 (lambda (p) (zoom 0 1/2 p)) 0 1 '(1/4 1/2 2/3 3/4))
        (check-combinator :stack (lambda (p) (stack p (per-cycle :z))) 0 1 '(1/2 2/3 3/4))
        ;; pflatmap :inner and join :inner
        (check-combinator :pflatmap-inner
                          (lambda (p) (pflatmap (cat 1 2) (lambda (k) (fast k p)) :mode :inner))
                          0 2 '(1/2 2/3 3/4 1 5/4 7/4))
        (check-combinator :join-inner
                          (lambda (p) (join (cat (per-cycle p) (per-cycle (fast 2 p))) :mode :inner))
                          0 2 '(1/2 2/3 3/4 1 5/4 7/4)))
      ;; Merges (!>, >!, !>!) over mixed swung/unswung
      (let* ((sw-f (with-swing '(:amount 1/3 :every 1) (seq (fields :n 1) (fields :n 2))))
             (unsw-f (seq (fields :amp 1) (fields :amp 1/2)))
             (m-left (!> sw-f unsw-f))
             (m-right (>! unsw-f sw-f))
             (m-both (!>! sw-f unsw-f)))
        ;; !> and >! fragment driving events at secondary boundaries by design (:check-wholes nil)
        (check-query-properties :merge-left-mixed m-left ctx-outer 0 1 '(1/2 2/3 3/4) :check-wholes nil)
        (check-query-properties :merge-right-mixed m-right ctx-outer 0 1 '(1/2 2/3 3/4) :check-wholes nil)
        (check-query-properties :merge-both-mixed m-both ctx-outer 0 1 '(1/2 2/3 3/4))
        (is evs= (list (list 0 2/3 0 1/2 (fields :n 1 :amp 1))
                       (list 0 2/3 1/2 2/3 (fields :n 1 :amp 1/2))
                       (list 2/3 1 2/3 1 (fields :n 2 :amp 1/2)))
            (sigs m-left 0 1 ctx-outer))))))

(define-test context-swing-clips-phrase-end
  :parent nami-patterns/tests
  ;; Fix 2: Under context swing, a phrase of length L clips the last whole and part at L,
  ;; matching with-swing.
  (flet ((sigs (p s e ctx)
           (mapcar (lambda (ev)
                     (list (event-whole-start ev) (event-whole-end ev)
                           (event-part-start ev) (event-part-end ev)
                           (event-value ev)))
                   (query p s e ctx))))
    (let* ((ph (then (phrase :a 1/2) (phrase :b 1/2) (phrase :c 1/2))) ; length 3/2
           (ctx-sw (make-context :cycle 4 :swing '(:amount 1/3 :every 1)))
           (ctx-plain (make-context :cycle 4))
           (got (sigs ph 0 2 ctx-sw))
           (expected (sigs (with-swing '(:amount 1/3 :every 1) ph) 0 2 ctx-plain)))
      ;; :a [0, 2/3), :b [2/3, 1), :c [1, 3/2) — NOT [1, 5/3)!
      (is equal '((0 2/3 0 2/3 :a) (2/3 1 2/3 1 :b) (1 3/2 1 3/2 :c)) got)
      (is equal expected got)
      (is equal '() (sigs ph 3/2 2 ctx-sw))
      (check-query-properties :context-swing-phrase-clip ph ctx-sw 0 2 '(1/2 2/3 1 5/4 3/2)))))

(define-test swing-grid-bar-aligned-and-partial-tail-straight
  :parent nami-patterns/tests
  ;; Fix 3: Timeline and player swing subdivisions start at each bar start,
  ;; and a partial subdivision at the end of a bar stays straight.
  (let ((tl (make-timeline :meter '(7 8)))) ; bar 1 = [0, 7/2), bar 2 = [7/2, 7)
    (timeline-set tl :swing (bar 1) '(:amount 1/3 :every 1))
    ;; 7 eighth notes per bar = 1/2 beat each:
    ;; Bar 1: [0,1/2),[1/2,1) -> [0,2/3),[2/3,1)
    ;;        [1,3/2),[3/2,2) -> [1,5/3),[5/3,2)
    ;;        [2,5/2),[5/2,3) -> [2,8/3),[8/3,3)
    ;;        [3,7/2) is partial (3 + 1 = 4 > 7/2) -> stays straight [3, 7/2)!
    ;; Bar 2 starts fresh at 7/2:
    ;;        [7/2,4),[4,9/2) -> [7/2, 25/6),[25/6, 9/2)
    ;;        [9/2,5),[5,11/2) -> [9/2, 31/6),[31/6, 11/2)
    ;;        [11/2,6),[6,13/2) -> [11/2, 37/6),[37/6, 13/2)
    ;;        [13/2,7) is partial -> stays straight [13/2, 7)!
    (let* ((ctx (make-context :timeline tl))
           (p (seq :n1 :n2 :n3 :n4 :n5 :n6 :n7))
           (expected-starts '(0 2/3 1 5/3 2 8/3 3
                              7/2 25/6 9/2 31/6 11/2 37/6 13/2))
           (expected-ends '(2/3 1 5/3 2 8/3 3 7/2
                            25/6 9/2 31/6 11/2 37/6 13/2 7)))
      ;; Context (timeline) swing
      (let ((es (query p 0 7 ctx)))
        (is equal expected-starts (mapcar #'event-whole-start es))
        (is equal expected-ends (mapcar #'event-whole-end es)))
      ;; Pattern with-swing
      (let ((es (query (with-swing nil p) 0 7 ctx)))
        (is equal expected-starts (mapcar #'event-whole-start es))
        (is equal expected-ends (mapcar #'event-whole-end es)))
      (check-query-properties :swing-7/8-ctx p ctx 0 7 '(1/2 2/3 1 2 3 13/4 7/2 4 25/6 5 13/2))
      (check-query-properties :swing-7/8-with-swing (with-swing nil p) ctx 0 7 '(1/2 2/3 1 2 3 13/4 7/2 4 25/6 5 13/2))))
  ;; Across a 4/4 -> 7/8 meter change
  (let ((tl (make-timeline :meter '(4 4))))
    (timeline-set tl :meter (bar 2) (meter '(7 8)))
    (timeline-set tl :swing (bar 1) '(:amount 1/3 :every 1))
    (let ((ctx (make-context :timeline tl))
          (p (seq :a :b :c :d :e :f :g :h)))
      (check-query-properties :swing-4/4-to-7/8 p ctx 0 15/2 '(1/2 2/3 1 3 4 9/2 5 7 29/4)))))

(define-test cues-in-local-only
  :parent nami-patterns/tests
  ;; Fix 4 helper: :local-only t returns only the timeline's own cues without recursing into parent.
  (let* ((parent (make-timeline :name :cue-parent))
         (child (derive-timeline parent :name :cue-child :ratio 2))
         (cp (make-cue :from-parent :go))
         (cc (make-cue :from-child :stop)))
    (timeline-set parent :cue 4 cp)
    ;; Default inherits parent cue (scaled to beat 8)
    (is equal (list (cons 8 cp)) (cues-in child 0 12))
    ;; :local-only t returns nil when child has no own cues
    (is equal '() (cues-in child 0 12 :local-only t))
    ;; When child has its own cue, :local-only t returns it
    (timeline-set child :cue 6 cc)
    (is equal (list (cons 6 cc)) (cues-in child 0 12 :local-only t))))

(define-test context-swing-outer-grid-merges-and-with-timeline
  :parent nami-patterns/tests
  ;; Context swing over merges (!>, >!, !>!) and with-timeline wrapped in
  ;; time-transforming combinators (shift, fast, rev, rotate, zoom, palindrome)
  ;; must swing unswung material on the outer grid, matching with-swing outside.
  (flet ((sigs (p s e ctx)
           (mapcar (lambda (ev)
                     (list (event-whole-start ev) (event-whole-end ev)
                           (event-part-start ev) (event-part-end ev)
                           (event-value ev)))
                   (query p s e ctx))))
    (let* ((ctx-plain (make-context :cycle 1))
           (ctx-outer (make-context :cycle 1 :swing '(:amount 1/3 :every 1)))
           (hats (seq (fields :s :hh) (fields :s :hh)))
           (hat1 (per-cycle (fields :s :hh)))
           (amp-sw (with-swing 0 (per-cycle (fields :amp 1))))
           (amp-plain (per-cycle (fields :amp 1)))
           (tl-plain (make-timeline :meter '(4 4)))
           (tl-sw (make-timeline :meter '(4 4))))
      (timeline-set tl-sw :swing (bar 1) '(:amount 1/2 :every 1))

      ;; Reviewer repro 1: (shift 1/4 (!> hats amp-sw)) -> hat onset at 1/3
      (let* ((p (shift 1/4 (!> hats amp-sw)))
             (es (query p 0 1 ctx-outer))
             (onsets (mapcar #'event-part-start es)))
        (is equal '(0 1/3 5/6) onsets)
        (check-query-properties :repro-1-shift-merge p ctx-outer 0 1 '(1/4 1/3 1/2 2/3 5/6)))

      ;; Reviewer repro 2: (fast 2 (!> hat1 amp-sw)) -> hat onsets at 0 and 2/3
      (let* ((p (fast 2 (!> hat1 amp-sw)))
             (es (query p 0 1 ctx-outer))
             (onsets (mapcar #'event-whole-start es)))
        (is equal '(0 2/3) onsets)
        (check-query-properties :repro-2-fast-merge p ctx-outer 0 1 '(1/4 1/2 2/3 3/4)))

      ;; Reviewer repro 3: (shift 1/4 (with-timeline tl hats))
      (let* ((p-plain (shift 1/4 (with-timeline tl-plain (seq :a :b) :cycle 1)))
             (exp-plain (sigs (with-swing '(:amount 1/3 :every 1) p-plain) 0 1 ctx-plain)))
        (is equal exp-plain (sigs p-plain 0 1 ctx-outer))
        (is equal '(0 1/3 5/6) (mapcar #'event-part-start (query p-plain 0 1 ctx-outer)))
        (check-query-properties :repro-3-shift-with-timeline-plain p-plain ctx-outer 0 1 '(1/4 1/3 1/2 5/6)))
      ;; With tl-sw and player :swing overriding to 1/3:
      ;; with-timeline swings inner [0, 1/2) -> [0, 2/3) and marks events swung,
      ;; then shift 1/4 shifts them to 0 (frag from -1/12), 1/4, 11/12.
      (let* ((p-sw (shift 1/4 (with-timeline tl-sw (seq :a :b) :cycle 1)))
             (onsets (mapcar #'event-part-start (query p-sw 0 1 ctx-outer))))
        (is equal '(0 1/4 11/12) onsets)
        (check-query-properties :repro-3-shift-with-timeline-override p-sw ctx-outer 0 1 '(1/4 1/3 1/2 5/6 11/12)))
      ;; With tl-sw and player (:scale 1/2) (effective swing 1/4)
      (let* ((ctx-scale (make-context :cycle 1 :swing '(:scale 1/2)))
             (p-sw (shift 1/4 (with-timeline tl-sw (seq :a :b) :cycle 1)))
             (es (query p-sw 0 1 ctx-scale)))
        ;; Inner [0, 1/2) -> [0, 5/8), shifted by +1/4 -> onset at 7/8 (not straight 3/4)
        (is equal '(0 1/4 7/8) (mapcar #'event-part-start es))
        (check-query-properties :repro-3-shift-with-timeline-scale p-sw ctx-scale 0 1 '(1/4 1/2 3/4 7/8)))

      ;; Property: context swing = with-swing outside for shift, fast, rev, rotate, zoom, palindrome
      ;; wrapped around each merge (!>, >!, !>!) and around with-timeline
      (let ((unsw-a (seq (fields :n 1) (fields :n 2)))
            (transforms (list (cons :shift (lambda (p) (shift 1/4 p)))
                              (cons :fast (lambda (p) (fast 2 p)))
                              (cons :rev (lambda (p) (rev p)))
                              (cons :rotate (lambda (p) (rotate 1/4 p)))
                              (cons :zoom (lambda (p) (zoom 0 1/2 p)))
                              (cons :palindrome (lambda (p) (palindrome p))))))
        (dolist (tr transforms)
          (destructuring-bind (tname . tfn) tr
            (let ((end (if (eq tname :palindrome) 2 1))
                  (splits (if (eq tname :palindrome) '(1/3 1/2 2/3 1 4/3 3/2 5/3) '(1/4 1/3 1/2 2/3 5/6))))
              ;; !>
              (let ((p-mixed (funcall tfn (!> unsw-a amp-sw)))
                    (p-plain (funcall tfn (!> unsw-a amp-plain))))
                (is evs= (sigs (with-swing '(:amount 1/3 :every 1) p-plain) 0 end ctx-plain)
                    (sigs p-mixed 0 end ctx-outer)
                    "~A !> must match outer with-swing" tname)
                (check-query-properties (list tname :merge-left) p-mixed ctx-outer 0 end splits))
              ;; >!
              (let ((p-mixed (funcall tfn (>! amp-sw unsw-a)))
                    (p-plain (funcall tfn (>! amp-plain unsw-a))))
                (is evs= (sigs (with-swing '(:amount 1/3 :every 1) p-plain) 0 end ctx-plain)
                    (sigs p-mixed 0 end ctx-outer)
                    "~A >! must match outer with-swing" tname)
                (check-query-properties (list tname :merge-right) p-mixed ctx-outer 0 end splits))
              ;; !>!: both sides supply structure, so amp-sw's swung mark carries to the
              ;; merged event and prevents outer swing from re-warping it.
              (let ((p-mixed (funcall tfn (!>! unsw-a amp-sw))))
                (is evs= (sigs p-mixed 0 end ctx-plain)
                    (sigs p-mixed 0 end ctx-outer)
                    "~A !>! with marked side must not be re-warped by outer swing" tname)
                (check-query-properties (list tname :merge-both) p-mixed ctx-outer 0 end splits))
              ;; with-timeline
              (let ((p-tl (funcall tfn (with-timeline tl-plain (seq :a :b) :cycle 1))))
                (is equal (sigs (with-swing '(:amount 1/3 :every 1) p-tl) 0 end ctx-plain)
                    (sigs p-tl 0 end ctx-outer)
                    "~A with-timeline must match outer with-swing" tname)
                (check-query-properties (list tname :with-timeline) p-tl ctx-outer 0 end splits))))))

      ;; Non-constant with-swing side in merges under shift/fast/rev: query properties hold
      (let* ((sw-amp (with-swing '(:amount 1/2 :every 1) (seq (fields :amp 1) (fields :amp 1/2))))
             (unsw-n (seq (fields :n 1) (fields :n 2))))
        (check-query-properties :shift-merge-left-nonconst
                                (shift 1/4 (!> unsw-n sw-amp)) ctx-outer 0 1 '(1/4 1/3 1/2 2/3 3/4) :check-wholes nil)
        (check-query-properties :fast-merge-right-nonconst
                                (fast 2 (>! sw-amp unsw-n)) ctx-outer 0 1 '(1/4 1/3 1/2 2/3 3/4) :check-wholes nil)
        (check-query-properties :rev-merge-both-nonconst
                                (rev (!>! unsw-n sw-amp)) ctx-outer 0 1 '(1/4 1/3 1/2 2/3 3/4))))))

(define-test context-swing-skips-phrase-clip-when-swung
  :parent nami-patterns/tests
  ;; apply-context-swing must skip the [0, len) phrase clip when the pattern
  ;; tree is already :swung, so zoom / linger over a swung phrase keep the
  ;; exact same wholes and parts under player swing as without it.
  (flet ((sigs (p s e ctx)
           (mapcar (lambda (ev)
                     (list (event-whole-start ev) (event-whole-end ev)
                           (event-part-start ev) (event-part-end ev)
                           (event-value ev)))
                   (query p s e ctx))))
    (let* ((ctx-plain (make-context :cycle 1))
           (ctx-outer (make-context :cycle 1 :swing '(:amount 1/2 :every 1)))
           (sw-phrase (phrase (with-swing '(:amount 1/3 :every 1) (seq :a :b)) 3))
           (p-zoom (zoom 1/4 3/4 sw-phrase))
           (p-linger (linger 1/4 sw-phrase)))
      (is equal (sigs p-zoom 0 3 ctx-plain) (sigs p-zoom 0 3 ctx-outer))
      (check-query-properties :zoom-swung-phrase p-zoom ctx-outer 0 3 '(1/2 1 3/2 2 5/2))
      (is equal (sigs p-linger 0 3 ctx-plain) (sigs p-linger 0 3 ctx-outer))
      (check-query-properties :linger-swung-phrase p-linger ctx-outer 0 3 '(1/2 1 3/2 2 5/2) :check-wholes nil))))

(define-test context-swing-group-a-shift-merge-with-swing-zero
  :parent nami-patterns/tests
  ;; Group A repro: (shift 1/3 (!> (with-swing 0 kicks) ...)) under outer swing.
  ;; Kicks are marked straight by (with-swing 0 ...), the mark survives !> and shift,
  ;; so outer context swing does not warp them: kicks stay at 1/3, 4/3, 7/3.
  (let* ((ctx-outer (make-context :cycle 1 :swing '(:amount 1/2 :every 1)))
         (kicks (per-cycle (fields :s :bd)))
         (amp (per-cycle (fields :amp 1)))
         (p (shift 1/3 (!> (with-swing 0 kicks) amp)))
         (es (query p 0 3 ctx-outer))
         (onsets (mapcar #'event-whole-start (remove-if-not #'event-onset-p es))))
    (is equal '(1/3 4/3 7/3) onsets)
    (check-query-properties :group-a-repro p ctx-outer 0 3 '(1/3 1/2 2/3 1 4/3 3/2 2 7/3))))

(define-test context-swing-group-b-no-spurious-events
  :parent nami-patterns/tests
  ;; Group B repro: querying mixed/shifted/merged patterns with windows not starting
  ;; at 0 must never leak a spurious (0 :A) event or any event outside [start, end).
  (let* ((ctx-outer (make-context :cycle 1 :swing '(:amount 1/2 :every 1)))
         (p1 (shift 1/4 (!> (with-swing 0 (seq (fields :v :a) (fields :v :b)))
                            (fields :amp 1))))
         (p2 (stack (with-swing '(:amount 1/3 :every 1) (seq :a :b)) (seq :c :d)))
         (p3 (!> (seq (fields :v :a) (fields :v :b))
                 (with-swing '(:amount 1/3 :every 1) (seq (fields :amp 1) (fields :amp 1/2))))))
    ;; At [0, 1), the fragment at 0 of p1 is :b (from [-1/4, 1/4)), NEVER a spurious (0 :a)
    (let ((at-zero (remove-if-not (lambda (e) (= 0 (event-part-start e))) (query p1 0 1 ctx-outer))))
      (is eql 1 (length at-zero))
      (is eq :b (field (event-value (first at-zero)) :v)))
    ;; Non-zero-start query windows stay strictly inside [start, end)
    (dolist (pat (list p1 p2 p3))
      (dolist (span '((1/2 1) (2/3 1) (1/3 5/6) (3/4 1)))
        (destructuring-bind (s e) span
          (dolist (ev (query pat s e ctx-outer))
            (true (<= s (event-part-start ev)))
            (true (< (event-part-start ev) (event-part-end ev)))
            (true (<= (event-part-end ev) e))))))))

(define-test swung-mark-survives-combinators-and-never-in-fields
  :parent nami-patterns/tests
  ;; Verify the internal swung mark survives ratchet, !>, >!, !>!, pflatmap,
  ;; join, and stack, and NEVER appears as a field key in event-value.
  (let* ((ctx-plain (make-context :cycle 1))
         (ctx-outer (make-context :cycle 1 :swing '(:amount 1/2 :every 1)))
         (sw-f (with-swing '(:amount 1/3 :every 1)
                           (seq (fields :s :bd) (fields :s :sn))))
         (amp (per-cycle (fields :amp 1)))
         (cases
           (list
            (cons :ratchet (ratchet 2 sw-f))
            (cons :merge-left (!> sw-f amp))
            (cons :merge-right (>! amp sw-f))
            (cons :merge-both (!>! sw-f amp))
            (cons :pflatmap-inner (pflatmap (per-cycle :x) (lambda (v) (declare (ignore v)) sw-f) :mode :inner))
            (cons :pflatmap-outer (pflatmap sw-f (lambda (v) (per-cycle v)) :mode :outer))
            (cons :pflatmap-mix (pflatmap (per-cycle :x) (lambda (v) (declare (ignore v)) sw-f) :mode :mix))
            (cons :pflatmap-squeeze (pflatmap (per-cycle :x) (lambda (v) (declare (ignore v)) sw-f) :mode :squeeze))
            (cons :join-inner (join (per-cycle sw-f) :mode :inner))
            (cons :join-mix (join (per-cycle sw-f) :mode :mix))
            (cons :join-squeeze (join (per-cycle sw-f) :mode :squeeze))
            (cons :stack (stack sw-f (with-swing 0 (per-cycle (fields :s :hh))))))))
    (dolist (c cases)
      (destructuring-bind (label . pat) c
        (let ((es-plain (query pat 0 1 ctx-plain))
              (es-outer (query pat 0 1 ctx-outer)))
          (is equal
              (mapcar (lambda (e) (list (event-whole-start e) (event-whole-end e)
                                        (event-part-start e) (event-part-end e)))
                      es-plain)
              (mapcar (lambda (e) (list (event-whole-start e) (event-whole-end e)
                                        (event-part-start e) (event-part-end e)))
                      es-outer)
              "~A: swung mark must prevent double-warping" label)
          (dolist (e es-outer)
            (true (nami-patterns::event-swung e) "~A: event-swung must be T" label)
            (let ((v (event-value e)))
              (true (fields-p v))
              (dolist (k (fields-keys v))
                (true (member k '(:s :amp) :test #'eq)
                      "~A: unexpected field key ~S in event value" label k)))))))))

(define-test pflatmap-inner-outer-swung-chord-arpeggio
  :parent nami-patterns/tests
  ;; Reviewer repro: outer (with-swing 0 (seq :cmaj :gmaj)) fed into pflatmap/join :inner
  ;; under outer player swing (:amount 1/2 :every 1). Each inner note inherits the outer
  ;; swung mark so it plays straight at 0, 1/4, 1/2, 3/4 with the chord in force there.
  (flet ((sigs (p s e ctx)
           (mapcar (lambda (ev)
                     (list (event-whole-start ev) (event-whole-end ev)
                           (event-part-start ev) (event-part-end ev)
                           (tuple-values (event-value ev))))
                   (query p s e ctx))))
    (let* ((ctx-outer (make-context :cycle 1 :swing '(:amount 1/2 :every 1)))
           (chords (with-swing 0 (seq :cmaj :gmaj)))
           (arp-pf (pflatmap chords (lambda (c) (seq (list c 0) (list c 1) (list c 2) (list c 3)))))
           (arp-join (join (pmap (lambda (c) (seq (list c 0) (list c 1) (list c 2) (list c 3))) chords)))
           (expected '((0 1/4 0 1/4 (:cmaj 0))
                       (1/4 1/2 1/4 1/2 (:cmaj 1))
                       (1/2 3/4 1/2 3/4 (:gmaj 2))
                       (3/4 1 3/4 1 (:gmaj 3)))))
      (is equal expected (sigs arp-pf 0 1 ctx-outer))
      (is equal expected (sigs arp-join 0 1 ctx-outer))
      (check-query-properties :pflatmap-inner-chord-arp arp-pf ctx-outer 0 1 '(1/4 1/3 1/2 2/3 3/4))
      (check-query-properties :join-inner-chord-arp arp-join ctx-outer 0 1 '(1/4 1/3 1/2 2/3 3/4)))))

(define-test swing-pass-b-skip-flag-and-equivalence
  :parent nami-patterns/tests
  (let* ((plain (seq :a :b))
         (plain-f (seq (fields :n 1) (fields :n 2)))
         (plain-ph (phrase plain 4))
         (tl (make-timeline :meter '(4 4)))
         (gr (make-groove 1/2 '(0 1/16)))
         (sw (with-swing '(:amount 1/3 :every 1) plain))
         (sw-f (with-swing '(:amount 1/3 :every 1) plain-f))
         (sw-ph (phrase sw 4)))
    ;; Plain combinators without with-swing/with-timeline/pflatmap/join have may-contain-swing = NIL
    (dolist (p (list (per-cycle :a) silence plain
                     (cat :a :b) (timecat 1 :a 2 :b) (stack plain (per-cycle :c))
                     (fast 2 plain) (slow 2 plain) (shift 1/4 plain)
                     (rotate 1/4 plain) (rotate-each 2 plain)
                     (zoom 0 1/2 plain) (linger 1/2 plain)
                     (rev plain) (palindrome plain) (ratchet 2 plain)
                     (pmap #'identity plain) (pfilter #'keywordp plain) (pfilter-onsets plain)
                     (!> plain-f (fields :amp 1)) (>! (fields :amp 1) plain-f) (!>! plain-f (fields :amp 1))
                     (combine #'list plain (per-cycle 1) :structure :left)
                     (every-n 2 #'rev plain) (when-cycle #'oddp #'rev plain) (whenmod 2 1 #'rev plain)
                     (within 0 1/2 #'rev plain) (chunk 2 #'rev plain)
                     (off 1/4 #'identity plain) (superimpose #'rev plain)
                     (degrade-by 1/2 plain) (some-cycles-by 1/2 #'rev plain)
                     (with-cycle 2 plain) (repeat-each-pass plain)
                     (apply-groove gr plain) plain-ph (loop-phrase plain-ph)
                     (expand-tuples (per-cycle '(1 2)))
                     (land-on (beats 8) plain-ph) (eduppu 1/4 plain-ph)
                     (counter plain) (walk plain) (swing-by 1/3 2 plain)))
      (false (nami-patterns::pattern-may-contain-swing p)))

    ;; Leaf sources of swing have may-contain-swing = T
    (true (nami-patterns::pattern-may-contain-swing sw))
    (true (nami-patterns::pattern-may-contain-swing (with-timeline tl plain)))
    (true (nami-patterns::pattern-may-contain-swing (pflatmap plain (lambda (x) (per-cycle x)) :mode :inner)))
    (true (nami-patterns::pattern-may-contain-swing (pflatmap plain (lambda (x) (per-cycle x)) :mode :outer)))
    (true (nami-patterns::pattern-may-contain-swing (pflatmap plain (lambda (x) (per-cycle x)) :mode :mix)))
    (true (nami-patterns::pattern-may-contain-swing (pflatmap plain (lambda (x) (per-cycle x)) :mode :squeeze)))
    (true (nami-patterns::pattern-may-contain-swing (join (per-cycle plain))))

    ;; Combinators wrapping a pattern with may-contain-swing = T propagate T
    (dolist (p (list (seq sw :c) (cat sw :c) (timecat 1 sw 2 :c) (stack sw :c)
                     (fast 2 sw) (slow 2 sw) (shift 1/4 sw)
                     (rotate 1/4 sw) (rotate-each 2 sw)
                     (zoom 0 1/2 sw) (linger 1/2 sw)
                     (rev sw) (palindrome sw) (ratchet 2 sw)
                     (pmap #'identity sw) (pfilter #'keywordp sw) (pfilter-onsets sw)
                     (!> sw-f (fields :amp 1)) (!> plain-f sw-f)
                     (>! (fields :amp 1) sw-f) (!>! sw-f (fields :amp 1))
                     (every-n 2 #'rev sw) (every-n 2 (lambda (q) (with-swing 0 q)) plain)
                     (when-cycle #'oddp #'rev sw) (whenmod 2 1 #'rev sw)
                     (within 0 1/2 #'rev sw) (chunk 2 #'rev sw) (chunk 2 #'rev sw :over 2)
                     (off 1/4 #'identity sw) (superimpose #'rev sw)
                     (degrade-by 1/2 sw) (some-cycles-by 1/2 #'rev sw)
                     (with-cycle 2 sw) (repeat-each-pass sw)
                     (apply-groove gr sw) sw-ph (loop-phrase sw-ph)
                     (expand-tuples (with-swing 0 (per-cycle '(1 2))))
                     (land-on (beats 8) sw-ph) (eduppu 1/4 sw-ph)
                     (counter sw) (walk sw) (swing-by 1/3 2 sw)))
      (true (nami-patterns::pattern-may-contain-swing p)))

    ;; Equivalence: query results with *force-swing-pass-b* = NIL vs T are identical
    (let ((tl-mc (make-timeline :meter '(4 4))))
      (timeline-set tl-mc :meter (bar 2) (meter '(7 8)))
      (timeline-set tl-mc :swing (bar 1) '(:default (:amount 1/3 :every 1)
                                           :hats (:amount 1/2 :every 1/2)))
      (timeline-set tl-mc :swing (bar 2) '(:default (:amount 1/4 :every 1/2)
                                           :hats (:amount 1/3 :every 1/2)))
      (flet ((sigs (p s e ctx)
               (mapcar (lambda (ev)
                         (list (event-whole-start ev) (event-whole-end ev)
                               (event-part-start ev) (event-part-end ev)
                               (event-value ev)))
                       (query p s e ctx))))
        (let ((cases
                (list
                 (list :plain-player (seq :a :b :c :d) 0 4 (make-context :cycle 4 :swing '(:amount 1/3 :every 1)))
                 (list :stack-player (stack (fast 2 (seq :a :b)) (shift 1/4 (seq :c :d))) 0 2
                       (make-context :cycle 1 :swing '(:amount 1/2 :every 1)))
                 (list :meter-change (seq :a :b :c :d :e :f :g) 0 15/2 (make-context :timeline tl-mc))
                 (list :meter-change-part (fast 2 (seq :h1 :h2 :h3 :h4)) 0 15/2
                       (make-context :timeline tl-mc :part :hats :swing '(:scale 1/2)))
                 (list :phrase-clip (then (phrase :a 1/2) (phrase :b 1/2) (phrase :c 1/2)) 0 2
                       (make-context :cycle 4 :swing '(:amount 1/3 :every 1)))
                 (list :mixed-stack (stack sw (seq :c :d)) 0 1
                       (make-context :cycle 1 :swing '(:amount 1/2 :every 1)))
                 (list :with-tl (with-timeline tl-mc (seq :a :b :c :d)) 0 15/2
                       (make-context :swing '(:scale 1/2)))
                 (list :pflatmap-inner (pflatmap (cat :a :b) (lambda (k) (seq k :x))) 0 2
                       (make-context :cycle 1 :swing '(:amount 1/3 :every 1))))))
          (dolist (c cases)
            (destructuring-bind (label pat s e ctx) c
              (let ((with-skip (let ((nami-patterns::*force-swing-pass-b* nil))
                                 (sigs pat s e ctx)))
                    (with-pass-b (let ((nami-patterns::*force-swing-pass-b* t))
                                   (sigs pat s e ctx))))
                (is equal with-pass-b with-skip "~A: Pass B skip must match forced Pass B" label)))))))))
