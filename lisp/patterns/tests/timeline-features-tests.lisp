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
