;;;; Tests for alignment operators: land-on, eduppu, tihai, and korvai.

(in-package #:nami-patterns/tests)

(define-test alignment-tests
  :parent nami-patterns/tests)

(define-test land-on-beats-and-bars
  :parent alignment-tests
  ;; Fixed beat target, :align :end (default): 3-beat phrase ends at beat 16 -> starts at 13.
  (let* ((p (then (phrase :a 1) (phrase :b 1) (phrase :c 1)))
         (landed (land-on (beats 16) p))
         (evs (query landed 12 18)))
    ;; Phrase length is dropped so play-pattern :from-start :default won't shift it.
    (fail (phrase-length landed) 'pattern-error)
    (is equal '(:a :b :c) (mapcar #'event-value evs))
    (is equal '(13 14 15) (mapcar #'event-whole-start evs))
    (is equal '(14 15 16) (mapcar #'event-whole-end evs)))
  ;; :align :last-onset: last event (:c) starts at beat 16 -> phrase starts at 14.
  (let* ((p (then (phrase :a 1) (phrase :b 1) (phrase :c 1)))
         (landed (land-on (beats 16) p :align :last-onset))
         (evs (query landed 12 18)))
    (is equal '(:a :b :c) (mapcar #'event-value evs))
    (is equal '(14 15 16) (mapcar #'event-whole-start evs))
    (is equal '(15 16 17) (mapcar #'event-whole-end evs)))
  ;; (bar n [beat]) target resolved at query time against timeline (including meter change).
  (let ((tl (make-timeline :meter '(4 4))))
    (timeline-set tl :meter (bar 2) (meter '(3 4)))
    ;; Bar 1 = [0,4), bar 2 = [4,7), bar 3 = [7,10). So (bar 3 1) = 7 beats, (bar 3 2) = 8 beats.
    (let* ((p (then (phrase :a 1) (phrase :b 1)))
           (ctx (make-context :timeline tl))
           (evs-end (query (land-on (bar 3 1) p) 0 12 ctx))
           (evs-last (query (land-on (bar 3 1) p :align :last-onset) 0 12 ctx))
           (evs-b2 (query (land-on (bar 3 2) p) 0 12 ctx)))
      (is equal '(5 6) (mapcar #'event-whole-start evs-end))
      (is equal '(6 7) (mapcar #'event-whole-end evs-end))
      (is equal '(6 7) (mapcar #'event-whole-start evs-last))
      (is equal '(7 8) (mapcar #'event-whole-end evs-last))
      (is equal '(6 7) (mapcar #'event-whole-start evs-b2))
      (is equal '(7 8) (mapcar #'event-whole-end evs-b2))
      ;; Split-invariance and whole-completeness on land-on.
      (check-query-properties "land-on end" (land-on (bar 3 1) p) ctx 0 12 '(5 11/2 6 7))
      (check-query-properties "land-on last-onset" (land-on (bar 3 1) p :align :last-onset) ctx 0 12 '(6 13/2 7 8)))))

(define-test land-on-errors
  :parent alignment-tests
  ;; Non-phrase rejected.
  (fail (land-on 8 (seq :a :b)) 'pattern-error)
  ;; Float target rejected with time-not-rational.
  (fail (land-on 8.0 (phrase (seq :a :b) 2)) 'time-not-rational)
  ;; :sam rejected (deferred to P2d).
  (fail (land-on :sam (phrase (seq :a :b) 2)) 'pattern-error)
  ;; Unknown :align rejected.
  (fail (land-on 8 (phrase (seq :a :b) 2) :align :middle) 'pattern-error)
  ;; (bar ...) target with no timeline in context signals pattern-error on query.
  (fail (query (land-on (bar 2 1) (phrase (seq :a :b) 2)) 0 8) 'pattern-error)
  ;; :last-onset on a silent phrase signals pattern-error on query.
  (fail (query (land-on 8 (phrase silence 2) :align :last-onset) 0 10) 'pattern-error))

(define-test eduppu-beats-and-nadai
  :parent alignment-tests
  ;; Anagata (positive) in beats: starts 1/2 beat after sam (beat 0).
  (let* ((p (then (phrase :a 1) (phrase :b 1)))
         (e (eduppu 1/2 p))
         (evs (query e 0 4)))
    (is equal '(1/2 3/2) (mapcar #'event-whole-start evs))
    (is equal '(3/2 5/2) (mapcar #'event-whole-end evs))
    (check-query-properties "eduppu anagata" e (make-context) 0 4 '(1/2 1 3/2 5/2)))
  ;; Atita (negative) in beats: starts 1/2 beat BEFORE sam (beat 0), not clipped!
  (let* ((p (then (phrase :a 1) (phrase :b 1)))
         (e (eduppu -1/2 p))
         (evs (query e -2 4)))
    (is equal '(:a :b) (mapcar #'event-value evs))
    (is equal '(-1/2 1/2) (mapcar #'event-whole-start evs))
    (is equal '(1/2 3/2) (mapcar #'event-whole-end evs))
    (check-query-properties "eduppu atita" e (make-context) -2 4 '(-1/2 0 1/2 3/2)))
  ;; :unit :nadai uses the nadai in force at the sam being offset from.
  (let ((tl (make-timeline :meter '(4 4))))
    (timeline-set tl :nadai (bar 1) :tisra)   ; 3 subdivisions/beat at bar 1
    (timeline-set tl :nadai (bar 3) :khanda)  ; 5 subdivisions/beat at bar 3
    (let* ((ctx (make-context :timeline tl))
           (p (then (phrase :a 1) (phrase :b 1)))
           ;; Offset from bar 1 sam (tisra = 3): +1 subdivision = +1/3 beat.
           (e1 (eduppu 1 p :unit :nadai))
           (evs1 (query e1 0 4 ctx))
           ;; Offset from bar 3 sam (khanda = 5) via land-on: -1 subdivision = -1/5 beat.
           (e3 (eduppu -1 (land-on (bar 3 1) p) :unit :nadai))
           (evs3 (query e3 4 10 ctx)))
      (is equal '(1/3 4/3) (mapcar #'event-whole-start evs1))
      (is equal '(4/3 7/3) (mapcar #'event-whole-end evs1))
      ;; land-on (bar 3 1) puts 2-beat phrase at [6, 8); -1/5 shifts to [29/5, 39/5).
      (is equal '(29/5 34/5) (mapcar #'event-whole-start evs3))
      (is equal '(34/5 39/5) (mapcar #'event-whole-end evs3))
      (check-query-properties "eduppu nadai bar1" e1 ctx 0 4 '(1/3 1 4/3 7/3))
      (check-query-properties "eduppu nadai bar3" e3 ctx 4 10 '(29/5 6 34/5 39/5))))
  ;; Default nadai (4) when no timeline is in context.
  (let* ((p (then (phrase :a 1) (phrase :b 1)))
         (evs (query (eduppu 1 p :unit :nadai) 0 4)))
    (is equal '(1/4 5/4) (mapcar #'event-whole-start evs)))
  ;; Validation errors.
  (fail (eduppu 0.5 (seq :a :b)) 'time-not-rational)
  (fail (eduppu 1 (seq :a :b) :unit :bars) 'pattern-error))

(define-test tihai-basic-and-solved-gap
  :parent alignment-tests
  ;; Bedam (gap 0): 3 copies of a 2-beat pala -> 6-beat phrase.
  (let* ((pala (then (phrase :ta 1) (phrase :dha 1)))
         (th (tihai pala))
         (evs (query th 0 8)))
    (is = 6 (phrase-length th))
    (is equal '(:ta :dha :ta :dha :ta :dha) (mapcar #'event-value evs))
    (is equal '(0 1 2 3 4 5) (mapcar #'event-whole-start evs)))
  ;; Damdar (explicit gap 1/2): 3*2 + 2*(1/2) = 7 beats.
  (let* ((pala (then (phrase :ta 1) (phrase :dha 1)))
         (th (tihai pala :gap 1/2))
         (evs (query th 0 8)))
    (is = 7 (phrase-length th))
    (is equal '(0 1 5/2 7/2 5 6) (mapcar #'event-whole-start evs))
    (check-query-properties "tihai damdar" th (make-context) 0 8 '(1 2 5/2 4 5 6)))
  ;; Solved gap from :total-length: 3*2 + 2*gap = 8 -> gap = 1.
  (let* ((pala (then (phrase :ta 1) (phrase :dha 1)))
         (th (tihai pala :total-length 8))
         (evs (query th 0 9)))
    (is = 8 (phrase-length th))
    (is equal '(0 1 3 4 6 7) (mapcar #'event-whole-start evs)))
  ;; Giving both :gap and :total-length succeeds when they agree, errors when they disagree.
  (let ((pala (then (phrase :ta 1) (phrase :dha 1))))
    (is = 8 (phrase-length (tihai pala :gap 1 :total-length 8)))
    (fail (tihai pala :gap 1/2 :total-length 8) 'pattern-error))
  ;; :target defaults :align to :last-onset (final :dha strikes on beat 16).
  (let* ((pala (then (phrase :ta 1) (phrase :dha 1)))
         (th (tihai pala :gap 1/2 :target (beats 16)))
         (evs (query th 8 18)))
    (fail (phrase-length th) 'pattern-error)
    ;; Unshifted last onset is at 6; shifted by +10 so final :dha starts at 16!
    (is equal '(10 11 25/2 27/2 15 16) (mapcar #'event-whole-start evs)))
  ;; :target with :align :end and (bar ...) on a timeline with meter change.
  (let ((tl (make-timeline :meter :adi))) ; 8-beat Adi tala
    (let* ((pala (then (phrase :ta 1) (phrase :dha 1)))
           (th (tihai pala :gap 1/2 :target (bar 2 1) :align :end))
           (ctx (make-context :timeline tl))
           (evs (query th 0 10 ctx)))
      ;; Bar 2 beat 1 is beat 8; 7-beat tihai starts at beat 1 and ends at 8.
      (is equal '(1 2 7/2 9/2 6 7) (mapcar #'event-whole-start evs))
      (is = 8 (event-whole-end (car (last evs))))
      (check-query-properties "tihai bar target" th ctx 0 10 '(1 2 7/2 5 6 8))))
  ;; Error cases.
  (let ((pala (phrase :ta 2)))
    (fail (tihai (seq :ta :dha)) 'pattern-error)
    (fail (tihai pala :gap -1) 'bad-span)
    (fail (tihai pala :gap 0.5) 'time-not-rational)
    (fail (tihai pala :total-length 5) 'bad-span)
    (fail (tihai pala :repeats 0) 'pattern-error)))

(define-test korvai-basic-and-target
  :parent alignment-tests
  (let* ((purvanga (then (phrase :a 1) (phrase :b 1)))
         (uttaranga (tihai (then (phrase :ta 1/2) (phrase :dha 1/2)) :gap 1/2))
         ;; purvanga = 2, uttaranga = 3*1 + 2*(1/2) = 4 -> total = 6
         (k (korvai purvanga uttaranga))
         (evs (query k 0 8)))
    (is = 6 (phrase-length k))
    (is equal '(:a :b :ta :dha :ta :dha :ta :dha) (mapcar #'event-value evs))
    (is equal '(0 1 2 5/2 7/2 4 5 11/2) (mapcar #'event-whole-start evs))
    (check-query-properties "korvai phrase" k (make-context) 0 8 '(1 2 3 4 5 11/2)))
  ;; With :target (default :align :last-onset): final :dha lands at beat 8.
  (let* ((purvanga (then (phrase :a 1) (phrase :b 1)))
         (uttaranga (tihai (then (phrase :ta 1/2) (phrase :dha 1/2)) :gap 1/2))
         (k (korvai purvanga uttaranga :target (beats 8)))
         (evs (query k 0 10)))
    (fail (phrase-length k) 'pattern-error)
    ;; Unshifted last onset is 11/2; shifted by +5/2 -> final :dha starts at 8.
    (is = 8 (event-whole-start (car (last evs))))
    (is = 5/2 (event-whole-start (first evs))))
  ;; Non-phrase argument errors.
  (fail (korvai (seq :a :b) (phrase :c 1)) 'pattern-error)
  (fail (korvai (phrase :a 1) (seq :c :d)) 'pattern-error))

(define-test eduppu-endless-per-sam-nadai-and-negative-then
  :parent alignment-tests
  ;; Endless pattern with :unit :nadai uses each sam's own nadai across a nadai change.
  (let ((tl (make-timeline :meter '(4 4))))
    (timeline-set tl :nadai (bar 1) :tisra)   ; 3 subdivisions/beat at bar 1
    (timeline-set tl :nadai (bar 2) :khanda)  ; 5 subdivisions/beat at bar 2
    (let* ((ctx (make-context :timeline tl))
           (p (per-cycle :x))
           (ep (eduppu 1 p :unit :nadai))
           (en (eduppu -1 p :unit :nadai))
           (evsp (query ep 1/2 9 ctx))
           (evsn (query en -1/4 8 ctx)))
      ;; Bar 1 [0,4) -> [1/3, 13/3); Bar 2 [4,8) -> [21/5, 41/5); Bar 3 [8,12) -> [41/5, 61/5)
      (is equal '(1/3 21/5 41/5) (mapcar #'event-whole-start evsp))
      (is equal '(13/3 41/5 61/5) (mapcar #'event-whole-end evsp))
      ;; Negative: Bar 1 -> [-1/3, 11/3); Bar 2 -> [19/5, 39/5); Bar 3 -> [39/5, 59/5)
      (is equal '(-1/3 19/5 39/5) (mapcar #'event-whole-start evsn))
      (is equal '(11/3 39/5 59/5) (mapcar #'event-whole-end evsn))
      (check-query-properties "eduppu endless nadai +" ep ctx 1/2 9 '(1 2 4 21/5 6 8))
      (check-query-properties "eduppu endless nadai -" en ctx -1/4 8 '(0 2 11/3 19/5 6))))
  ;; Negative eduppu drops phrase length; THEN on it signals pattern-error naming negative offset.
  (let* ((e (eduppu -1/2 (phrase :a 2)))
         (err (handler-case (progn (then e (phrase :b 2)) nil)
                (pattern-error (c) c))))
    (true (typep err 'pattern-error))
    (true (search "negative" (string-downcase (princ-to-string err))))
    (true (search "phrase length" (string-downcase (princ-to-string err))))))
