(in-package #:nami-play/tests)

;;; Live multi-timeline scheduler tests: independent & derived timelines,
;;; :quant (:bar across meter changes, (beats n), nil, validation), live tempo
;;; ramps, live :tempo and :loop edits inside an already-scheduled window,
;;; live loops (per-pass variation, repeat-each-pass, tempo ramps in loops),
;;; stalls across multiple timelines, launch re-anchoring, and timeline switch.

(defun notes-for-freq (backend freq)
  (remove-if-not (lambda (n) (eql freq (getf (second n) :freq)))
                 (recording-notes backend)))

(defun onsets-for-freq (backend freq)
  (mapcar #'third (notes-for-freq backend freq)))

(define-test multi-timeline-independent
  :parent nami-play/tests
  (let ((backend (make-recording-backend))
        (tl1 (nami-patterns:make-timeline :tempo 120))
        (tl2 (nami-patterns:make-timeline :tempo 90)))
    (nami-patterns:timeline-set tl2 :meter (nami-patterns:bar 1) (nami-patterns:meter '(3 4)))
    (with-scheduler (s backend :lookahead 1/5)
      ;; Player A on tl1 (120 bpm, 4/4, 1 note per beat -> every 1/2 s)
      ;; Player B on tl2 (90 bpm, 3/4, 1 note per beat -> every 2/3 s)
      ;; Player C on default transport (120 bpm, 1 note per beat -> every 1/2 s)
      (is equal '(:scheduled 0)
          (multiple-value-list (play-pattern 'a (nami-patterns:fast 4 (tone 100)) :timeline tl1)))
      (is equal '(:scheduled 0)
          (multiple-value-list (play-pattern 'b (nami-patterns:fast 3 (tone 200)) :timeline tl2)))
      (is equal '(:scheduled 0)
          (multiple-value-list (play-pattern 'c (nami-patterns:fast 4 (tone 300)))))
      ;; Step to 1 s (window up to 6/5 s, i.e., 1 s after origin 1/5).
      (loop for now from 0 to 1 by 1/10
            do (step-at s backend now))
      ;; Change default tempo to 60 bpm: affects C only, not A or B.
      (setf (pattern-tempo) 60)
      (loop for now from 11/10 to 2 by 1/10
            do (step-at s backend now))
      ;; A (tl1, 120 bpm): beats 0, 1, 2, 3 -> 1/5, 7/10, 6/5, 17/10 s
      (is equal '(1/5 7/10 6/5 17/10) (onsets-for-freq backend 100))
      ;; B (tl2, 90 bpm): beats 0, 1, 2 -> 1/5, 13/15, 23/15 s
      (is equal '(1/5 13/15 23/15) (onsets-for-freq backend 200))
      ;; C (default: 120 bpm for [0, 2) beats -> 1/5, 7/10; then 60 bpm from beat 2 at 6/5 s -> 6/5)
      (is equal '(1/5 7/10 6/5) (onsets-for-freq backend 300)))))

(define-test multi-timeline-derived-in-phase
  :parent nami-play/tests
  (let* ((backend (make-recording-backend))
         (tl1 (nami-patterns:make-timeline :tempo 120))
         (tl2 (nami-patterns:derive-timeline tl1 :ratio 3/2)))
    (with-scheduler (s backend :lookahead 1/5)
      ;; Start A on parent tl1 (120 bpm: 2 beats/s).
      (is equal '(:scheduled 0)
          (multiple-value-list (play-pattern 'a (nami-patterns:fast 4 (tone 100)) :timeline tl1)))
      ;; Step for 1 s: tl1 reaches 2 beats (at 6/5 s).
      (loop for now from 0 to 1 by 1/10
            do (step-at s backend now))
      ;; Now start B on derived tl2 (ratio 3/2 -> 180 bpm: 3 beats/s, bar = 6 beats)
      ;; on the already-running scheduler! At 6/5 s (1 s after origin 1/5), tl2 is at
      ;; 3 beats; :quant (beats 3) starts at beat 3 (6/5 s), aligning with tl1's beat 2!
      ;; (fast 6 ...) puts 1 note per beat in tl2's 6-beat bar -> every 1/3 s.
      (is equal '(:scheduled 3)
          (multiple-value-list (play-pattern 'b (nami-patterns:fast 6 (tone 200))
                                             :timeline tl2 :quant (nami-patterns:beats 3))))
      (loop for now from 11/10 to 2 by 1/10
            do (step-at s backend now))
      ;; tl1 beats 0, 1, 2, 3 -> 1/5, 7/10, 6/5, 17/10 s
      (is equal '(1/5 7/10 6/5 17/10) (onsets-for-freq backend 100))
      ;; tl2 beats 3, 4, 5 -> 6/5, 23/15, 28/15 s
      ;; Beat 3 of tl2 == beat 2 of tl1 == 6/5 s (exact phase!).
      (is equal '(6/5 23/15 28/15) (onsets-for-freq backend 200)))))

(define-test quant-bar-across-meter-changes
  :parent nami-play/tests
  ;; Bar 1: 4/4 [0, 4), Bar 2: 7/8 [4, 15/2), Bar 3: 3/4 [15/2, 21/2) at 60 bpm (1 beat = 1 s).
  (let ((backend (make-recording-backend))
        (tl (nami-patterns:make-timeline :tempo 60)))
    (nami-patterns:timeline-set tl :meter (nami-patterns:bar 2) (nami-patterns:meter '(7 8)))
    (nami-patterns:timeline-set tl :meter (nami-patterns:bar 3) (nami-patterns:meter '(3 4)))
    (with-scheduler (s backend :lookahead 1/5)
      (is equal '(:scheduled 0)
          (multiple-value-list (play-pattern 'a (nami-patterns:per-cycle (tone 100)) :timeline tl)))
      ;; Step to 1 s in 1/10 s ticks -> horizon = 1 beat (inside bar 1).
      (loop for now from 0 to 1 by 1/10
            do (step-at s backend now))
      ;; Replace with :quant :bar -> bar 2 beat 1 = 4 beats.
      (is equal '(:scheduled 4)
          (multiple-value-list (play-pattern 'a (nami-patterns:per-cycle (tone 200)) :timeline tl :quant :bar)))
      ;; Step to 5 s -> horizon = 5 beats (inside bar 2, which is 7/8 = 7/2 beats).
      (loop for now from 11/10 to 5 by 1/10
            do (step-at s backend now))
      ;; Replace with :quant :bar -> bar 3 beat 1 = 15/2 beats.
      (is equal '(:scheduled 15/2)
          (multiple-value-list (play-pattern 'a (nami-patterns:per-cycle (tone 300)) :timeline tl :quant :bar)))
      ;; Step to 8 s -> horizon = 8 beats (inside bar 3, which is 3/4 = 3 beats).
      (loop for now from 51/10 to 8 by 1/10
            do (step-at s backend now))
      ;; Replace with :quant :bar -> bar 4 beat 1 = 21/2 beats.
      (is equal '(:scheduled 21/2)
          (multiple-value-list (play-pattern 'a (nami-patterns:per-cycle (tone 400)) :timeline tl :quant :bar)))
      ;; Step to 11 s to render bar 4's onset.
      (loop for now from 81/10 to 11 by 1/10
            do (step-at s backend now))
      ;; One note per bar: 100 at 0 (1/5 s), 200 at 4 (21/5 s), 300 at 15/2 (77/10 s), 400 at 21/2 (107/10 s).
      (is equal '(100 200 300 400) (freqs backend))
      (is equal '(1/5 21/5 77/10 107/10) (onsets backend)))))

(define-test quant-beats-nil-and-validation
  :parent nami-play/tests
  (let ((backend (make-recording-backend))
        (tl (nami-patterns:make-timeline :tempo 120)))
    (with-scheduler (s backend :lookahead 1/5)
      (play-pattern 'a (nami-patterns:fast 4 (tone 1)) :timeline tl)
      ;; Step at 1/10 -> horizon = 1/5 beat.
      (step-at s backend 1/10)
      ;; :quant (beats 2) -> next multiple of 2 >= 1/5 is 2.
      (is equal '(:scheduled 2)
          (multiple-value-list (play-pattern 'b (tone 2) :timeline tl :quant (nami-patterns:beats 2))))
      ;; :quant (beats 1/2) -> next multiple of 1/2 >= 1/5 is 1/2.
      (is equal '(:scheduled 1/2)
          (multiple-value-list (play-pattern 'c (tone 3) :timeline tl :quant (nami-patterns:beats 1/2))))
      ;; :quant nil -> immediate swap at horizon 1/5.
      (is equal '(:scheduled 1/5)
          (multiple-value-list (play-pattern 'd (tone 4) :timeline tl :quant nil)))
      ;; Also works without a timeline (default transport, horizon = 1/5).
      (is equal '(:scheduled 2)
          (multiple-value-list (play-pattern 'e (tone 5) :quant (nami-patterns:beats 2))))
      (is equal '(:scheduled 1/5)
          (multiple-value-list (play-pattern 'f (tone 6) :quant nil)))
      ;; Validation errors.
      (fail (play-pattern 'x (tone 1) :quant 2.0) 'nami-patterns:time-not-rational)
      (fail (play-pattern 'x (tone 1) :quant 0) 'play-error)
      (fail (play-pattern 'x (tone 1) :quant -2) 'play-error)
      (fail (play-pattern 'x (tone 1) :quant :beat) 'play-error)
      (fail (play-pattern 'x (tone 1) :quant "bar") 'play-error))))

(define-test live-tempo-ramps
  :parent nami-play/tests
  (dolist (curve '(:linear :exp))
    (let ((backend (make-recording-backend))
          (tl (nami-patterns:make-timeline :tempo 60)))
      (nami-patterns:timeline-set tl :tempo 0 60 :kind :ramp :curve curve)
      (nami-patterns:timeline-set tl :tempo 4 120)
      (with-scheduler (s backend :lookahead 1/5)
        (play-pattern 'a (nami-patterns:fast 4 (tone 1)) :timeline tl)
        (let ((dur (beats->seconds tl 4)))
          (loop for k from 0 to (ceiling (* (+ dur 1/2) 10))
                do (step-at s backend (/ k 10))))
        ;; Check first 4 onsets (beats 0, 1, 2, 3) match 1/5 + (beats->seconds tl b),
        ;; accelerating (intervals strictly decreasing).
        (let ((first4 (subseq (onsets backend) 0 4)))
          (loop for b below 4
                for onset in first4
                do (true (approx= (+ 1/5 (beats->seconds tl b)) onset 1d-5)))
          (let ((dt0 (- (second first4) (first first4)))
                (dt1 (- (third first4) (second first4)))
                (dt2 (- (fourth first4) (third first4))))
            (true (> dt0 dt1 dt2))))
        ;; Horizon stays an exact rational even during a ramp!
        (let ((clock (gethash tl (nami-play::scheduler-timeline-clocks s))))
          (true (rationalp (nami-play::timeline-clock-horizon-beats clock))))))))

(define-test live-tempo-edit-inside-scheduled-window
  :parent nami-play/tests
  (let ((backend (make-recording-backend))
        (tl (nami-patterns:make-timeline :tempo 120)))
    (with-scheduler (s backend :lookahead 1/5)
      ;; One note per beat (duration 1 beat).
      (play-pattern 'a (nami-patterns:fast 4 (tone 1)) :timeline tl)
      ;; Step to 1/2 s in 1/10 s ticks -> window [0, 1) beats sent (origin 1/5, beat 0 -> [1/5, 7/10) s).
      (loop for now from 0 to 1/2 by 1/10
            do (step-at s backend now))
      (is equal '((sine (:freq 1) 1/5 7/10)) (recording-notes backend))
      ;; Edit :tempo AT beat 0 (inside the already-scheduled window [0, 1)!) to 60 bpm.
      (nami-patterns:timeline-set tl :tempo 0 60)
      ;; Continue stepping to 7/2 s (reaches 37/10 s = 4 beats).
      (loop for now from 6/10 to 7/2 by 1/10
            do (step-at s backend now))
      ;; Note 0 kept [1/5, 7/10); beats 1, 2, 3 continue from 7/10 at 60 bpm (1 s each)
      ;; with ZERO discontinuity, NO duplicates, and NO dropped beats!
      (is equal '((sine (:freq 1) 1/5 7/10)
                  (sine (:freq 1) 7/10 17/10)
                  (sine (:freq 1) 17/10 27/10)
                  (sine (:freq 1) 27/10 37/10))
          (subseq (recording-notes backend) 0 4))))
  ;; Future :tempo edit (after current horizon) applies at its exact beat with no re-anchoring.
  (let ((backend (make-recording-backend))
        (tl (nami-patterns:make-timeline :tempo 120)))
    (with-scheduler (s backend :lookahead 1/5)
      (play-pattern 'a (nami-patterns:fast 4 (tone 1)) :timeline tl)
      (loop for now from 0 to 1/2 by 1/10
            do (step-at s backend now)) ; horizon = 1 beat
      ;; Schedule a future tempo change at beat 2.
      (nami-patterns:timeline-set tl :tempo 2 60)
      (loop for now from 6/10 to 3 by 1/10
            do (step-at s backend now))
      ;; Beat 0: [1/5, 7/10), Beat 1: [7/10, 6/5) (still 120 bpm), Beat 2: [6/5, 11/5) (60 bpm).
      (is equal '((sine (:freq 1) 1/5 7/10)
                  (sine (:freq 1) 7/10 6/5)
                  (sine (:freq 1) 6/5 11/5)
                  (sine (:freq 1) 11/5 16/5))
          (subseq (recording-notes backend) 0 4)))))

(define-test live-loop-edit-inside-scheduled-window
  :parent nami-play/tests
  ;; 120 bpm on [0, 4), 60 bpm on [4, 8), no loop initially.
  (let ((backend (make-recording-backend))
        (tl (nami-patterns:make-timeline :tempo 120)))
    (nami-patterns:timeline-set tl :tempo 4 60)
    (with-scheduler (s backend :lookahead 1/5)
      ;; One note per beat, freq = 100 + beat-in-bar (101, 102, 103, 104).
      (let ((pat (nami-patterns:seq (tone 101) (tone 102) (tone 103) (tone 104))))
        (play-pattern 'a pat :timeline tl)
        ;; Step to 4 s in 1/10 s ticks -> to-sec = 21/5 s -> beats 0..3 (2 s) + beats 4..5 (2 s) = 6 beats!
        (loop for now from 0 to 4 by 1/10
              do (step-at s backend now))
        (let ((before (copy-list (recording-notes backend))))
          (is = 6 (length before))
          ;; Beat 5 ended at 21/5 s.
          (is = 21/5 (fourth (car (last before))))
          ;; Now set a loop [0, 4) — strictly BEFORE horizon-beats = 6!
          (nami-patterns:set-loop tl 0 4)
          ;; Continue stepping by 2 more seconds (4 beats at 120 bpm: elapsed 6, 7, 8, 9
          ;; -> wrapped positions 2, 3 (pass 1) and 0, 1 (pass 2) -> freqs 103, 104, 101, 102).
          (loop for now from 41/10 to 6 by 1/10
                do (step-at s backend now))
          ;; Already-sent notes unchanged.
          (is equal before (subseq (recording-notes backend) 0 6))
          ;; Next 4 notes continue seamlessly from 21/5 s at 120 bpm (1/2 s each),
          ;; with NO jump, NO duplicates, and NO dropped beats!
          (is equal '((sine (:freq 103) 21/5 47/10)
                      (sine (:freq 104) 47/10 26/5)
                      (sine (:freq 101) 26/5 57/10)
                      (sine (:freq 102) 57/10 31/5))
              (subseq (recording-notes backend) 6 10)))))))

(define-test live-loops-per-pass-and-repeat-each-pass
  :parent nami-play/tests
  ;; 1. Per-pass variation (pass-number, rand, computed lane reading pass) vs repeat-each-pass.
  (let ((backend (make-recording-backend))
        (tl (nami-patterns:make-timeline :tempo 120)))
    (nami-patterns:set-loop tl 0 4)
    (nami-patterns:timeline-set tl :energy 0
                                (lambda (snap beat pass)
                                  (declare (ignore snap beat))
                                  (+ 10 (* 10 pass)))
                                :kind :computed)
    (with-scheduler (s backend :lookahead 1/5)
      (let* ((pass-pat (nami-patterns:pmap (lambda (p) (tone (+ 100 p)))
                                           (nami-patterns:pass-number)))
             (lane-pat (nami-patterns:pmap (lambda (e) (tone e))
                                           (nami-patterns:segment 1 (nami-patterns:lane :energy))))
             (rand-base (nami-patterns:pmap (lambda (x) (tone (+ 1000 (floor (* 500 x)))))
                                            (nami-patterns:segment 2 (nami-patterns:rand))))
             (rep-pat (nami-patterns:repeat-each-pass
                       (nami-patterns:pmap (lambda (x) (tone (+ 2000 (floor (* 500 x)))))
                                           (nami-patterns:segment 2 (nami-patterns:rand))))))
        (play-pattern 'p pass-pat :timeline tl)
        (play-pattern 'l lane-pat :timeline tl)
        (play-pattern 'r rand-base :timeline tl :seed 7)
        (play-pattern 'rep rep-pat :timeline tl :seed 7)
        ;; 3 passes = 12 beats = 6 s at 120 bpm.
        (loop for now from 0 to 6 by 1/5
              do (step-at s backend now))
        (let ((pass-freqs (remove-if-not (lambda (f) (<= 100 f 110)) (freqs backend)))
              (lane-freqs (remove-if-not (lambda (f) (<= 10 f 50)) (freqs backend)))
              (rand-freqs (remove-if-not (lambda (f) (<= 1000 f 1500)) (freqs backend)))
              (rep-freqs (remove-if-not (lambda (f) (<= 2000 f 2500)) (freqs backend))))
          (is equal '(100 101 102) (subseq pass-freqs 0 3))
          (is equal '(10 20 30) (subseq lane-freqs 0 3))
          ;; Plain rand differs across passes.
          (false (equal (subseq rand-freqs 0 2) (subseq rand-freqs 2 4)))
          ;; repeat-each-pass is identical on every pass.
          (is equal (subseq rep-freqs 0 2) (subseq rep-freqs 2 4))
          (is equal (subseq rep-freqs 0 2) (subseq rep-freqs 4 6))))))
  ;; 2. Tempo ramp inside a loop repeats each pass.
  (let ((backend (make-recording-backend))
        (tl (nami-patterns:make-timeline :tempo 60)))
    (nami-patterns:timeline-set tl :tempo 0 60 :kind :ramp :curve :linear)
    (nami-patterns:timeline-set tl :tempo 4 120)
    (nami-patterns:set-loop tl 0 4)
    (with-scheduler (s backend :lookahead 1/5)
      (play-pattern 'a (nami-patterns:per-cycle (tone 1)) :timeline tl)
      (let ((loop-dur (beats->seconds tl 4)))
        (loop for k from 0 to (ceiling (* (+ (* 3 loop-dur) 1/2) 10))
              do (step-at s backend (/ k 10)))
        (let ((first3 (subseq (onsets backend) 0 3)))
          (loop for p below 3
                for onset in first3
                do (true (approx= (+ 1/5 (* p loop-dur)) onset 1d-5)))))))
  ;; 3. :quant :bar inside a loop swaps at the start of the next pass when mid-bar.
  (let ((backend (make-recording-backend))
        (tl (nami-patterns:make-timeline :tempo 120)))
    (nami-patterns:set-loop tl 0 4)
    (with-scheduler (s backend :lookahead 1/5)
      (play-pattern 'a (nami-patterns:per-cycle (tone 1)) :timeline tl)
      (step-at s backend 1/2) ; horizon = 1 beat (pass 0, mid-bar 1)
      (is equal '(:scheduled 4)
          (multiple-value-list (play-pattern 'a (nami-patterns:per-cycle (tone 2))
                                             :timeline tl :quant :bar))))))

(define-test stall-across-multiple-timelines
  :parent nami-play/tests
  (let ((backend (make-recording-backend))
        (tl (nami-patterns:make-timeline :tempo 60))
        (spans (list '())))
    (with-scheduler (s backend :lookahead 1/5)
      (play-pattern 'def (four-tones 1))
      (play-pattern 'tl-a (nami-patterns:fast 4 (tone 100)) :timeline tl)
      (play-pattern 'tl-spy (spy-pattern spans) :timeline tl)
      (step-at s backend 0)
      (step-at s backend 1/10)
      ;; Beat 0 sent on both (at 1/5 s).
      (is equal '(1/5) (onsets-for-freq backend 100))
      (setf (car spans) '())
      ;; Jump 10 s ahead -> stall!
      (step-at s backend 101/10)
      ;; Spy on tl must NEVER have queried the skipped span [1/10, 99/10)!
      (true (car spans))
      (dolist (span (car spans))
        (true (>= (first span) 99/10) "queried skipped span ~S" span))
      ;; Next note on tl (60 bpm, origin 1/5 s): beat 10 is at 51/5 s = 10.2 s >= 10.1 s.
      (let ((tl-onsets (onsets-for-freq backend 100)))
        (is = 2 (length tl-onsets))
        (is = 51/5 (second tl-onsets)))
      ;; 0 late, 0 dropped, exact stall totals on default transport.
      (is equal '(0 0 0 1/10 98/5 49/5) (multiple-value-list (late-count))))))

(define-test launch-reanchors-timeline-clocks
  :parent nami-play/tests
  (let* ((backend (make-recording-backend))
         (nami-play::*scheduler* nil)
         (nami-play::*tempo* 120)
         (tl (nami-patterns:make-timeline :tempo 120))
         (s (nami-play::make-scheduler backend :log (quiet-log) :lookahead 1/5)))
    (setf nami-play::*scheduler* s)
    (play-pattern 'a (nami-patterns:fast 4 (tone 1)) :timeline tl)
    (setf (backend-now backend) 10)
    (unwind-protect
         (progn
           (nami-play::launch-scheduler s)
           (let ((clock (gethash tl (nami-play::scheduler-timeline-clocks s))))
             (true clock)
             (is = 51/5 (nami-play::timeline-clock-origin clock))
             (is = 51/5 (nami-play::timeline-clock-horizon-seconds clock)))
           (setf (backend-now backend) 101/10)
           (sleep 1/5))
      (shutdown-scheduler))
    (is = 51/5 (third (first (recording-notes backend))))))

(define-test player-switches-timelines
  :parent nami-play/tests
  (let ((backend (make-recording-backend))
        (tl1 (nami-patterns:make-timeline :tempo 120))
        (tl2 (nami-patterns:make-timeline :tempo 60)))
    (with-scheduler (s backend :lookahead 1/5)
      (play-pattern 'a (nami-patterns:fast 4 (tone 100)) :timeline tl1)
      ;; Step to 1 s -> tl1 has rendered beats 0, 1 (onsets 1/5, 7/10 s), horizon = 2 beats (6/5 s).
      (loop for now from 0 to 1 by 1/10
            do (step-at s backend now))
      (is equal '(1/5 7/10) (onsets-for-freq backend 100))
      ;; Switch player 'a to tl2 (60 bpm, at 6/5 s tl2 is at 1 beat -> :quant :bar swaps at beat 4 = 21/5 s).
      (is equal '(:scheduled 4)
          (multiple-value-list (play-pattern 'a (nami-patterns:fast 4 (tone 200))
                                             :timeline tl2 :quant :bar)))
      ;; Step to 5 s -> up to 21/5 s (beat 8 of tl1) plays 100; from 21/5 s (beat 4 of tl2) plays 200!
      (loop for now from 11/10 to 5 by 1/10
            do (step-at s backend now))
      ;; tl1 played beats 0..7 -> onsets 1/5 + k/2 for k = 0..7 (last is 37/10 s < 21/5 s).
      (is equal '(1/5 7/10 6/5 17/10 11/5 27/10 16/5 37/10) (onsets-for-freq backend 100))
      ;; tl2 played beat 4 (21/5 s) and beat 5 (26/5 s -> wait: 5 + 1/5 = 26/5, exclusive, so only beat 4!).
      (is equal '(21/5) (onsets-for-freq backend 200)))))

(define-test from-start-phrase-on-looped-timeline
  :parent nami-play/tests
  ;; 1. Phrase starting at a loop pass boundary (swap = 4 on loop [0, 4)) plays
  ;; once across pass 1 and does NOT repeat on pass 2 or 3.
  (let ((backend (make-recording-backend))
        (tl (nami-patterns:make-timeline :tempo 120)))
    (nami-patterns:set-loop tl 0 4)
    (with-scheduler (s backend :lookahead 1/5)
      (play-pattern 'bg (nami-patterns:per-cycle (tone 1)) :timeline tl)
      (loop for now from 0 to 1/2 by 1/10 do (step-at s backend now))
      (let ((phr (nami-patterns:phrase
                  (nami-patterns:seq (tone 10) (tone 20) (tone 30) (tone 40)) 4)))
        (is equal '(:scheduled 4)
            (multiple-value-list (play-pattern 'lead phr :timeline tl :quant :bar)))
        ;; Step through 3 full passes (12 beats = 6 s).
        (loop for now from 6/10 to 7 by 1/10 do (step-at s backend now))
        (let ((lead-notes (remove-if (lambda (n) (eql 1 (getf (second n) :freq)))
                                     (recording-notes backend))))
          (is equal '(10 20 30 40)
              (mapcar (lambda (n) (getf (second n) :freq)) lead-notes))
          (is equal '(11/5 27/10 16/5 37/10)
              (mapcar #'third lead-notes))))))
  ;; 2. Phrase starting mid-loop (swap = 2 on loop [0, 4)) plays all 4 notes
  ;; once across the wrap at le = 4, resolving pitches at wrapped positions.
  (let ((backend (make-recording-backend))
        (tl (nami-patterns:make-timeline :tempo 120)))
    (nami-patterns:set-loop tl 0 4)
    (with-scheduler (s backend :lookahead 1/5)
      (play-pattern 'bg (nami-patterns:per-cycle (tone 1)) :timeline tl)
      (loop for now from 0 to 1/2 by 1/10 do (step-at s backend now))
      (let ((phr (nami-patterns:phrase
                  (nami-patterns:seq (tone 10) (tone 20) (tone 30) (tone 40)) 4)))
        (is equal '(:scheduled 2)
            (multiple-value-list (play-pattern 'lead phr :timeline tl :quant (nami-patterns:beats 2))))
        (loop for now from 6/10 to 6 by 1/10 do (step-at s backend now))
        (let ((lead-notes (remove-if (lambda (n) (eql 1 (getf (second n) :freq)))
                                     (recording-notes backend))))
          (is equal '(10 20 30 40)
              (mapcar (lambda (n) (getf (second n) :freq)) lead-notes))
          (is equal '(6/5 17/10 11/5 27/10)
              (mapcar #'third lead-notes)))))))

(define-test in-flight-swap-preserved-across-timeline-switch
  :parent nami-play/tests
  (let ((backend (make-recording-backend))
        (tl1 (nami-patterns:make-timeline :tempo 120))
        (tl2 (nami-patterns:make-timeline :tempo 60))
        (switched nil))
    (with-scheduler (s backend :lookahead 1/5)
      (play-pattern 'a (nami-patterns:fast 4 (tone 100)) :timeline tl1)
      (loop for now from 0 to 1/2 by 1/10 do (step-at s backend now))
      ;; Schedule pat2 on tl1 at beat 4. During the in-flight step that renders
      ;; pat2 (after tl1's horizon has already moved past 4, before post-render
      ;; promotion), pat2 triggers a concurrent replacement onto tl2 at beat 4.
      ;; pat2 must NOT be lost (reverting to pat1) before tl2's swap arrives!
      (let* ((in-step nil)
             (pat2 (nami-patterns:pmap
                    (lambda (x)
                      (when (and in-step (not switched))
                        (setf switched t)
                        (play-pattern 'a (nami-patterns:fast 4 (tone 300))
                                      :timeline tl2 :quant (nami-patterns:beats 4)))
                      x)
                    (nami-patterns:fast 4 (tone 200)))))
        (is equal '(:scheduled 4)
            (multiple-value-list (play-pattern 'a pat2 :timeline tl1 :quant :bar)))
        (setf in-step t)
        (loop for now from 6/10 to 5 by 1/10 do (step-at s backend now))
        (true switched)
        ;; Beats 0..3 on tl1: pat1 (100)
        (is equal '(1/5 7/10 6/5 17/10) (onsets-for-freq backend 100))
        ;; Beats 4..7 on tl1: pat2 (200) — preserved!
        (is equal '(11/5 27/10 16/5 37/10) (onsets-for-freq backend 200))
        ;; Beat 4 on tl2 (21/5 s): pat3 (300)
        (is equal '(21/5) (onsets-for-freq backend 300))))))
