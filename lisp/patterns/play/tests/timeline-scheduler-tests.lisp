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

(define-test live-four-level-swing
  :parent nami-play/tests
  ;; 4-level swing: (4) timeline overall -> (3) timeline part -> (2) player :swing -> (1) inner with-swing.
  ;; At 60 bpm (1 beat = 1 s), origin = 1/5 s: beat b sounds at 1/5 + b seconds.
  ;; With swing s over :every 1 (default), eighth notes at 0, 1/2, 1, 3/2 warp to:
  ;;   0, (1 + s)/2, 1, 1 + (1 + s)/2.
  (let ((backend (make-recording-backend))
        (tl (nami-patterns:make-timeline :tempo 60)))
    (nami-patterns:timeline-set tl :swing 0 '(:default 1/3 :drums 1/2 :bass (:scale 1/2)))
    (with-scheduler (s backend :lookahead 1/5)
      ;; 8th-note pattern: 8 notes per 4-beat bar -> beats 0, 1/2, 1, 3/2, ...
      ;; 1. Player 'overall (no :part, no :swing): uses Level 4 (:default 1/3) -> 1/2 warps to 2/3.
      (play-pattern 'overall (nami-patterns:fast 8 (tone 100)) :timeline tl)
      ;; 2. Player 'drums (:part :drums, no :swing): uses Level 3 (1/2) -> 1/2 warps to 3/4.
      (play-pattern 'drums (nami-patterns:fast 8 (tone 200)) :timeline tl :part :drums)
      ;; 3. Player 'bass (:part :bass, :swing (:scale 1/2)):
      ;;    Level 4 = 1/3 -> Level 3 (:scale 1/2) = 1/6 -> Level 2 (:scale 1/2) = 1/12 -> 1/2 warps to 13/24.
      (play-pattern 'bass (nami-patterns:fast 8 (tone 300)) :timeline tl
                    :part :bass :swing '(:scale 1/2))
      ;; 4. Player 'mixed (:part :drums, :swing (:scale 1/2)):
      ;;    stack of unwarped branch (freq 400: gets Level 3=1/2 * Level 2=1/2 = 1/4 -> 1/2 warps to 5/8)
      ;;    and inner (with-swing 0 ...) branch (freq 401: Level 1=0, straight 1/2, NO double-warp!).
      (play-pattern 'mixed
                    (nami-patterns:stack
                     (nami-patterns:fast 8 (tone 400))
                     (nami-patterns:with-swing 0 (nami-patterns:fast 8 (tone 401))))
                    :timeline tl :part :drums :swing '(:scale 1/2))
      ;; Step to 1 s (window [0, 1) beats: beats 0 and 1/2).
      (loop for now from 0 to 1 by 1/10 do (step-at s backend now))
      (is equal (list 1/5 (+ 1/5 2/3)) (subseq (onsets-for-freq backend 100) 0 2))
      (is equal (list 1/5 (+ 1/5 3/4)) (subseq (onsets-for-freq backend 200) 0 2))
      (is equal (list 1/5 (+ 1/5 13/24)) (subseq (onsets-for-freq backend 300) 0 2))
      (is equal (list 1/5 (+ 1/5 5/8)) (subseq (onsets-for-freq backend 400) 0 2))
      (is equal (list 1/5 (+ 1/5 1/2)) (subseq (onsets-for-freq backend 401) 0 2))
      ;; Live :swing lane edit takes effect on the next window (beat 1..2)!
      ;; Change :default to 0 (straight) while running.
      (nami-patterns:timeline-set tl :swing 0 '(:default 0 :drums 1/2 :bass (:scale 1/2)))
      (loop for now from 11/10 to 2 by 1/10 do (step-at s backend now))
      ;; 'overall now plays beat 1 (6/5 s) and straight 3/2 (17/10 s), while earlier 2/3 stayed untouched.
      (is equal (list 1/5 (+ 1/5 2/3) (+ 1/5 1) (+ 1/5 3/2))
          (subseq (onsets-for-freq backend 100) 0 4))
      ;; Validation errors at REPL do not disturb running players.
      (fail (play-pattern 'bad (tone 1) :timeline tl :swing 0.5) 'nami-patterns:time-not-rational)
      (fail (play-pattern 'bad (tone 1) :timeline tl :swing 1) 'nami-patterns:pattern-error)
      (fail (play-pattern 'bad (tone 1) :timeline tl :part "drums") 'nami-patterns:pattern-error))))

(define-test live-swing-without-timeline
  :parent nami-play/tests
  ;; :swing works on the default 4/4 transport (no :timeline) with no double-warping.
  (let ((backend (make-recording-backend)))
    (with-scheduler (s backend :lookahead 1/5 :bpm 60)
      (play-pattern 'a (nami-patterns:fast 8 (tone 100)) :swing 1/3)
      (play-pattern 'b (nami-patterns:with-swing '(:scale 1/2) (nami-patterns:fast 8 (tone 200)))
                    :swing 1/2)
      (loop for now from 0 to 2 by 1/10 do (step-at s backend now))
      ;; 'a: swing 1/3 -> 0, 2/3, 1, 5/3 beats (+ 1/5 s origin)
      (is equal (list 1/5 (+ 1/5 2/3) (+ 1/5 1) (+ 1/5 5/3))
          (subseq (onsets-for-freq backend 100) 0 4))
      ;; 'b: player 1/2 * inner (:scale 1/2) = 1/4 -> 0, 5/8, 1, 13/8 beats (+ 1/5 s origin)
      (is equal (list 1/5 (+ 1/5 5/8) (+ 1/5 1) (+ 1/5 13/8))
          (subseq (onsets-for-freq backend 200) 0 4)))))

(define-test live-land-on-sam
  :parent nami-play/tests
  ;; 1. :align :end and :align :last-onset at swap = 0 and non-zero swap, across meter changes.
  ;; Bar 1: 4/4 [0, 4), Bar 2: 3/4 [4, 7), Bar 3: 5/4 [7, 12) at 60 bpm (1 beat = 1 s, origin 1/5 s).
  (let ((backend (make-recording-backend))
        (tl (nami-patterns:make-timeline :tempo 60)))
    (nami-patterns:timeline-set tl :meter (nami-patterns:bar 2) (nami-patterns:meter '(3 4)))
    (nami-patterns:timeline-set tl :meter (nami-patterns:bar 3) (nami-patterns:meter '(5 4)))
    (with-scheduler (s backend :lookahead 1/5)
      ;; 2-beat phrase (notes at 0, 1) with :align :end at swap = 0:
      ;; first sam >= 0 + 2 is beat 4 -> plays at beats 2, 3.
      (let ((phr (nami-patterns:then (nami-patterns:phrase (tone 100) 1)
                                     (nami-patterns:phrase (tone 100) 1))))
        (is equal '(:scheduled 0)
            (multiple-value-list (play-pattern 'end0 (nami-patterns:land-on :sam phr :align :end)
                                               :timeline tl))))
      ;; Same phrase with :align :last-onset at swap = 0:
      ;; last onset = 1, first sam >= 0 + 1 is beat 4 -> plays at beats 3, 4.
      (let ((phr (nami-patterns:then (nami-patterns:phrase (tone 200) 1)
                                     (nami-patterns:phrase (tone 200) 1))))
        (is equal '(:scheduled 0)
            (multiple-value-list (play-pattern 'lo0 (nami-patterns:land-on :sam phr :align :last-onset)
                                               :timeline tl :from-start nil))))
      ;; Explicit :from-start t with (land-on :sam ...) or (eduppu ... (land-on :sam ...)) signals play-error!
      (let ((sam-pat (nami-patterns:land-on :sam (nami-patterns:phrase (tone 999) 1))))
        (fail (play-pattern 'bad1 sam-pat :timeline tl :from-start t) 'play-error)
        (fail (play-pattern 'bad2 (nami-patterns:eduppu 1/2 sam-pat) :timeline tl :from-start t)
              'play-error))
      ;; Step to 2 s (horizon = 2 beats, inside bar 1).
      (loop for now from 0 to 2 by 1/10 do (step-at s backend now))
      ;; Now play a tihai :target :sam with :quant :bar -> swaps at bar 2 = beat 4!
      ;; pala = 1 beat, repeats = 3, gap = 0 -> length 3, last onset = 2.
      ;; swap = 4, min-beat = 4 + 2 = 6, first sam >= 6 is bar 3 = beat 7!
      ;; Plays at beats 5, 6, 7 (landing last onset on sam of bar 3 = beat 7!).
      (let ((tih (nami-patterns:tihai (nami-patterns:phrase (tone 300) 1) :target :sam)))
        (is equal '(:scheduled 4)
            (multiple-value-list (play-pattern 'tih tih :timeline tl :quant :bar))))
      ;; Step to 10 s.
      (loop for now from 21/10 to 10 by 1/10 do (step-at s backend now))
      (is equal (list (+ 1/5 2) (+ 1/5 3)) (onsets-for-freq backend 100))
      (is equal (list (+ 1/5 3) (+ 1/5 4)) (onsets-for-freq backend 200))
      (is equal (list (+ 1/5 5) (+ 1/5 6) (+ 1/5 7)) (onsets-for-freq backend 300)))))

(define-test derived-child-snapshot-error-containment
  :parent nami-play/tests
  ;; Parent :meter edit breaks a derived child's (bar 2 4) entry during live playback.
  ;; Other players continue uninterrupted; broken child is skipped and logged rate-limited
  ;; naming the child timeline and offending entry; fixing the child recovers cleanly!
  (let* ((backend (make-recording-backend))
         (stream (make-string-output-stream))
         (clock 0)
         (log (make-rate-limited-log :stream stream :interval 10 :clock (lambda () clock)))
         (parent (nami-patterns:make-timeline :name :parent :tempo 120))
         (child (nami-patterns:derive-timeline parent :name :child :ratio 1)))
    ;; Child has an entry at (bar 2 4) — valid in 4/4, invalid if parent changes bar 2 to 3/4.
    (nami-patterns:timeline-set child :energy (nami-patterns:bar 2 4) 1)
    (with-scheduler (s backend :lookahead 1/5 :log log)
      (play-pattern 'p (nami-patterns:with-cycle (nami-patterns:beats 1) (tone 100)) :timeline parent)
      (play-pattern 'c (nami-patterns:with-cycle (nami-patterns:beats 1) (tone 200)) :timeline child)
      (play-pattern 'indep (nami-patterns:with-cycle (nami-patterns:beats 1) (tone 300)))
      ;; Step to 1/2 s (origin 1/5, 120 bpm -> beat 0 at 1/5 s sent on all three; horizon = 1 beat = 7/10 s).
      (loop for now from 0 to 1/2 by 1/10 do (step-at s backend now))
      (is equal '(1/5) (onsets-for-freq backend 100))
      (is equal '(1/5) (onsets-for-freq backend 200))
      (is equal '(1/5) (onsets-for-freq backend 300))
      ;; Break child by changing parent's bar 2 meter to 3/4!
      (nami-patterns:timeline-set parent :meter (nami-patterns:bar 2) (nami-patterns:meter '(3 4)))
      ;; Step 10 ticks (6/10 s to 3/2 s): beats 1 and 2 (7/10 s, 6/5 s) arrive!
      (loop for now from 6/10 to 3/2 by 1/10
            do (setf clock now)
               (step-at s backend now))
      ;; Parent and indep kept playing uninterrupted!
      (is equal '(1/5 7/10 6/5) (onsets-for-freq backend 100))
      (is equal '(1/5 7/10 6/5) (onsets-for-freq backend 300))
      ;; Child was skipped for all 10 broken ticks (still only beat 0).
      (is equal '(1/5) (onsets-for-freq backend 200))
      ;; Log has ONE rate-limited key for child's timeline-error, counted 10 times!
      (let ((counts (log-counts log))
            (output (get-output-stream-string stream)))
        (is = 1 (length counts))
        (is = 10 (cdar counts))
        (is eq 'c (first (caar counts)))
        (is eq 'nami-patterns:timeline-error (second (caar counts)))
        ;; Output printed once (rate-limited), naming the child timeline and offending entry.
        (let ((up (string-upcase output)))
          (true (search "CHILD" up))
          (true (search "ENERGY" up))
          (true (search "BAR 2" up))
          (let ((first-pos (search "TIMELINE-ERROR" up)))
            (true first-pos)
            (false (search "TIMELINE-ERROR" up :start2 (+ first-pos 1))
                   "expected one rate-limited print within interval, got: ~S" output))))
      ;; Fix child at the REPL by removing the offending entry.
      (nami-patterns:timeline-remove child :energy (nami-patterns:bar 2 4))
      ;; Step further (16/10 s to 5/2 s): beats 3 and 4 (17/10 s, 11/5 s) arrive!
      (loop for now from 16/10 to 5/2 by 1/10
            do (setf clock now)
               (step-at s backend now))
      ;; Child recovered cleanly on the next step, in exact phase with parent,
      ;; without replaying skipped beats 1..2 and with 0 late / 0 dropped notes!
      (is equal '(1/5 7/10 6/5 17/10 11/5) (onsets-for-freq backend 100))
      (is equal '(1/5 17/10 11/5) (onsets-for-freq backend 200))
      (is equal '(0 0 0) (subseq (multiple-value-list (late-count)) 0 3))))
  ;; Also verify clean recovery via overriding child's own :meter at bar 2!
  (let* ((backend (make-recording-backend))
         (log (quiet-log))
         (parent (nami-patterns:make-timeline :name :parent2 :tempo 120))
         (child (nami-patterns:derive-timeline parent :name :child2 :ratio 1)))
    (nami-patterns:timeline-set child :energy (nami-patterns:bar 2 4) 1)
    (with-scheduler (s backend :lookahead 1/5 :log log)
      (play-pattern 'c (nami-patterns:with-cycle (nami-patterns:beats 1) (tone 200)) :timeline child)
      (loop for now from 0 to 1/2 by 1/10 do (step-at s backend now))
      (nami-patterns:timeline-set parent :meter (nami-patterns:bar 2) (nami-patterns:meter '(3 4)))
      (loop for now from 6/10 to 3/2 by 1/10 do (step-at s backend now))
      (is equal '(1/5) (onsets-for-freq backend 200))
      (nami-patterns:timeline-set child :meter (nami-patterns:bar 2) (nami-patterns:meter '(4 4)))
      (loop for now from 16/10 to 5/2 by 1/10 do (step-at s backend now))
      (is equal '(1/5 17/10 11/5) (onsets-for-freq backend 200)))))

(define-test from-start-land-on-sam-conflict-before-engine-and-through-combinators
  :parent nami-play/tests
  ;; With no engine booted (nami:*server* = nil) and no active scheduler,
  ;; :from-start t + (land-on :sam ...) must signal PLAY-ERROR about the conflict
  ;; (NOT "no engine is running"), including through stack and other combinators.
  (let ((nami:*server* nil)
        (nami-play::*scheduler* nil)
        (sam (nami-patterns:land-on :sam (nami-patterns:phrase (tone 440) 2))))
    (flet ((check-conflict (pat)
             (let ((msg (handler-case
                            (progn (play-pattern 'x pat :from-start t) nil)
                          (play-error (c) (princ-to-string c)))))
               (true msg "expected PLAY-ERROR for ~S" pat)
               (true (search "land-on :sam" (string-downcase msg))
                     "expected land-on :sam conflict message, got: ~S" msg)
               (false (search "no engine" (string-downcase msg))
                      "must check conflict before engine check, got: ~S" msg))))
      (check-conflict sam)
      (check-conflict (nami-patterns:stack (tone 220) sam))
      (check-conflict (nami-patterns:fast 2 sam))
      (check-conflict (nami-patterns:shift 1 sam))
      (check-conflict (nami-patterns:pmap #'identity sam))
      (check-conflict (nami-patterns:!> sam (nami-patterns:fields :amp 1/2)))
      (check-conflict (nami-patterns:with-swing 1/4 sam)))))
