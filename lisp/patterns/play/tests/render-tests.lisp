(in-package #:nami-play/tests)

;;; Offline rendering with timelines: meter changes, tempo maps & ramps,
;;; harmony/mode resolution at onset, 4-level swing + :part (single warp),
;;; loops (multiple passes, :repeat-each-pass, tempo ramps inside loops),
;;; land-on :sam, cues never executing offline, and validation.

(defun render-offline-recording (pattern beats &key timeline (bpm 120) swing part (seed 0) (salt 0))
  "Runs the offline rendering core onto a RECORDING-BACKEND and returns
(values backend duration-without-tail)."
  (let* ((snap (if timeline
                   (nami-patterns:timeline-snapshot timeline)
                   (nami-patterns:timeline-snapshot (nami-patterns:make-timeline :tempo bpm))))
         (lp (nami-patterns:timeline-loop snap))
         (ctx (nami-patterns:make-context :seed seed :salt salt :timeline snap
                                          :loop lp :swing swing :part part :swap-beats 0))
         (tr (nami-play::make-timeline-transport snap))
         (backend (make-recording-backend)))
    (nami-play::render-pattern-to-backend pattern beats snap ctx tr backend)
    (values backend (beats->seconds tr beats))))

(define-test render-pattern-timeline-validation
  :parent nami-play/tests
  (let ((tl (nami-patterns:make-timeline)))
    ;; :timeline + explicit :bpm signals PLAY-ERROR.
    (fail (render-pattern (tone 440) "out.wav" :beats 4 :timeline tl :bpm 120) 'play-error)
    ;; Invalid :timeline signals PLAY-ERROR.
    (fail (render-pattern (tone 440) "out.wav" :beats 4 :timeline :not-a-timeline) 'play-error)
    ;; :pitch-env was removed from render-pattern.
    (fail (apply #'render-pattern (tone 440) "out.wav"
                 (list :beats 4 :pitch-env (cmajor-env)))
          'program-error)))

(define-test render-offline-meter-and-harmony-changes
  :parent nami-play/tests
  ;; Bar 1: 4/4 (4 beats), C major; Bar 2: 7/8 (7/2 beats), A minor.
  (let ((tl (nami-patterns:make-timeline :tempo 120)))
    (nami-patterns:timeline-set tl :meter (nami-patterns:bar 2) (nami-patterns:meter '(7 8)))
    (nami-patterns:timeline-set tl :mode (nami-patterns:bar 1) (nami-scales:mode :major :c4))
    (nami-patterns:timeline-set tl :mode (nami-patterns:bar 2) (nami-scales:mode :minor :a3))
    (let* ((pat (nami-patterns:per-cycle
                 (nami-patterns:fields :instrument 'sine :freq (nami-scales:degree 0))))
           (backend (render-offline-recording pat 15/2 :timeline tl))
           (notes (recording-notes backend)))
      (is = 2 (length notes))
      ;; Note 1: bar 1 [0, 4) -> [0, 2) s, C4
      (is = 0 (third (first notes)))
      (is = 2 (fourth (first notes)))
      (true (approx= 261.6255653005986d0 (getf (second (first notes)) :freq)))
      ;; Note 2: bar 2 [4, 15/2) -> [2, 15/4) s, A3
      (is = 2 (third (second notes)))
      (is = 15/4 (fourth (second notes)))
      (true (approx= 220d0 (getf (second (second notes)) :freq))))))

(define-test render-offline-tempo-map-and-ramps
  :parent nami-play/tests
  ;; Held tempo change: 120 bpm on [0, 4), 60 bpm on [4, 8).
  (let ((tl (nami-patterns:make-timeline :tempo 120)))
    (nami-patterns:timeline-set tl :tempo 4 60)
    (multiple-value-bind (backend dur)
        (render-offline-recording (nami-patterns:fast 2 (tone 440)) 8 :timeline tl)
      (is = 6 dur)
      (is equal '(0 1 2 4) (onsets backend))))
  ;; Linear and exponential tempo ramps: onset times match timeline beats->seconds.
  (dolist (curve '(:linear :exp))
    (let ((tl (nami-patterns:make-timeline :tempo 60)))
      (nami-patterns:timeline-set tl :tempo 0 60 :kind :ramp :curve curve)
      (nami-patterns:timeline-set tl :tempo 4 120)
      (multiple-value-bind (backend dur)
          (render-offline-recording (nami-patterns:fast 4 (tone 440)) 4 :timeline tl)
        (true (approx= (beats->seconds tl 4) dur))
        (is = 4 (length (recording-notes backend)))
        (loop for beat below 4
              for onset in (onsets backend)
              do (true (approx= (beats->seconds tl beat) onset)))))))

(define-test render-offline-swing-and-part-single-warp
  :parent nami-play/tests
  ;; Timeline overall swing 1/3, :drums part swing 1/2, player :part :drums -> 1/2.
  ;; At 60 bpm (1 beat = 1 s), 2 events per beat at 0, 1/2 -> swung to 0, 3/4.
  (let ((tl (nami-patterns:make-timeline :tempo 60)))
    (nami-patterns:timeline-set tl :swing 0 '(:default 1/3 :drums 1/2))
    (let* ((pat (nami-patterns:fast 8 (tone 440)))
           (b-drums (render-offline-recording pat 2 :timeline tl :part :drums))
           (b-default (render-offline-recording pat 2 :timeline tl))
           ;; Inner with-swing scales the resolved amount by 1/2 (single warp, not doubled).
           (b-inner (render-offline-recording
                     (nami-patterns:with-swing '(:scale 1/2) pat)
                     2 :timeline tl :part :drums))
           ;; Player-level :swing overrides timeline part.
           (b-player (render-offline-recording pat 2 :timeline tl :part :drums :swing 1/4)))
      ;; :drums -> swing 1/2 -> 0, 3/4, 1, 7/4
      (is equal '(0 3/4 1 7/4) (onsets b-drums))
      ;; default -> swing 1/3 -> 0, 2/3, 1, 5/3
      (is equal '(0 2/3 1 5/3) (onsets b-default))
      ;; inner (:scale 1/2) on 1/2 -> 1/4 -> 0, 5/8, 1, 13/8 (single warp!)
      (is equal '(0 5/8 1 13/8) (onsets b-inner))
      ;; player :swing 1/4 -> 0, 5/8, 1, 13/8
      (is equal '(0 5/8 1 13/8) (onsets b-player)))))

(define-test render-offline-loops-and-passes
  :parent nami-play/tests
  ;; Loop [0, 4) with a tempo ramp inside the loop, rendered for 12 beats (3 passes).
  (let ((tl (nami-patterns:make-timeline :tempo 60)))
    (nami-patterns:timeline-set tl :tempo 0 60 :kind :ramp :curve :linear)
    (nami-patterns:timeline-set tl :tempo 4 120)
    (nami-patterns:set-loop tl 0 4)
    (let* ((pass-pat (nami-patterns:pmap
                      (lambda (p) (tone (+ 100 (* 100 p))))
                      (nami-patterns:pass-number)))
           (loop-dur (beats->seconds tl 4)))
      (multiple-value-bind (backend dur)
          (render-offline-recording pass-pat 12 :timeline tl)
        (true (approx= (* 3 loop-dur) dur))
        (is equal '(100 200 300) (freqs backend))
        (loop for p below 3
              for onset in (onsets backend)
              do (true (approx= (* p loop-dur) onset))))))
  ;; repeat-each-pass produces identical random values across passes, whereas plain rand varies.
  (let ((tl (nami-patterns:make-timeline :tempo 120)))
    (nami-patterns:set-loop tl 0 4)
    (let* ((r (nami-patterns:pmap (lambda (x) (tone (floor (* 1000 x))))
                                  (nami-patterns:segment 4 (nami-patterns:rand))))
           (varying (freqs (render-offline-recording r 8 :timeline tl :seed 7)))
           (repeated (freqs (render-offline-recording
                             (nami-patterns:repeat-each-pass r) 8 :timeline tl :seed 7))))
      (is = 8 (length varying))
      (is = 8 (length repeated))
      (false (equal (subseq varying 0 4) (subseq varying 4 8)))
      (is equal (subseq repeated 0 4) (subseq repeated 4 8)))))

(define-test render-offline-land-on-sam
  :parent nami-play/tests
  ;; 4/4 at 60 bpm (1 beat = 1 s). A 3-beat phrase landed on :sam (:end)
  ;; lands at beat 4 (first sam >= 0 + 3), so its 3 notes fall at beats 1, 2, 3.
  (let* ((tl (nami-patterns:make-timeline :tempo 60))
         (phr (nami-patterns:then (nami-patterns:phrase (tone 100) 1)
                                  (nami-patterns:phrase (tone 200) 1)
                                  (nami-patterns:phrase (tone 300) 1)))
         (pat (nami-patterns:land-on :sam phr))
         (backend (render-offline-recording pat 8 :timeline tl)))
    (is equal '(1 2 3) (onsets backend))
    (is equal '(100 200 300) (freqs backend))))

(define-test render-offline-cues-never-run
  :parent nami-play/tests
  (let ((tl (nami-patterns:make-timeline :tempo 120))
        (ran nil))
    (nami-patterns:timeline-set tl :cue 0 (nami-patterns:make-cue :start :go))
    (nami-patterns:timeline-set tl :cue 2
                                (lambda (snap beat pass)
                                  (declare (ignore snap beat pass))
                                  (setf ran t)
                                  (error "cue must never run offline"))
                                :kind :computed)
    (let ((backend (render-offline-recording (tone 440) 4 :timeline tl)))
      (false ran)
      (is = 1 (length (recording-notes backend))))))

(define-test render-offline-restarts
  :parent nami-play/tests
  (let* ((tl (nami-patterns:make-timeline :tempo 120))
         (pat (nami-patterns:seq
               (nami-patterns:fields :instrument 'sine :freq (nami-scales:degree 0))
               (nami-patterns:fields :freq 220)
               (tone 440))))
    ;; USE-VALUE fixes unresolvable degree, SKIP-EVENT skips missing instrument.
    (let ((backend
            (handler-bind ((bad-event
                             (lambda (c)
                               (if (eq (bad-event-field c) :freq)
                                   (use-value 330)
                                   (skip-event)))))
              (render-offline-recording pat 4 :timeline tl))))
      (is equal '(330 440) (freqs backend)))
    ;; ABORT unwinds cleanly.
    (is eq :aborted
        (restart-case
            (handler-bind ((bad-event (lambda (c) (declare (ignore c)) (abort))))
              (render-offline-recording pat 4 :timeline tl)
              :completed)
          (abort () :aborted)))))
