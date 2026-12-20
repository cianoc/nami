;;;; The garbage benchmark: bytes consed per event when a renderer queries a
;;;; reference loop window by window, as a live renderer does; and bytes
;;;; consed per resolved pitch, as the player resolves each pitch field.

(defpackage #:nami-patterns/bench
  (:use #:cl #:nami-patterns)
  (:export #:reference-loop #:measure #:measure-timeline
           #:measure-swing #:measure-swing-mixed
           #:measure-pitches #:+pitch-byte-limit+ #:run))

(in-package #:nami-patterns/bench)

(defconstant +bar+ 4 "Beats in a bar (the default cycle).")
(defconstant +warmup-bars+ 16)

(defun reference-loop ()
  "A stack of four parts: step-string drums with an amp, a degraded Euclid
rhythm, a melody with a segmented amp ramp, and a random walk."
  (stack
   (!> (as-field :s (steps "x-x_ |x--x")) (fields :amp 1/2))
   (degrade-by 1/4 (as-field :s (euclid 5 16)))
   (!> (as-field :note (seq 60 62 64 67))
       (as-field :amp (segment 4 (range 1/4 1 saw))))
   (as-field :note (walk (fast 8 :x) :max-step 2 :low 48 :high 72))))

(defun query-windows (pattern ctx first-bar end-bar window)
  "Query PATTERN over consecutive WINDOW-beat windows from FIRST-BAR to
END-BAR through do-events, returning the number of events seen. The callback
only increments a fixnum."
  (let ((events 0)
        (end (* end-bar +bar+)))
    (declare (type fixnum events))
    (loop for start = (* first-bar +bar+) then stop
          for stop = (+ start window)
          while (<= stop end)
          do (do-events ((e) pattern start stop ctx)
               (declare (ignore e))
               (incf events)))
    events))

(defun measure (&key (bars 256) (window 1/8))
  "Warm up over bars 0-15, collect garbage, then query bars 16 to BARS-1 in
consecutive WINDOW-beat windows. Returns (values events bytes
bytes-per-event), counted over the measured bars only. Builds a fresh
reference loop, so no generator cache carries over between calls."
  (unless (and (integerp bars) (> bars +warmup-bars+))
    (error 'pattern-error
           :value bars
           :detail (format nil "bench: bars must be an integer above ~D, got ~S"
                            +warmup-bars+ bars)))
  (let ((pattern (reference-loop))
        (ctx (make-context)))
    (query-windows pattern ctx 0 +warmup-bars+ window)
    (sb-ext:gc :full t)
    (let* ((before (sb-ext:get-bytes-consed))
           (events (query-windows pattern ctx +warmup-bars+ bars window))
           (bytes (- (sb-ext:get-bytes-consed) before)))
      (values events bytes (if (plusp events) (/ bytes events) 0)))))

(defconstant +pitch-byte-limit+ 32
  "The most bytes one resolved pitch may cons, once its scale has resolved it
before: room for one boxed double-float, well below the 240 bytes and more
that parsing a note name or building a keyword costs.")

(defun pitch-cases ()
  "(label pitch env) for each kind of pitch the player resolves."
  (let* ((dorian (nami-scales:mode :dorian :d4))
         (env (nami-scales:make-pitch-env :mode dorian
                                          :harmony (nami-scales:chord :g7 :octave 3)))
         (just (nami-scales:make-pitch-env :mode (nami-scales:mode :minor :a3 :scale :just-c)))
         (edo31 (nami-scales:make-pitch-env :scale :31-edo-a440))
         (transposed (nami-scales:make-pitch-env :mode dorian :transpose 2)))
    (list (list "note :a4" :a4 env)
          (list "note :c+4" :c+4 env)
          (list "note :e^4 (31-EDO)" :e^4 edo31)
          (list "note struct" (nami-scales:note :c 4) env)
          (list "degree 2" (nami-scales:degree 2) env)
          (list "degree 2 (just)" (nami-scales:degree 2) just)
          (list "chord-tone 2" (nami-scales:chord-tone 2) env)
          (list "chord-tone :third" (nami-scales:chord-tone :third) env)
          (list "midi 60" (nami-scales:midi 60) env)
          ;; computed on every call: fractional steps and degrees (glides,
          ;; signals), a step past the cache's limit, and a frequency
          (list "midi 60.37 (fractional)" (nami-scales:midi 60.37d0) env)
          (list "degree 2.5 (fractional)" (nami-scales:degree 2.5d0) env)
          (list "degree 2.5 (fractional, just)" (nami-scales:degree 2.5d0) just)
          (list "degree 5/2 (rational)" (nami-scales:degree 5/2) env)
          (list "degree 2.5 transposed 2" (nami-scales:degree 2.5d0) transposed)
          (list "midi 5000 (past the cache)" (nami-scales:midi 5000) env)
          (list "midi 5000 (past the cache, just)" (nami-scales:midi 5000) just)
          (list "hz 440.5" (nami-scales:hz 440.5d0) env))))

(defun fill-step-caches ()
  "Fill the frequency caches of the scales PITCH-CASES uses, so that a step
outside them is past the limit."
  (dolist (scale (list (nami-scales:find-scale :12-edo-a440) (nami-scales:find-scale :just-c)))
    (loop for k from -2000 below 2200 do (nami-scales:step-freq scale k))))

(defun measure-pitches (&key (count 200000))
  "Resolve each kind of pitch (PITCH-CASES) 1000 times to warm its scale's
caches, then COUNT times more. The registered scales' step caches are filled
first, so a step past them is computed on every call. Returns a list of
(label bytes-per-pitch)."
  (fill-step-caches)
  (loop for (label pitch env) in (pitch-cases)
        collect (progn
                  (dotimes (i 1000) (nami-scales:resolve-pitch pitch env))
                  (let ((before (sb-ext:get-bytes-consed)))
                    (dotimes (i count) (nami-scales:resolve-pitch pitch env))
                    (list label (/ (- (sb-ext:get-bytes-consed) before) (float count)))))))

(defun measure-timeline (&key (bars 256) (window 1/8))
  "Warm up, then query a timeline-bound pattern (4/4 -> 7/8 meter change and
intensity/section/harmony lanes) over BARS bars in WINDOW-beat windows.
Returns (values events bytes bytes-per-event)."
  (let ((tl (make-timeline :name :bench)))
    (timeline-set tl :meter (bar 2) (meter '(7 8)))
    (timeline-set tl :section (bar 1) :a)
    (timeline-set tl :intensity 0 0 :kind :ramp :curve :linear)
    (timeline-set tl :intensity 64 1)
    (timeline-set tl :harmony (bar 1) (nami-scales:chord :cmaj :octave 4))
    (let* ((pattern (stack
                     (!> (as-field :s (steps "x-x_ |x--x"))
                         (as-field :sec (lane :section)))
                     (!> (as-field :note (seq 60 62 64 67))
                         (as-field :amp (segment 4 (lane :intensity))))))
           (ctx (make-context :timeline tl)))
      (query-windows pattern ctx 0 +warmup-bars+ window)
      (sb-ext:gc :full t)
      (let* ((before (sb-ext:get-bytes-consed))
             (events (query-windows pattern ctx +warmup-bars+ bars window))
             (bytes (- (sb-ext:get-bytes-consed) before)))
        (values events bytes (if (plusp events) (/ bytes events) 0))))))

(defun measure-swing (&key (bars 256) (window 1/8))
  "Warm up, then query REFERENCE-LOOP (no WITH-SWING, exercising the Pass B
skip) under player swing (:amount 1/3 :every 1) over BARS bars in WINDOW-beat
windows. Returns (values events bytes bytes-per-event elapsed-ms)."
  (let ((pattern (reference-loop))
        (ctx (make-context :swing '(:amount 1/3 :every 1))))
    (query-windows pattern ctx 0 +warmup-bars+ window)
    (sb-ext:gc :full t)
    (let* ((t0 (get-internal-real-time))
           (before (sb-ext:get-bytes-consed))
           (events (query-windows pattern ctx +warmup-bars+ bars window))
           (bytes (- (sb-ext:get-bytes-consed) before))
           (elapsed-ms (* 1000.0d0 (/ (- (get-internal-real-time) t0)
                                      internal-time-units-per-second))))
      (values events bytes (if (plusp events) (/ bytes events) 0) elapsed-ms))))

(defun measure-swing-mixed (&key (bars 256) (window 1/8))
  "Warm up, then query a mixed stack (half wrapped in WITH-SWING (:scale 1/2),
half unswung, exercising both Pass A and Pass B) under player swing
(:amount 1/3 :every 1) over BARS bars in WINDOW-beat windows. Returns
(values events bytes bytes-per-event elapsed-ms)."
  (let ((pattern
          (stack
           (with-swing '(:scale 1/2)
             (stack
              (!> (as-field :s (steps "x-x_ |x--x")) (fields :amp 1/2))
              (degrade-by 1/4 (as-field :s (euclid 5 16)))))
           (!> (as-field :note (seq 60 62 64 67))
               (as-field :amp (segment 4 (range 1/4 1 saw))))
           (as-field :note (walk (fast 8 :x) :max-step 2 :low 48 :high 72))))
        (ctx (make-context :swing '(:amount 1/3 :every 1))))
    (query-windows pattern ctx 0 +warmup-bars+ window)
    (sb-ext:gc :full t)
    (let* ((t0 (get-internal-real-time))
           (before (sb-ext:get-bytes-consed))
           (events (query-windows pattern ctx +warmup-bars+ bars window))
           (bytes (- (sb-ext:get-bytes-consed) before))
           (elapsed-ms (* 1000.0d0 (/ (- (get-internal-real-time) t0)
                                      internal-time-units-per-second))))
      (values events bytes (if (plusp events) (/ bytes events) 0) elapsed-ms))))

(defun run ()
  "Print one line for window 1/8 and one for window 1, then timeline bench,
swing benches, then one per kind of pitch. Signals an error when a pitch conses
more than +PITCH-BYTE-LIMIT+ bytes."
  (dolist (window '(1/8 1))
    (multiple-value-bind (events bytes per-event) (measure :window window)
      (format t "nami-patterns bench: ~D events, ~D bytes, ~,1F bytes/event (window ~A beats)~%"
              events bytes (float per-event) window)))
  (multiple-value-bind (events bytes per-event) (measure-timeline)
    (format t "nami-patterns timeline bench: ~D events, ~D bytes, ~,1F bytes/event (window 1/8 beats)~%"
            events bytes (float per-event)))
  (multiple-value-bind (events bytes per-event elapsed-ms) (measure-swing)
    (format t "nami-patterns swing bench (no with-swing): ~D events, ~D bytes, ~,1F bytes/event, ~,1F ms (window 1/8 beats)~%"
            events bytes (float per-event) elapsed-ms))
  (multiple-value-bind (events bytes per-event elapsed-ms) (measure-swing-mixed)
    (format t "nami-patterns swing bench (mixed tree): ~D events, ~D bytes, ~,1F bytes/event, ~,1F ms (window 1/8 beats)~%"
            events bytes (float per-event) elapsed-ms))
  (let ((over '()))
    (loop for (label bytes) in (measure-pitches)
          do (format t "nami-scales bench: ~,1F bytes/pitch (~A; limit ~D)~%"
                     bytes label +pitch-byte-limit+)
             (when (> bytes +pitch-byte-limit+) (push label over)))
    (when over
      (error "resolving a pitch conses more than ~D bytes: ~{~A~^, ~}"
             +pitch-byte-limit+ (reverse over)))))
