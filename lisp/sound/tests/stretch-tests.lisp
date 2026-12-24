(in-package #:nami-sound/tests)

;;;; Tests for S1b Task 7: librubberband lazy CFFI loader, TIME-STRETCH, and
;;;; PITCH-SHIFT. Measured length and pitch accuracy bounds are added after
;;;; Cian approves the measured numbers.

(define-test rubberband-loader-tests
  :parent nami-sound/tests
  ;; Lazy load, engine version (:r3 or :r2), unload/reload, *librubberband-path*,
  ;; and use-library-path restart.
  (let ((loaded (load-rubberband-library)))
    (true (stringp loaded))
    (true (member (rubberband-engine-version) '(:r3 :r2))))
  (let ((real-path (load-rubberband-library)))
    (unload-rubberband-library)
    (let ((*librubberband-path* "/nonexistent/librubberband.dylib"))
      (fail (load-rubberband-library) native-library-not-found)
      (let ((recovered
              (handler-bind ((native-library-not-found
                               (lambda (c)
                                 (declare (ignore c))
                                 (invoke-restart 'use-library-path real-path))))
                (load-rubberband-library))))
        (is string= real-path recovered)))))

(define-test time-stretch-and-pitch-shift-basic-tests
  :parent nami-sound/tests
  ;; time-stretch: scales frame count, preserves rate/channels, records engine in
  ;; metadata, drops exactness, and scales regions/marks/loops.
  (let* ((s (dither (make-sine-sound 440.0d0 0.25d0 :sample-rate 48000 :amplitude 0.5d0 :channels 2)
                    :bits 16))
         (s (make-sound-from-arrays (list (aref (sound-samples s) 0) (aref (sound-samples s) 1))
                                    :sample-rate 48000 :format :f64
                                    :metadata '(:loops ((:mode :forward :start 2000 :end 8000 :count 0)))))
         (s (add-region s :r (engine:samples 2000) (engine:samples 8000)))
         (s (add-mark s :m (engine:samples 4000)))
         (st (time-stretch s 1.5d0)))
    (is = 48000 (sound-rate st))
    (is = 2 (sound-channels st))
    (is = 18000 (sound-frames st))
    (is eq nil (nami-sound::sound-exact-pcm-bits st))
    (is eq :time-stretch (first (sound-operation st)))
    (true (member (getf (sound-metadata st) :rubberband-engine) '(:r3 :r2)))
    (is = 3000 (region-start (find-region st :r)))
    (is = 12000 (region-end (find-region st :r)))
    (is = 6000 (mark-position (find-mark st :m)))
    (is equal '((3000 12000))
        (mapcar (lambda (lp) (list (getf lp :start) (getf lp :end)))
                (getf (sound-metadata st) :loops)))
    (is = 18000 (length (aref (sound-samples st) 0))))

  ;; pitch-shift: preserves frame count, rate, channels, keeps loops/regions in
  ;; place, supports :unit (:semitones, :cents, :ratio) and :formants (:shift, :keep).
  (let* ((raw (make-sine-sound 440.0d0 0.25d0 :sample-rate 48000 :amplitude 0.5d0 :channels 2))
         (s (make-sound-from-arrays (list (aref (sound-samples raw) 0) (aref (sound-samples raw) 1))
                                    :sample-rate 48000 :format :f64
                                    :metadata '(:loops ((:mode :forward :start 2000 :end 8000 :count 0)))))
         (s (add-region s :r (engine:samples 2000) (engine:samples 8000)))
         (p-semi (pitch-shift s 7 :unit :semitones))
         (p-cent (pitch-shift s 700 :unit :cents :formants :keep))
         (p-rat  (pitch-shift s 1.5d0 :unit :ratio)))
    (dolist (p (list p-semi p-cent p-rat))
      (is = 12000 (sound-frames p))
      (is = 48000 (sound-rate p))
      (is = 2 (sound-channels p))
      (is eq nil (nami-sound::sound-exact-pcm-bits p))
      (is eq :pitch-shift (first (sound-operation p)))
      (true (member (getf (sound-metadata p) :rubberband-engine) '(:r3 :r2)))
      (is = 2000 (region-start (find-region p :r)))
      (is = 8000 (region-end (find-region p :r)))
      (is equal '((2000 8000))
          (mapcar (lambda (lp) (list (getf lp :start) (getf lp :end)))
                  (getf (sound-metadata p) :loops)))
      (is = 12000 (length (aref (sound-samples p) 0))))
    (is eq :keep (getf (sound-metadata p-cent) :formants)))

  ;; :region support on both time-stretch and pitch-shift
  (let* ((s (make-sine-sound 440.0d0 0.3d0 :sample-rate 48000 :amplitude 0.5d0))
         (s (add-region s :all (engine:samples 0) (engine:samples 14400)))
         (s (add-region s :mid (engine:samples 4800) (engine:samples 9600)))
         (st (time-stretch s 1.5d0 :region :mid :crossfade 0))
         (ps (pitch-shift s 5 :region :mid :crossfade 0)))
    ;; 4800 * 1.5 = 7200 -> total 14400 + 2400 = 16800
    (is = 16800 (sound-frames st))
    (is = 0 (region-start (find-region st :all)))
    (is = 16800 (region-end (find-region st :all)))
    (is = (aref (aref (sound-samples s) 0) 100)
        (aref (aref (sound-samples st) 0) 100))
    (is = 14400 (sound-frames ps))
    (is = (aref (aref (sound-samples s) 0) 100)
        (aref (aref (sound-samples ps) 0) 100)))

  ;; Empty sound & invalid arguments
  (let ((empty (make-silence (engine:samples 0) :sample-rate 48000 :format :f64))
        (s (make-silence 0.05d0 :sample-rate 48000 :format :f64)))
    (is = 0 (sound-frames (time-stretch empty 2.0d0)))
    (is = 0 (sound-frames (pitch-shift empty 7)))
    (fail (time-stretch s 0.0d0) sound-error)
    (fail (time-stretch s -1.0d0) sound-error)
    (fail (time-stretch s 1.5d0 :method :bogus) sound-error)
    (fail (pitch-shift s 0.0d0 :unit :ratio) sound-error)
    (fail (pitch-shift s 7 :unit :octaves) sound-error)
    (fail (pitch-shift s 7 :formants :bogus) sound-error)
    (fail (pitch-shift s 7 :method :bogus) sound-error)))

(define-test rubberband-measured-tests
  :parent nami-sound/tests
  ;; Approved bounds: time-stretch length within +/- 1 frame, pitch-shift length
  ;; exact, and pitch within +/- 0.5 cents on R3 (engine-aware for R2 fallback).
  (let* ((sr 48000)
         (s (make-sine-sound 997.0d0 0.5d0 :sample-rate sr :amplitude 0.5d0))
         (in-f (sound-frames s))
         (pitch-tol (if (eq (rubberband-engine-version) :r3) 0.5d0 25.0d0)))
    (flet ((mid (snd)
             (let ((v (aref (sound-samples snd) 0)))
               (subseq v 2000 (- (length v) 2000)))))
      (dolist (ratio '(0.5d0 1.5d0 2.0d0 1.0594631d0))
        (let* ((st (time-stretch s ratio))
               (exp-f (* (float in-f 1.0d0) ratio))
               (f-meas (%estimate-tone-freq (mid st) sr 997.0d0))
               (cents (* 1200.0d0 (log (/ f-meas 997.0d0) 2.0d0))))
          (true (<= (abs (- (float (sound-frames st) 1.0d0) exp-f)) 1.0d0))
          (true (<= (abs cents) pitch-tol))))
      (dolist (spec '((7 :semitones :shift)
                      (-5 :semitones :shift)
                      (100 :cents :shift)
                      (1.5d0 :ratio :shift)
                      (7 :semitones :keep)))
        (destructuring-bind (amt unit formants) spec
          (let* ((ps (pitch-shift s amt :unit unit :formants formants))
                 (scale (ecase unit
                          (:semitones (expt 2.0d0 (/ amt 12.0d0)))
                          (:cents (expt 2.0d0 (/ amt 1200.0d0)))
                          (:ratio amt)))
                 (f-exp (* 997.0d0 scale))
                 (f-meas (%estimate-tone-freq (mid ps) sr f-exp))
                 (cents (* 1200.0d0 (log (/ f-meas f-exp) 2.0d0))))
            (is = in-f (sound-frames ps))
            (true (<= (abs cents) pitch-tol))))))))

(define-test characterful-stretch-and-pitch-tests
  :parent nami-sound/tests
  ;; All four characterful methods (:granular, :ola, :drop-repeat, :zero-order)
  ;; on both time-stretch and pitch-shift: exact frame counts, non-silent output,
  ;; exactness dropped, determinism, :region support, and pure-Lisp independence.
  (let* ((s (make-sine-sound 440.0d0 0.2d0 :sample-rate 48000 :amplitude 0.5d0 :channels 2))
         (s (add-region s :all (engine:samples 0) (engine:samples 9600)))
         (s (add-region s :mid (engine:samples 2400) (engine:samples 7200))))
    (dolist (m '(:granular :ola :drop-repeat :zero-order))
      ;; time-stretch (1.5x -> 14400 frames; 0.5x -> 4800 frames)
      (let ((st-long (time-stretch s 1.5d0 :method m))
            (st-short (time-stretch s 0.5d0 :method m))
            (st-reg (time-stretch s 1.5d0 :method m :region :mid :crossfade 0)))
        (is = 14400 (sound-frames st-long))
        (is = 4800 (sound-frames st-short))
        (is = 48000 (sound-rate st-long))
        (is = 2 (sound-channels st-long))
        (is eq nil (nami-sound::sound-exact-pcm-bits st-long))
        (true (> (getf (stat st-long) :rms) 0.05d0))
        (true (> (getf (stat st-short) :rms) 0.05d0))
        ;; :region stretches [2400, 7200) (4800 fr) -> 7200 fr, total 12000 fr
        (is = 12000 (sound-frames st-reg))
        (is = 0 (region-start (find-region st-reg :all)))
        (is = 12000 (region-end (find-region st-reg :all)))
        (is = (aref (aref (sound-samples s) 0) 100)
            (aref (aref (sound-samples st-reg) 0) 100)))
      ;; pitch-shift (+7 st -> same 9600 frames)
      (let ((ps (pitch-shift s 7 :method m))
            (ps-reg (pitch-shift s -5 :method m :region :mid :crossfade 0)))
        (is = 9600 (sound-frames ps))
        (is = 48000 (sound-rate ps))
        (is = 2 (sound-channels ps))
        (is eq nil (nami-sound::sound-exact-pcm-bits ps))
        (true (> (getf (stat ps) :rms) 0.05d0))
        (is = 9600 (sound-frames ps-reg))
        (is = (aref (aref (sound-samples s) 0) 100)
            (aref (aref (sound-samples ps-reg) 0) 100))))

    ;; :granular determinism (same seed -> equalp; different seed with jitter -> differs)
    (let ((g1 (time-stretch s 1.5d0 :method :granular :grain-size 0.04d0 :jitter 0.015d0 :seed 77))
          (g2 (time-stretch s 1.5d0 :method :granular :grain-size 0.04d0 :jitter 0.015d0 :seed 77))
          (g3 (time-stretch s 1.5d0 :method :granular :grain-size 0.04d0 :jitter 0.015d0 :seed 78)))
      (is equalp (aref (sound-samples g1) 0) (aref (sound-samples g2) 0))
      (false (equalp (aref (sound-samples g1) 0) (aref (sound-samples g3) 0))))
    (let ((p1 (pitch-shift s 7 :method :granular :grain-size 0.04d0 :jitter 0.015d0 :seed 77))
          (p2 (pitch-shift s 7 :method :granular :grain-size 0.04d0 :jitter 0.015d0 :seed 77))
          (p3 (pitch-shift s 7 :method :granular :grain-size 0.04d0 :jitter 0.015d0 :seed 78)))
      (is equalp (aref (sound-samples p1) 0) (aref (sound-samples p2) 0))
      (false (equalp (aref (sound-samples p1) 0) (aref (sound-samples p3) 0))))

    ;; :drop-repeat accepts custom :block-size
    (let ((dr (time-stretch s 1.5d0 :method :drop-repeat :block-size (engine:samples 128))))
      (is = 14400 (sound-frames dr))
      (true (> (getf (stat dr) :rms) 0.05d0)))
    (clear-cache)))
