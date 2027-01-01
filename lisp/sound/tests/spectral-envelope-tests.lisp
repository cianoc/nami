(in-package #:nami-sound/engine-tests)

;;;; Engine/harness DSP tests for S2b Task 1:
;;;; Shared spectral envelope (lisp/sound/src/spectral-envelope.lisp) and
;;;; PITCH-SHIFT :METHOD :PHASE-VOCODER :FORMANTS :KEEP repairs:
;;;; - Fault 2: 98 Hz (pure & harmonic) pulsing under steady 1568 Hz (+3 st)
;;;; - Fault 3: equal-level high dyad 784 + 988 Hz (+3 st)
;;;; - Fault 4: linked stereo with different high notes on L & R
;;;; - Fault 5: constant-RMS note leaps past 1000 Hz (220 -> 1318.5 / 1568 Hz)
;;;; - Fault 6: very bright flat-harmonic tones at 8 and 16 kHz
;;;; - Shared %SPECTRAL-ENVELOPE-EXTRACT-LOG API (for S2c CROSS-SYNTHESISE)
;;;; - Full 7-signal-class coverage: 30-100 Hz low notes, chord, hit, noise,
;;;;   glide, voice-like sound, and fading notes, plus immutability & :region.

(defun %s2b-t1-db (a b)
  (* 20.0d0 (log (/ (max a 1.0d-12) (max b 1.0d-12)) 10.0d0)))

(defun %s2b-t1-make-harmonic (f0 dur sr &key (amp 0.3d0) (power 1.0d0))
  (let* ((n (round (* dur sr)))
         (nyq (* 0.48d0 sr))
         (a (make-array n :element-type 'double-float :initial-element 0.0d0))
         (max-h (max 1 (floor nyq f0))))
    (dotimes (i n)
      (let ((sum 0.0d0) (tsec (/ (float i 1.0d0) sr)))
        (loop for h from 1 to max-h
              do (incf sum (/ (sin (* 2.0d0 pi f0 h tsec)) (expt (float h 1.0d0) power))))
        (setf (aref a i) (* amp sum))))
    a))

(defun %s2b-t1-norm-rms (arr target)
  (let* ((r (%rms-slice arr 0 (length arr)))
         (g (/ target (max r 1.0d-12))))
    (dotimes (i (length arr) arr)
      (setf (aref arr i) (* (aref arr i) g)))))

(define-test s2b-t1-envelope-fault-repairs-tests
  :parent nami-sound/engine-tests
  (measure:load-harness-library)
  (let ((sr 48000))
    ;; 1. Fault 2: 98 Hz pulsing under steady 1568 Hz (+3 st) — no big swell as 98 Hz fades.
    (dolist (spec '((:sine-98 1.0d0) (:harm-98 3.5d0)))
      (destructuring-bind (mode swell-lim) spec
        (let* ((dur 1.4d0) (n (round (* dur sr)))
               (a (make-array n :element-type 'double-float :initial-element 0.0d0))
               (hi-a (%s2b-t1-norm-rms (%s2b-t1-make-harmonic 1568.0d0 dur sr) 0.18d0))
               (lo-a (%s2b-t1-norm-rms
                      (if (eq mode :sine-98)
                          (let ((x (make-array n :element-type 'double-float)))
                            (dotimes (i n x) (setf (aref x i) (sin (/ (* 2.0d0 pi 98.0d0 i) sr)))))
                          (%s2b-t1-make-harmonic 98.0d0 dur sr))
                      0.25d0)))
          (dotimes (i n)
            (let* ((tsec (/ (float i 1.0d0) sr))
                   (g (cond ((< tsec 0.60d0) 1.0d0)
                            ((< tsec 0.75d0) (* 0.5d0 (+ 1.0d0 (cos (* pi (/ (- tsec 0.60d0) 0.15d0))))))
                            (t 0.0d0))))
              (setf (aref a i) (+ (aref hi-a i) (* g (aref lo-a i))))))
          (let* ((s (make-sound-from-arrays a :sample-rate sr :format :f64))
                 (v (aref (sound-samples (pitch-shift s 3 :method :phase-vocoder :formants :keep)) 0))
                 (f-hi (* 1568.0d0 (expt 2.0d0 (/ 3.0d0 12.0d0))))
                 (ref-m (%goertzel-complex hi-a sr 1568.0d0 :start 4800 :end 24000))
                 (m-on  (%goertzel-complex v sr f-hi :start 7200 :end 24000))
                 (m-off (%goertzel-complex v sr f-hi :start 43200 :end 62400))
                 (swell (abs (%s2b-t1-db m-off m-on))))
            (format t "~&; S2b T1 Fault 2 (~A): ON=~,2@FdB OFF=~,2@FdB swell=~,2FdB~%"
                    mode (%s2b-t1-db m-on ref-m) (%s2b-t1-db m-off ref-m) swell)
            (true (<= swell swell-lim)
                  "Fault 2 (~A) swell ~,2F dB > ~,1F dB" mode swell swell-lim)))))

    ;; 2. Fault 3: equal-level high dyad 784 + 988 Hz (+3 st) — upper note not lost.
    (let* ((dur 0.60d0) (n (round (* dur sr)))
           (a1 (%s2b-t1-norm-rms (%s2b-t1-make-harmonic 784.0d0 dur sr) 0.20d0))
           (a2 (%s2b-t1-norm-rms (%s2b-t1-make-harmonic 987.8d0 dur sr) 0.20d0))
           (mix (make-array n :element-type 'double-float)))
      (dotimes (i n) (setf (aref mix i) (+ (aref a1 i) (aref a2 i))))
      (let* ((s (make-sound-from-arrays mix :sample-rate sr :format :f64))
             (v (aref (sound-samples (pitch-shift s 3 :method :phase-vocoder :formants :keep)) 0))
             (r (expt 2.0d0 (/ 3.0d0 12.0d0)))
             (d1 (%s2b-t1-db (%goertzel-complex v sr (* 784.0d0 r) :start 4800 :end 24000)
                             (%goertzel-complex mix sr 784.0d0 :start 4800 :end 24000)))
             (d2 (%s2b-t1-db (%goertzel-complex v sr (* 987.8d0 r) :start 4800 :end 24000)
                             (%goertzel-complex mix sr 987.8d0 :start 4800 :end 24000)))
             (gap (abs (- d1 d2))))
        (format t "~&; S2b T1 Fault 3 (784+988 +3st): d1=~,2@FdB d2=~,2@FdB gap=~,2FdB~%" d1 d2 gap)
        (true (>= d2 -3.0d0) "Fault 3 upper note 988->1175Hz dropped to ~,2F dB" d2)
        (true (<= gap 3.0d0) "Fault 3 note balance gap ~,2F dB > 3.0 dB" gap)))

    ;; 3. Fault 4: linked stereo with different high notes L & R — no 12-14 dB loss.
    (dolist (pair '((1046.5d0 1568.0d0) (1100.3d0 1400.7d0)))
      (let* ((dur 0.50d0)
             (l (%s2b-t1-norm-rms (%s2b-t1-make-harmonic (first pair) dur sr) 0.25d0))
             (r (%s2b-t1-norm-rms (%s2b-t1-make-harmonic (second pair) dur sr) 0.25d0))
             (n (length l)) (lo (floor n 5)) (hi (- n lo))
             (s (make-sound-from-arrays (list l r) :sample-rate sr :format :f64)))
        (dolist (st '(3 7))
          (let* ((ch (sound-samples (pitch-shift s st :method :phase-vocoder :formants :keep :channel-link t)))
                 (dl (%s2b-t1-db (%rms-slice (aref ch 0) lo hi) (%rms-slice l lo hi)))
                 (dr (%s2b-t1-db (%rms-slice (aref ch 1) lo hi) (%rms-slice r lo hi))))
            (format t "~&; S2b T1 Fault 4 (L=~,1F R=~,1F ~@Dst): dL=~,2@FdB dR=~,2@FdB~%"
                    (first pair) (second pair) st dl dr)
            (true (<= (abs dl) 0.5d0) "Fault 4 L=~,1F ~@Dst dL=~,2F dB" (first pair) st dl)
            (true (<= (abs dr) 0.5d0) "Fault 4 R=~,1F ~@Dst dR=~,2F dB" (second pair) st dr)))))

    ;; 4. Fault 5: note leap 220 Hz -> 1318.5 / 1568 Hz — settles by 20-80 ms (no 80 ms dip).
    (dolist (f-hi '(1318.5d0 1568.0d0))
      (let* ((n1 (round (* 0.40d0 sr))) (n2 (round (* 0.50d0 sr))) (n (+ n1 n2))
             (a1 (%s2b-t1-norm-rms (%s2b-t1-make-harmonic 220.0d0 0.40d0 sr) 0.25d0))
             (a2 (%s2b-t1-norm-rms (%s2b-t1-make-harmonic f-hi 0.50d0 sr) 0.25d0))
             (arr (make-array n :element-type 'double-float)))
        (replace arr a1) (replace arr a2 :start1 n1)
        (let ((s (make-sound-from-arrays arr :sample-rate sr :format :f64)))
          (dolist (st '(3 7))
            (let* ((v (aref (sound-samples (pitch-shift s st :method :phase-vocoder :formants :keep)) 0))
                   (ref (%rms-slice a2 4800 14400))
                   (d20-40 (%s2b-t1-db (%rms-slice v (+ n1 960) (+ n1 1920)) ref))
                   (d40-60 (%s2b-t1-db (%rms-slice v (+ n1 1920) (+ n1 2880)) ref))
                   (d60-80 (%s2b-t1-db (%rms-slice v (+ n1 2880) (+ n1 3840)) ref)))
              (format t "~&; S2b T1 Fault 5 (220->~,1F ~@Dst): 20-40=~,2@F 40-60=~,2@F 60-80=~,2@FdB~%"
                      f-hi st d20-40 d40-60 d60-80)
              (true (>= d20-40 -1.5d0) "Fault 5 20-40ms dip ~,2F dB < -1.5" d20-40)
              (true (>= d40-60 -1.0d0) "Fault 5 40-60ms dip ~,2F dB < -1.0" d40-60)
              (true (>= d60-80 -1.0d0) "Fault 5 60-80ms dip ~,2F dB < -1.0" d60-80))))))

    ;; 5. Fault 6: very bright flat-harmonic tones at 8 & 16 kHz — accurate period (no octave drop).
    (dolist (spec '((8000 (440.3d0 659.3d0 880.3d0 1100.7d0 1318.5d0 1568.0d0))
                    (16000 (659.3d0 987.8d0 1100.7d0 1568.0d0 2200.3d0 3000.7d0))))
      (destructuring-bind (sr-low freqs) spec
        (let* ((nfft (nami-sound::%default-pv-fft-size sr-low 43.0d0))
               (nbins (1+ (floor nfft 2)))
               (win (nami-engine/measure:window :hann nfft))
               (st-env (nami-sound::%make-spectral-envelope-state nfft sr-low))
               (buf (make-array nfft :element-type 'double-float))
               (re (make-array nbins :element-type 'double-float))
               (im (make-array nbins :element-type 'double-float))
               (mag (make-array nbins :element-type 'double-float)))
          (dolist (f0 freqs)
            (let* ((a (%s2b-t1-norm-rms (%s2b-t1-make-harmonic f0 0.40d0 sr-low :power 0.0d0) 0.25d0))
                   (mid (floor (length a) 2)))
              (dotimes (k nfft) (setf (aref buf k) (* (aref a (+ (- mid (floor nfft 2)) k)) (aref win k))))
              (measure:fft-real buf re im)
              (dotimes (k nbins)
                (setf (aref mag k) (sqrt (+ (* (aref re k) (aref re k)) (* (aref im k) (aref im k))))))
              (let* ((t0 (nami-sound::%spectral-envelope-est-period
                          mag nfft sr-low
                          (nami-sound::%spectral-envelope-state-ac-pow st-env)
                          (nami-sound::%spectral-envelope-state-ac-im0 st-env)
                          (nami-sound::%spectral-envelope-state-ac-out st-env)))
                     (f-est (when t0 (/ (float sr-low 1.0d0) t0)))
                     (rel-err (if f-est (abs (/ (- f-est f0) f0)) 1.0d0)))
                (format t "~&; S2b T1 Fault 6 (@~DHz f0=~,1F): est=~AHz rel-err=~,4F~%"
                        sr-low f0 (if f-est (format nil "~,1F" f-est) "NIL") rel-err)
                (true (and f-est (<= rel-err 0.02d0))
                      "Fault 6 @~DHz f0=~,1F estimated ~A Hz (err ~,3F > 2%)"
                      sr-low f0 f-est rel-err)))))))))

(define-test s2b-t1-envelope-signal-classes-and-api-tests
  :parent nami-sound/engine-tests
  (measure:load-harness-library)
  (let ((sr 48000))
    ;; 1. Shared %SPECTRAL-ENVELOPE-EXTRACT-LOG API directly on voice formants & silence
    (let* ((nfft 2048)
           (nbins (1+ (floor nfft 2)))
           (st (nami-sound::%make-spectral-envelope-state nfft sr))
           (v (%t5-make-formant-voice 187.3d0 0.50d0 sr))
           (win (measure:window :hann nfft))
           (buf (make-array nfft :element-type 'double-float))
           (re (make-array nbins :element-type 'double-float))
           (im (make-array nbins :element-type 'double-float))
           (mag (make-array nbins :element-type 'double-float))
           (env (make-array nbins :element-type 'double-float))
           (df (/ (float sr 1.0d0) nfft)))
      (dotimes (k nfft) (setf (aref buf k) (* (aref v (+ 8000 k)) (aref win k))))
      (measure:fft-real buf re im)
      (dotimes (k nbins) (setf (aref mag k) (sqrt (+ (* (aref re k) (aref re k)) (* (aref im k) (aref im k))))))
      (multiple-value-bind (e max-lv ord) (nami-sound::%spectral-envelope-extract-log st mag env :use-warm nil)
        (is eq env e)
        (true (plusp ord))
        (true (and (numberp max-lv) (not (sb-ext:float-nan-p max-lv))))
        ;; Envelope must peak near F1 (700 Hz) & F2 (1800 Hz) above valley (1250 Hz)
        (let ((e-f1 (aref env (round 700.0d0 df)))
              (e-v1 (aref env (round 1250.0d0 df)))
              (e-f2 (aref env (round 1800.0d0 df))))
          (true (> e-f1 (+ e-v1 0.5d0)) "Envelope F1 (~,2F) not > valley (~,2F)" e-f1 e-v1)
          (true (> e-f2 (+ e-v1 0.5d0)) "Envelope F2 (~,2F) not > valley (~,2F)" e-f2 e-v1)))
      ;; Silence produces finite floor, no NaN/Inf
      (fill mag 0.0d0)
      (nami-sound::%spectral-envelope-extract-log st mag env :use-warm nil)
      (false (some (lambda (x) (or (sb-ext:float-nan-p x) (sb-ext:float-infinity-p x))) env)))

    ;; 2. Full 7-signal-class sweep under :FORMANTS :KEEP:
    ;;    low notes (41.3, 82.4 Hz @ 4096), chord, hit, noise, glide, voice-like, fading notes.
    ;; 2a. Low notes (30-100 Hz) with recommended :fft-size 4096
    (dolist (f0 '(41.3d0 82.4d0))
      (let* ((a (%s2b-t1-norm-rms (%s2b-t1-make-harmonic f0 0.80d0 sr) 0.25d0))
             (orig (copy-seq a))
             (s (make-sound-from-arrays a :sample-rate sr :format :f64))
             (v (aref (sound-samples (pitch-shift s 7 :method :phase-vocoder :formants :keep :fft-size 4096)) 0))
             (f-exp (* f0 (expt 2.0d0 (/ 7.0d0 12.0d0))))
             (f-got (%estimate-offbin-freq (subseq v 8000 30000) sr f-exp))
             (ct (abs (* 1200.0d0 (log (/ (max f-got 1.0d-6) f-exp) 2.0d0)))))
        (false (some (lambda (x) (or (sb-ext:float-nan-p x) (sb-ext:float-infinity-p x))) v))
        (true (<= ct 2.0d0) "Low note ~,1FHz +7st pitch err ~,2F cents > 2" f0 ct)
        (is equalp orig (aref (sound-samples s) 0))))

    ;; 2b. Chord (220 + 277.2 + 329.6 Hz triad) + fading chord (decay flutter check)
    (let* ((ch-arr (%t5-make-fading-chord '(220.0d0 277.2d0 329.6d0) 1.50d0 sr))
           (s (make-sound-from-arrays ch-arr :sample-rate sr :format :f64))
           (v-kp (aref (sound-samples (pitch-shift s 5 :method :phase-vocoder :formants :keep)) 0))
           (v-sh (aref (sound-samples (pitch-shift s 5 :method :phase-vocoder :formants :shift)) 0)))
      (multiple-value-bind (fl-max fl-rms) (%t5-env-flutter-vs-ref v-kp v-sh sr :s0 0.15d0 :s1 1.25d0)
        (format t "~&; S2b T1 fading chord +5st flutter: max=~,2FdB rms=~,2FdB~%" fl-max fl-rms)
        (false (some (lambda (x) (or (sb-ext:float-nan-p x) (sb-ext:float-infinity-p x))) v-kp))
        (true (<= fl-rms 1.0d0) "Fading chord flutter rms ~,2F dB > 1.0" fl-rms)))

    ;; 2c. Percussive hit, pink noise, harmonic glide, :region splice & short/empty sounds
    (let* ((h-arr (%t5-make-hit-train 24000 sr '(6000 14400)))
           (hs (make-sound-from-arrays h-arr :sample-rate sr :format :f64))
           (hv (aref (sound-samples (pitch-shift hs 5 :method :phase-vocoder :formants :keep
                                                 :transient-reset '(0.125d0 0.30d0))) 0))
           (ref-o (%t5-find-hit-onset-sample h-arr 6000))
           (got-o (%t5-find-hit-onset-sample hv 6000))
           (err-ms (* 1000.0d0 (/ (abs (- got-o ref-o)) (float sr 1.0d0)))))
      (true (<= err-ms 1.5d0) "Hit under :keep timing err ~,2F ms > 1.5" err-ms))
    ;; Pink noise colour & level preservation under :keep +7st
    (let* ((pn (%ps-make-pink 24000 54321))
           (ps (make-sound-from-arrays pn :sample-rate sr :format :f64))
           (pv (aref (sound-samples (pitch-shift ps 7 :method :phase-vocoder :formants :keep)) 0))
           (dlvl (%s2b-t1-db (%rms-slice pv 4000 20000) (%rms-slice pn 4000 20000))))
      (false (some (lambda (x) (or (sb-ext:float-nan-p x) (sb-ext:float-infinity-p x))) pv))
      (true (<= (abs dlvl) 1.5d0) "Pink noise +7st :keep level err ~,2F dB > 1.5" dlvl))
    ;; Smooth harmonic glide 220 -> 880 Hz under :keep +5st (no dropouts or NaNs)
    (let* ((gn 24000)
           (ga (make-array gn :element-type 'double-float))
           (ph 0.0d0))
      (dotimes (i gn)
        (let ((f (* 220.0d0 (expt 4.0d0 (/ (float i 1.0d0) gn)))))
          (incf ph (/ (* 2.0d0 pi f) sr))
          (setf (aref ga i) (+ (* 0.25d0 (sin ph)) (* 0.15d0 (sin (* 2.0d0 ph))) (* 0.10d0 (sin (* 3.0d0 ph)))))))
      (let* ((gs (make-sound-from-arrays ga :sample-rate sr :format :f64))
             (gv (aref (sound-samples (pitch-shift gs 5 :method :phase-vocoder :formants :keep)) 0))
             (dlvl (%s2b-t1-db (%rms-slice gv 4000 20000) (%rms-slice ga 4000 20000)))
             ;; :region splice keeps samples outside region bit-identical
             (rv (aref (sound-samples (pitch-shift gs 5 :method :phase-vocoder :formants :keep
                                                   :region (list (engine:samples 8000) (engine:samples 16000)))) 0)))
        (false (some (lambda (x) (or (sb-ext:float-nan-p x) (sb-ext:float-infinity-p x))) gv))
        (true (<= (abs dlvl) 3.0d0) "Glide +5st :keep level err ~,2F dB > 3.0" dlvl)
        (is = (aref ga 1000) (aref rv 1000))
        (is = (aref ga 22000) (aref rv 22000))))
    (dolist (nf '(0 1 7 513))
      (let* ((a (make-array nf :element-type 'double-float :initial-element 0.1d0))
             (s (make-sound-from-arrays a :sample-rate sr :format :f64))
             (v (aref (sound-samples (pitch-shift s 5 :method :phase-vocoder :formants :keep)) 0)))
        (is = nf (length v))
        (false (some (lambda (x) (or (sb-ext:float-nan-p x) (sb-ext:float-infinity-p x))) v))))))

(define-test s2b-t1-stereo-drift-no-click-tests
  :parent nami-sound/engine-tests
  (measure:load-harness-library)
  ;; Channels drift smoothly alike -> different -> alike under :channel-link t.
  ;; Channel L plays a continuous steady 223.7 Hz formant voice throughout;
  ;; Channel R crossfades from the same voice to 1568 Hz and back.
  ;; Transitions between joint and separate envelopes must not click or jump.
  (let* ((sr 48000)
         (dur 2.0d0)
         (n (round (* dur sr)))
         (voice (%t5-make-formant-voice 223.7d0 dur sr))
         (hi (%s2b-t1-norm-rms (%s2b-t1-make-harmonic 1568.0d0 dur sr) 0.25d0))
         (r-arr (make-array n :element-type 'double-float)))
    (dotimes (i n)
      (let* ((tsec (/ (float i 1.0d0) sr))
             (w-hi (cond
                     ((< tsec 0.60d0) 0.0d0)
                     ((< tsec 0.80d0) (* 0.5d0 (- 1.0d0 (cos (* pi (/ (- tsec 0.60d0) 0.20d0))))))
                     ((< tsec 1.20d0) 1.0d0)
                     ((< tsec 1.40d0) (* 0.5d0 (+ 1.0d0 (cos (* pi (/ (- tsec 1.20d0) 0.20d0))))))
                     (t 0.0d0))))
        (setf (aref r-arr i) (+ (* (- 1.0d0 w-hi) (aref voice i)) (* w-hi (aref hi i))))))
    (let* ((s-st (make-sound-from-arrays (list voice r-arr) :sample-rate sr :format :f64))
           (s-mo (make-sound-from-arrays voice :sample-rate sr :format :f64))
           (out-st (sound-samples (pitch-shift s-st 7 :method :phase-vocoder :formants :keep :channel-link t)))
           (out-mo (aref (sound-samples (pitch-shift s-mo 7 :method :phase-vocoder :formants :keep)) 0))
           (out-l (aref out-st 0))
           (out-r (aref out-st 1))
           ;; Compare 20 ms windowed RMS of L vs steady mono reference across [0.20..1.80s]
           (win 960)
           (step 480)
           (max-dev-db 0.0d0)
           (max-step-db 0.0d0)
           (prev-db nil)
           ;; Also check no sudden sample-level click spike on L (|diff| <= 4x mono ref max |diff|)
           (ref-max-diff (loop for i from 9600 below (- n 9600)
                               maximize (abs (- (aref out-mo i) (aref out-mo (1- i))))))
           (got-max-diff (loop for i from 9600 below (- n 9600)
                               maximize (abs (- (aref out-l i) (aref out-l (1- i)))))))
      (loop for pos from 9600 to (- n 9600 win) by step
            do (let* ((db (%s2b-t1-db (%rms-slice out-l pos (+ pos win))
                                      (%rms-slice out-mo pos (+ pos win)))))
                 (when (> (abs db) max-dev-db) (setf max-dev-db (abs db)))
                 (when prev-db
                   (let ((st (abs (- db prev-db))))
                     (when (> st max-step-db) (setf max-step-db st))))
                 (setf prev-db db)))
      ;; Also check R stays well-behaved in its 1568 Hz middle section [0.90..1.10s],
      ;; and compare L's peak sample jump against :shift :channel-link t (since PV
      ;; phase linking already modulates L's derivative slightly when R plays 1568 Hz).
      (let* ((out-sh-l (aref (sound-samples (pitch-shift s-st 7 :method :phase-vocoder :formants :shift :channel-link t)) 0))
             (sh-max-diff (loop for i from 9600 below (- n 9600)
                                maximize (abs (- (aref out-sh-l i) (aref out-sh-l (1- i))))))
             (r-mid-db (%s2b-t1-db (%rms-slice out-r 43200 52800) (%rms-slice hi 43200 52800)))
             (diff-ratio (/ got-max-diff (max ref-max-diff sh-max-diff 1.0d-12))))
        (format t "~&; S2b T1 stereo drift (alike->diff->alike): L max-dev=~,2FdB max-step=~,2FdB diff-ratio=~,2Fx | R-mid=~,2@FdB~%"
                max-dev-db max-step-db diff-ratio r-mid-db)
        (false (some (lambda (x) (or (sb-ext:float-nan-p x) (sb-ext:float-infinity-p x))) out-l))
        (false (some (lambda (x) (or (sb-ext:float-nan-p x) (sb-ext:float-infinity-p x))) out-r))
        (true (<= max-dev-db 1.0d0) "Stereo drift L deviation ~,2F dB > 1.0" max-dev-db)
        (true (<= max-step-db 0.8d0) "Stereo drift L step jump ~,2F dB > 0.8" max-step-db)
        (true (<= diff-ratio 1.8d0) "Stereo drift L click ratio ~,2Fx > 1.8" diff-ratio)
        (true (<= (abs r-mid-db) 1.0d0) "Stereo drift R mid level ~,2F dB > 1.0" r-mid-db)))))

(define-test s2b-t1-octave-harmonic-leaps-and-vibrato-tests
  :parent nami-sound/engine-tests
  (measure:load-harness-library)
  (let ((sr 48000))
    ;; 1. Upward & downward leaps of +12, +19, +24 semitones (and down again)
    ;;    must meet approved limits (>= -1.5 dB at 20-40 ms, >= -1.0 dB at 40-80 ms).
    (dolist (pair '((523.3d0 1046.5d0) (1046.5d0 523.3d0)
                    (600.0d0 1200.0d0) (1200.0d0 600.0d0)
                    (440.0d0 1318.5d0) (1318.5d0 440.0d0)
                    (329.6d0 1318.5d0) (1318.5d0 329.6d0)))
      (destructuring-bind (f1 f2) pair
        (let* ((n1 (round (* 0.40d0 sr)))
               (n2 (round (* 0.50d0 sr)))
               (n (+ n1 n2))
               (a1 (%s2b-t1-norm-rms (%s2b-t1-make-harmonic f1 0.40d0 sr) 0.25d0))
               (a2 (%s2b-t1-norm-rms (%s2b-t1-make-harmonic f2 0.50d0 sr) 0.25d0))
               (arr (make-array n :element-type 'double-float)))
          (replace arr a1)
          (replace arr a2 :start1 n1)
          (let* ((s (make-sound-from-arrays arr :sample-rate sr :format :f64))
                 (v (aref (sound-samples (pitch-shift s 7 :method :phase-vocoder :formants :keep)) 0))
                 ;; Compare post-leap windows against settled steady output RMS of note 2 ([n1+12000..n1+20000])
                 (settled (%rms-slice v (+ n1 12000) (+ n1 20000)))
                 (d20-40 (%s2b-t1-db (%rms-slice v (+ n1 960) (+ n1 1920)) settled))
                 (d40-60 (%s2b-t1-db (%rms-slice v (+ n1 1920) (+ n1 2880)) settled))
                 (d60-80 (%s2b-t1-db (%rms-slice v (+ n1 2880) (+ n1 3840)) settled)))
            (format t "~&; S2b T1 leap (~6,1F->~6,1F +7st): 20-40=~,2@F 40-60=~,2@F 60-80=~,2@FdB~%"
                    f1 f2 d20-40 d40-60 d60-80)
            (true (>= d20-40 -1.5d0) "Leap ~,1F->~,1F 20-40ms dip ~,2F dB < -1.5" f1 f2 d20-40)
            (true (>= d40-60 -1.0d0) "Leap ~,1F->~,1F 40-60ms dip ~,2F dB < -1.0" f1 f2 d40-60)
            (true (>= d60-80 -1.0d0) "Leap ~,1F->~,1F 60-80ms dip ~,2F dB < -1.0" f1 f2 d60-80)))))

    ;; 2. Zero false leap releases on +-50 and +-100 cent 5 Hz vibrato across 40 pitches
    ;;    from 200 to 4000 Hz (explicitly including the old hard 16-band edges 1705.4 & 3588.2 Hz)
    ;;    on both pure sine and 1/h harmonic tones.
    (let* ((nfft 2048)
           (hop 512)
           (nbins (1+ (floor nfft 2)))
           (win (measure:window :hann nfft))
           (ring-len (max 1 (round nfft hop)))
           (buf (make-array nfft :element-type 'double-float))
           (re (make-array nbins :element-type 'double-float))
           (im (make-array nbins :element-type 'double-float))
           (mag (make-array nbins :element-type 'double-float))
           (st-env (nami-sound::%make-spectral-envelope-state nfft sr))
           ;; 38 log-spaced pitches 200..4000 Hz + the 2 exact old hard 16-band edges = 40 pitches
           (pitches (append (loop for i below 38
                                  collect (* 200.0d0 (expt 20.0d0 (/ (float i 1.0d0) 37.0d0))))
                            (list 1705.4d0 3588.2d0)))
           (max-chg-50 0.0d0)
           (max-chg-100 0.0d0)
           (false-triggers 0))
      (multiple-value-bind (nbands b0 w0) (nami-sound::%make-leap-band-table nbins sr nfft)
        (let ((cur-vec (make-array nbands :element-type 'double-float))
              (ring (make-array (list ring-len nbands) :element-type 'double-float))
              (t0-ring (make-array ring-len :initial-element nil)))
          (dolist (cents '(50.0d0 100.0d0))
            (let ((semi (/ cents 100.0d0)))
              (dolist (mode '(:sine :harm))
                (dolist (f0 pitches)
                  (let* ((n 19200) ; 0.40 s = 2 full 5 Hz vibrato cycles
                         (arr (make-array n :element-type 'double-float :initial-element 0.0d0))
                         (ph 0.0d0)
                         (max-h (if (eq mode :sine) 1 (min 12 (max 1 (floor (* 0.45d0 sr) f0))))))
                    (dotimes (i n)
                      (let* ((tsec (/ (float i 1.0d0) sr))
                             (fi (* f0 (expt 2.0d0 (/ (* semi (sin (* 2.0d0 pi 5.0d0 tsec))) 12.0d0)))))
                        (incf ph (/ (* 2.0d0 pi fi) sr))
                        (let ((sum 0.0d0))
                          (loop for h from 1 to max-h
                                do (incf sum (/ (sin (* h ph)) (float h 1.0d0))))
                          (setf (aref arr i) (* 0.25d0 sum)))))
                    (fill t0-ring nil)
                    (let ((lcnt 0))
                      (loop for start from 0 to (- n nfft) by hop
                            do (dotimes (k nfft)
                                 (setf (aref buf k) (* (aref arr (+ start k)) (aref win k))))
                               (measure:fft-real buf re im)
                               (dotimes (k nbins)
                                 (setf (aref mag k) (sqrt (+ (* (aref re k) (aref re k))
                                                             (* (aref im k) (aref im k))))))
                               (let ((t0 (nami-sound::%spectral-envelope-est-period
                                          mag nfft sr
                                          (nami-sound::%spectral-envelope-state-ac-pow st-env)
                                          (nami-sound::%spectral-envelope-state-ac-im0 st-env)
                                          (nami-sound::%spectral-envelope-state-ac-out st-env))))
                                 (multiple-value-bind (chg rel)
                                     (nami-sound::%leap-band-spec-change
                                      mag nbins nbands b0 w0 cur-vec ring lcnt ring-len (plusp lcnt)
                                      :t0 t0 :t0-ring t0-ring)
                                   (incf lcnt)
                                   (if (= cents 50.0d0)
                                       (when (> chg max-chg-50) (setf max-chg-50 chg))
                                       (when (> chg max-chg-100) (setf max-chg-100 chg)))
                                   (when (> rel 0.0d0) (incf false-triggers)))))))))))))
      (format t "~&; S2b T1 vibrato 40-pitch sweep: max-chg(+-50c)=~,3F max-chg(+-100c)=~,3F false-triggers=~D~%"
              max-chg-50 max-chg-100 false-triggers)
      (is = 0 false-triggers))

    ;; 3. Hop-scaled leap window at -24 st (adaptive hop = fft-size/8 -> ring-len = 8)
    (let* ((n1 (round (* 0.40d0 sr)))
           (n2 (round (* 0.50d0 sr)))
           (n (+ n1 n2))
           (a1 (%s2b-t1-norm-rms (%s2b-t1-make-harmonic 440.0d0 0.40d0 sr) 0.25d0))
           (a2 (%s2b-t1-norm-rms (%s2b-t1-make-harmonic 1318.5d0 0.50d0 sr) 0.25d0))
           (arr (make-array n :element-type 'double-float)))
      (replace arr a1)
      (replace arr a2 :start1 n1)
      (let* ((s (make-sound-from-arrays arr :sample-rate sr :format :f64))
             (v (aref (sound-samples (pitch-shift s -24 :method :phase-vocoder :formants :keep)) 0))
             (settled (%rms-slice v (+ n1 12000) (+ n1 20000)))
             (d40-60 (%s2b-t1-db (%rms-slice v (+ n1 1920) (+ n1 2880)) settled)))
        (false (some (lambda (x) (or (sb-ext:float-nan-p x) (sb-ext:float-infinity-p x))) v))
        (true (>= d40-60 -1.5d0) "Hop-scaled -24st leap 40-60ms dip ~,2F dB < -1.5" d40-60)))))

(define-test s2b-t1-stereo-link-both-directions-tests
  :parent nami-sound/engine-tests
  (measure:load-harness-library)
  (let ((sr 48000))
    ;; 1. Catches link ALWAYS ON (lw = 1.0 / forced joint):
    ;;    Mixed-register stereo (L = 223.7 Hz voice, R = 1568 Hz harmonic note, +7 st).
    ;;    Separate per-channel envelopes keep L's formant RMSE low and R at unity;
    ;;    forcing joint/lw=1.0 degrades L's RMSE to ~6.3 dB and drops R by ~3.8 dB.
    (let* ((dur 0.60d0)
           (l (%t5-make-formant-voice 223.7d0 dur sr))
           (r (%s2b-t1-norm-rms (%s2b-t1-make-harmonic 1568.0d0 dur sr) 0.25d0))
           (s (make-sound-from-arrays (list l r) :sample-rate sr :format :f64))
           (out (sound-samples (pitch-shift s 7 :method :phase-vocoder :formants :keep :channel-link t)))
           (f0-out (* 223.7d0 (expt 2.0d0 (/ 7.0d0 12.0d0))))
           (rmse-l (%t5-formant-curve-rmse (aref out 0) f0-out sr))
           (dr (%s2b-t1-db (%rms-slice (aref out 1) 6000 22000) (%rms-slice r 6000 22000))))
      (format t "~&; S2b T1 stereo-link mixed-register (voice L + 1568Hz R +7st): L-RMSE=~,2FdB R-lvl=~,2@FdB~%"
              rmse-l dr)
      (true (<= rmse-l 3.5d0) "Mixed-register stereo L formant RMSE ~,2F dB > 3.5" rmse-l)
      (true (<= (abs dr) 0.5d0) "Mixed-register stereo R level ~,2F dB > 0.5" dr))

    ;; 2. Catches link ALWAYS OFF (lw = 0.0 / unlinked):
    ;;    Correlated stereo with a mild L/R timbre difference (same 223.7 Hz voice,
    ;;    R has +5 dB stronger F2=1800 Hz -> sim ~ 0.93 >= 0.70).
    ;;    With :channel-link t, L and R share one identical gain curve G(f) so the
    ;;    per-harmonic L/R ratio matches :formants :shift closely (zero stereo pan warp);
    ;;    if linking is disabled (lw = 0.0), per-channel envelopes warp the F2 L/R ratio.
    (let* ((dur 0.60d0)
           (l (%t5-make-formant-voice 223.7d0 dur sr))
           (r (%t5-make-formant-voice 223.7d0 dur sr
                                      :formants '((700.0d0 160.0d0 1.0d0)
                                                  (1800.0d0 220.0d0 1.55d0)
                                                  (3200.0d0 300.0d0 0.65d0))))
           (s (make-sound-from-arrays (list l r) :sample-rate sr :format :f64))
           (out-kp (sound-samples (pitch-shift s 7 :method :phase-vocoder :formants :keep :channel-link t)))
           (out-sh (sound-samples (pitch-shift s 7 :method :phase-vocoder :formants :shift :channel-link t)))
           (out-un (sound-samples (pitch-shift s 7 :method :phase-vocoder :formants :keep :channel-link nil)))
           (f0-out (* 223.7d0 (expt 2.0d0 (/ 7.0d0 12.0d0))))
           ;; Check shifted harmonics h5..h9 (~1675..3015 Hz covering F2 and shifted-F2)
           (max-warp-kp 0.0d0)
           (max-warp-un 0.0d0))
      (loop for h from 1 to 10
            for f = (* h f0-out)
            do (let* ((sh-lr (%s2b-t1-db (%goertzel-complex (aref out-sh 1) sr f :start 6000 :end 22000)
                                         (%goertzel-complex (aref out-sh 0) sr f :start 6000 :end 22000)))
                      (kp-lr (%s2b-t1-db (%goertzel-complex (aref out-kp 1) sr f :start 6000 :end 22000)
                                         (%goertzel-complex (aref out-kp 0) sr f :start 6000 :end 22000)))
                      (un-lr (%s2b-t1-db (%goertzel-complex (aref out-un 1) sr f :start 6000 :end 22000)
                                         (%goertzel-complex (aref out-un 0) sr f :start 6000 :end 22000)))
                      (wk (abs (- kp-lr sh-lr)))
                      (wu (abs (- un-lr sh-lr))))
                 (when (> wk max-warp-kp) (setf max-warp-kp wk))
                 (when (> wu max-warp-un) (setf max-warp-un wu))))
      (format t "~&; S2b T1 stereo-link correlated mild-diff: linked-warp=~,3FdB unlinked-warp=~,2FdB~%"
              max-warp-kp max-warp-un)
      (true (<= max-warp-kp 0.25d0) "Correlated stereo linked L/R pan warp ~,3F dB > 0.25" max-warp-kp)
      (true (>= max-warp-un 1.5d0) "Sanity check: unlinked warp ~,2F dB should be >= 1.5" max-warp-un))))

(define-test s2b-t1-small-fft-and-dc-immunity-tests
  :parent nami-sound/engine-tests
  (measure:load-harness-library)
  ;; 1. Small FFT order limits: ord-min <= ord-def <= ord-max <= fft-size/4
  ;;    Previously inverted at 48 kHz / FFT 128 (43 > 32) and 96 kHz / FFT 256 (86 > 64).
  (dolist (cfg '((48000 128) (96000 256) (48000 64)))
    (destructuring-bind (sr fft) cfg
      (let* ((st (nami-sound::%make-spectral-envelope-state fft sr))
             (omin (nami-sound::%spectral-envelope-state-ord-min st))
             (odef (nami-sound::%spectral-envelope-state-ord-def st))
             (omax (nami-sound::%spectral-envelope-state-ord-max st)))
        (format t "~&; S2b T1 small-FFT (~D Hz, FFT ~D): ord-min=~D ord-def=~D ord-max=~D~%"
                sr fft omin odef omax)
        (true (<= omin odef) "Small FFT ~D/~D: ord-min ~D > ord-def ~D" sr fft omin odef)
        (true (<= odef omax) "Small FFT ~D/~D: ord-def ~D > ord-max ~D" sr fft odef omax)
        (true (<= omax (floor fft 4)) "Small FFT ~D/~D: ord-max ~D > fft/4 (~D)" sr fft omax (floor fft 4)))
      ;; End-to-end pitch-shift :formants :keep at small FFT completes cleanly without NaN/Inf
      (let* ((dur 0.25d0)
             (x (%s2b-t1-make-harmonic 440.0d0 dur sr))
             (s (make-sound-from-arrays x :sample-rate sr :format :f64))
             (v (aref (sound-samples (pitch-shift s 5 :method :phase-vocoder :formants :keep
                                                  :fft-size fft)) 0)))
        (false (some (lambda (y) (or (sb-ext:float-nan-p y) (sb-ext:float-infinity-p y))) v)))))

  ;; 2. DC offset immunity: adding +0.5 DC to a -14 dB attenuated 187.3 Hz voice (+7 st)
  ;;    must not degrade formant preservation (DC bin k=0 excluded from peak/floor).
  (let* ((sr 48000)
         (dur 0.60d0)
         (base (%s2b-t1-norm-rms (%t5-make-formant-voice 187.3d0 dur sr) 0.05d0))
         (dc (make-array (length base) :element-type 'double-float)))
    (dotimes (i (length base))
      (setf (aref dc i) (+ (aref base i) 0.5d0)))
    (let* ((s0 (make-sound-from-arrays base :sample-rate sr :format :f64))
           (sd (make-sound-from-arrays dc :sample-rate sr :format :f64))
           (v0 (aref (sound-samples (pitch-shift s0 7 :method :phase-vocoder :formants :keep)) 0))
           (vd (aref (sound-samples (pitch-shift sd 7 :method :phase-vocoder :formants :keep)) 0))
           (f0-out (* 187.3d0 (expt 2.0d0 (/ 7.0d0 12.0d0))))
           (rmse0 (%t5-formant-curve-rmse v0 f0-out sr))
           (rmsed (%t5-formant-curve-rmse vd f0-out sr)))
      (format t "~&; S2b T1 DC-offset voice (+0.5 DC, 0.05 RMS 187.3Hz +7st): clean-RMSE=~,2FdB dc-RMSE=~,2FdB~%"
              rmse0 rmsed)
      (true (<= rmsed 3.0d0) "DC-offset voice formant RMSE ~,2F dB > 3.0 (clean ~,2F dB)" rmsed rmse0))))

(defun %s2b-t9-trace-stereo-envelope-modes (sound semitones)
  "Runs PITCH-SHIFT :METHOD :PHASE-VOCODER :FORMANTS :KEEP :CHANNEL-LINK T and
returns (VALUES SAMPLES MODES) where MODES is a vector of per-frame envelope
estimation counts during %PV-PITCH-POST-PASS (1 = joint envelope, 2 = separate
per-channel envelopes, 0 = quiet frame)."
  (let* ((orig-est (symbol-function 'nami-sound::%spectral-envelope-est-period))
         (orig-chk (symbol-function 'nami-sound::%check-cancel))
         (orig-post (symbol-function 'nami-sound::%pv-pitch-post-pass))
         (in-post nil)
         (cur-count nil)
         (frames nil)
         (out nil))
    (unwind-protect
         (progn
           (setf (symbol-function 'nami-sound::%pv-pitch-post-pass)
                 (lambda (&rest args)
                   (setf in-post t cur-count nil frames nil)
                   (unwind-protect (apply orig-post args)
                     (when cur-count (push cur-count frames))
                     (setf in-post nil))))
           (setf (symbol-function 'nami-sound::%check-cancel)
                 (lambda (&rest args)
                   (when in-post
                     (when cur-count (push cur-count frames))
                     (setf cur-count 0))
                   (apply orig-chk args)))
           (setf (symbol-function 'nami-sound::%spectral-envelope-est-period)
                 (lambda (&rest args)
                   (when (and in-post cur-count)
                     (incf cur-count))
                   (apply orig-est args)))
           (setf out (sound-samples
                      (pitch-shift sound semitones
                                   :method :phase-vocoder
                                   :formants :keep
                                   :channel-link t))))
      (setf (symbol-function 'nami-sound::%spectral-envelope-est-period) orig-est
            (symbol-function 'nami-sound::%check-cancel) orig-chk
            (symbol-function 'nami-sound::%pv-pitch-post-pass) orig-post))
    ;; Drop trailing non-frame %check-cancel calls from WOLA normalization loop
    (let ((active (remove-if #'zerop (nreverse frames))))
      (values out (coerce active 'vector)))))

(defun %s2b-t9-count-mode-flips (modes &key (start 0) (end (length modes)))
  "Counts transitions between joint (1) and separate (> 1) modes in MODES[START..END)."
  (let ((flips 0)
        (prev nil))
    (loop for i from start below (min end (length modes))
          for m = (aref modes i)
          when (plusp m)
            do (let ((kind (if (= m 1) :joint :separate)))
                 (when (and prev (not (eq kind prev)))
                   (incf flips))
                 (setf prev kind)))
    flips))

(define-test s2b-t9-stereo-similarity-hysteresis-tests
  :parent nami-sound/engine-tests
  (measure:load-harness-library)
  ;; Stereo pitch-shift :formants :keep :channel-link t hysteresis around 0.70:
  ;; When inter-channel similarity hovers in [0.66..0.74] around 0.70,
  ;; processing must NOT flip repeatedly between one joint envelope and two
  ;; separate ones, whether entering the hover from correlated (0.90) or
  ;; uncorrelated (0.15) stereo. A full excursion (1.0 -> 0.15 -> 1.0) must
  ;; still transition cleanly joint -> separate -> joint (2 flips).
  (let* ((sr 48000)
         (dur 2.0d0)
         (n (round (* dur sr)))
         (voice (%t5-make-formant-voice 223.7d0 dur sr))
         (v-rms (%rms-slice voice 4800 (- n 4800)))
         (hi (%s2b-t1-norm-rms (%s2b-t1-make-harmonic 1568.0d0 dur sr) v-rms))
         (r-from-hi (make-array n :element-type 'double-float))
         (r-from-lo (make-array n :element-type 'double-float))
         (r-full    (make-array n :element-type 'double-float))
         (fhi-out (* 1568.0d0 (expt 2.0d0 (/ 7.0d0 12.0d0)))))
    (dotimes (i n)
      (let* ((tsec (/ (float i 1.0d0) sr))
             ;; Start correlated (sim ~ 0.94), ramp into [0.66..0.74] 6 Hz hover
             (c-hi (cond ((< tsec 0.20d0) 0.90d0)
                         ((< tsec 0.30d0) (+ 0.90d0 (* (- 0.635d0 0.90d0) (/ (- tsec 0.20d0) 0.10d0))))
                         (t (+ 0.635d0 (* 0.035d0 (sin (* 2.0d0 pi 6.0d0 (- tsec 0.30d0))))))))
             (s-hi (sqrt (max 0.0d0 (- 1.0d0 (* c-hi c-hi)))))
             ;; Start unlike (sim ~ 0.22), ramp into same [0.66..0.74] 6 Hz hover
             (c-lo (cond ((< tsec 0.20d0) 0.15d0)
                         ((< tsec 0.30d0) (+ 0.15d0 (* (- 0.635d0 0.15d0) (/ (- tsec 0.20d0) 0.10d0))))
                         (t (+ 0.635d0 (* 0.035d0 (sin (* 2.0d0 pi 6.0d0 (- tsec 0.30d0))))))))
             (s-lo (sqrt (max 0.0d0 (- 1.0d0 (* c-lo c-lo)))))
             ;; Full excursion: correlated -> unlike -> correlated
             (c-fu (cond ((< tsec 0.50d0) 1.0d0)
                         ((< tsec 0.70d0) (+ 1.0d0 (* -0.90d0 (/ (- tsec 0.50d0) 0.20d0))))
                         ((< tsec 1.30d0) 0.10d0)
                         ((< tsec 1.50d0) (+ 0.10d0 (* 0.90d0 (/ (- tsec 1.30d0) 0.20d0))))
                         (t 1.0d0)))
             (s-fu (sqrt (max 0.0d0 (- 1.0d0 (* c-fu c-fu))))))
        (setf (aref r-from-hi i) (+ (* c-hi (aref voice i)) (* s-hi (aref hi i)))
              (aref r-from-lo i) (+ (* c-lo (aref voice i)) (* s-lo (aref hi i)))
              (aref r-full i)    (+ (* c-fu (aref voice i)) (* s-fu (aref hi i))))))
    (let ((s-hi (make-sound-from-arrays (list voice r-from-hi) :sample-rate sr :format :f64))
          (s-lo (make-sound-from-arrays (list voice r-from-lo) :sample-rate sr :format :f64))
          (s-fu (make-sound-from-arrays (list voice r-full)    :sample-rate sr :format :f64)))
      ;; 1. Hover entering from correlated stereo (must stay joint: 0 flips in hover [35..175])
      (multiple-value-bind (out-hi modes-hi) (%s2b-t9-trace-stereo-envelope-modes s-hi 7)
        (let* ((flips-hi (%s2b-t9-count-mode-flips modes-hi :start 35 :end 175))
               (rh-vals (loop for pos from 19200 to (- n 9600 960) by 480
                              collect (%s2b-t1-db (%goertzel-complex (aref out-hi 1) sr fhi-out :start pos :end (+ pos 960))
                                                  (%goertzel-complex r-from-hi sr 1568.0d0 :start pos :end (+ pos 960)))))
               (rh-span (- (reduce #'max rh-vals) (reduce #'min rh-vals)))
               (rh-step (loop for (a b) on rh-vals while b maximize (abs (- b a)))))
          (format t "~&; S2b T9 hover-from-joint: flips=~D (mode@80=~D) R-1568 span=~,2FdB step=~,2FdB~%"
                  flips-hi (aref modes-hi 80) rh-span rh-step)
          (is = 0 flips-hi "Hovering from joint flipped ~D times around 0.70 (R-1568 span=~,2FdB)" flips-hi rh-span)
          (is = 1 (aref modes-hi 80) "Expected joint mode (1) during hover from joint")
          (true (<= rh-span 0.25d0) "Hover-from-joint R-1568 span ~,2F dB > 0.25 dB" rh-span)
          (true (<= rh-step 0.15d0) "Hover-from-joint R-1568 step ~,2F dB > 0.15 dB" rh-step)))
      ;; 2. Hover entering from unlike stereo (must stay separate: 0 flips in hover [35..175])
      (multiple-value-bind (out-lo modes-lo) (%s2b-t9-trace-stereo-envelope-modes s-lo 7)
        (let* ((flips-lo (%s2b-t9-count-mode-flips modes-lo :start 35 :end 175))
               (rl-vals (loop for pos from 19200 to (- n 9600 960) by 480
                              collect (%s2b-t1-db (%goertzel-complex (aref out-lo 1) sr fhi-out :start pos :end (+ pos 960))
                                                  (%goertzel-complex r-from-lo sr 1568.0d0 :start pos :end (+ pos 960)))))
               (rl-span (- (reduce #'max rl-vals) (reduce #'min rl-vals)))
               (rl-step (loop for (a b) on rl-vals while b maximize (abs (- b a)))))
          (format t "~&; S2b T9 hover-from-separate: flips=~D (mode@80=~D) R-1568 span=~,2FdB step=~,2FdB~%"
                  flips-lo (aref modes-lo 80) rl-span rl-step)
          (is = 0 flips-lo "Hovering from separate flipped ~D times around 0.70 (R-1568 span=~,2FdB)" flips-lo rl-span)
          (is = 2 (aref modes-lo 80) "Expected separate mode (2) during hover from separate")
          (true (<= rl-span 1.50d0) "Hover-from-separate R-1568 span ~,2F dB > 1.50 dB" rl-span)
          (true (<= rl-step 0.40d0) "Hover-from-separate R-1568 step ~,2F dB > 0.40 dB" rl-step)))
      ;; 3. Full excursion 1.0 -> 0.15 -> 1.0 must transition cleanly joint -> separate -> joint (2 flips)
      (multiple-value-bind (_out modes-fu) (%s2b-t9-trace-stereo-envelope-modes s-fu 7)
        (declare (ignore _out))
        (let ((flips-fu (%s2b-t9-count-mode-flips modes-fu :start 10 :end (- (length modes-fu) 10))))
          (format t "~&; S2b T9 full excursion (1.0->0.15->1.0): flips=~D (start=~D mid=~D end=~D)~%"
                  flips-fu (aref modes-fu 20) (aref modes-fu 95) (aref modes-fu (- (length modes-fu) 20)))
          (is = 2 flips-fu "Expected exactly 2 transitions on full excursion, got ~D" flips-fu)
          (is = 1 (aref modes-fu 20))
          (is = 2 (aref modes-fu 95))
          (is = 1 (aref modes-fu (- (length modes-fu) 20))))))))

(define-test s2b-stereo-split-channel2-continuity-tests
  :parent nami-sound/engine-tests
  (measure:load-harness-library)
  ;; When stereo :formants :keep :channel-link t transitions from joint mode to
  ;; separate mode, channel 1 must inherit slot 0's smoothed formant gain rather
  ;; than resetting to 0 dB. Channel 1 stays a steady formant voice throughout
  ;; while channel 0 switches from identical voice to an unlike high harmonic
  ;; tone at 0.5 s; channel 1's 10 ms RMS level must not jump across the switch.
  (let* ((sr 48000)
         (dur 1.2d0)
         (n (round (* dur sr)))
         (voice (%t5-make-formant-voice 223.7d0 dur sr))
         (v-rms (%rms-slice voice 4800 (- n 4800)))
         (hi (%s2b-t1-norm-rms (%s2b-t1-make-harmonic 1568.0d0 dur sr) v-rms))
         (ch0 (make-array n :element-type 'double-float))
         (ch1 (copy-seq voice)))
    (dotimes (i n)
      (let* ((tsec (/ (float i 1.0d0) sr))
             (alpha (cond ((< tsec 0.50d0) 0.0d0)
                          ((< tsec 0.52d0) (/ (- tsec 0.50d0) 0.02d0))
                          (t 1.0d0))))
        (setf (aref ch0 i) (+ (* (- 1.0d0 alpha) (aref voice i))
                              (* alpha (aref hi i))))))
    (let* ((st (make-sound-from-arrays (list ch0 ch1) :sample-rate sr :format :f64))
           (r-lnk (aref (sound-samples (pitch-shift st 7 :method :phase-vocoder
                                                    :formants :keep :channel-link t)) 1))
           (r-nol (aref (sound-samples (pitch-shift st 7 :method :phase-vocoder
                                                    :formants :keep :channel-link nil)) 1))
           (win 1200) ; 25 ms (matching switch.py)
           (hop 240)  ; 5 ms
           (f4 (* 4.0d0 223.7d0 (expt 2.0d0 (/ 7.0d0 12.0d0))))
           ;; Compare channel 1's 4th harmonic (:channel-link t) against :channel-link nil
           ;; (which never switches) across the switch window [0.45s .. 0.75s].
           ;; Good: ~0.29 dB; m03 (resetting smooth-de-ch[1] to 0): ~7.93 dB.
           (h4-diffs (loop for pos from (round (* 0.45d0 sr)) to (- (round (* 0.75d0 sr)) win) by hop
                           for a-l = (%goertzel-complex r-lnk sr f4 :start pos :end (+ pos win))
                           for a-n = (%goertzel-complex r-nol sr f4 :start pos :end (+ pos win))
                           collect (abs (* 20.0d0 (log (/ (max 1.0d-12 a-l) (max 1.0d-12 a-n)) 10.0d0)))))
           (max-h4-diff (reduce #'max h4-diffs)))
      (format t "~&; S2b stereo split ch1 H4 vs unlinked: max-h4-diff=~,2FdB~%" max-h4-diff)
      (true (<= max-h4-diff 1.00d0)
            "Channel 1 H4 diverged from unlinked across joint->separate switch by ~,2F dB > 1.00 dB"
            max-h4-diff))))
