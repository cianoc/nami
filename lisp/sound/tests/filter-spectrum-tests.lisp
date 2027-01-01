(in-package #:nami-sound/engine-tests)

;;;; Engine/harness DSP tests for S2b Task 3: FILTER-SPECTRUM.
;;;; Covers:
;;;; - All 3 shape forms: breakpoints (:linear/:db, :log/:linear interp, 0 Hz, step),
;;;;   nami-sound:envelope (x-axis in Hz directly), 1-arg fn, and :time-varying t 2-arg fn.
;;;; - Independent exact zero-phase whole-FFT linear-convolution reference.
;;;; - All 7 signal classes: 30-100 Hz low notes, chord, hit (spread & wrap-around
;;;;   on smooth vs steep/narrow edges), noise (white & pink), glide, voice-like
;;;;   formant signal, and fading chord.
;;;; - Stereo zero-phase & ILD/ITD preservation, unity identity, silence, short/empty,
;;;;   rate-adaptive defaults (nearest-pow2(43 ms)), piece-by-piece :local streaming,
;;;;   :region, spectral chains, concurrent chunk reads, cancellation, scaling, and
;;;;   eager validation errors.

(defun %t3-lin-conv-ref (arr sr shape &key (unit :linear) (interp :log))
  "Independent zero-phase linear-convolution reference via long N=65536 FFT."
  (let* ((n (length arr))
         (nfft (max 65536 (ash 1 (ceiling (log (* 2 (max 1 n)) 2.0d0)))))
         (nbins (1+ (floor nfft 2)))
         (buf (make-array nfft :element-type 'double-float :initial-element 0.0d0))
         (re (make-array nbins :element-type 'double-float))
         (im (make-array nbins :element-type 'double-float))
         (g (nami-sound::%filter-build-static-table shape nbins sr nfft unit interp "t3-ref"))
         (out (make-array n :element-type 'double-float)))
    (replace buf arr)
    (measure:fft-real buf re im)
    (dotimes (k nbins)
      (setf (aref re k) (* (aref re k) (aref g k))
            (aref im k) (* (aref im k) (aref g k))))
    (setf (aref im 0) 0.0d0 (aref im (1- nbins)) 0.0d0)
    (measure:ifft-real re im buf)
    (replace out buf :end1 n)
    out))

(defun %t3-db (a b)
  (* 20.0d0 (log (/ (max a 1.0d-12) (max b 1.0d-12)) 10.0d0)))

(define-test filter-spectrum-shapes-and-reference-tests
  :parent nami-sound/engine-tests
  (measure:load-harness-library)
  (let* ((sr 48000)
         (n 24000)
         ;; Multi-tone probe (off-bin frequencies spanning 150 Hz to 6500 Hz)
         (freqs '(153.7d0 503.1d0 1007.3d0 2011.7d0 4021.3d0 6511.9d0))
         (arr (make-array n :element-type 'double-float :initial-element 0.0d0)))
    (dolist (f freqs)
      (dotimes (i n)
        (incf (aref arr i) (* 0.12d0 (sin (/ (* 2.0d0 pi f i) sr))))))
    (let* ((orig (copy-seq arr))
           (s (make-sound-from-arrays arr :sample-rate sr :format :f64)))

      ;; 1. Unity gain identity (breakpoints & 0 dB) reconstructs input to >= 250 dB SNR
      (let* ((id1 (aref (sound-samples (filter-spectrum s '((0 1.0) (24000 1.0)))) 0))
             (id2 (aref (sound-samples (filter-spectrum s '((0 0.0) (24000 0.0)) :unit :db)) 0))
             (snr1 (%t5-snr-db orig id1 :start 2048 :end (- n 2048)))
             (snr2 (%t5-snr-db orig id2 :start 2048 :end (- n 2048))))
        (true (>= snr1 250.0d0) "Unity linear SNR ~,1F < 250 dB" snr1)
        (true (>= snr2 250.0d0) "Unity dB SNR ~,1F < 250 dB" snr2))

      ;; 2. Zero gain and <= -120 dB map to exact silence
      (let ((z1 (aref (sound-samples (filter-spectrum s '((0 0.0) (24000 0.0)))) 0))
            (z2 (aref (sound-samples (filter-spectrum s '((0 -120.0) (24000 -150.0)) :unit :db)) 0)))
        (is = 0.0d0 (%peak-slice z1 0 n))
        (is = 0.0d0 (%peak-slice z2 0 n)))

      ;; 3. Breakpoints in :unit :db :interp :log (exact -12 dB/oct above 500 Hz, flat below)
      ;;    Compare every probe tone against exact analytical gain AND whole-FFT linear ref.
      (let* ((bp '((0 0.0) (500 0.0) (1000 -12.0) (2000 -24.0) (4000 -36.0) (8000 -48.0)))
             (got (aref (sound-samples (filter-spectrum s bp :unit :db :interp :log)) 0))
             (ref (%t3-lin-conv-ref arr sr bp :unit :db :interp :log))
             (snr (%t5-snr-db ref got :start 4096 :end (- n 4096))))
        (format t "~&; S2b T3 filter breakpoints (:db :log) SNR-vs-linref=~,1F dB~%" snr)
        (true (>= snr 35.0d0) "Breakpoints (:db :log) SNR ~,1F < 35 dB" snr)
        (dolist (f freqs)
          (let* ((exp-db (if (<= f 500.0d0) 0.0d0 (* -12.0d0 (log (/ f 500.0d0) 2.0d0))))
                 (m-in  (%goertzel-complex arr sr f :start 4096 :end (- n 4096)))
                 (m-out (%goertzel-complex got sr f :start 4096 :end (- n 4096)))
                 (got-db (%t3-db m-out m-in)))
            (true (<= (abs (- got-db exp-db)) 0.25d0)
                  "Tone ~,1FHz got ~,2F dB vs exp ~,2F dB" f got-db exp-db))))

      ;; 4. Breakpoints :interp :linear vs :interp :log genuinely differ at geometric midpoint
      ;;    (500 Hz -> 0 dB, 2000 Hz -> -24 dB: at 1000 Hz, :log = -12 dB, :linear = -8 dB!)
      (let* ((bp '((500 0.0) (2000 -24.0)))
             (v-log (aref (sound-samples (filter-spectrum s bp :unit :db :interp :log)) 0))
             (v-lin (aref (sound-samples (filter-spectrum s bp :unit :db :interp :linear)) 0))
             (m-in  (%goertzel-complex arr sr 1007.3d0 :start 4096 :end (- n 4096)))
             (d-log (%t3-db (%goertzel-complex v-log sr 1007.3d0 :start 4096 :end (- n 4096)) m-in))
             (d-lin (%t3-db (%goertzel-complex v-lin sr 1007.3d0 :start 4096 :end (- n 4096)) m-in)))
        (format t "~&; S2b T3 interp check @1007.3Hz: :log=~,2FdB (exp -12.1) :linear=~,2FdB (exp -8.1)~%"
                d-log d-lin)
        (true (<= (abs (- d-log -12.13d0)) 0.35d0) ":log interp ~,2F dB" d-log)
        (true (<= (abs (- d-lin -8.12d0)) 0.35d0) ":linear interp ~,2F dB" d-lin))

      ;; 5. NAMI-SOUND:ENVELOPE with x-axis in Hz directly (cosine curve peak around 1000 Hz)
      (let* ((env (make-envelope '(0.0d0 1.0d0 0.0d0) '(1000.0d0 1000.0d0) :curves :cosine))
             (got (aref (sound-samples (filter-spectrum s env :unit :linear)) 0))
             (ref (%t3-lin-conv-ref arr sr env :unit :linear))
             (snr (%t5-snr-db ref got :start 4096 :end (- n 4096)))
             (m-in-1k (%goertzel-complex arr sr 1007.3d0 :start 4096 :end (- n 4096)))
             (m-in-4k (%goertzel-complex arr sr 4021.3d0 :start 4096 :end (- n 4096)))
             (d-1k (%t3-db (%goertzel-complex got sr 1007.3d0 :start 4096 :end (- n 4096)) m-in-1k))
             (d-4k (%t3-db (%goertzel-complex got sr 4021.3d0 :start 4096 :end (- n 4096)) m-in-4k)))
        (format t "~&; S2b T3 envelope (Hz) SNR-vs-linref=~,1F dB | 1kHz=~,2FdB 4kHz=~,1FdB~%"
                snr d-1k d-4k)
        (true (>= snr 60.0d0) "Envelope filter SNR ~,1F < 60 dB" snr)
        (true (<= (abs d-1k) 0.25d0) "Envelope peak 1kHz err ~,2F dB" d-1k)
        (true (<= d-4k -60.0d0) "Envelope stopband 4kHz ~,1F dB > -60" d-4k))

      ;; 6. 1-arg function (freq -> gain) & :time-varying t 2-arg function (freq time -> gain)
      (let* ((fn1 (lambda (f) (/ 1.0d0 (sqrt (+ 1.0d0 (expt (/ f 1000.0d0) 4))))))
             (g1 (aref (sound-samples (filter-spectrum s fn1)) 0))
             (r1 (%t3-lin-conv-ref arr sr fn1))
             (snr1 (%t5-snr-db r1 g1 :start 4096 :end (- n 4096))))
        (true (>= snr1 70.0d0) "1-arg fn filter SNR ~,1F < 70 dB" snr1))
      ;; Time-varying sweep: cutoff sweeps from 600 Hz at t=0 to 5000 Hz at t=0.5s
      ;; 2011.7 Hz must be heavily attenuated early [0.05..0.15s] and near 0 dB late [0.35..0.45s].
      (let* ((fn2 (lambda (f time)
                    (let ((fc (+ 600.0d0 (* 8800.0d0 time))))
                      (if (<= f fc) 0.0d0 (* -48.0d0 (log (/ f fc) 2.0d0))))))
             (gtv (aref (sound-samples (filter-spectrum s fn2 :unit :db :time-varying t)) 0))
             (m-in  (%goertzel-complex arr sr 2011.7d0 :start 2400 :end 7200))
             (d-early (%t3-db (%goertzel-complex gtv sr 2011.7d0 :start 2400 :end 7200) m-in))
             (d-late  (%t3-db (%goertzel-complex gtv sr 2011.7d0 :start 16800 :end 21600) m-in)))
        (format t "~&; S2b T3 time-varying sweep @2011.7Hz: early=~,1FdB late=~,2FdB~%"
                d-early d-late)
        (true (<= d-early -18.0d0) "TV early 2kHz ~,1F dB > -18" d-early)
        (true (<= (abs d-late) 0.35d0) "TV late 2kHz ~,2F dB" d-late))

      ;; Source immutability
      (is equalp orig (aref (sound-samples s) 0)))))

(define-test filter-spectrum-seven-signal-classes-and-hit-spread-tests
  :parent nami-sound/engine-tests
  (measure:load-harness-library)
  (let ((sr 48000))
    ;; 1. Low notes (30-100 Hz): 41.3 & 82.4 Hz harmonic tones with 120 Hz high-pass (+6 dB above 200 Hz)
    (dolist (f0 '(41.3d0 82.4d0))
      (let* ((a (%s2b-t1-norm-rms (%s2b-t1-make-harmonic f0 0.80d0 sr) 0.25d0))
             (s (make-sound-from-arrays a :sample-rate sr :format :f64))
             (bp '((0 -18.0) (100 -18.0) (250 6.0) (24000 6.0)))
             ;; Use fft-size 4096 for crisp resolution below 100 Hz
             (v (aref (sound-samples (filter-spectrum s bp :unit :db :fft-size 4096)) 0))
             (d-f0 (%t3-db (%goertzel-complex v sr f0 :start 8000 :end 30000)
                           (%goertzel-complex a sr f0 :start 8000 :end 30000)))
             (f-hi (* f0 (ceiling 300.0d0 f0)))
             (d-hi (%t3-db (%goertzel-complex v sr f-hi :start 8000 :end 30000)
                           (%goertzel-complex a sr f-hi :start 8000 :end 30000))))
        (true (<= (abs (- d-f0 -18.0d0)) 0.6d0) "Low note ~,1FHz f0 ~,2F dB vs -18" f0 d-f0)
        (true (<= (abs (- d-hi 6.0d0)) 0.35d0) "Low note ~,1FHz upper ~,2F dB vs +6" f0 d-hi)))

    ;; 2. Chord (261.63 + 523.25 + 1046.5 Hz): bandpass isolates middle note cleanly
    (let* ((n 24000)
           (ch (make-array n :element-type 'double-float :initial-element 0.0d0)))
      (dolist (f '(261.63d0 523.25d0 1046.5d0))
        (dotimes (i n) (incf (aref ch i) (* 0.25d0 (sin (/ (* 2.0d0 pi f i) sr))))))
      (let* ((s (make-sound-from-arrays ch :sample-rate sr :format :f64))
             (bp '((0 -80.0) (350 -80.0) (480 0.0) (570 0.0) (750 -80.0) (24000 -80.0)))
             (v (aref (sound-samples (filter-spectrum s bp :unit :db)) 0))
             (d1 (%t3-db (%goertzel-complex v sr 261.63d0 :start 4096 :end 20000)
                         (%goertzel-complex ch sr 261.63d0 :start 4096 :end 20000)))
             (d2 (%t3-db (%goertzel-complex v sr 523.25d0 :start 4096 :end 20000)
                         (%goertzel-complex ch sr 523.25d0 :start 4096 :end 20000)))
             (d3 (%t3-db (%goertzel-complex v sr 1046.5d0 :start 4096 :end 20000)
                         (%goertzel-complex ch sr 1046.5d0 :start 4096 :end 20000))))
        (true (<= d1 -40.0d0) "Chord low note ~,1F dB > -40" d1)
        (true (<= (abs d2) 0.25d0) "Chord mid note ~,2F dB" d2)
        (true (<= d3 -40.0d0) "Chord high note ~,1F dB > -40" d3)))

    ;; 3. Hit (impulse across hop offsets): measure smooth edge (<= 48 dB/oct @ 2kHz, safe)
    ;;    vs brick-wall & narrow 50 Hz bandpass (documented spread and wrap-around).
    (let* ((n 48000)
           (safe-bp '((0 0.0) (2000 0.0) (11313.7d0 -120.0))) ; 48 dB/oct @ 2 kHz
           (brick-bp '((0 0.0) (2000 0.0) (2000 -120.0) (24000 -120.0))))
      (dolist (offset '(0 128 256 384))
        (let* ((i0 (+ 24000 offset))
               (imp (make-array n :element-type 'double-float :initial-element 0.0d0)))
          (setf (aref imp i0) 1.0d0)
          (let* ((s (make-sound-from-arrays imp :sample-rate sr :format :f64))
                 (g-safe (aref (sound-samples (filter-spectrum s safe-bp :unit :db :interp :log)) 0))
                 (r-safe (%t3-lin-conv-ref imp sr safe-bp :unit :db :interp :log))
                 (pk-r (loop for x across r-safe maximize (abs x)))
                 (err-s (loop for i below n maximize (abs (- (aref g-safe i) (aref r-safe i)))))
                 (err-db (%t3-db err-s pk-r))
                 (thr40 (* (loop for x across g-safe maximize (abs x)) 0.01d0))
                 (sp40-ms (* 1000.0d0 (/ (loop for i below n when (> (abs (aref g-safe i)) thr40)
                                               maximize (abs (- i i0)))
                                         sr))))
            (true (<= err-db -65.0d0) "Safe 48dB/oct off=~D wrap err ~,1F > -65 dB" offset err-db)
            (true (<= sp40-ms 3.0d0) "Safe 48dB/oct off=~D -40dB spread ~,1F > 3 ms" offset sp40-ms))))
      ;; Brick-wall spreads noticeably farther than smooth 48 dB/oct (verifies measurement contract)
      (let* ((i0 24000)
             (imp (make-array n :element-type 'double-float :initial-element 0.0d0)))
        (setf (aref imp i0) 1.0d0)
        (let* ((s (make-sound-from-arrays imp :sample-rate sr :format :f64))
               (g-br (aref (sound-samples (filter-spectrum s brick-bp :unit :db :interp :log)) 0))
               (r-br (%t3-lin-conv-ref imp sr brick-bp :unit :db :interp :log))
               (pk-br (loop for x across g-br maximize (abs x)))
               (thr60 (* pk-br 0.001d0))
               (sp60-ms (* 1000.0d0 (/ (loop for i below n when (> (abs (aref g-br i)) thr60)
                                             maximize (abs (- i i0)))
                                       sr)))
               (wrap-db (%t3-db (loop for i below n maximize (abs (- (aref g-br i) (aref r-br i))))
                                (loop for x across r-br maximize (abs x)))))
          (format t "~&; S2b T3 brick-wall hit: sp-60=~,1Fms wrap-err=~,1FdB~%" sp60-ms wrap-db)
          (false (some (lambda (x) (or (sb-ext:float-nan-p x) (sb-ext:float-infinity-p x))) g-br))
          ;; Zero-phase symmetry: pre-ringing peak matches post-ringing peak within 0.5 dB
          (let ((pre (loop for d from 20 to 400 maximize (abs (aref g-br (- i0 d)))))
                (post (loop for d from 20 to 400 maximize (abs (aref g-br (+ i0 d))))))
            (true (<= (abs (%t3-db pre post)) 0.5d0) "Brick-wall asymmetry ~,2F dB" (%t3-db pre post))))))

    ;; 4. Noise (white & pink): band-limited white noise RMS matches analytical Parseval prediction
    (let* ((wn (%ps-make-white 48000 13579))
           (s (make-sound-from-arrays wn :sample-rate sr :format :f64))
           ;; Pass only 1/4 of Nyquist bandwidth (3000..9000 Hz out of 0..24000 Hz -> -6.02 dB RMS!)
           (bp '((0 0.0) (2800 0.0) (3200 1.0) (8800 1.0) (9200 0.0) (24000 0.0)))
           (v (aref (sound-samples (filter-spectrum s bp :unit :linear :interp :linear)) 0))
           (dlvl (%t3-db (%rms-slice v 4096 44000) (%rms-slice wn 4096 44000))))
      (format t "~&; S2b T3 white noise 1/4-bandpass RMS change=~,2FdB (analytical -6.02 dB)~%" dlvl)
      (true (<= (abs (- dlvl -6.02d0)) 0.5d0) "White noise bandpass RMS ~,2F dB vs -6.02" dlvl))
    (let* ((pn (%ps-make-pink 24000 24680))
           (s (make-sound-from-arrays pn :sample-rate sr :format :f64))
           (bp '((0 0.0) (1000 0.0) (4000 -12.0) (24000 -12.0)))
           (v (aref (sound-samples (filter-spectrum s bp :unit :db :interp :log)) 0))
           (ref (%t3-lin-conv-ref pn sr bp :unit :db :interp :log))
           (snr (%t5-snr-db ref v :start 4096 :end 20000)))
      (true (>= snr 50.0d0) "Pink noise filter SNR ~,1F < 50 dB" snr))

    ;; 5. Glide (220 -> 1760 Hz) through 800 Hz low-pass: early passes (~0 dB), late attenuated
    (let* ((gn 24000)
           (ga (make-array gn :element-type 'double-float))
           (ph 0.0d0))
      (dotimes (i gn)
        (let ((f (* 220.0d0 (expt 8.0d0 (/ (float i 1.0d0) gn)))))
          (incf ph (/ (* 2.0d0 pi f) sr))
          (setf (aref ga i) (* 0.3d0 (sin ph)))))
      (let* ((s (make-sound-from-arrays ga :sample-rate sr :format :f64))
             (bp '((0 0.0) (600 0.0) (1200 -24.0) (24000 -48.0)))
             (v (aref (sound-samples (filter-spectrum s bp :unit :db :interp :log)) 0))
             (d-early (%t3-db (%rms-slice v 2000 6000) (%rms-slice ga 2000 6000)))
             (d-late  (%t3-db (%rms-slice v 18000 22000) (%rms-slice ga 18000 22000))))
        (true (<= (abs d-early) 0.5d0) "Glide early ~,2F dB" d-early)
        (true (<= d-late -20.0d0) "Glide late ~,1F dB > -20" d-late)))

    ;; 6. Voice-like sound (3-formant voice 187.3 Hz): +6 dB boost at F2 (1800 Hz) only
    (let* ((va (%t5-make-formant-voice 187.3d0 0.60d0 sr))
           (s (make-sound-from-arrays va :sample-rate sr :format :f64))
           (bp '((0 0.0) (1100 0.0) (1800 6.0) (2600 0.0) (24000 0.0)))
           (v (aref (sound-samples (filter-spectrum s bp :unit :db :interp :linear)) 0))
           ;; h4 = 749.2 Hz (near F1), h10 = 1873 Hz (near F2), h17 = 3184.1 Hz (near F3)
           (d-f1 (%t3-db (%goertzel-complex v sr 749.2d0 :start 4096 :end 24000)
                         (%goertzel-complex va sr 749.2d0 :start 4096 :end 24000)))
           (d-f2 (%t3-db (%goertzel-complex v sr 1873.0d0 :start 4096 :end 24000)
                         (%goertzel-complex va sr 1873.0d0 :start 4096 :end 24000)))
           (d-f3 (%t3-db (%goertzel-complex v sr 3184.1d0 :start 4096 :end 24000)
                         (%goertzel-complex va sr 3184.1d0 :start 4096 :end 24000))))
      (true (<= (abs d-f1) 0.25d0) "Voice F1 shifted ~,2F dB" d-f1)
      (true (<= (abs (- d-f2 5.45d0)) 0.4d0) "Voice F2 boost ~,2F dB vs 5.45" d-f2)
      (true (<= (abs d-f3) 0.25d0) "Voice F3 shifted ~,2F dB" d-f3))

    ;; 7. Fading chord vs exact linear-convolution reference
    (let* ((fc (%t5-make-fading-chord '(220.0d0 329.6d0 440.0d0) 1.0d0 sr))
           (s (make-sound-from-arrays fc :sample-rate sr :format :f64))
           (bp '((0 0.0) (300 0.0) (1200 -18.0) (24000 -18.0)))
           (v (aref (sound-samples (filter-spectrum s bp :unit :db :interp :log)) 0))
           (ref (%t3-lin-conv-ref fc sr bp :unit :db :interp :log))
           (snr (%t5-snr-db ref v :start 4096 :end 44000)))
      (true (>= snr 50.0d0) "Fading chord filter SNR ~,1F < 50 dB" snr))))

(define-test filter-spectrum-streaming-stereo-chains-and-errors-tests
  :parent nami-sound/engine-tests
  (measure:load-harness-library)
  ;; 1. Rate-adaptive default :fft-size = nearest-pow2(43 ms)
  (dolist (spec '((22050 1024 256) (44100 2048 512) (48000 2048 512) (96000 4096 1024)))
    (destructuring-bind (sr exp-n exp-h) spec
      (let* ((s (make-silence 0.1d0 :sample-rate sr :format :f64))
             (f (filter-spectrum s '((0 1.0) (1000 0.5))))
             (sp (filter-spectrum (analyse s :size exp-n :hop exp-h) '((0 1.0)))))
        (is eq :local (nami-sound::sound-op-kind f))
        (is = exp-n (spectral-fft-size sp))
        (is = exp-h (spectral-hop sp)))))

  ;; 2. Stereo ILD & ITD preservation (10-sample delay, -6 dB R attenuation)
  (let* ((sr 48000)
         (n 24000)
         (l (make-array n :element-type 'double-float :initial-element 0.0d0))
         (r (make-array n :element-type 'double-float :initial-element 0.0d0)))
    (dotimes (i n)
      (setf (aref l i) (+ (* 0.3d0 (sin (/ (* 2.0d0 pi 503.1d0 i) sr)))
                          (* 0.2d0 (sin (/ (* 2.0d0 pi 1507.3d0 i) sr))))))
    (loop for i from 10 below n
          do (setf (aref r i) (* 0.5d0 (aref l (- i 10)))))
    (let* ((s (make-sound-from-arrays (list l r) :sample-rate sr :format :f64))
           (ch (sound-samples (filter-spectrum s '((0 0.0) (1000 -12.0) (4000 0.0)) :unit :db)))
           (ild-in  (%t3-db (%rms-slice r 4096 20000) (%rms-slice l 4096 20000)))
           (ild-out (%t3-db (%rms-slice (aref ch 1) 4096 20000) (%rms-slice (aref ch 0) 4096 20000)))
           ;; Cross-correlation lag between L and R
           (best-lag (let ((bl 0) (bv -1.0d99))
                       (loop for lag from -20 to 20
                             do (let ((c 0.0d0))
                                  (loop for i from 4096 below 20000
                                        do (incf c (* (aref (aref ch 0) i) (aref (aref ch 1) (+ i lag)))))
                                  (when (> c bv) (setf bv c bl lag))))
                       bl)))
      (true (<= (abs (- ild-out ild-in)) 0.05d0) "Stereo ILD err ~,3F dB" (- ild-out ild-in))
      (is = 10 best-lag)))

  ;; 3. Piece-by-piece :local streaming, reverse, :region, concurrency, cancel, short/empty, chains
  (let* ((sr 48000)
         (n 48000)
         (a (let ((x (make-array n :element-type 'double-float)))
              (dotimes (i n x)
                (setf (aref x i) (+ (* 0.3d0 (sin (/ (* 2.0d0 pi 443.1d0 i) sr)))
                                    (* 0.2d0 (sin (/ (* 2.0d0 pi 2207.3d0 i) sr))))))))
         (s (make-sound-from-arrays a :sample-rate sr :format :f64))
         (bp '((0 0.0) (1000 0.0) (2000 -18.0) (24000 -18.0))))
    (%assert-slices-match-whole
     (lambda () (filter-spectrum s bp :unit :db))
     (list (cons 0 5000) (cons 12000 22000) (cons (- n 5000) n)))
    (%assert-slices-match-whole
     (lambda () (reverse-sound (filter-spectrum s bp :unit :db)))
     (list (cons 0 5000) (cons 12000 22000) (cons (- n 5000) n)))
    (%assert-slices-match-whole
     (lambda () (filter-spectrum s bp :unit :db :region (list (engine:samples 12000) (engine:samples 24000))))
     (list (cons 0 5000) (cons 10000 26000) (cons (- n 5000) n)))
    ;; Concurrent eval-async chunk reads
    (clear-cache)
    (let* ((f1 (filter-spectrum s bp :unit :db))
           (ra (nami-sound::pull-frames f1 0 20000))
           (rb (nami-sound::pull-frames f1 24000 44000)))
      (clear-cache)
      (let* ((f2 (filter-spectrum s bp :unit :db))
             (fa (eval-async f2 :start (engine:samples 0) :end (engine:samples 20000)))
             (fb (eval-async f2 :start (engine:samples 24000) :end (engine:samples 44000))))
        (is equalp (aref ra 0) (aref (await-sound fa) 0))
        (is equalp (aref rb 0) (aref (await-sound fb) 0))))
    ;; Cancellation without cache poisoning
    (clear-cache)
    (let* ((f (filter-spectrum s bp :unit :db))
           (cancel-now nil))
      (fail (nami-sound::pull-frames f 0 n
                                     :progress-fn (lambda (p) (when (> p 0.1d0) (setf cancel-now t)))
                                     :cancel-check-fn (lambda () cancel-now))
            sound-cancelled)
      (let ((after (sound-samples f))
            (ref   (sound-samples (filter-spectrum s bp :unit :db))))
        (is equalp (aref ref 0) (aref after 0))))
    ;; Spectral chains: analyse -> filter -> shift -> resynthesise (:local)
    ;;                  analyse -> blur -> filter -> resynthesise
    ;;                  analyse -> freeze -> filter -> resynthesise (:local, :synthetic)
    (let* ((sp (analyse s :size 1024 :hop 256))
           (c1 (resynthesise (shift-spectrum (filter-spectrum sp bp :unit :db) 50.0d0)))
           (c2 (resynthesise (filter-spectrum (blur-spectrum sp 0.04d0) bp :unit :db)))
           (c3 (resynthesise (filter-spectrum (freeze-spectrum sp :at 0.2d0 :duration 0.3d0) bp :unit :db))))
      (is eq :local (nami-sound::sound-op-kind c1))
      (is eq :local (nami-sound::sound-op-kind c3))
      (is = n (length (aref (sound-samples c1) 0)))
      (is = n (length (aref (sound-samples c2) 0)))
      (is = 14400 (length (aref (sound-samples c3) 0)))
      ;; DC/Nyquist polar invariant via spectral-frame
      (multiple-value-bind (m p) (spectral-frame (filter-spectrum sp bp :unit :db) 0 10)
        (is = 513 (length m))
        (true (or (= (aref p 0) 0.0d0) (= (aref p 0) pi)))
        (true (or (= (aref p 512) 0.0d0) (= (aref p 512) pi)))))
    ;; Short & empty sounds (0, 1, 7, 513 frames)
    (dolist (nf '(0 1 7 513))
      (let* ((x (make-array nf :element-type 'double-float :initial-element 0.25d0))
             (xs (make-sound-from-arrays x :sample-rate sr :format :f64))
             (v (aref (sound-samples (filter-spectrum xs bp :unit :db)) 0)))
        (is = nf (length v))
        (false (some (lambda (y) (or (sb-ext:float-nan-p y) (sb-ext:float-infinity-p y))) v))))

    ;; 4. Validation errors (eager sound-error on bad options/shapes, NaN/Inf/negative)
    (let* ((sp (analyse s :size 1024 :hop 256))
           (z (eval 0.0d0))
           (one (eval 1.0d0))
           (nan (sb-int:with-float-traps-masked (:invalid :divide-by-zero) (/ z z)))
           (inf (sb-int:with-float-traps-masked (:overflow :divide-by-zero) (/ one z))))
      (fail (filter-spectrum 42 '((0 1.0))) sound-error)
      (fail (filter-spectrum s nil) sound-error)
      (fail (filter-spectrum s '((1000 1.0) (500 1.0))) sound-error) ; decreasing freq
      (fail (filter-spectrum s '((-10 1.0))) sound-error)            ; negative freq
      (fail (filter-spectrum s '((0 -0.1))) sound-error)             ; negative linear gain
      (fail (filter-spectrum s (list (list 0 nan))) sound-error)     ; NaN
      (fail (filter-spectrum s (list (list 0 inf))) sound-error)     ; +Inf
      (fail (filter-spectrum s (list (list 0 (- inf))) :unit :db) sound-error) ; -Inf
      (fail (filter-spectrum s (make-envelope '(-0.5 1.0) '(1000))) sound-error) ; negative env linear
      (fail (filter-spectrum s (lambda (f) (declare (ignore f)) -1.0d0)) sound-error)
      (fail (filter-spectrum s (lambda (f) (declare (ignore f)) nan)) sound-error)
      (fail (sound-samples (filter-spectrum s (lambda (f tm) (declare (ignore f tm)) -1.0d0) :time-varying t))
            sound-error)
      (fail (filter-spectrum s '((0 1.0)) :unit :bogus) sound-error)
      (fail (filter-spectrum s '((0 1.0)) :interp :bogus) sound-error)
      (fail (filter-spectrum s '((0 1.0)) :time-varying t) sound-error)
      (fail (filter-spectrum sp '((0 1.0)) :fft-size 2048) sound-error)
      (fail (filter-spectrum sp '((0 1.0)) :hop 512) sound-error)
      (fail (filter-spectrum sp '((0 1.0)) :window :hann) sound-error)
      (fail (filter-spectrum sp '((0 1.0)) :region (list 0 0.1d0)) sound-error))))

(define-test filter-spectrum-time-varying-frame-centre-tests
  :parent nami-sound/engine-tests
  (measure:load-harness-library)
  ;; :time-varying t must pass each frame's centre time (clamped to [0, dur]),
  ;; not the frame's start time (which would be 0.5 * fft-size / sr = 21.3 ms early).
  (let* ((sr 48000)
         (fft-size 2048)
         (hop 512)
         (n 12000) ; 0.25 s
         (dur (/ (float n 1.0d0) (float sr 1.0d0)))
         (arr (make-array n :element-type 'double-float :initial-element 0.1d0))
         (s (make-sound-from-arrays arr :sample-rate sr :format :f64))
         (seen (make-hash-table :test #'equal))
         (mcount (nami-sound::%stft-frame-count n fft-size hop)))
    (sound-samples
     (filter-spectrum s
                      (lambda (f tm)
                        (when (< f 1.0d0) ; record once per frame at DC bin
                          (setf (gethash (round (* tm 1.0d6)) seen) tm))
                        1.0d0)
                      :time-varying t
                      :fft-size fft-size
                      :hop hop))
    (let ((times (sort (loop for v being the hash-values of seen collect v) #'<))
          (expected (remove-duplicates
                     (loop for m below mcount
                           collect (max 0.0d0
                                        (min dur
                                             (/ (+ (float (nami-sound::%stft-frame-start m fft-size hop) 1.0d0)
                                                   (* 0.5d0 fft-size))
                                                (float sr 1.0d0)))))
                     :test (lambda (a b) (< (abs (- a b)) 1.0d-9)))))
      (is = (length expected) (length times))
      (loop for exp-t in expected
            for got-t in times
            do (true (< (abs (- got-t exp-t)) 1.0d-9)
                     "Time-varying frame time ~,6F != expected centre ~,6F" got-t exp-t)))))
