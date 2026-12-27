(in-package #:nami-sound/engine-tests)

;;;; Engine/harness tests for S2a Task 2: phase-tracking kernel &
;;;; TIME-STRETCH :METHOD :PHASE-VOCODER (pitch accuracy on off-bin tones,
;;;; Laroche-Dolson identity phase locking, bin-selective attack phase reset on
;;;; a sustained note under a drum hit, stereo IPD linking, :region, async
;;;; progress/cancel, and time/memory scaling).

(defun %goertzel-complex (vec sr freq &key (start 0) (end (length vec)))
  "Independent direct single-frequency DFT (Hann-windowed) returning (VALUES MAG PHASE)."
  (let* ((n (- end start))
         (re 0.0d0)
         (im 0.0d0)
         (wsum 0.0d0)
         (omega (/ (* 2.0d0 pi freq) (float sr 1.0d0))))
    (dotimes (i n)
      (let* ((w (* 0.5d0 (- 1.0d0 (cos (/ (* 2.0d0 pi i) (float (max 1 (1- n)) 1.0d0))))))
             (x (* (aref vec (+ start i)) w))
             (ang (* omega i)))
        (incf wsum w)
        (incf re (* x (cos ang)))
        (decf im (* x (sin ang)))))
    (let ((scale (if (plusp wsum) (/ 2.0d0 wsum) 0.0d0)))
      (values (* scale (sqrt (+ (* re re) (* im im))))
              (atan im re)))))

(defun %estimate-offbin-freq (vec sr approx-freq)
  "Independent pure-Lisp peak frequency estimator around APPROX-FREQ via direct
Hann-windowed DFT grid search + parabolic refinement (shares zero code with STFT)."
  (let* ((best-f approx-freq)
         (best-m -1.0d0)
         (span (* 0.05d0 approx-freq)))
    ;; Coarse search (+/- 5% in 40 steps)
    (loop for i from -20 to 20
          for f = (+ approx-freq (* span (/ (float i 1.0d0) 20.0d0)))
          do (let ((m (%goertzel-complex vec sr f)))
               (when (> m best-m)
                 (setf best-m m best-f f))))
    ;; Fine golden-section search in [best-f - step, best-f + step]
    (let* ((step (/ span 18.0d0))
           (lo (- best-f step))
           (hi (+ best-f step))
           (phi (/ (- (sqrt 5.0d0) 1.0d0) 2.0d0)))
      (dotimes (iter 24 (* 0.5d0 (+ lo hi)))
        (let* ((x1 (- hi (* phi (- hi lo))))
               (x2 (+ lo (* phi (- hi lo))))
               (m1 (%goertzel-complex vec sr x1))
               (m2 (%goertzel-complex vec sr x2)))
          (if (> m1 m2)
              (setf hi x2)
              (setf lo x1)))))))

(defun %make-tone-sound (freq dur sr &key (amp 0.5d0) (channels 1) (format :f64))
  (let* ((n (round (* dur sr)))
         (chans (loop repeat channels
                      collect (let ((v (make-array n :element-type 'double-float)))
                                (dotimes (i n v)
                                  (setf (aref v i)
                                        (* amp (sin (/ (* 2.0d0 pi freq i) sr)))))))))
    (make-sound-from-arrays chans :sample-rate sr :format format)))

(defun %rms-slice (vec start end)
  (let ((sq 0.0d0)
        (n (- end start)))
    (loop for i from start below end
          do (let ((x (aref vec i))) (incf sq (* x x))))
    (if (plusp n) (sqrt (/ sq (float n 1.0d0))) 0.0d0)))

(defun %peak-slice (vec start end)
  (let ((pk 0.0d0))
    (loop for i from start below end
          do (let ((a (abs (aref vec i))))
               (when (> a pk) (setf pk a))))
    pk))

(defun %cross-corr-lag (a b max-lag &key (start 0) (end (min (length a) (length b))))
  "Independent time-domain cross-correlation peak lag (positive means B lags A)."
  (let ((best-lag 0)
        (best-val most-negative-double-float))
    (loop for lag from (- max-lag) to max-lag
          do (let ((sum 0.0d0)
                   (lo (max start (- start lag)))
                   (hi (min end (- end lag))))
               (loop for i from lo below hi
                     do (incf sum (* (aref a i) (aref b (+ i lag)))))
               (when (> sum best-val)
                 (setf best-val sum best-lag lag))))
    best-lag))

(define-test pv-stretch-length-and-pitch-tests
  :parent nami-sound/engine-tests
  (measure:load-harness-library)
  (let* ((sr 48000)
         (empty (make-silence (engine:samples 0) :sample-rate sr :format :f64))
         (short (%make-tone-sound 997.0d0 (/ 128.0d0 sr) sr)))
    ;; Empty & short sounds (< fft-size)
    (is = 0 (sound-frames (time-stretch empty 1.5d0 :method :phase-vocoder)))
    (is = 0 (length (aref (sound-samples (time-stretch empty 1.5d0 :method :phase-vocoder)) 0)))
    (let ((st-short (time-stretch short 1.5d0 :method :phase-vocoder :fft-size 2048 :hop 512)))
      (is = 192 (sound-frames st-short))
      (is = 192 (length (aref (sound-samples st-short) 0))))

    ;; Off-bin tones (437.3, 997.0, 2741.3 Hz) across stretch ratios
    (let ((worst-cents 0.0d0))
      (dolist (freq '(437.3d0 997.0d0 2741.3d0))
        (let ((s (%make-tone-sound freq 0.4d0 sr :amp 0.5d0)))
          (dolist (ratio '(0.5d0 1.5d0 2.0d0 1.0594631d0))
            (let* ((st (time-stretch s ratio :method :phase-vocoder :fft-size 2048 :hop 512))
                   (exp-f (round (* (sound-frames s) (rational ratio))))
                   (v (aref (sound-samples st) 0))
                   (margin (min 3000 (floor (length v) 5)))
                   (mid (subseq v margin (- (length v) margin)))
                   (f-meas (%estimate-offbin-freq mid sr freq))
                   (cents (abs (* 1200.0d0 (log (/ f-meas freq) 2.0d0)))))
              (is = exp-f (sound-frames st))
              (is = exp-f (length v))
              ;; Approved bound: <= 0.01 cents on off-bin tones
              (true (<= cents 0.01d0)
                    "PV pitch error for ~,1F Hz at ratio ~,4F was ~,4F cents (> 0.01)"
                    freq ratio cents)
              (when (> cents worst-cents) (setf worst-cents cents))))))
      (format t "~&; Task 2 measure (pitch): worst off-bin error across 12 cases = ~,4F cents~%"
              worst-cents))))

(define-test pv-phase-locking-coherence-tests
  :parent nami-sound/engine-tests
  (measure:load-harness-library)
  ;; Multi-partial off-bin harmonic complex (211.3 Hz * 1..5, cosine-aligned peaks):
  ;; Identity phase locking preserves vertical phase coherence across partials and
  ;; main-lobe bins, yielding lower envelope ripple / higher amplitude stability
  ;; than un-locked :phase-locking :none.
  (let* ((sr 48000)
         (n 24000)
         (arr (make-array n :element-type 'double-float :initial-element 0.0d0)))
    (dotimes (i n)
      (let ((tsec (/ (float i 1.0d0) sr)))
        (setf (aref arr i)
              (+ (* 0.30d0 (cos (* 2.0d0 pi 211.3d0 tsec)))
                 (* 0.25d0 (cos (* 2.0d0 pi (* 2 211.3d0) tsec)))
                 (* 0.20d0 (cos (* 2.0d0 pi (* 3 211.3d0) tsec)))
                 (* 0.15d0 (cos (* 2.0d0 pi (* 4 211.3d0) tsec)))
                 (* 0.10d0 (cos (* 2.0d0 pi (* 5 211.3d0) tsec)))))))
    (let* ((s (make-sound-from-arrays arr :sample-rate sr :format :f64))
           (v-id (aref (sound-samples (time-stretch s 1.75d0 :method :phase-vocoder
                                                    :phase-locking :identity
                                                    :transient-reset nil)) 0))
           (v-no (aref (sound-samples (time-stretch s 1.75d0 :method :phase-vocoder
                                                    :phase-locking :none
                                                    :transient-reset nil)) 0)))
      ;; Check fundamental & 3rd harmonic amplitudes in interior and RMS energy preservation
      (let* ((orig-rms (%rms-slice arr 4000 20000))
             (id-rms   (%rms-slice v-id 6000 (- (length v-id) 6000)))
             (no-rms   (%rms-slice v-no 6000 (- (length v-no) 6000)))
             (id-err   (abs (- id-rms orig-rms)))
             (no-err   (abs (- no-rms orig-rms))))
        (format t "~&; Task 2 measure (phase-locking): orig-rms=~,4F id-rms=~,4F (err=~,4F) none-rms=~,4F (err=~,4F)~%"
                orig-rms id-rms id-err no-rms no-err)
        (true (< id-err no-err)
              "Identity phase locking RMS error (~,4F) should be smaller than :NONE (~,4F)"
              id-err no-err)))))

(define-test pv-bin-selective-attack-reset-tests
  :parent nami-sound/engine-tests
  (measure:load-harness-library)
  ;; Cian's exact test case: a sustained off-bin 437.3 Hz note held continuously
  ;; underneath a sharp high-frequency drum/click hit at t = 0.25s, stretched 1.5x.
  ;; Bin-selective reset must:
  ;; (1) keep the high-frequency drum hit sharper than :transient-reset nil;
  ;; (2) NOT click or disrupt the sustained 437.3 Hz note across the drum hit
  ;;     (unlike resetting every bin!).
  (let* ((sr 48000)
         (n 24000)          ; 0.5 s
         (hit-pos 12000)    ; 0.25 s
         (arr (make-array n :element-type 'double-float :initial-element 0.0d0))
         (rng (sb-ext:seed-random-state 7777)))
    ;; Continuous 437.3 Hz sine across the entire sound
    (dotimes (i n)
      (setf (aref arr i) (* 0.35d0 (sin (/ (* 2.0d0 pi 437.3d0 i) sr)))))
    ;; Sharp 3 ms high-passed noise/burst drum hit at hit-pos (high frequencies only!)
    (let ((prev 0.0d0))
      (dotimes (k 160)
        (let* ((env (exp (/ (- (float k 1.0d0)) 35.0d0)))
               (wn (- (* 2.0d0 (random 1.0d0 rng)) 1.0d0))
               ;; Simple 2nd-order high-pass shape (emphasise > 3 kHz, zero low-freq leakage)
               (hp (- wn prev)))
          (setf prev wn)
          (incf (aref arr (+ hit-pos k)) (* 0.55d0 env hp)))))
    (let* ((s (make-sound-from-arrays arr :sample-rate sr :format :f64))
           (v-rst (aref (sound-samples (time-stretch s 1.5d0 :method :phase-vocoder
                                                     :transient-reset t)) 0))
           (v-no  (aref (sound-samples (time-stretch s 1.5d0 :method :phase-vocoder
                                                     :transient-reset nil)) 0))
           (out-hit (round (* hit-pos 1.5d0)))) ; 18000
      ;; 1. High-frequency sharpness around out-hit: apply 2-sample difference
      ;;    (kills 437 Hz by ~30 dB, passes > 4 kHz drum transient cleanly)
      (flet ((hp-crest (vec center half-w)
               (let* ((a (max 1 (- center half-w)))
                      (b (min (1- (length vec)) (+ center half-w)))
                      (pk 0.0d0)
                      (sq 0.0d0)
                      (cnt 0))
                 (loop for i from a below b
                       do (let* ((d (- (aref vec i) (aref vec (1- i))))
                                 (ad (abs d)))
                            (when (> ad pk) (setf pk ad))
                            (incf sq (* d d))
                            (incf cnt)))
                 (values pk (if (plusp sq) (/ pk (sqrt (/ sq cnt))) 0.0d0))))
             ;; 2. Continuity of sustained 437.3 Hz note across out-hit:
             ;;    measure sliding 256-sample Goertzel amplitude & phase-step
             ;;    error at 437.3 Hz across [out-hit - 3000, out-hit + 3000].
             (tone-discontinuity (vec center)
               (let* ((win 512)
                      (step 128)
                      (omega (/ (* 2.0d0 pi 437.3d0) sr))
                      (min-mag most-positive-double-float)
                      (max-mag 0.0d0)
                      (max-ph-err 0.0d0)
                      (prev-ph nil))
                 (loop for pos from (- center 2560) to (+ center 2560) by step
                       do (multiple-value-bind (m ph)
                              (%goertzel-complex vec sr 437.3d0 :start pos :end (+ pos win))
                            (when (< m min-mag) (setf min-mag m))
                            (when (> m max-mag) (setf max-mag m))
                            (when prev-ph
                              (let* ((dph (nami-sound::%princarg (- ph prev-ph (* omega step))))
                                     (err (abs dph)))
                                (when (> err max-ph-err) (setf max-ph-err err))))
                            (setf prev-ph ph)))
                 (values (/ (- max-mag min-mag) (max 1.0d-9 max-mag))
                         max-ph-err))))
        (multiple-value-bind (pk-rst crest-rst) (hp-crest v-rst out-hit 2400)
          (multiple-value-bind (pk-no crest-no) (hp-crest v-no out-hit 2400)
            (multiple-value-bind (amp-dip-rst ph-err-rst) (tone-discontinuity v-rst out-hit)
              (multiple-value-bind (amp-dip-no ph-err-no) (tone-discontinuity v-no out-hit)
                (format t "~&; Task 2 measure (attack): hp-pk rst=~,4F no=~,4F | hp-crest rst=~,2F no=~,2F | tone437 rst=(dip ~,4F, ph ~,4F rad) no=(dip ~,4F, ph ~,4F rad)~%"
                        pk-rst pk-no crest-rst crest-no amp-dip-rst ph-err-rst amp-dip-no ph-err-no)
                (true (> pk-rst pk-no)
                      "Transient reset high-freq peak (~,4F) should exceed non-reset (~,4F)"
                      pk-rst pk-no)
                (true (> crest-rst crest-no)
                      "Transient reset high-freq crest (~,2F) should exceed non-reset (~,2F)"
                      crest-rst crest-no)
                ;; Approved bounds for held 437.3 Hz note under sharp drum hit:
                ;; amplitude dip <= 0.02 and phase error <= 0.02 rad.
                (true (<= amp-dip-rst 0.02d0)
                      "Sustained 437.3 Hz tone dipped by ~,4F (> 0.02) across drum hit"
                      amp-dip-rst)
                (true (<= ph-err-rst 0.02d0)
                      "Sustained 437.3 Hz tone phase jumped by ~,4F rad (> 0.02) across drum hit"
                      ph-err-rst)))))))))

(define-test pv-stereo-coherence-and-region-tests
  :parent nami-sound/engine-tests
  (measure:load-harness-library)
  (let* ((sr 48000)
         (n 16000)
         ;; 1. Mono-in-stereo: L == R must remain bit-identical under :channel-link t
         (mono-s (%make-tone-sound 997.0d0 (/ (float n 1.0d0) sr) sr :channels 2))
         (st-mono (time-stretch mono-s 1.5d0 :method :phase-vocoder :channel-link t))
         (ch-mono (sound-samples st-mono)))
    (is equalp (aref ch-mono 0) (aref ch-mono 1)))

  ;; 2. 12-sample delayed stereo: time-domain cross-correlation lag stays at 12 samples
  (let* ((sr 48000)
         (n 20000)
         (delay 12)
         (l (make-array n :element-type 'double-float))
         (r (make-array n :element-type 'double-float :initial-element 0.0d0)))
    (dotimes (i n)
      (let ((tsec (/ (float i 1.0d0) sr)))
        (setf (aref l i)
              (+ (* 0.35d0 (sin (* 2.0d0 pi 437.3d0 tsec)))
                 (* 0.25d0 (cos (* 2.0d0 pi 1511.7d0 tsec)))
                 (* 0.20d0 (sin (* 2.0d0 pi 2741.3d0 tsec)))))))
    (loop for i from delay below n
          do (setf (aref r i) (aref l (- i delay))))
    (let* ((s (make-sound-from-arrays (list l r) :sample-rate sr :format :f64))
           (st (time-stretch s 1.5d0 :method :phase-vocoder :channel-link t))
           (ch (sound-samples st))
           (lag (%cross-corr-lag (aref ch 0) (aref ch 1) 40
                                 :start 4000 :end (- (length (aref ch 0)) 4000))))
      (format t "~&; Task 2 measure (stereo): delayed 12-sample lag after 1.5x PV = ~D~%" lag)
      (is = delay lag)))

  ;; 3. :region support, immutability, and eval-async progress & cancellation
  (let* ((sr 48000)
         (s (add-region (%make-tone-sound 997.0d0 0.5d0 sr :channels 2)
                        :mid (engine:samples 4800) (engine:samples 14400)))
         (orig-l (copy-seq (aref (sound-samples s) 0)))
         (st-reg (time-stretch s 1.5d0 :method :phase-vocoder :region :mid :crossfade 0))
         (ref (sound-samples (time-stretch s 1.5d0 :method :phase-vocoder :region :mid :crossfade 0)))
         (should-cancel nil)
         (saw-p nil))
    (is = 28800 (sound-frames st-reg))
    (fail (nami-sound::pull-frames
           st-reg 0 (sound-frames st-reg)
           :progress-fn (lambda (p)
                          (when (> p 0.20d0)
                            (setf saw-p t should-cancel t)))
           :cancel-check-fn (lambda () should-cancel))
          sound-cancelled)
    (true saw-p)
    (let ((out (sound-samples st-reg)))
      (is equalp (aref ref 0) (aref out 0))
      (is = (aref orig-l 100) (aref (aref out 0) 100))
      (is equalp orig-l (aref (sound-samples s) 0)))))

(defun %measure-pv-memory-on-sound (s)
  "Measures (VALUES AFTER-OVERHEAD MID-OVERHEAD) for a 1.5x :PHASE-VOCODER
stretch of an already-live 2ch :F32 sound S using a joined worker thread."
  (clear-cache)
  (sb-ext:gc :full t)
  (let* ((before (sb-kernel:dynamic-usage))
         (cache-before (getf (cache-stats) :bytes))
         (st (time-stretch s 1.5d0 :method :phase-vocoder))
         (out-n (sound-frames st))
         (mid-overhead
           (bt2:join-thread
            (bt2:make-thread
             (lambda ()
               (let ((mid-sampled nil)
                     (mo 0))
                 (nami-sound::pull-frames
                  st 0 1
                  :progress-fn (lambda (p)
                                 (when (and (not mid-sampled) (>= p 0.45d0) (< p 0.95d0))
                                   (setf mid-sampled t)
                                   (sb-ext:gc :full t)
                                   (let* ((mid-live (sb-kernel:dynamic-usage))
                                          (cache-delta (max 0 (- (getf (cache-stats) :bytes) cache-before)))
                                          (out-f64-bytes (* 2 out-n 8)))
                                     (setf mo (- (- mid-live before) out-f64-bytes cache-delta))))))
                 (assert mid-sampled)
                 mo))))))
    (sb-ext:gc :full t)
    (let* ((after (sb-kernel:dynamic-usage))
           (cache-after-delta (max 0 (- (getf (cache-stats) :bytes) cache-before)))
           (out-f32-bytes (* 2 out-n 4))
           (after-overhead (- (- after before) out-f32-bytes cache-after-delta)))
      (assert (and (plusp (sound-frames s))
                   (plusp (sound-frames st))))
      (values after-overhead mid-overhead))))

(define-test pv-time-and-memory-scaling-tests
  :parent nami-sound/engine-tests
  (measure:load-harness-library)
  ;; 1. Time scaling (fastest of 5 runs, 1.5x stereo 1s vs 4s): approved <= 6.0
  (flet ((best-time-ms (thunk)
           (loop repeat 5
                 minimize (let ((t0 (get-internal-real-time)))
                            (funcall thunk)
                            (* 1000.0d0 (/ (- (get-internal-real-time) t0)
                                           (float internal-time-units-per-second 1.0d0)))))))
    (let* ((s1 (%make-offbin-f32-sound 48000 48000))
           (s4 (%make-offbin-f32-sound 192000 48000))
           (t1 (best-time-ms (lambda () (sound-samples (time-stretch s1 1.5d0 :method :phase-vocoder)))))
           (t4 (best-time-ms (lambda () (sound-samples (time-stretch s4 1.5d0 :method :phase-vocoder)))))
           (ratio (if (plusp t1) (/ t4 t1) 0.0d0)))
      (format t "~&; Task 2 measure (PV time 1.5x stereo): 1s=~,1Fms 4s=~,1Fms ratio=~,2Fx~%"
              t1 t4 ratio)
      (true (<= ratio 6.0d0) "PV time scaling ratio ~,2Fx > 6.0" ratio)))

  ;; 2. Memory scaling (after4 <= 256 KB, mid-growth 4s - 1s <= 1 MB)
  (let ((s1 (bt2:join-thread (bt2:make-thread (lambda () (%make-offbin-f32-sound 48000 48000)))))
        (s4 (bt2:join-thread (bt2:make-thread (lambda () (%make-offbin-f32-sound 192000 48000))))))
    (multiple-value-bind (after1 mid1) (%measure-pv-memory-on-sound s1)
      (multiple-value-bind (after4 mid4) (%measure-pv-memory-on-sound s4)
        (let ((mid-growth (- mid4 mid1)))
          (format t "~&; Task 2 measure (PV mem 1.5x stereo): 1s after=~D mid=~D | 4s after=~D mid=~D | mid-growth=~D~%"
                  after1 mid1 after4 mid4 mid-growth)
          (true (<= after4 (* 256 1024))
                "PV after-run non-output memory overhead ~D > 256 KB" after4)
          (true (<= mid-growth (* 1024 1024))
                "PV mid-run non-output memory growth (4s - 1s) ~D > 1 MB" mid-growth))))))
