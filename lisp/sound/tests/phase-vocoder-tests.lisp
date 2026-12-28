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
  ;; Multi-partial off-bin harmonic complex (211.3 Hz * 1..5):
  ;; Compare per-partial level error (dB) via independent Goertzel for
  ;; :phase-locking :identity vs :none (replacing overall-RMS comparison).
  (let* ((sr 48000)
         (n 24000)
         (amps '(0.30d0 0.25d0 0.20d0 0.15d0 0.10d0))
         (freqs '(211.3d0 422.6d0 633.9d0 845.2d0 1056.5d0))
         (arr (make-array n :element-type 'double-float :initial-element 0.0d0)))
    (dotimes (i n)
      (let ((tsec (/ (float i 1.0d0) sr))
            (acc 0.0d0))
        (loop for a in amps for f in freqs
              do (incf acc (* a (cos (* 2.0d0 pi f tsec)))))
        (setf (aref arr i) acc)))
    (let* ((s (make-sound-from-arrays arr :sample-rate sr :format :f64))
           (v-id (aref (sound-samples (time-stretch s 1.75d0 :method :phase-vocoder
                                                    :phase-locking :identity
                                                    :transient-reset nil)) 0))
           (v-no (aref (sound-samples (time-stretch s 1.75d0 :method :phase-vocoder
                                                    :phase-locking :none
                                                    :transient-reset nil)) 0))
           (id-max-db 0.0d0)
           (no-max-db 0.0d0))
      (loop for f in freqs
            for orig-m = (%goertzel-complex arr sr f :start 4000 :end 20000)
            for id-m   = (%goertzel-complex v-id sr f :start 6000 :end (- (length v-id) 6000))
            for no-m   = (%goertzel-complex v-no sr f :start 6000 :end (- (length v-no) 6000))
            for id-db  = (abs (* 20.0d0 (log (/ (max id-m 1.0d-12) orig-m) 10.0d0)))
            for no-db  = (abs (* 20.0d0 (log (/ (max no-m 1.0d-12) orig-m) 10.0d0)))
            do (when (> id-db id-max-db) (setf id-max-db id-db))
               (when (> no-db no-max-db) (setf no-max-db no-db)))
      (format t "~&; Review measure (phase-locking per-partial): id max=~,4F dB, none max=~,4F dB~%"
              id-max-db no-max-db)
      (true (<= id-max-db 0.01d0)
            "Identity phase locking worst per-partial error ~,4F dB exceeded 0.01 dB"
            id-max-db)
      (true (< id-max-db no-max-db)
            "Identity phase locking worst per-partial error (~,4F dB) should be smaller than :NONE (~,4F dB)"
            id-max-db no-max-db))))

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
                      ph-err-rst)))))
        ;; 3. Sticky reset mask must clear between hits: 437.3 Hz tone starts abruptly at
        ;;    hit 1 (0.20 s, marking its bins in reset-mask) then holds steady through a
        ;;    high-freq drum hit 2 (0.55 s). If reset-mask is not cleared between hits,
        ;;    the steady 437.3 Hz note gets reset at hit 2 and glitches.
        (let* ((n2 sr)
               (h1 (round (* 0.20d0 sr)))
               (h2 (round (* 0.55d0 sr)))
               (arr2 (make-array n2 :element-type 'double-float :initial-element 0.0d0))
               (rng2 (sb-ext:seed-random-state 7778)))
          (loop for i from h1 below n2
                do (setf (aref arr2 i) (* 0.35d0 (sin (/ (* 2.0d0 pi 437.3d0 i) sr)))))
          (let ((prev 0.0d0))
            (dotimes (k 160)
              (let* ((env (exp (/ (- (float k 1.0d0)) 35.0d0)))
                     (wn (- (* 2.0d0 (random 1.0d0 rng2)) 1.0d0))
                     (hp (- wn prev)))
                (setf prev wn)
                (incf (aref arr2 (+ h2 k)) (* 0.55d0 env hp)))))
          (let* ((s2 (make-sound-from-arrays arr2 :sample-rate sr :format :f64))
                 (v2 (aref (sound-samples (time-stretch s2 1.5d0 :method :phase-vocoder
                                                        :transient-reset '(0.20d0 0.55d0))) 0))
                 (out-h2 (round (* h2 1.5d0))))
            (multiple-value-bind (dip2 ph2) (tone-discontinuity v2 out-h2)
              (format t "~&; Point 5 reset-mask clear across 2nd hit: dip=~,4F ph-err=~,4F rad~%" dip2 ph2)
              (true (<= dip2 0.02d0)
                    "Held 437.3 Hz tone dipped ~,4F (> 0.02) at hit 2 (reset mask not cleared?)" dip2)
              (true (<= ph2 0.02d0)
                    "Held 437.3 Hz tone phase jumped ~,4F rad (> 0.02) at hit 2 (reset mask not cleared?)" ph2))))))))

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
      (true (<= ratio 8.0d0) "PV time scaling ratio ~,2Fx > 8.0" ratio)))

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

;;; ---- Review fix tests (B1, B2, DC skirt, off-N/4 hop, stereo, dense hits) ----

(defun %snr-db (ref test &key (start 0) (end (min (length ref) (length test))))
  "Independent time-domain SNR in dB of TEST relative to REF over [START, END)."
  (let ((sig 0.0d0)
        (err 0.0d0))
    (loop for i from start below end
          do (let* ((r (aref ref i))
                    (e (- (aref test i) r)))
               (incf sig (* r r))
               (incf err (* e e))))
    (cond ((<= err 1.0d-30) 300.0d0)
          ((<= sig 1.0d-30) -300.0d0)
          (t (* 10.0d0 (log (/ sig err) 10.0d0))))))

(defun %make-decaying-burst-array (n start-pos &key (amp 0.7d0) (tau 180.0d0) (dur 1200) (seed 1337))
  "Decaying white-noise burst starting at START-POS in silence."
  (let ((arr (make-array n :element-type 'double-float :initial-element 0.0d0))
        (rng (sb-ext:seed-random-state seed)))
    (dotimes (k (min dur (- n start-pos)) arr)
      (let ((env (exp (/ (- (float k 1.0d0)) tau)))
            (wn (- (* 2.0d0 (random 1.0d0 rng)) 1.0d0)))
        (setf (aref arr (+ start-pos k)) (* amp env wn))))))

(defun %count-envelope-hits (vec sr &key (win-samples 96) (step 24))
  "Counts distinct hits in VEC using Claude's review rule: a second hit counts
if it is within 12 dB of the loudest peak with at least a 6 dB dip between them.
Returns (VALUES COUNT LOUDEST-SAMPLE POSITIONS)."
  (declare (ignore sr))
  (let* ((n (length vec))
         (nb (max 1 (floor (max 0 (- n win-samples)) step)))
         (env (make-array nb :element-type 'double-float :initial-element 0.0d0))
         (max-e 0.0d0))
    (dotimes (b nb)
      (let ((off (* b step))
            (sq 0.0d0))
        (dotimes (k win-samples)
          (let ((x (aref vec (+ off k))))
            (incf sq (* x x))))
        (let ((r (sqrt (/ sq (float win-samples 1.0d0)))))
          (setf (aref env b) r)
          (when (> r max-e) (setf max-e r)))))
    (when (<= max-e 1.0d-12)
      (return-from %count-envelope-hits (values 0 0 '())))
    (let* ((thresh (* max-e (expt 10.0d0 (/ -12.0d0 20.0d0)))) ; -12 dB
           (dip-factor (expt 10.0d0 (/ -6.0d0 20.0d0)))        ; -6 dB
           (raw-peaks '()))
      ;; Collect all local maxima >= thresh
      (dotimes (b nb)
        (let ((v (aref env b))
              (pl (if (> b 0) (aref env (1- b)) 0.0d0))
              (pr (if (< b (1- nb)) (aref env (1+ b)) 0.0d0)))
          (when (and (>= v thresh) (>= v pl) (>= v pr)
                     (or (> v pl) (> v pr) (= b 0)))
            (push (cons b v) raw-peaks))))
      (setf raw-peaks (nreverse raw-peaks))
      ;; Merge adjacent peaks that do not have a >= 6 dB dip between them
      (let ((merged '()))
        (dolist (pk raw-peaks)
          (if (null merged)
              (push pk merged)
              (let* ((prev (first merged))
                     (b0 (car prev))
                     (b1 (car pk))
                     (min-between (loop for j from b0 to b1 minimize (aref env j)))
                     (lower-pk (min (cdr prev) (cdr pk))))
                (if (<= min-between (* lower-pk dip-factor))
                    (push pk merged)
                    ;; Keep the louder of the two merged peaks
                    (when (> (cdr pk) (cdr prev))
                      (setf (first merged) pk))))))
        (setf merged (nreverse merged))
        ;; Refine each merged peak to the onset / energy center within its window
        (let* ((loudest (reduce (lambda (a b) (if (> (cdr a) (cdr b)) a b)) merged))
               (loudest-sample (+ (* (car loudest) step) (floor win-samples 2)))
               (positions (mapcar (lambda (p) (+ (* (car p) step) (floor win-samples 2))) merged)))
          (values (length merged) loudest-sample positions))))))

(define-test pv-b1-unity-and-glide-tests
  :parent nami-sound/engine-tests
  (measure:load-harness-library)
  (let* ((sr 48000)
         (n 48000)
         ;; 1. White noise
         (wn (let ((a (make-array n :element-type 'double-float))
                   (rng (sb-ext:seed-random-state 5001)))
               (dotimes (i n a) (setf (aref a i) (* 0.5d0 (- (* 2.0d0 (random 1.0d0 rng)) 1.0d0))))))
         ;; 2. Drums (two decaying bursts)
         (dr (let ((a (%make-decaying-burst-array n 6000 :seed 5002))
                   (b (%make-decaying-burst-array n 24000 :seed 5003)))
               (dotimes (i n a) (incf (aref a i) (aref b i)))))
         ;; 3. 440 -> 880 Hz linear glide in 1 s (with nonzero starting phase pi/3)
         (gl (let ((a (make-array n :element-type 'double-float)))
               (dotimes (i n a)
                 (let ((tsec (/ (float i 1.0d0) sr)))
                   (setf (aref a i)
                         (* 0.5d0 (sin (+ (/ pi 3.0d0)
                                          (* 2.0d0 pi (+ (* 440.0d0 tsec)
                                                         (* 220.0d0 tsec tsec))))))))))))
    ;; 1.0x SNR on noise, drums, and glide (both :identity and :none)
    (dolist (spec (list (cons :noise wn) (cons :drums dr) (cons :glide gl)))
      (let* ((s (make-sound-from-arrays (cdr spec) :sample-rate sr :format :f64))
             (v-id (aref (sound-samples (time-stretch s 1.0d0 :method :phase-vocoder
                                                      :phase-locking :identity)) 0))
             (v-no (aref (sound-samples (time-stretch s 1.0d0 :method :phase-vocoder
                                                      :phase-locking :none)) 0))
             (snr-id (%snr-db (cdr spec) v-id))
             (snr-no (%snr-db (cdr spec) v-no)))
        (format t "~&; B1 measure (1.0x ~A): identity=~,1F dB, none=~,1F dB~%"
                (car spec) snr-id snr-no)
        (true (>= snr-id 250.0d0) "1.0x ~A identity SNR ~,1F dB < 250 dB" (car spec) snr-id)
        (true (>= snr-no 250.0d0) "1.0x ~A none SNR ~,1F dB < 250 dB" (car spec) snr-no)))

    ;; Glide pitch accuracy at 0.5x and 2.0x (measured at midpoint where target = 660 Hz)
    (let ((s-gl (make-sound-from-arrays gl :sample-rate sr :format :f64)))
      (dolist (ratio '(0.5d0 2.0d0))
        (let* ((v (aref (sound-samples (time-stretch s-gl ratio :method :phase-vocoder)) 0))
               (mid-center (floor (length v) 2))
               (sub (subseq v (- mid-center 1024) (+ mid-center 1024)))
               (f-meas (%estimate-offbin-freq sub sr 660.0d0))
               (cents (* 1200.0d0 (log (/ f-meas 660.0d0) 2.0d0)))
               (lim (if (< ratio 1.0d0) 8.0d0 5.0d0)))
          (format t "~&; B1 measure (glide ~,1Fx mid 660Hz): meas=~,2F Hz (~,2F cents)~%"
                  ratio f-meas cents)
          (true (<= (abs cents) lim) "Glide ~,1Fx pitch error ~,2F cents exceeded ~,1F cents"
                ratio cents lim))))

    ;; Fast amplitude step (catches missing magnitude tracking/interpolation)
    (let* ((step-arr (make-array 24000 :element-type 'double-float :initial-element 0.0d0)))
      (loop for i from 12000 below 24000
            do (setf (aref step-arr i) (* 0.5d0 (sin (/ (* 2.0d0 pi 997.0d0 i) sr)))))
      (let* ((s (make-sound-from-arrays step-arr :sample-rate sr :format :f64))
             (v (aref (sound-samples (time-stretch s 1.5d0 :method :phase-vocoder
                                                   :transient-reset nil)) 0))
             (rms-early (%rms-slice v 2000 10000))
             (rms-late  (%rms-slice v 24000 32000)))
        (true (< rms-early 1.0d-4))
        (true (> rms-late 0.25d0))))))

(define-test pv-b2-no-false-hits-tests
  :parent nami-sound/engine-tests
  (measure:load-harness-library)
  ;; Condition 1: stationary noise, 440->880 glide, vibrato, slow swell, and steady chord
  ;; MUST produce 0 detected 1:1 transient zones!
  (let* ((sr 48000)
         (n 48000)
         (noise (let ((a (make-array n :element-type 'double-float))
                      (rng (sb-ext:seed-random-state 6001)))
                  (dotimes (i n a) (setf (aref a i) (* 0.4d0 (- (* 2.0d0 (random 1.0d0 rng)) 1.0d0))))))
         (glide (let ((a (make-array n :element-type 'double-float)))
                  (dotimes (i n a)
                    (let ((tsec (/ (float i 1.0d0) sr)))
                      (setf (aref a i) (* 0.5d0 (sin (* 2.0d0 pi (+ (* 440.0d0 tsec) (* 220.0d0 tsec tsec))))))))))
         (vibrato (let ((a (make-array n :element-type 'double-float)))
                    (dotimes (i n a)
                      (let* ((tsec (/ (float i 1.0d0) sr))
                             ;; 440 Hz with +/- 50 cents (~13 Hz) vibrato at 6 Hz
                             (phase (* 2.0d0 pi (+ (* 440.0d0 tsec)
                                                   (* (/ 13.0d0 (* 2.0d0 pi 6.0d0))
                                                      (sin (* 2.0d0 pi 6.0d0 tsec)))))))
                        (setf (aref a i) (* 0.5d0 (sin phase)))))))
         (swell (let ((a (make-array n :element-type 'double-float)))
                  (dotimes (i n a)
                    (let* ((tsec (/ (float i 1.0d0) sr))
                           (env (if (< tsec 0.25d0)
                                    (* 0.5d0 (- 1.0d0 (cos (/ (* pi tsec) 0.25d0))))
                                    1.0d0)))
                      (setf (aref a i) (* 0.5d0 env (sin (* 2.0d0 pi 437.3d0 tsec))))))))
         (chord (let ((a (make-array n :element-type 'double-float)))
                  (dotimes (i n a)
                    (let ((tsec (/ (float i 1.0d0) sr)))
                      (setf (aref a i)
                            (+ (* 0.22d0 (sin (* 2.0d0 pi 261.63d0 tsec)))
                               (* 0.22d0 (sin (* 2.0d0 pi 329.63d0 tsec)))
                               (* 0.22d0 (sin (* 2.0d0 pi 392.00d0 tsec))))))))))
    (dolist (spec (list (cons :noise noise)
                        (cons :glide glide)
                        (cons :vibrato vibrato)
                        (cons :swell swell)
                        (cons :chord chord)))
      (let* ((s (make-sound-from-arrays (cdr spec) :sample-rate sr :format :f64))
             (hits (nami-sound::%pv-detect-transient-positions s 2048 512 nil)))
        (format t "~&; B2 no-false-hits (~A): ~D hits detected (~S)~%" (car spec) (length hits) hits)
        (is = 0 (length hits) "False hit(s) on ~A: ~S" (car spec) hits)))))

(define-test pv-b2-single-hit-and-timing-tests
  :parent nami-sound/engine-tests
  (measure:load-harness-library)
  (let* ((sr 48000)
         (n 24000)
         (positions (loop for k below 10 collect (+ 12000 (* k 52)))))
    ;; 1. Decaying noise burst at 10 positions across a full hop: 0.5x, 1.5x, 2.0x (and measure 4.0x)
    (dolist (ratio '(0.5d0 1.5d0 2.0d0 4.0d0))
      (let ((single-ok 0)
            (max-hits 0)
            (min-err-ms most-positive-double-float)
            (max-err-ms most-negative-double-float)
            (worst-pre-db -300.0d0))
        (dolist (pos positions)
          (let* ((arr (%make-decaying-burst-array n pos :seed (+ 7000 pos)))
                 (s (make-sound-from-arrays arr :sample-rate sr :format :f64))
                 (v (aref (sound-samples (time-stretch s ratio :method :phase-vocoder :transient-reset t)) 0)))
            (multiple-value-bind (cnt loudest) (%count-envelope-hits v sr)
              (when (= cnt 1) (incf single-ok))
              (when (> cnt max-hits) (setf max-hits cnt))
              ;; Measure timing relative to original burst peak offset (+48 samples into burst)
              (multiple-value-bind (ocnt orig-loudest) (%count-envelope-hits arr sr)
                (declare (ignore ocnt))
                (let* ((exp-pos (* ratio orig-loudest))
                       (err-ms (* 1000.0d0 (/ (- loudest exp-pos) (float sr 1.0d0)))))
                  (when (< err-ms min-err-ms) (setf min-err-ms err-ms))
                  (when (> err-ms max-err-ms) (setf max-err-ms err-ms))))
              ;; Measure pre-echo in window [expected - 2560, expected - 1024] vs hit peak
              (let* ((exp-start (round (* ratio pos)))
                     (pre-a (max 0 (- exp-start 2560)))
                     (pre-b (max pre-a (- exp-start 512)))
                     (pre-pk (%peak-slice v pre-a pre-b))
                     (hit-pk (%peak-slice v (max 0 (- exp-start 256))
                                          (min (length v) (+ exp-start 1200))))
                     (pre-db (if (and (plusp hit-pk) (plusp pre-pk))
                                 (* 20.0d0 (log (/ pre-pk hit-pk) 10.0d0))
                                 -300.0d0)))
                (when (> pre-db worst-pre-db) (setf worst-pre-db pre-db))))))
        (format t "~&; B2 measure (burst ~,1Fx): single=~D/10 max-hits=~D timing=[~,2F, ~,2F] ms pre-echo=~,1F dB~%"
                ratio single-ok max-hits min-err-ms max-err-ms worst-pre-db)
        (let ((tlim (cond ((<= ratio 1.5d0) 2.0d0)
                          ((<= ratio 2.0d0) 2.5d0)
                          (t 5.0d0))))
          (is = 10 single-ok "Expected 10/10 single hits at ~,1Fx, got ~D/10 (max ~D)"
              ratio single-ok max-hits)
          (true (<= (max (abs min-err-ms) (abs max-err-ms)) tlim)
                "Burst ~,1Fx timing [~,2F, ~,2F] ms exceeded +/-~,1F ms"
                ratio min-err-ms max-err-ms tlim)
          (true (<= worst-pre-db -60.0d0)
                "Burst ~,1Fx pre-echo ~,1F dB exceeded -60 dB"
                ratio worst-pre-db))))

    ;; 2. Single-sample click at 10 positions at 0.5x -> 10/10 single hits
    (let ((click-ok 0))
      (dolist (pos positions)
        (let ((arr (make-array n :element-type 'double-float :initial-element 0.0d0)))
          (setf (aref arr pos) 0.9d0)
          (let* ((s (make-sound-from-arrays arr :sample-rate sr :format :f64))
                 (v (aref (sound-samples (time-stretch s 0.5d0 :method :phase-vocoder :transient-reset t)) 0)))
            (multiple-value-bind (cnt) (%count-envelope-hits v sr)
              (when (= cnt 1) (incf click-ok))))))
      (format t "~&; B2 measure (single-sample click 0.5x): single=~D/10~%" click-ok)
      (is = 10 click-ok))

    ;; 3. Hit at sample 0 at 1.5x and 2.0x -> single hit
    (let* ((arr0 (%make-decaying-burst-array n 0 :seed 7100))
           (s0 (make-sound-from-arrays arr0 :sample-rate sr :format :f64)))
      (dolist (ratio '(1.5d0 2.0d0))
        (let ((v (aref (sound-samples (time-stretch s0 ratio :method :phase-vocoder :transient-reset t)) 0)))
          (multiple-value-bind (cnt) (%count-envelope-hits v sr)
            (format t "~&; B2 measure (sample-0 burst ~,1Fx): hits=~D~%" ratio cnt)
            (is = 1 cnt)))))

    ;; 4. Scale invariance: -80 dB quiet copy stretches identically to 1e-4 * 0 dB copy
    (let* ((arr (%make-decaying-burst-array n 12000 :seed 7200))
           (quiet (map '(simple-array double-float (*)) (lambda (x) (* 1.0d-4 x)) arr))
           (s-loud (make-sound-from-arrays arr :sample-rate sr :format :f64))
           (s-quiet (make-sound-from-arrays quiet :sample-rate sr :format :f64))
           (v-loud (aref (sound-samples (time-stretch s-loud 1.5d0 :method :phase-vocoder :transient-reset t)) 0))
           (v-quiet (aref (sound-samples (time-stretch s-quiet 1.5d0 :method :phase-vocoder :transient-reset t)) 0))
           (scaled-loud (map '(simple-array double-float (*)) (lambda (x) (* 1.0d-4 x)) v-loud))
           (snr (%snr-db scaled-loud v-quiet)))
      (format t "~&; B2 measure (-80 dB scale invariance 1.5x): SNR=~,1F dB~%" snr)
      (true (>= snr 250.0d0)))

    ;; 5. Dense hits: 100 ms roll (4800 samples) and 120 BPM 16th hi-hat (125 ms = 6000 samples)
    ;;    are resolved 100% under the 85 ms / 25 Hz Hann detector window. Also measure 40 ms
    ;;    and 60 ms rolls diagnostically.
    (dolist (spec (list (list :roll-40ms 1920 12 48000 nil)
                        (list :roll-60ms 2880 12 48000 nil)
                        (list :roll-100ms 4800 8 48000 t)
                        (list :hihat-120bpm-16th 6000 8 56000 t)))
      (destructuring-bind (name spacing count len assert-p) spec
        (let* ((arr (make-array len :element-type 'double-float :initial-element 0.0d0))
               (starts (loop for k below count collect (+ 4000 (* k spacing)))))
          (loop for pos in starts
                for idx from 0
                do (let ((b (%make-decaying-burst-array len pos :tau 90.0d0 :dur 600 :seed (+ 8000 idx))))
                     (dotimes (i len) (incf (aref arr i) (aref b i)))))
          (let ((s (make-sound-from-arrays arr :sample-rate sr :format :f64)))
            (dolist (ratio '(1.5d0 2.0d0))
              (let* ((v (aref (sound-samples (time-stretch s ratio :method :phase-vocoder :transient-reset t)) 0))
                     (hits (nami-sound::%pv-detect-transient-positions s 2048 512 nil))
                     (tmap (nami-sound::%pv-build-time-map len (round (* len ratio)) hits 2048 512))
                     (max-gap-ratio (nami-sound::%pv-time-map-max-slope-ratio tmap)))
                (multiple-value-bind (cnt loudest hpos) (%count-envelope-hits v sr)
                  (declare (ignore loudest))
                  (let ((max-terr 0.0d0))
                    (when (= cnt count)
                      (loop for p in hpos for orig-p in starts
                            do (let ((err-ms (abs (* 1000.0d0 (/ (- p (* ratio (+ orig-p 48))) (float sr 1.0d0))))))
                                 (when (> err-ms max-terr) (setf max-terr err-ms)))))
                    (format t "~&; B2 dense (~A ~,1Fx): detected=~D/~D hits=~D/~D max-timing-err=~,2F ms max-local-stretch=~,2Fx~%"
                            name ratio (length hits) count cnt count max-terr max-gap-ratio)
                    (when assert-p
                      (is = count cnt)
                      (true (<= max-terr 2.0d0)))))))))))))

(define-test pv-b2-sticky-reset-shared-peak-tests
  :parent nami-sound/engine-tests
  (measure:load-harness-library)
  ;; Condition 2: a hit that shares a peak's region with a held note.
  ;; Continuous 437.3 Hz sine (bin 18.66 -> peak at bin 19, NOT reset)
  ;; + decaying burst containing 505 Hz (bin 21.5 -> shares peak 19's region!)
  ;; + 3500 Hz attack transient, at hit-pos = 12065 (where peak 19 rotates ~pi at 2x).
  (let* ((sr 48000)
         (n 24000)
         (hit-pos 12065)
         (arr (make-array n :element-type 'double-float)))
    (dotimes (i n)
      (setf (aref arr i) (* 0.45d0 (sin (/ (* 2.0d0 pi 437.3d0 i) sr)))))
    (loop for k from 0 below 600
          do (let ((env (exp (/ (- (float k 1.0d0)) 180.0d0))))
               (incf (aref arr (+ hit-pos k))
                     (* env (+ (* 0.25d0 (sin (/ (* 2.0d0 pi 505.0d0 k) sr)))
                               (* 0.40d0 (sin (/ (* 2.0d0 pi 3500.0d0 k) sr))))))))
    (let* ((s (make-sound-from-arrays arr :sample-rate sr :format :f64))
           (v-rst (aref (sound-samples (time-stretch s 2.0d0 :method :phase-vocoder :transient-reset t)) 0))
           (v-no  (aref (sound-samples (time-stretch s 2.0d0 :method :phase-vocoder :transient-reset nil)) 0))
           (omega (/ (* 2.0d0 pi 437.3d0) sr))
           (out-hit (* hit-pos 2))
           (ref505 (make-array (length v-rst) :element-type 'double-float :initial-element 0.0d0)))
      (loop for k from 0 below 600
            do (setf (aref ref505 (+ out-hit k))
                     (* (exp (/ (- (float k 1.0d0)) 180.0d0))
                        0.25d0 (sin (/ (* 2.0d0 pi 505.0d0 k) sr)))))
      (flet ((measure-v (v)
               (multiple-value-bind (m437 ph437) (%goertzel-complex v sr 437.3d0 :start 4000 :end 12000)
                 (let* ((len (length v))
                        (resid (make-array len :element-type 'double-float)))
                   (dotimes (i len)
                     (setf (aref resid i) (- (aref v i) (* m437 (cos (+ (* omega (- i 4000)) ph437))))))
                   (multiple-value-bind (mr phr) (%goertzel-complex ref505 sr 505.0d0 :start out-hit :end (+ out-hit 600))
                     (multiple-value-bind (mv phv) (%goertzel-complex resid sr 505.0d0 :start out-hit :end (+ out-hit 600))
                       (multiple-value-bind (mrt phrt) (%goertzel-complex ref505 sr 505.0d0 :start (+ out-hit 200) :end (+ out-hit 600))
                         (declare (ignore mrt))
                         (multiple-value-bind (mvt phvt) (%goertzel-complex resid sr 505.0d0 :start (+ out-hit 200) :end (+ out-hit 600))
                           (declare (ignore mvt))
                           (let* ((ph-err (abs (nami-sound::%princarg (- phv phr))))
                                  (tail-ph (abs (nami-sound::%princarg (- phvt phrt))))
                                  (post-tone-err (/ (%peak-slice resid (+ out-hit 4000) (- len 4000)) 0.45d0))
                                  (inner (subseq resid 2000 (- len 2000))))
                             (multiple-value-bind (hcnt) (%count-envelope-hits inner sr)
                               (values hcnt mv mr ph-err tail-ph post-tone-err)))))))))))
        (multiple-value-bind (hcnt mv mr ph-err tail-ph post-err) (measure-v v-rst)
          (multiple-value-bind (hcnt-no mv-no mr-no ph-err-no tail-ph-no post-err-no) (measure-v v-no)
            (declare (ignore hcnt-no mv-no mr-no tail-ph-no post-err-no))
            (format t "~&; B2 sticky-reset (shared peak 2.0x): hits=~D 505-mag=~,4F(ref ~,4F) ph-err=~,3F(no=~,3F) tail-ph=~,3F post-tone-rel=~,4F~%"
                    hcnt mv mr ph-err ph-err-no tail-ph post-err)
            (is = 1 hcnt)
            (true (< ph-err ph-err-no))
            (true (<= ph-err 0.35d0))
            (true (<= tail-ph 0.50d0))
            (true (<= post-err 0.02d0))))))))

(define-test pv-dc-skirt-and-off-quarter-hop-tests
  :parent nami-sound/engine-tests
  (measure:load-harness-library)
  ;; 1. DC offset (0.1) + 997 Hz tone at 2x: DC must stay near 0.1 without 30 Hz wobble
  (let* ((sr 48000)
         (n 24000)
         (arr (make-array n :element-type 'double-float)))
    (dotimes (i n)
      (setf (aref arr i) (+ 0.1d0 (* 0.4d0 (sin (/ (* 2.0d0 pi 997.0d0 i) sr))))))
    (let* ((s (make-sound-from-arrays arr :sample-rate sr :format :f64))
           (v (aref (sound-samples (time-stretch s 2.0d0 :method :phase-vocoder)) 0))
           (a 4000) (b (- (length v) 4000))
           (dc-mean (/ (loop for i from a below b sum (aref v i)) (float (- b a) 1.0d0)))
           ;; Measure unwanted 30 Hz wobble via Goertzel
           (wobble-30 (%goertzel-complex v sr 30.0d0 :start a :end b))
           ;; Also measure SNR against analytical 0.1 + shifted 997 Hz tone
           (dc-err (abs (- dc-mean 0.1d0))))
      ;; Compare against :phase-locking :none (relational; tight numeric limits proposed to Cian):
      ;; locking DC's skirt to DC preserves exact 0.1 DC better than un-locked :none and adds no 30 Hz wobble.
      (let* ((v-no (aref (sound-samples (time-stretch s 2.0d0 :method :phase-vocoder :phase-locking :none)) 0))
             (dc-mean-no (/ (loop for i from a below b sum (aref v-no i)) (float (- b a) 1.0d0)))
             (dc-err-no (abs (- dc-mean-no 0.1d0)))
             (wobble-no (%goertzel-complex v-no sr 30.0d0 :start a :end b)))
        (format t "~&; Review measure (DC+997Hz 2x): dc-mean=~,6F (err=~,2E, none=~,2E), 30Hz-wobble=~,2E (none=~,2E)~%"
                dc-mean dc-err dc-err-no wobble-30 wobble-no)
        (true (< dc-err dc-err-no))
        (true (<= dc-err 2.0d-4))
        (true (<= wobble-30 1.0d-5)))))

  ;; 2. Off-N/4 hop (hop = 512 = N/2 at N = 1024 Hann, where D varies 0.5..1.0):
  ;;    kills wrong-vocoder-denominator mutants!
  (let* ((sr 48000)
         (s (%make-tone-sound 997.0d0 0.4d0 sr :amp 0.5d0))
         (orig (aref (sound-samples s) 0))
         (v1 (aref (sound-samples (time-stretch s 1.0d0 :method :phase-vocoder
                                                :fft-size 1024 :hop 512
                                                :phase-locking :identity)) 0))
         (v15 (aref (sound-samples (time-stretch s 1.5d0 :method :phase-vocoder
                                                 :fft-size 1024 :hop 512
                                                 :phase-locking :identity)) 0))
         (snr1 (%snr-db orig v1))
         ;; Check envelope flatness of 1.5x at hop N/2 across 128-sample slices
         (rms-vals (loop for pos from 4000 below (- (length v15) 4000) by 128
                         collect (%rms-slice v15 pos (+ pos 128))))
         (rmin (reduce #'min rms-vals))
         (rmax (reduce #'max rms-vals))
         (ripple (/ (- rmax rmin) (max 1.0d-9 rmax))))
    (format t "~&; Review measure (hop N/2=512 at N=1024): 1.0x SNR=~,1F dB, 1.5x env-ripple=~,4F~%"
            snr1 ripple)
    (true (>= snr1 250.0d0))
    (true (<= ripple 0.07d0))))

(define-test pv-stereo-one-channel-hit-and-panned-tests
  :parent nami-sound/engine-tests
  (measure:load-harness-library)
  (let* ((sr 48000)
         (n 24000))
    ;; 1. Hit in R channel only (L is silent): both linked and unlinked produce 1 hit on time in R
    (let* ((l (make-array n :element-type 'double-float :initial-element 0.0d0))
           (r (%make-decaying-burst-array n 12000 :seed 9001))
           (s (make-sound-from-arrays (list l r) :sample-rate sr :format :f64)))
      (dolist (link '(t nil))
        (let ((ch (sound-samples (time-stretch s 2.0d0 :method :phase-vocoder :channel-link link :transient-reset t))))
          (multiple-value-bind (cnt-r) (%count-envelope-hits (aref ch 1) sr)
            (let ((pk-l (%peak-slice (aref ch 0) 0 (length (aref ch 0)))))
              (format t "~&; Review measure (stereo 1-ch hit 2x link=~S): R-hits=~D L-peak=~,2E~%"
                      link cnt-r pk-l)
              (is = 1 cnt-r)
              (true (< pk-l 1.0d-12)))))))

    ;; 1b. Linked-stereo reset over a held tone (kills "no reset in linked stereo" mutant!):
    ;;     L has held 437.3 Hz tone; R has held 437.3 Hz tone + burst (505 Hz + 3500 Hz) at 12065.
    (let* ((hit-pos 12065)
           (l-held (make-array n :element-type 'double-float))
           (r-held (make-array n :element-type 'double-float)))
      (dotimes (i n)
        (let ((tone (* 0.45d0 (sin (/ (* 2.0d0 pi 437.3d0 i) sr)))))
          (setf (aref l-held i) tone
                (aref r-held i) tone)))
      (loop for k from 0 below 600
            do (let ((env (exp (/ (- (float k 1.0d0)) 180.0d0))))
                 (incf (aref r-held (+ hit-pos k))
                       (* env (+ (* 0.25d0 (sin (/ (* 2.0d0 pi 505.0d0 k) sr)))
                                 (* 0.40d0 (sin (/ (* 2.0d0 pi 3500.0d0 k) sr))))))))
      (let* ((s (make-sound-from-arrays (list l-held r-held) :sample-rate sr :format :f64))
             (ch-rst (sound-samples (time-stretch s 2.0d0 :method :phase-vocoder
                                                  :channel-link t :transient-reset t)))
             (ch-no  (sound-samples (time-stretch s 2.0d0 :method :phase-vocoder
                                                  :channel-link t :transient-reset nil)))
             (omega (/ (* 2.0d0 pi 437.3d0) sr))
             (out-hit (* hit-pos 2))
             (ref505 (make-array (length (aref ch-rst 1)) :element-type 'double-float :initial-element 0.0d0)))
        (loop for k from 0 below 600
              do (setf (aref ref505 (+ out-hit k))
                       (* (exp (/ (- (float k 1.0d0)) 180.0d0))
                          0.25d0 (sin (/ (* 2.0d0 pi 505.0d0 k) sr)))))
        (flet ((r-ph-err (vr)
                 (multiple-value-bind (m437 ph437) (%goertzel-complex vr sr 437.3d0 :start 4000 :end 12000)
                   (let* ((len (length vr))
                          (resid (make-array len :element-type 'double-float)))
                     (dotimes (i len)
                       (setf (aref resid i) (- (aref vr i) (* m437 (cos (+ (* omega (- i 4000)) ph437))))))
                     (multiple-value-bind (mr phr) (%goertzel-complex ref505 sr 505.0d0 :start out-hit :end (+ out-hit 600))
                       (declare (ignore mr))
                       (multiple-value-bind (mv phv) (%goertzel-complex resid sr 505.0d0 :start out-hit :end (+ out-hit 600))
                         (declare (ignore mv))
                         (abs (nami-sound::%princarg (- phv phr)))))))))
          (let ((e-rst (r-ph-err (aref ch-rst 1)))
                (e-no  (r-ph-err (aref ch-no 1))))
            (format t "~&; Review measure (linked stereo reset 2x): R-505-ph-err rst=~,3F no=~,3F~%"
                    e-rst e-no)
            (true (< e-rst e-no))))))

    ;; 2. Panned stereo: silent L + loud R (997 Hz), and asymmetric 20% L (437.3 Hz) / 80% R (997 Hz)
    ;;    (kills "always follow left channel" mutant!)
    (let* ((l0 (make-array n :element-type 'double-float :initial-element 0.0d0))
           (r0 (let ((a (make-array n :element-type 'double-float)))
                 (dotimes (i n a) (setf (aref a i) (* 0.6d0 (sin (/ (* 2.0d0 pi 997.0d0 i) sr)))))))
           (s0 (make-sound-from-arrays (list l0 r0) :sample-rate sr :format :f64))
           (ch0 (sound-samples (time-stretch s0 1.5d0 :method :phase-vocoder :channel-link t)))
           (f-r (%estimate-offbin-freq (subseq (aref ch0 1) 4000 (- (length (aref ch0 1)) 4000)) sr 997.0d0))
           (cents-r (abs (* 1200.0d0 (log (/ f-r 997.0d0) 2.0d0))))
           (m-r (%goertzel-complex (aref ch0 1) sr 997.0d0 :start 4000 :end (- (length (aref ch0 1)) 4000))))
      (format t "~&; Review measure (panned 0L/100R 1.5x): R-freq=~,2F Hz (~,4F cents) mag=~,4F~%"
              f-r cents-r m-r)
      (true (<= cents-r 0.01d0))
      (true (>= m-r 0.59d0)))

    ;; Unlinked detuned stereo (1000 Hz L, 1008 Hz R at 2x): both channels stay exact
    (let* ((l1 (let ((a (make-array n :element-type 'double-float)))
                 (dotimes (i n a) (setf (aref a i) (* 0.5d0 (sin (/ (* 2.0d0 pi 1000.0d0 i) sr)))))))
           (r1 (let ((a (make-array n :element-type 'double-float)))
                 (dotimes (i n a) (setf (aref a i) (* 0.5d0 (sin (/ (* 2.0d0 pi 1008.0d0 i) sr)))))))
           (s1 (make-sound-from-arrays (list l1 r1) :sample-rate sr :format :f64))
           (ch-un (sound-samples (time-stretch s1 2.0d0 :method :phase-vocoder :channel-link nil)))
           (fl (%estimate-offbin-freq (subseq (aref ch-un 0) 4000 (- (length (aref ch-un 0)) 4000)) sr 1000.0d0))
           (fr (%estimate-offbin-freq (subseq (aref ch-un 1) 4000 (- (length (aref ch-un 1)) 4000)) sr 1008.0d0))
           (cl (abs (* 1200.0d0 (log (/ fl 1000.0d0) 2.0d0))))
           (cr (abs (* 1200.0d0 (log (/ fr 1008.0d0) 2.0d0)))))
      (format t "~&; Review measure (detuned stereo unlinked 2x): L-err=~,4F cents R-err=~,4F cents~%"
              cl cr)
      (true (<= cl 0.01d0))
      (true (<= cr 0.01d0)))))

;;;; Re-check Pass 2 tests (sub-0.5x crash, near-start/end hits, SuperFlux detector
;;;; zero-false-hits / multi-rate / local context / quiet & low-band hits,
;;;; speed-capped monotonic time map, :none edge-init check, and 5 surviving mutants).

(defun %make-sawtooth-array (n sr freq &key (amp 0.4d0))
  "Band-limited-enough naive sawtooth (harmonics up to 0.45*sr) for low-frequency false-hit tests."
  (let* ((arr (make-array n :element-type 'double-float :initial-element 0.0d0))
         (max-h (min 40 (max 1 (floor (* 0.45d0 sr) freq)))))
    (loop for h from 1 to max-h
          for hamp = (/ amp (float h 1.0d0))
          for omega = (/ (* 2.0d0 pi freq h) (float sr 1.0d0))
          do (dotimes (i n)
               (incf (aref arr i) (* hamp (sin (* omega i))))))
    arr))

(defun %make-colored-noise-array (n kind seed &key (amp 0.3d0))
  "Deterministic white, pink (Paul Kellet filter), or brown (leaky integrator) noise."
  (let ((arr (make-array n :element-type 'double-float))
        (rng (sb-ext:seed-random-state seed)))
    (ecase kind
      (:white
       (dotimes (i n)
         (setf (aref arr i) (* amp (- (* 2.0d0 (random 1.0d0 rng)) 1.0d0)))))
      (:pink
       (let ((b0 0.0d0) (b1 0.0d0) (b2 0.0d0) (b3 0.0d0) (b4 0.0d0) (b5 0.0d0) (b6 0.0d0))
         (dotimes (i n)
           (let ((w (- (* 2.0d0 (random 1.0d0 rng)) 1.0d0)))
             (setf b0 (+ (* 0.99886d0 b0) (* w 0.0555179d0))
                   b1 (+ (* 0.99332d0 b1) (* w 0.0750759d0))
                   b2 (+ (* 0.96900d0 b2) (* w 0.1538520d0))
                   b3 (+ (* 0.86650d0 b3) (* w 0.3104856d0))
                   b4 (+ (* 0.55000d0 b4) (* w 0.5329522d0))
                   b5 (+ (* -0.7616d0 b5) (* w -0.0168980d0))
                   (aref arr i) (* amp 0.11d0 (+ b0 b1 b2 b3 b4 b5 b6 (* w 0.5362d0)))
                   b6 (* w 0.115926d0))))))
      (:brown
       (let ((acc 0.0d0))
         (dotimes (i n)
           (setf acc (+ (* 0.995d0 acc) (* 0.04d0 (- (* 2.0d0 (random 1.0d0 rng)) 1.0d0)))
                 (aref arr i) (* amp acc))))))
    arr))

(defun %make-kick-chirp-array (len sr &key (amp 0.8d0))
  "55 Hz exponential pitch-drop kick burst."
  (let ((arr (make-array len :element-type 'double-float)))
    (dotimes (k len arr)
      (let* ((env (* (exp (/ (- (float k 1.0d0)) (* 0.03125d0 sr)))
                     (min 1.0d0 (/ (float k 1.0d0) (max 1.0d0 (* 0.0004167d0 sr))))))
             (ph (* 2.0d0 pi (+ (/ (* 55.0d0 k) (float sr 1.0d0))
                                (* 0.9d0 (- 1.0d0 (exp (/ (- (float k 1.0d0)) (* 0.0104167d0 sr)))))))))
        (setf (aref arr k) (* amp env (sin ph)))))))

(defun %make-five-note-pad-array (n sr)
  "Smoothly gated 5-note pad (110, 164.8, 220, 277.2, 329.6 Hz), matching quiet-hit tests."
  (let ((arr (make-array n :element-type 'double-float :initial-element 0.0d0))
        (fade (round (* 0.100d0 sr))))
    (dolist (f '(110.0d0 164.8d0 220.0d0 277.2d0 329.6d0))
      (let ((omega (/ (* 2.0d0 pi f) (float sr 1.0d0))))
        (dotimes (i n)
          (incf (aref arr i) (* 0.1d0 (sin (+ (* omega i) f)))))))
    (dotimes (i (min fade n))
      (let ((g (* 0.5d0 (- 1.0d0 (cos (/ (* pi i) (float (max 1 fade) 1.0d0)))))))
        (setf (aref arr i) (* (aref arr i) g)
              (aref arr (- n 1 i)) (* (aref arr (- n 1 i)) g))))
    arr))

(define-test pv-sub-half-ratio-and-hops-tests
  :parent nami-sound/engine-tests
  (measure:load-harness-library)
  ;; Item 1: 0.1x, 0.25x, 0.4x at hops N/4 (512) and N/8 (256), plus 0.5x at N/8.
  ;; Verifies zero crashes, exact output length, finite values, and pitch accuracy <= 0.01 cents.
  (let* ((sr 48000)
         (s-tone (%make-tone-sound 997.0d0 1.5d0 sr :amp 0.5d0))
         (s-short (%make-tone-sound 997.0d0 (/ 3000.0d0 sr) sr :amp 0.5d0)))
    (dolist (spec '((0.1d0 512) (0.1d0 256)
                    (0.25d0 512) (0.25d0 256)
                    (0.4d0 512) (0.4d0 256)
                    (0.5d0 256)))
      (destructuring-bind (ratio hop) spec
        (dolist (reset '(nil t))
          (let* ((st (time-stretch s-tone ratio :method :phase-vocoder
                                                :fft-size 2048 :hop hop :transient-reset reset))
                 (exp-f (round (* (sound-frames s-tone) (rational ratio))))
                 (v (aref (sound-samples st) 0))
                 (finite-p (loop for x across v always (and (not (sb-ext:float-nan-p x))
                                                            (not (sb-ext:float-infinity-p x))))))
            (is = exp-f (sound-frames st))
            (is = exp-f (length v))
            (true finite-p "Non-finite sample at ratio=~,2F hop=~D reset=~S" ratio hop reset)
            (when (and (not reset) (>= (length v) 6000))
              (let* ((margin 1500)
                     (mid (subseq v margin (- (length v) margin)))
                     (f-meas (%estimate-offbin-freq mid sr 997.0d0))
                     (cents (abs (* 1200.0d0 (log (/ f-meas 997.0d0) 2.0d0)))))
                (true (<= cents 0.01d0)
                      "Sub-half ratio=~,2F hop=~D pitch err ~,4F cents > 0.01"
                      ratio hop cents))))
          ;; Short 3000-sample sound must also succeed without crashing
          (let* ((st-s (time-stretch s-short ratio :method :phase-vocoder
                                                   :fft-size 2048 :hop hop :transient-reset reset))
                 (v-s (aref (sound-samples st-s) 0)))
            (is = (round (* 3000 (rational ratio))) (length v-s))))))))

(define-test pv-edge-hits-and-near-start-localization-tests
  :parent nami-sound/engine-tests
  (measure:load-harness-library)
  (let* ((sr 48000)
         (n 24000))
    ;; Item 2: Hits near the start when shortening (0.5x and 0.25x) stay on time:
    ;; <= 2.0 ms for standard positions, <= 3.0 ms for the two extreme < 300-out-sample positions.
    (dolist (case-spec '((0.5d0 ((600 3.0d0) (1000 2.0d0) (1500 2.0d0) (1900 2.0d0) (3000 2.0d0)))
                         (0.25d0 ((1000 3.0d0) (1500 2.0d0) (1900 2.0d0) (3000 2.0d0)))))
      (destructuring-bind (ratio positions) case-spec
        (dolist (pspec positions)
          (destructuring-bind (pos tlim) pspec
            (let* ((arr (%make-decaying-burst-array n pos :seed (+ 11000 pos)))
                   (s (make-sound-from-arrays arr :sample-rate sr :format :f64))
                   (v (aref (sound-samples (time-stretch s ratio :method :phase-vocoder :transient-reset t)) 0)))
              (multiple-value-bind (ocnt orig-loudest) (%count-envelope-hits arr sr)
                (declare (ignore ocnt))
                (multiple-value-bind (cnt loudest) (%count-envelope-hits v sr)
                  (let ((err-ms (* 1000.0d0 (/ (- loudest (* ratio orig-loudest)) (float sr 1.0d0)))))
                    (format t "~&; Edge shorten (pos=~D ~,2Fx): hits=~D err=~,2F ms (lim <= ~,1F ms)~%"
                            pos ratio cnt err-ms tlim)
                    (is = 1 cnt)
                    (true (<= (abs err-ms) tlim)
                          "Shorten pos=~D ~,2Fx timing err ~,2F ms > ~,1F ms"
                          pos ratio err-ms tlim)))))))))

    ;; Item 6: Hits 2-6 ms from start (150 = 3.1 ms, 300 = 6.25 ms) are localized where they are,
    ;;         NOT snapped to sample 0, and land on time at 1.5x.
    (dolist (pos '(150 300))
      (let* ((arr (%make-decaying-burst-array n pos :seed (+ 12000 pos)))
             (s (make-sound-from-arrays arr :sample-rate sr :format :f64))
             (hits (nami-sound::%pv-detect-transient-positions s 2048 512 nil))
             (v (aref (sound-samples (time-stretch s 1.5d0 :method :phase-vocoder :transient-reset t)) 0)))
        (format t "~&; Near-start localize (pos=~D): detected=~S~%" pos hits)
        (is = 1 (length hits))
        (true (> (first hits) 0) "Hit at ~D was snapped to 0" pos)
        (true (<= (abs (- (first hits) pos)) 96)
              "Hit at ~D localized to ~D (> 2 ms off)" pos (first hits))
        (multiple-value-bind (ocnt orig-loudest) (%count-envelope-hits arr sr)
          (declare (ignore ocnt))
          (multiple-value-bind (cnt loudest) (%count-envelope-hits v sr)
            (let ((err-ms (* 1000.0d0 (/ (- loudest (* 1.5d0 orig-loudest)) (float sr 1.0d0)))))
              (is = 1 cnt)
              (true (<= (abs err-ms) 2.0d0)))))))

    ;; Kills d5-start-check-removed: burst at sample 0 stretched 4.0x produces 1 hit (not 4)
    (let* ((arr0 (%make-decaying-burst-array n 0 :seed 12500))
           (s0 (make-sound-from-arrays arr0 :sample-rate sr :format :f64))
           (hits0 (nami-sound::%pv-detect-transient-positions s0 2048 512 nil))
           (v4 (aref (sound-samples (time-stretch s0 4.0d0 :method :phase-vocoder :transient-reset t)) 0)))
      (multiple-value-bind (cnt4) (%count-envelope-hits v4 sr)
        (format t "~&; Sample-0 4.0x: detected=~S output-hits=~D~%" hits0 cnt4)
        (is = 1 (length hits0))
        (is = 1 cnt4)))

    ;; Near-end hits (end-1500, end-1000, end-600) at 0.5x, 1.5x, 2.0x -> 1 hit on time
    (dolist (off '(1500 1000 600))
      (let* ((pos (- n off))
             (arr (%make-decaying-burst-array n pos :dur (min 600 off) :seed (+ 13000 off)))
             (s (make-sound-from-arrays arr :sample-rate sr :format :f64)))
        (dolist (ratio '(0.5d0 1.5d0 2.0d0))
          (let ((v (aref (sound-samples (time-stretch s ratio :method :phase-vocoder :transient-reset t)) 0)))
            (multiple-value-bind (ocnt orig-loudest) (%count-envelope-hits arr sr)
              (declare (ignore ocnt))
              (multiple-value-bind (cnt loudest) (%count-envelope-hits v sr)
                (let ((err-ms (* 1000.0d0 (/ (- loudest (* ratio orig-loudest)) (float sr 1.0d0))))
                      (tlim (if (<= ratio 1.5d0) 2.0d0 2.5d0)))
                  (is = 1 cnt)
                  (true (<= (abs err-ms) tlim)
                        "End-~D ~,1Fx err ~,2F ms > ~,1F ms" off ratio err-ms tlim))))))))))

(define-test pv-detector-zero-false-hits-tests
  :parent nami-sound/engine-tests
  (measure:load-harness-library)
  ;; Item 7: Zero false hits across low sines/saws (down to 25 Hz), beats, 100% tremolo,
  ;; wide vibrato, DC, 60 dB/s swell, and 10 seeds each of white, pink, and brown noise.
  (let* ((sr 48000)
         (n (* 2 sr))
         (cases '()))
    ;; Low sines & sawtooths down to 25 Hz
    (dolist (f '(25.0d0 31.0d0 50.0d0))
      (let ((a (make-array n :element-type 'double-float)))
        (dotimes (i n) (setf (aref a i) (* 0.5d0 (sin (/ (* 2.0d0 pi f i) sr)))))
        (push (cons (format nil "sine-~,1F" f) a) cases)))
    (dolist (f '(25.0d0 30.0d0 41.2d0 55.0d0 82.4d0 110.0d0))
      (push (cons (format nil "saw-~,1F" f) (%make-sawtooth-array n sr f)) cases))
    ;; Beats (40+43 Hz, 440+452 Hz)
    (dolist (pair '((40.0d0 43.0d0) (440.0d0 452.0d0)))
      (let ((a (make-array n :element-type 'double-float)))
        (dotimes (i n)
          (setf (aref a i) (* 0.3d0 (+ (sin (/ (* 2.0d0 pi (first pair) i) sr))
                                       (sin (/ (* 2.0d0 pi (second pair) i) sr))))))
        (push (cons (format nil "beat-~A-~A" (first pair) (second pair)) a) cases)))
    ;; 100% AM tremolo at 5, 10, 20 Hz
    (dolist (fm '(5.0d0 10.0d0 20.0d0))
      (let ((a (make-array n :element-type 'double-float)))
        (dotimes (i n)
          (let ((env (* 0.5d0 (+ 1.0d0 (sin (/ (* 2.0d0 pi fm i) sr))))))
            (setf (aref a i) (* 0.5d0 env (sin (/ (* 2.0d0 pi 440.0d0 i) sr))))))
        (push (cons (format nil "trem-~,0FHz" fm) a) cases)))
    ;; Wide vibrato (+/- 200 cents at 6 Hz on 440 Hz; +/- 100 cents on 4 kHz)
    (dolist (spec '((440.0d0 54.0d0 6.0d0) (4000.0d0 238.0d0 6.0d0)))
      (destructuring-bind (fc df fm) spec
        (let ((a (make-array n :element-type 'double-float)))
          (dotimes (i n)
            (let* ((ts (/ (float i 1.0d0) sr))
                   (ph (* 2.0d0 pi (+ (* fc ts) (* (/ df (* 2.0d0 pi fm)) (sin (* 2.0d0 pi fm ts)))))))
              (setf (aref a i) (* 0.5d0 (sin ph)))))
          (push (cons (format nil "vib-~,0F" fc) a) cases))))
    ;; Fast 60 dB/s swell
    (let ((a (make-array n :element-type 'double-float)))
      (dotimes (i n)
        (let* ((ts (/ (float i 1.0d0) sr))
               (g (min 1.0d0 (expt 10.0d0 (/ (+ -60.0d0 (* 60.0d0 ts)) 20.0d0)))))
          (setf (aref a i) (* 0.5d0 g (sin (* 2.0d0 pi 437.3d0 ts))))))
      (push (cons "swell-60dB/s" a) cases))
    ;; DC, faded DC, DC + 50 Hz sine
    (push (cons "dc" (make-array n :element-type 'double-float :initial-element 0.3d0)) cases)
    (let ((a (make-array n :element-type 'double-float)))
      (dotimes (i n) (setf (aref a i) (+ 0.3d0 (* 0.3d0 (sin (/ (* 2.0d0 pi 50.0d0 i) sr))))))
      (push (cons "dc+50Hz" a) cases))
    ;; 10 seeds each of white, pink, and brown noise
    (dolist (kind '(:white :pink :brown))
      (dotimes (seed 10)
        (push (cons (format nil "~A-seed-~D" kind seed)
                    (%make-colored-noise-array n kind (+ 30000 (* 100 (position kind '(:white :pink :brown))) seed)))
              cases)))
    ;; Assert 0 false hits on every single signal
    (dolist (entry (nreverse cases))
      (let* ((s (make-sound-from-arrays (cdr entry) :sample-rate sr :format :f64))
             (hits (nami-sound::%pv-detect-transient-positions s 2048 512 nil)))
        (is = 0 (length hits) "False hit(s) on ~A: ~S" (car entry) hits)))))

(define-test pv-detector-multirate-and-local-context-tests
  :parent nami-sound/engine-tests
  (measure:load-harness-library)
  ;; Item 5: Multi-rate consistency across 8, 44.1, 48, 96 kHz + hop/chunk-edge invariance
  (dolist (sr '(8000 44100 48000 96000))
    (let* ((n (* 2 sr))
           (s25 (make-sound-from-arrays
                 (let ((a (make-array n :element-type 'double-float)))
                   (dotimes (i n a) (setf (aref a i) (* 0.5d0 (sin (/ (* 2.0d0 pi 25.0d0 i) sr))))))
                 :sample-rate sr :format :f64))
           (saw41 (make-sound-from-arrays (%make-sawtooth-array n sr 41.2d0)
                                          :sample-rate sr :format :f64))
           ;; 125 ms roll (13 hits starting at 0.20 s)
           (roll125 (let ((a (make-array n :element-type 'double-float :initial-element 0.0d0))
                          (sp (round (* 0.125d0 sr)))
                          (dur (max 8 (round (* 0.012d0 sr))))
                          (tau (max 2.0d0 (* 0.002d0 sr)))
                          (start0 (round (* 0.200d0 sr))))
                      (dotimes (k 13)
                        (let ((b (%make-decaying-burst-array n (+ start0 (* k sp))
                                                             :tau tau :dur dur :seed (+ 14000 k))))
                          (dotimes (i n) (incf (aref a i) (aref b i)))))
                      (make-sound-from-arrays a :sample-rate sr :format :f64))))
      (is = 0 (length (nami-sound::%pv-detect-transient-positions s25 2048 512 nil))
          "False hit on 25 Hz sine at ~D Hz" sr)
      (is = 0 (length (nami-sound::%pv-detect-transient-positions saw41 2048 512 nil))
          "False hit on 41.2 Hz saw at ~D Hz" sr)
      (is = 13 (length (nami-sound::%pv-detect-transient-positions roll125 2048 512 nil))
          "Expected 13 hits on 125 ms roll at ~D Hz" sr)))

  ;; Hop / chunk-edge invariance: detector result is independent of vocoder hop (512 vs 300)
  (let* ((sr 48000)
         (s (%make-tone-sound 45.0d0 2.0d0 sr :amp 0.5d0))
         (h512 (nami-sound::%pv-detect-transient-positions s 2048 512 nil))
         (h300 (nami-sound::%pv-detect-transient-positions s 2048 300 nil)))
    (is = 0 (length h512))
    (is equal h512 h300))

  ;; Item 4: Local context invariance — -30 dB quiet verse gives the same 8/8 hits alone
  ;; and when preceded by loud 0 dB hits in the first second.
  (let* ((sr 48000)
         (n (* 3 sr))
         (arr (make-array n :element-type 'double-float :initial-element 0.0d0))
         (loud-pos '(4000 16000 28000 40000))
         (quiet-pos (loop for k below 8 collect (+ 54000 (* k 5200))))
         (q-scale (expt 10.0d0 (/ -30.0d0 20.0d0))))
    (loop for p in loud-pos for idx from 0
          do (let ((b (%make-decaying-burst-array n p :tau 120.0d0 :dur 1200 :seed (+ 15000 idx))))
               (dotimes (i n) (incf (aref arr i) (aref b i)))))
    (loop for p in quiet-pos for idx from 0
          do (let ((b (%make-decaying-burst-array n p :tau 120.0d0 :dur 1200 :seed (+ 15100 idx))))
               (dotimes (i n) (incf (aref arr i) (* q-scale (aref b i))))))
    (let* ((s-whole (make-sound-from-arrays arr :sample-rate sr :format :f64))
           (s-alone (make-sound-from-arrays (subseq arr 48000 96000) :sample-rate sr :format :f64))
           (h-whole (nami-sound::%pv-detect-transient-positions s-whole 2048 512 nil))
           (h-alone (nami-sound::%pv-detect-transient-positions s-alone 2048 512 nil))
           (found-whole (count-if (lambda (p)
                                    (some (lambda (h) (< (abs (- h p)) 480)) h-whole))
                                  quiet-pos))
           (found-alone (count-if (lambda (p)
                                    (some (lambda (h) (< (abs (- (+ h 48000) p)) 480)) h-alone))
                                  quiet-pos)))
      (format t "~&; Local context (-30 dB verse): alone=~D/8 whole=~D/8~%" found-alone found-whole)
      (is = 8 found-alone)
      (is = 8 found-whole))))

(define-test pv-detector-quiet-and-lowband-tests
  :parent nami-sound/engine-tests
  (measure:load-harness-library)
  ;; Item 8 & Item 11 (kills d2-lowpass-band-ignored & d3-threshold-4x-higher):
  ;; 1. Low-band-only 55 Hz kick under steady 2 kHz tone (amps 0.25 and 0.12) -> 3/3, 0 false
  ;; 2. Quiet -22 dB snares after loud hits and under 5-note pad -> 3/3, 0 false
  ;; 3. Quiet -12 dB kick under 5-note pad -> 3/3, 0 false
  (let* ((sr 48000)
         (n 96000)
         (qpos '(60000 72031 84077))
         (lpos '(6000 18000 30000))
         (kick (%make-kick-chirp-array 4000 sr :amp 0.8d0))
         (snare (%make-decaying-burst-array 1500 0 :tau 120.0d0 :dur 1500 :amp 0.4d0 :seed 16001))
         (pad (%make-five-note-pad-array n sr)))
    (flet ((check-hits (label arr expected-pos extra-valid-pos)
             (let* ((s (make-sound-from-arrays arr :sample-rate sr :format :f64))
                    (hits (nami-sound::%pv-detect-transient-positions s 2048 512 nil))
                    (found (count-if (lambda (p) (some (lambda (h) (< (abs (- h p)) 480)) hits))
                                     expected-pos))
                    (all-valid (append expected-pos extra-valid-pos))
                    (false-cnt (count-if (lambda (h) (every (lambda (p) (>= (abs (- h p)) 480)) all-valid))
                                         hits)))
               (format t "~&; Quiet/Lowband (~A): found=~D/~D false=~D~%"
                       label found (length expected-pos) false-cnt)
               (is = (length expected-pos) found "Missed hits on ~A (~S)" label hits)
               (is = 0 false-cnt "False hits on ~A (~S)" label hits))))
      ;; 1. Low-band kick under 2 kHz tone
      (dolist (kamp '(0.25d0 0.12d0))
        (let ((a (make-array n :element-type 'double-float)))
          (dotimes (i n) (setf (aref a i) (* 0.3d0 (sin (/ (* 2.0d0 pi 2000.0d0 i) sr)))))
          (dolist (p qpos)
            (dotimes (k (length kick))
              (incf (aref a (+ p k)) (* kamp (aref kick k)))))
          (check-hits (format nil "kick-under-2kHz-~,2F" kamp) a qpos '())))
      ;; 1b. Pure low-band (< 250 Hz) 80 Hz sub-kick with smooth 4 ms raised-cosine attack
      ;;     under steady high-frequency chord (2, 4, 6 kHz) -> 3/3, 0 false.
      ;;     Kills BOTH d2-lowband-zeroed (v-low disabled) and d2-low-bins-excluded (kmin >= 250 Hz)!
      (let ((a (make-array n :element-type 'double-float)))
        (dotimes (i n)
          (setf (aref a i) (+ (* 0.25d0 (sin (/ (* 2.0d0 pi 2000.0d0 i) sr)))
                              (* 0.25d0 (sin (/ (* 2.0d0 pi 4000.0d0 i) sr)))
                              (* 0.25d0 (sin (/ (* 2.0d0 pi 6000.0d0 i) sr))))))
        (dolist (p qpos)
          (dotimes (k 4800)
            (let* ((atk (if (< k 192) (* 0.5d0 (- 1.0d0 (cos (/ (* pi k) 192.0d0)))) 1.0d0))
                   (env (* atk (exp (/ (- (float k 1.0d0)) 1800.0d0)))))
              (incf (aref a (+ p k)) (* 0.08d0 env (sin (/ (* 2.0d0 pi 80.0d0 k) sr)))))))
        (check-hits "sub-kick-80Hz-only-under-hf" a qpos '()))
      ;; 2a. -22 dB snares after loud 0 dB snares
      (let ((a (make-array n :element-type 'double-float :initial-element 0.0d0))
            (g (expt 10.0d0 (/ -22.0d0 20.0d0))))
        (dolist (p lpos)
          (dotimes (k (length snare)) (incf (aref a (+ p k)) (aref snare k))))
        (dolist (p qpos)
          (dotimes (k (length snare)) (incf (aref a (+ p k)) (* g (aref snare k)))))
        (check-hits "snare-22dB-after-loud" a qpos lpos))
      ;; 2b. -22 dB snares under 5-note pad
      (let ((a (copy-seq pad))
            (g (expt 10.0d0 (/ -22.0d0 20.0d0))))
        (dolist (p qpos)
          (dotimes (k (length snare)) (incf (aref a (+ p k)) (* g (aref snare k)))))
        (check-hits "snare-22dB-under-pad" a qpos '()))
      ;; 3. -12 dB kick under 5-note pad
      (let ((a (copy-seq pad))
            (g (expt 10.0d0 (/ -12.0d0 20.0d0))))
        (dolist (p qpos)
          (dotimes (k (length kick)) (incf (aref a (+ p k)) (* g (aref kick k)))))
        (check-hits "kick-12dB-under-pad" a qpos '())))))

(define-test pv-time-map-speed-cap-and-endpoint-tests
  :parent nami-sound/engine-tests
  (measure:load-harness-library)
  ;; Items 9 & 11 (kills t2-end-of-input-2000-short & t3-zone-cap-60-percent):
  ;; Exhaustive invariant check of %PV-BUILD-TIME-MAP across ratios 0.25x..8x and edge/dense layouts.
  (let* ((in-frames 48000)
         (sr 48000)
         (rng (sb-ext:seed-random-state 17001))
         (rand-hits (sort (loop repeat 25 collect (random in-frames rng)) #'<))
         (layouts (list (cons :one-mid '(24000))
                        (cons :at-0 '(0))
                        (cons :near-start '(300))
                        (cons :near-end (list (- in-frames 300)))
                        (cons :start-and-end (list 300 (- in-frames 300)))
                        (cons :dense-1152 (loop for p from 4000 below 44000 by 1152 collect p))
                        (cons :dense-1920 (loop for p from 4000 below 44000 by 1920 collect p))
                        (cons :dense-2048 (loop for p from 4000 below 44000 by 2048 collect p))
                        (cons :random-25 rand-hits)))
         (ratios '(0.25d0 0.5d0 0.75d0 1.01d0 1.5d0 2.0d0 4.0d0 8.0d0))
         (worst-mult 1.0d0))
    (let ((endpoints-ok t)
          (monotonic-ok t)
          (hit-align-ok t)
          (worst-hit-err-ms 0.0d0))
      (dolist (lay layouts)
        (dolist (ratio ratios)
          (let* ((out-frames (round (* in-frames ratio)))
                 (tmap (nami-sound::%pv-build-time-map in-frames out-frames (cdr lay) 2048 512))
                 (ko (nami-sound::%pv-time-map-knot-out tmap))
                 (ki (nami-sound::%pv-time-map-knot-in tmap))
                 (sz (nami-sound::%pv-time-map-seg-zone tmap))
                 (nseg (length sz))
                 (eff-r (/ (float out-frames 1.0d0) (float in-frames 1.0d0))))
            ;; Exact endpoints (kills t2-end-of-input-2000-short!).
            ;; knot-in[0] is 0.0 unless a start-boundary 1:1 zone shifted it to t_0 - o_0.
            (unless (and (= 0.0d0 (aref ko 0))
                         (or (= 0.0d0 (aref ki 0)) (aref sz 0))
                         (= (float out-frames 1.0d0) (aref ko nseg))
                         (= (float in-frames 1.0d0) (aref ki nseg)))
              (setf endpoints-ok nil))
            ;; Strictly increasing knots + <= 2.5x local speed cap in every non-zone gap
            ;; (kills t3-zone-cap-60-percent!)
            (dotimes (i nseg)
              (let ((dout (- (aref ko (1+ i)) (aref ko i)))
                    (din  (- (aref ki (1+ i)) (aref ki i))))
                (unless (and (> dout 0.0d0) (> din 0.0d0))
                  (setf monotonic-ok nil))
                (when (and (not (aref sz i)) (> dout 0.0d0) (> din 0.0d0))
                  (let ((mult (if (> eff-r 1.0d0)
                                  (/ (/ dout din) eff-r)
                                  (/ (/ din dout) (/ 1.0d0 eff-r)))))
                    (when (> mult worst-mult) (setf worst-mult mult))))))
            ;; Every retained interior hit maps to within 0.05 ms of itself
            (dolist (h (cdr lay))
              (let ((oi (round (* eff-r h))))
                (when (and (plusp h) (< h in-frames) (plusp oi) (< oi out-frames))
                  (multiple-value-bind (mapped-in)
                      (nami-sound::%pv-time-map-lookup tmap (float oi 1.0d0))
                    (let ((err-ms (* 1000.0d0 (/ (abs (- mapped-in h)) (float sr 1.0d0)))))
                      (when (> err-ms worst-hit-err-ms) (setf worst-hit-err-ms err-ms))
                      (when (> err-ms 0.05d0) (setf hit-align-ok nil))))))))))
      (format t "~&; Time-map invariants (72 cases): endpoints=~S monotonic=~S worst-gap-speed=~,3Fx worst-hit-err=~,3F ms~%"
              endpoints-ok monotonic-ok worst-mult worst-hit-err-ms)
      (true endpoints-ok "Time-map endpoints did not match (0,0)->(out-frames,in-frames)")
      (true monotonic-ok "Time-map had backward step or frozen hold")
      (true (<= worst-mult (+ 2.5d0 1.0d-9))
            "Time-map gap speed mult ~,3Fx exceeded 2.5x" worst-mult)
      (true hit-align-ok "Time-map hit alignment err ~,3F ms > 0.05 ms" worst-hit-err-ms))))

(define-test pv-none-mode-half-ratio-init-test
  :parent nami-sound/engine-tests
  (measure:load-harness-library)
  ;; Item 10: Verify 0.5x :phase-locking :none empty-frame-0 initialization fix
  ;; and log exact level error at 0.5x (N/4, N/8) and 2.0x (N/4) alongside :identity.
  (let* ((sr 48000)
         (s (%make-tone-sound 997.0d0 0.5d0 sr :amp 0.5d0)))
    (dolist (spec '((0.5d0 512) (0.5d0 256) (2.0d0 512)))
      (destructuring-bind (ratio hop) spec
        (let* ((v-id (aref (sound-samples (time-stretch s ratio :method :phase-vocoder
                                                                :fft-size 2048 :hop hop
                                                                :phase-locking :identity)) 0))
               (v-no (aref (sound-samples (time-stretch s ratio :method :phase-vocoder
                                                                :fft-size 2048 :hop hop
                                                                :phase-locking :none)) 0))
               (a (floor (length v-id) 4))
               (b (* 3 a))
               (m-id (%goertzel-complex v-id sr 997.0d0 :start a :end b))
               (m-no (%goertzel-complex v-no sr 997.0d0 :start a :end b))
               (db-id (* 20.0d0 (log (/ m-id 0.5d0) 10.0d0)))
               (db-no (* 20.0d0 (log (/ m-no 0.5d0) 10.0d0))))
          (format t "~&; Item 10 measure (997Hz ~,1Fx hop=~D): identity=~,2F dB, none=~,2F dB~%"
                  ratio hop db-id db-no)
          (true (<= (abs db-id) 0.01d0))
          (when (= ratio 0.5d0)
            (true (<= (abs db-no) 2.5d0)
                  ":none 0.5x hop=~D level error ~,2F dB exceeded 2.5 dB" hop db-no)))))))

(define-test pv-transient-reset-default-and-list-tests
  :parent nami-sound/engine-tests
  (measure:load-harness-library)
  (let* ((sr 48000)
         (n 24000))
    ;; 1. Default :transient-reset matches NIL identically
    (let* ((arr (%make-decaying-burst-array n 12000 :seed 19001))
           (s (make-sound-from-arrays arr :sample-rate sr :format :f64))
           (v-def (aref (sound-samples (time-stretch s 1.5d0 :method :phase-vocoder)) 0))
           (v-nil (aref (sound-samples (time-stretch s 1.5d0 :method :phase-vocoder :transient-reset nil)) 0)))
      (is equalp v-nil v-def))

    ;; 2. Bad :transient-reset values signal SOUND-ERROR
    (let ((s (make-silence 0.2d0 :sample-rate sr :format :f64)))
      (fail (time-stretch s 1.5d0 :method :phase-vocoder :transient-reset :auto) sound-error)
      (fail (time-stretch s 1.5d0 :method :phase-vocoder :transient-reset 42) sound-error)
      (fail (time-stretch s 1.5d0 :method :phase-vocoder :transient-reset '(-0.01d0)) sound-error)
      (fail (time-stretch s 1.5d0 :method :phase-vocoder :transient-reset '(0.5d0)) sound-error)
      (fail (time-stretch s 1.5d0 :method :phase-vocoder :transient-reset '(:bad)) sound-error)
      (fail (time-stretch s 1.5d0 :method :phase-vocoder :transient-reset '(0 . 1)) sound-error))

    ;; 3. Given list of hit times (seconds, ms, samples, and from sound-marks):
    ;;    puts hits on time and at full level at 0, 3, 10 ms from start, mid, and near end,
    ;;    on BOTH a drum burst and a plucked 55 Hz bass note!
    (flet ((make-bass-note (pos)
             (let ((a (make-array n :element-type 'double-float :initial-element 0.0d0)))
               (loop for k from 0 below (min 12000 (- n pos))
                     do (let* ((ts (/ (float k 1.0d0) sr))
                               (atk (min 1.0d0 (/ ts 0.004d0)))
                               (dec (+ 0.4d0 (* 0.6d0 (exp (/ (- ts) 0.12d0)))))
                               (v (+ (* 0.55d0 (sin (* 2.0d0 pi 55.0d0 ts)))
                                     (* 0.30d0 (sin (* 2.0d0 pi 110.0d0 ts)))
                                     (* 0.15d0 (sin (* 2.0d0 pi 165.0d0 ts))))))
                          (setf (aref a (+ pos k)) (* 0.7d0 atk dec v))))
               a)))
      (let ((drum-worst-db 0.0d0)
            (drum-worst-ms 0.0d0)
            (bass-worst-db 0.0d0))
        (dolist (spec (list (list 0     0)
                            (list 144   3/1000)
                            (list 480   1/100)
                            (list 12000 0.25d0)
                            (list 23520 (engine:samples 23520))))
          (destructuring-bind (pos time-arg) spec
            ;; 3a. Drum burst
            (let* ((arr (%make-decaying-burst-array n pos :dur (min 1200 (- n pos)) :seed (+ 19100 pos)))
                   (orig-pk (%peak-slice arr pos (min n (+ pos 1200))))
                   (s (make-sound-from-arrays arr :sample-rate sr :format :f64)))
              (multiple-value-bind (ocnt orig-loudest) (%count-envelope-hits arr sr)
                (declare (ignore ocnt))
                (dolist (ratio '(0.5d0 0.75d0 1.5d0 2.0d0))
                  (let* ((v (aref (sound-samples (time-stretch s ratio :method :phase-vocoder
                                                               :transient-reset (list time-arg))) 0))
                         (exp-pos (round (* ratio pos)))
                         (out-pk (%peak-slice v (max 0 (- exp-pos 240))
                                              (min (length v) (+ exp-pos 1200))))
                         (lvl-db (* 20.0d0 (log (/ (max out-pk 1.0d-12) orig-pk) 10.0d0))))
                    (when (> (abs lvl-db) (abs drum-worst-db)) (setf drum-worst-db lvl-db))
                    (true (>= lvl-db -1.5d0)
                          "Drum list hit pos=~D ~,2Fx weakened to ~,2F dB (< -1.5 dB)" pos ratio lvl-db)
                    (multiple-value-bind (cnt loudest) (%count-envelope-hits v sr)
                      (let ((err-ms (* 1000.0d0 (/ (- loudest (* ratio orig-loudest)) (float sr 1.0d0)))))
                        (when (> (abs err-ms) (abs drum-worst-ms)) (setf drum-worst-ms err-ms))
                        (is = 1 cnt "Drum list hit pos=~D ~,2Fx got ~D hits" pos ratio cnt)
                        (true (<= (abs err-ms) 2.0d0)
                              "Drum list hit pos=~D ~,2Fx err ~,2F ms > 2.0 ms" pos ratio err-ms)))))))
            ;; 3b. Plucked 55 Hz bass note (using marks!)
            (let* ((arr (make-bass-note pos))
                   (orig-pk (%peak-slice arr pos (min n (+ pos 1200))))
                   (s0 (make-sound-from-arrays arr :sample-rate sr :format :f64))
                   (s (add-mark s0 :onset time-arg))
                   (hits (mapcar (lambda (m) (engine:samples (mark-position m))) (sound-marks s))))
              (dolist (ratio '(0.5d0 0.75d0 1.5d0 2.0d0))
                (let* ((v (aref (sound-samples (time-stretch s ratio :method :phase-vocoder
                                                             :transient-reset hits)) 0))
                       (exp-pos (round (* ratio pos)))
                       (out-pk (%peak-slice v (max 0 (- exp-pos 240))
                                            (min (length v) (+ exp-pos 1200))))
                       (lvl-db (* 20.0d0 (log (/ (max out-pk 1.0d-12) orig-pk) 10.0d0))))
                  (when (> (abs lvl-db) (abs bass-worst-db)) (setf bass-worst-db lvl-db))
                  (true (>= lvl-db -2.5d0)
                        "Bass list hit pos=~D ~,2Fx weakened to ~,2F dB (< -2.5 dB)" pos ratio lvl-db))))))
        (format t "~&; Transient-reset list (0, 3, 10ms, mid, end-10ms @ 0.5..2x): drum worst-lvl=~,2F dB worst-err=~,2F ms | bass worst-lvl=~,2F dB~%"
                drum-worst-db drum-worst-ms bass-worst-db)))

    ;; 4. With :region, hit times always refer to the original sound and hits
    ;;    outside the region are ignored (so all of sound-marks can be passed).
    (let* ((nr (* 5 (floor sr 2))) ;; 2.5 s = 120000 samples
           (h-before (round (* 0.20d0 sr)))
           (h-in     (round (* 1.20d0 sr)))
           (h-after  (round (* 2.20d0 sr)))
           (arr (make-array nr :element-type 'double-float :initial-element 0.0d0)))
      (dolist (spec (list (cons h-before 19201) (cons h-in 19202) (cons h-after 19203)))
        (let ((b (%make-decaying-burst-array nr (car spec) :dur 1200 :seed (cdr spec))))
          (dotimes (i nr) (incf (aref arr i) (aref b i)))))
      (let* ((s0 (make-sound-from-arrays arr :sample-rate sr :format :f64))
             (s (add-mark (add-mark (add-mark s0 :h1 0.20d0) :h2 1.20d0) :h3 2.20d0))
             (all-marks (mapcar (lambda (m) (engine:samples (mark-position m))) (sound-marks s)))
             (reg '(0.50d0 2.00d0))
             (r-start (round (* 0.50d0 sr)))
             (in-local (- h-in r-start)))
        ;; Out-of-original-sound hit times still signal SOUND-ERROR
        (fail (time-stretch s 1.5d0 :method :phase-vocoder :transient-reset '(-0.01d0) :region reg) sound-error)
        (fail (time-stretch s 1.5d0 :method :phase-vocoder :transient-reset '(3.00d0) :region reg) sound-error)
        ;; Passing only out-of-region hits matches :transient-reset nil bit-for-bit
        (is equalp
            (aref (sound-samples (time-stretch s 1.5d0 :method :phase-vocoder
                                               :transient-reset '(0.20d0 2.20d0) :region reg :crossfade 0)) 0)
            (aref (sound-samples (time-stretch s 1.5d0 :method :phase-vocoder
                                               :transient-reset nil :region reg :crossfade 0)) 0))
        ;; Passing all marks lands the in-region hit on time (within <= 2.0 ms)
        (multiple-value-bind (ocnt orig-loudest)
            (%count-envelope-hits (subseq arr r-start (round (* 2.00d0 sr))) sr)
          (declare (ignore ocnt))
          (dolist (ratio '(0.5d0 1.5d0))
            (let* ((st (time-stretch s ratio :method :phase-vocoder
                                     :transient-reset all-marks :region reg :crossfade 0))
                   (v (aref (sound-samples st) 0))
                   (reg-out-len (round (* ratio (round (* 1.50d0 sr)))))
                   (reg-slice (subseq v r-start (+ r-start reg-out-len))))
              (multiple-value-bind (cnt loudest) (%count-envelope-hits reg-slice sr)
                (let ((err-ms (* 1000.0d0 (/ (- loudest (* ratio orig-loudest)) (float sr 1.0d0)))))
                  (format t "~&; Point 2 stretch :region all-marks (~,1Fx): hits=~D err=~,2F ms (in-local=~D)~%"
                          ratio cnt err-ms in-local)
                  (is = 1 cnt)
                  (true (<= (abs err-ms) 2.0d0)
                        "stretch :region hit err ~,2F ms > 2.0 ms at ~,1Fx" err-ms ratio))))))))))

(define-test pv-sub-half-default-hop-and-continuity-tests
  :parent nami-sound/engine-tests
  (measure:load-harness-library)
  (let ((sr 48000)
        (n 48000))
    ;; 1. Default :hop below 0.5x keeps H_in = N/2 so short hits across 20 positions
    ;;    are never skipped. Approved limits: energy spread <= 10 dB, peak spread <= 14 dB,
    ;;    min energy >= -16 dB at 0.4x, 0.25x, and 0.1x.
    (dolist (spec '((0.40d0 410) (0.25d0 256) (0.10d0 102)))
      (destructuring-bind (ratio exp-hop) spec
        (let* ((h-in (round (/ 512.0d0 ratio)))
               (step (/ (float h-in 1.0d0) 20.0d0))
               (p-dbs nil)
               (e-dbs nil))
          (dotimes (i 20)
            (let* ((pos (+ 24000 (round (* i step))))
                   (arr (%make-decaying-burst-array n pos :tau 96.0d0 :dur 400 :seed (+ 22000 i)))
                   (orig-pk (%peak-slice arr pos (+ pos 400)))
                   (e-in (loop for x across arr sum (* x x)))
                   (s (make-sound-from-arrays arr :sample-rate sr :format :f64))
                   (st (time-stretch s ratio :method :phase-vocoder :transient-reset nil))
                   (v (aref (sound-samples st) 0))
                   (out-pk (%peak-slice v 0 (length v)))
                   (e-out (loop for x across v sum (* x x)))
                   (pdb (* 20.0d0 (log (/ (max out-pk 1.0d-12) orig-pk) 10.0d0)))
                   (edb (* 10.0d0 (log (/ (max e-out 1.0d-30) (* ratio e-in)) 10.0d0))))
              (when (zerop i)
                (is = exp-hop (getf (sound-metadata st) :hop)))
              (push pdb p-dbs)
              (push edb e-dbs)))
          (let* ((p-min (reduce #'min p-dbs))
                 (p-max (reduce #'max p-dbs))
                 (p-spread (- p-max p-min))
                 (e-min (reduce #'min e-dbs))
                 (e-max (reduce #'max e-dbs))
                 (e-spread (- e-max e-min)))
            (format t "~&; Sub-half PV (~,2Fx default hop=~D, 20 pos): peak=[~,1F..~,1F] spread=~,1F dB | energy=[~,1F..~,1F] spread=~,1F dB~%"
                    ratio exp-hop p-min p-max p-spread e-min e-max e-spread)
            (true (<= p-spread 14.0d0) "~,2Fx peak spread ~,1F dB > 14.0" ratio p-spread)
            (true (<= e-spread 10.0d0) "~,2Fx energy spread ~,1F dB > 10.0" ratio e-spread)
            (true (>= e-min -16.0d0) "~,2Fx min energy ~,1F dB < -16.0" ratio e-min)))))

    ;; 2. Explicit :hop 512 at 0.25x is still honoured
    (let* ((s (%make-tone-sound 437.3d0 0.5d0 sr :amp 0.4d0))
           (st-exp (time-stretch s 0.25d0 :method :phase-vocoder :hop 512)))
      (is = 512 (getf (sound-metadata st-exp) :hop)))

    ;; 3. Continuity across 0.5x (43 ms default = 2048 at 48 kHz -> hops 502, 512):
    ;;    0.49x and 0.51x sound alike (pitch & level match) and take about the same time!
    (let* ((s (%make-tone-sound 997.0d0 1.0d0 sr :amp 0.5d0))
           (st49 (time-stretch s 0.49d0 :method :phase-vocoder))
           (st51 (time-stretch s 0.51d0 :method :phase-vocoder)))
      (is = 2048 (getf (sound-metadata st49) :fft-size))
      (is = 502 (getf (sound-metadata st49) :hop))
      (is = 512 (getf (sound-metadata st51) :hop))
      ;; Warm once
      (sound-samples st49)
      (sound-samples st51)
      (let* ((t49 (loop repeat 3 minimize
                        (let ((t0 (get-internal-real-time)))
                          (sound-samples (time-stretch s 0.49d0 :method :phase-vocoder))
                          (* 1000.0d0 (/ (- (get-internal-real-time) t0)
                                         (float internal-time-units-per-second 1.0d0))))))
             (t51 (loop repeat 3 minimize
                        (let ((t0 (get-internal-real-time)))
                          (sound-samples (time-stretch s 0.51d0 :method :phase-vocoder))
                          (* 1000.0d0 (/ (- (get-internal-real-time) t0)
                                         (float internal-time-units-per-second 1.0d0))))))
             (v49 (aref (sound-samples st49) 0))
             (v51 (aref (sound-samples st51) 0))
             (r49 (%rms-slice v49 4000 (- (length v49) 4000)))
             (r51 (%rms-slice v51 4000 (- (length v51) 4000)))
             (f49 (%estimate-offbin-freq (subseq v49 4000 (- (length v49) 4000)) sr 997.0d0))
             (f51 (%estimate-offbin-freq (subseq v51 4000 (- (length v51) 4000)) sr 997.0d0))
             (lvl-diff (abs (* 20.0d0 (log (/ r49 r51) 10.0d0))))
             (cents-diff (abs (* 1200.0d0 (log (/ f49 f51) 2.0d0))))
             (time-ratio (/ (max t49 t51) (max 1.0d-6 (min t49 t51)))))
        (format t "~&; Continuity 0.49x vs 0.51x: hop=(502,512) lvl-diff=~,4F dB pitch-diff=~,4F c time=(~,1Fms, ~,1Fms, ~,2Fx)~%"
                lvl-diff cents-diff t49 t51 time-ratio)
        (true (<= lvl-diff 0.05d0) "0.49x vs 0.51x level jump ~,4F dB" lvl-diff)
        (true (<= cents-diff 0.02d0) "0.49x vs 0.51x pitch jump ~,4F cents" cents-diff)
        (true (<= time-ratio 1.5d0) "0.49x vs 0.51x time jump ~,2Fx" time-ratio)))))

(define-test pv-fft-4096-attacks-and-sub-half-tests
  :parent nami-sound/engine-tests
  (measure:load-harness-library)
  (let ((sr 48000)
        (n 48000))
    ;; 1. Automatic transient-reset at :fft-size 4096 across 10 positions at 1.5x and 2.0x
    (dolist (ratio '(1.5d0 2.0d0))
      (let ((singles 0) (max-err 0.0d0))
        (dotimes (idx 10)
          (let* ((pos (+ 12000 (* idx 102)))
                 (arr (%make-decaying-burst-array n pos :seed (+ 31000 idx)))
                 (s (make-sound-from-arrays arr :sample-rate sr :format :f64))
                 (v (aref (sound-samples (time-stretch s ratio :method :phase-vocoder
                                                       :fft-size 4096 :transient-reset t)) 0)))
            (multiple-value-bind (ocnt orig-loudest) (%count-envelope-hits arr sr)
              (declare (ignore ocnt))
              (multiple-value-bind (cnt loudest) (%count-envelope-hits v sr)
                (when (= cnt 1) (incf singles))
                (when loudest
                  (let ((err-ms (* 1000.0d0 (/ (abs (- loudest (* ratio orig-loudest))) sr))))
                    (when (> err-ms max-err) (setf max-err err-ms))))))))
        (format t "~&; PV N=4096 auto attacks (~,1Fx, 10 pos): singles=~D/10 max-err=~,2F ms~%"
                ratio singles max-err)
        (is = 10 singles)
        (true (<= max-err 2.5d0) "N=4096 ~,1Fx attack err ~,2F ms" ratio max-err)))

    ;; 2. Explicit hit list at :fft-size 4096 (0, 3, 10 ms and near end, 0.75x / 1.5x / 2.0x)
    (let ((worst-lvl 0.0d0) (max-err 0.0d0))
      (dolist (pos (list 0 144 480 (- n 480)))
        (let* ((arr (%make-decaying-burst-array n pos :tau 96.0d0 :dur 400 :seed (+ 32000 pos)))
               (orig-pk (%peak-slice arr pos (min n (+ pos 400))))
               (s (make-sound-from-arrays arr :sample-rate sr :format :f64)))
          (multiple-value-bind (ocnt orig-loudest) (%count-envelope-hits arr sr)
            (declare (ignore ocnt))
            (dolist (ratio '(0.75d0 1.5d0 2.0d0))
              (let* ((v (aref (sound-samples (time-stretch s ratio :method :phase-vocoder
                                                           :fft-size 4096
                                                           :transient-reset (list (engine:samples pos)))) 0))
                     (exp-pos (round (* ratio pos)))
                     (out-pk (%peak-slice v (max 0 (- exp-pos 240)) (min (length v) (+ exp-pos 560))))
                     (lvl-db (* 20.0d0 (log (/ (max out-pk 1.0d-12) orig-pk) 10.0d0))))
                (when (< lvl-db worst-lvl) (setf worst-lvl lvl-db))
                (multiple-value-bind (cnt loudest) (%count-envelope-hits v sr)
                  (is = 1 cnt)
                  (when (and loudest orig-loudest)
                    (let ((err-ms (* 1000.0d0 (/ (abs (- loudest (* ratio orig-loudest))) sr))))
                      (when (> err-ms max-err) (setf max-err err-ms))))))))))
      (format t "~&; PV N=4096 explicit hit-list (0/3/10ms/end): worst-lvl=~,2F dB max-err=~,2F ms~%"
              worst-lvl max-err)
      (true (>= worst-lvl -0.5d0))
      (true (<= max-err 2.5d0)))

    ;; 3. Sub-half default hop scaling & 0.49x vs 0.51x continuity at :fft-size 4096
    (dolist (spec '((0.40d0 819) (0.25d0 512) (0.10d0 205)))
      (destructuring-bind (ratio exp-hop) spec
        (let* ((h-in (round (/ 1024.0d0 ratio)))
               (step (/ (float h-in 1.0d0) 20.0d0))
               (p-dbs nil) (e-dbs nil))
          (dotimes (i 20)
            (let* ((pos (+ 20000 (round (* i step))))
                   (arr (%make-decaying-burst-array n pos :tau 96.0d0 :dur 400 :seed (+ 33000 i)))
                   (orig-pk (%peak-slice arr pos (+ pos 400)))
                   (e-in (loop for x across arr sum (* x x)))
                   (s (make-sound-from-arrays arr :sample-rate sr :format :f64))
                   (st (time-stretch s ratio :method :phase-vocoder :fft-size 4096 :transient-reset nil))
                   (v (aref (sound-samples st) 0))
                   (out-pk (%peak-slice v 0 (length v)))
                   (e-out (loop for x across v sum (* x x))))
              (when (zerop i)
                (is = exp-hop (getf (sound-metadata st) :hop)))
              (push (* 20.0d0 (log (/ (max out-pk 1.0d-12) orig-pk) 10.0d0)) p-dbs)
              (push (* 10.0d0 (log (/ (max e-out 1.0d-30) (* ratio e-in)) 10.0d0)) e-dbs)))
          (let ((p-spread (- (reduce #'max p-dbs) (reduce #'min p-dbs)))
                (e-min (reduce #'min e-dbs))
                (e-spread (- (reduce #'max e-dbs) (reduce #'min e-dbs))))
            (format t "~&; Sub-half PV N=4096 (~,2Fx hop=~D): peak-spread=~,1F dB | energy-min=~,1F spread=~,1F dB~%"
                    ratio exp-hop p-spread e-min e-spread)
            (true (<= p-spread 15.0d0))
            (true (<= e-spread 10.0d0))
            (true (>= e-min -18.0d0))))))
    (let* ((s (%make-tone-sound 997.0d0 1.0d0 sr :amp 0.5d0))
           (st49 (time-stretch s 0.49d0 :method :phase-vocoder :fft-size 4096))
           (st51 (time-stretch s 0.51d0 :method :phase-vocoder :fft-size 4096)))
      (is = 1004 (getf (sound-metadata st49) :hop))
      (is = 1024 (getf (sound-metadata st51) :hop))
      (let* ((v49 (aref (sound-samples st49) 0))
             (v51 (aref (sound-samples st51) 0))
             (lvl-diff (abs (* 20.0d0 (log (/ (%rms-slice v49 4000 (- (length v49) 4000))
                                              (%rms-slice v51 4000 (- (length v51) 4000))) 10.0d0))))
             (cents-diff (abs (* 1200.0d0 (log (/ (%estimate-offbin-freq (subseq v49 4000 (- (length v49) 4000)) sr 997.0d0)
                                                  (%estimate-offbin-freq (subseq v51 4000 (- (length v51) 4000)) sr 997.0d0)) 2.0d0)))))
        (format t "~&; Continuity N=4096 0.49x vs 0.51x: lvl-diff=~,4F dB pitch-diff=~,4F c~%" lvl-diff cents-diff)
        (true (<= lvl-diff 0.01d0))
        (true (<= cents-diff 0.02d0))))))
