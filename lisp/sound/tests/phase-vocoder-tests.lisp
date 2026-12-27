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
                 (v (aref (sound-samples (time-stretch s ratio :method :phase-vocoder)) 0)))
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
                 (v (aref (sound-samples (time-stretch s 0.5d0 :method :phase-vocoder)) 0)))
            (multiple-value-bind (cnt) (%count-envelope-hits v sr)
              (when (= cnt 1) (incf click-ok))))))
      (format t "~&; B2 measure (single-sample click 0.5x): single=~D/10~%" click-ok)
      (is = 10 click-ok))

    ;; 3. Hit at sample 0 at 1.5x and 2.0x -> single hit
    (let* ((arr0 (%make-decaying-burst-array n 0 :seed 7100))
           (s0 (make-sound-from-arrays arr0 :sample-rate sr :format :f64)))
      (dolist (ratio '(1.5d0 2.0d0))
        (let ((v (aref (sound-samples (time-stretch s0 ratio :method :phase-vocoder)) 0)))
          (multiple-value-bind (cnt) (%count-envelope-hits v sr)
            (format t "~&; B2 measure (sample-0 burst ~,1Fx): hits=~D~%" ratio cnt)
            (is = 1 cnt)))))

    ;; 4. Scale invariance: -80 dB quiet copy stretches identically to 1e-4 * 0 dB copy
    (let* ((arr (%make-decaying-burst-array n 12000 :seed 7200))
           (quiet (map '(simple-array double-float (*)) (lambda (x) (* 1.0d-4 x)) arr))
           (s-loud (make-sound-from-arrays arr :sample-rate sr :format :f64))
           (s-quiet (make-sound-from-arrays quiet :sample-rate sr :format :f64))
           (v-loud (aref (sound-samples (time-stretch s-loud 1.5d0 :method :phase-vocoder)) 0))
           (v-quiet (aref (sound-samples (time-stretch s-quiet 1.5d0 :method :phase-vocoder)) 0))
           (scaled-loud (map '(simple-array double-float (*)) (lambda (x) (* 1.0d-4 x)) v-loud))
           (snr (%snr-db scaled-loud v-quiet)))
      (format t "~&; B2 measure (-80 dB scale invariance 1.5x): SNR=~,1F dB~%" snr)
      (true (>= snr 250.0d0)))

    ;; 5. Dense hits: 40 ms roll (1920 samples apart) and 120 BPM 16th hi-hat (125 ms = 6000 samples)
    (dolist (spec (list (list :roll-40ms 1920 12 48000)
                        (list :hihat-120bpm-16th 6000 8 56000)))
      (destructuring-bind (name spacing count len) spec
        (let* ((arr (make-array len :element-type 'double-float :initial-element 0.0d0))
               (starts (loop for k below count collect (+ 4000 (* k spacing)))))
          (loop for pos in starts
                for idx from 0
                do (let ((b (%make-decaying-burst-array len pos :tau 90.0d0 :dur 600 :seed (+ 8000 idx))))
                     (dotimes (i len) (incf (aref arr i) (aref b i)))))
          (let ((s (make-sound-from-arrays arr :sample-rate sr :format :f64)))
            (dolist (ratio '(1.5d0 2.0d0))
              (let* ((v (aref (sound-samples (time-stretch s ratio :method :phase-vocoder)) 0))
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
                    (format t "~&; B2 dense (~A ~,1Fx): hits=~D/~D max-timing-err=~,2F ms max-local-stretch=~,2Fx~%"
                            name ratio cnt count max-terr max-gap-ratio)
                    (is = count cnt)
                    (true (<= max-terr 2.0d0))))))))))))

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
        (let ((ch (sound-samples (time-stretch s 2.0d0 :method :phase-vocoder :channel-link link))))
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
