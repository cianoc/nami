(in-package #:nami-sound/engine-tests)

;;;; Engine/harness tests for S2a Task 3: BLUR-SPECTRUM and FREEZE-SPECTRUM.
;;;; Covers off-bin pitch preservation in blurred silent tails, steady-tone
;;;; level preservation, Parseval energy, checkpointed SPECTRAL-FRAME bit-exact
;;;; consistency and measured cold-replay cost, coherent vs seeded random
;;;; freeze, stereo IPD preservation, polymorphism, :region, chaining,
;;;; eval-async progress/cancellation, and time/memory scaling.

(define-test blur-spectrum-tail-pitch-level-and-checkpoints-tests
  :parent nami-sound/engine-tests
  (measure:load-harness-library)
  (let* ((sr 48000)
         (n sr))
    ;; 1. Steady off-bin 997.0 Hz tone blurred by 0.2 s:
    ;;    level stays at ~0 dB (no startup-edge phase cancellation) & exact pitch!
    (let* ((steady-s (%make-tone-sound 997.0d0 1.0d0 sr :amp 0.5d0))
           (orig-copy (copy-seq (aref (sound-samples steady-s) 0)))
           (blurred (blur-spectrum steady-s 0.2d0 :fft-size 2048 :hop 512))
           (vb (aref (sound-samples blurred) 0))
           (rms-mid (%rms-slice vb 16000 32000))
           (exp-rms (/ 0.5d0 (sqrt 2.0d0)))
           (level-db (* 20.0d0 (log (/ rms-mid exp-rms) 10.0d0)))
           (f-mid (%estimate-offbin-freq (subseq vb 16000 32000) sr 997.0d0))
           (cents-mid (abs (* 1200.0d0 (log (/ f-mid 997.0d0) 2.0d0)))))
      (format t "~&; Task 3 measure (blur steady 997Hz 0.2s): level=~,3F dB, pitch=~,3F Hz (~,4F cents)~%"
              level-db f-mid cents-mid)
      ;; Source immutability
      (is equalp orig-copy (aref (sound-samples steady-s) 0))
      (is = n (sound-frames blurred))
      ;; Approved Task 3 limits: |level| <= 0.05 dB, pitch <= 0.01 cents
      (true (<= (abs level-db) 0.05d0) "Steady blur level err ~,4F dB > 0.05" level-db)
      (true (<= cents-mid 0.01d0) "Steady blur pitch err ~,4F cents > 0.01" cents-mid)
      ;; 1b. Early level while a 0.5 s blur window is still filling (~0.1 s in):
      ;;     must divide by active frame count min(1+m, w), not full w (which drops ~4 dB).
      (let* ((b-long (blur-spectrum steady-s 0.5d0 :fft-size 2048 :hop 512))
             (vl (aref (sound-samples b-long) 0))
             (early-rms (%rms-slice vl 3500 6500))
             (early-db (* 20.0d0 (log (/ (max early-rms 1.0d-12) exp-rms) 10.0d0))))
        (format t "~&; Point 5 blur early window-fill (0.1s into 0.5s blur): ~,3@F dB~%" early-db)
        (true (>= early-db -2.5d0)
              "Blur early window-fill level ~,3F dB < -2.5 dB" early-db)))

    ;; 2. Sharp off-bin 997.0 Hz tone burst [0 .. 0.3 s] followed by silence [0.3 .. 1.0 s],
    ;;    blurred by 0.2 s:
    ;;    - Energy extends cleanly into the silent tail [0.35 .. 0.46 s]
    ;;    - Independent Goertzel pitch in the silent tail matches 997.0 Hz!
    ;;    - Parseval total energy ratio E_out / E_in is close to 1.0!
    (let* ((burst-arr (make-array n :element-type 'double-float :initial-element 0.0d0))
           (burst-end 14400)
           (fade 480))
      ;; Smooth 10 ms fade-in/out burst inside [2400 .. 16800) so boundary effects don't skew Parseval
      (loop for i from 2400 below (+ 2400 burst-end)
            for k = (- i 2400)
            do (let ((g (cond ((< k fade) (* 0.5d0 (- 1.0d0 (cos (/ (* pi k) fade)))))
                              ((> k (- burst-end fade))
                               (* 0.5d0 (- 1.0d0 (cos (/ (* pi (- burst-end 1 k)) fade)))))
                              (t 1.0d0))))
                 (setf (aref burst-arr i) (* 0.5d0 g (sin (/ (* 2.0d0 pi 997.0d0 i) sr))))))
      (let* ((s (make-sound-from-arrays burst-arr :sample-rate sr :format :f64))
             (b-snd (blur-spectrum s 0.2d0 :fft-size 2048 :hop 512))
             (b-sp  (blur-spectrum (analyse s :size 2048 :hop 512) 0.2d0))
             (b-res (resynthesise b-sp))
             (vb (aref (sound-samples b-snd) 0))
             (vr (aref (sound-samples b-res) 0))
             ;; Silent tail starts well after burst ends (16800 + 2048 = 18848 .. 24800)
             (orig-tail-rms (%rms-slice burst-arr 19000 24500))
             (blur-tail-rms (%rms-slice vb 19000 24500))
             (f-tail (%estimate-offbin-freq (subseq vb 19000 24500) sr 997.0d0))
             (cents-tail (abs (* 1200.0d0 (log (/ f-tail 997.0d0) 2.0d0))))
             (m-tail-997   (%goertzel-complex vb sr 997.0d0 :start 19000 :end 24500))
             (m-tail-bin43 (%goertzel-complex vb sr (* 43.0d0 (/ (float sr 1.0d0) 2048.0d0))
                                              :start 19000 :end 24500))
             (e-in  (loop for x across burst-arr sum (* x x)))
             (e-out (loop for x across vb sum (* x x)))
             (e-ratio (/ e-out e-in)))
        (format t "~&; Task 3 measure (blur burst 997Hz tail): orig-tail-rms=~,2E blur-tail-rms=~,4F tail-freq=~,3F Hz (~,4F cents) parseval-ratio=~,4F~%"
                orig-tail-rms blur-tail-rms f-tail cents-tail e-ratio)
        ;; Polymorphic sound vs spectral->resynthesise bit-identical
        (is equalp vb vr)
        ;; Source was silent in [19000..24500), blur extends real energy into tail
        (is = 0.0d0 orig-tail-rms)
        ;; Approved Task 3 limits: tail RMS >= 0.15, tail pitch <= 1.0 cents, Parseval [0.90, 1.15]
        (true (>= blur-tail-rms 0.15d0) "Blur tail RMS ~,4F < 0.15" blur-tail-rms)
        (true (<= cents-tail 1.0d0) "Blur tail pitch err ~,4F cents > 1.0" cents-tail)
        (true (and (>= e-ratio 0.90d0) (<= e-ratio 1.15d0))
              "Blur Parseval ratio ~,4F outside [0.90, 1.15]" e-ratio)
        (true (> m-tail-997 m-tail-bin43)
              "Silent-tail energy at 997 Hz (~,4F) did not beat bin-43 (~,4F)"
              m-tail-997 m-tail-bin43)))

    ;; 3. :region-scoped blur modifies only the region (outside samples bit-identical)
    (let* ((s (%make-tone-sound 437.3d0 0.5d0 sr :amp 0.5d0))
           (orig (aref (sound-samples s) 0))
           (reg (list (engine:samples 6000) (engine:samples 18000)))
           (br (blur-spectrum s 0.08d0 :fft-size 1024 :hop 256 :region reg :crossfade 0))
           (v (aref (sound-samples br) 0)))
      (is = (sound-frames s) (sound-frames br))
      (is = (aref orig 1000) (aref v 1000))
      (is = (aref orig 22000) (aref v 22000)))

    ;; 4. Stereo :channel-link T preserves exact 12-sample lag & mono-in-stereo identity
    (let* ((base (aref (sound-samples (%make-tone-sound 437.3d0 0.5d0 sr :amp 0.4d0)) 0))
           (len (length base))
           (delay 12)
           (r-del (make-array len :element-type 'double-float :initial-element 0.0d0)))
      (loop for i from delay below len do (setf (aref r-del i) (aref base (- i delay))))
      (let* ((s-mono2 (make-sound-from-arrays (list base (copy-seq base)) :sample-rate sr :format :f64))
             (ch-m (sound-samples (blur-spectrum s-mono2 0.1d0 :fft-size 2048 :hop 512 :channel-link t)))
             (s-del (make-sound-from-arrays (list base r-del) :sample-rate sr :format :f64))
             (ch-d (sound-samples (blur-spectrum s-del 0.1d0 :fft-size 2048 :hop 512 :channel-link t)))
             (lag (%cross-corr-lag (aref ch-d 0) (aref ch-d 1) 40 :start 6000 :end 18000)))
        (format t "~&; Task 3 measure (blur stereo 12-sample delay): lag=~D~%" lag)
        (is equalp (aref ch-m 0) (aref ch-m 1))
        (is = delay lag)))

    ;; 5. Checkpointed SPECTRAL-FRAME bit-for-bit equality & cold-replay cost measurement
    (let* ((s (%make-tone-sound 997.0d0 3.0d0 sr :amp 0.5d0))
           (sp (blur-spectrum (analyse s :size 2048 :hop 512) 0.15d0))
           (target-f 150)
           (next-blk-f 200)
           (nbins (spectral-bin-count sp)))
      ;; Cold jump to frame 150 (block 2, after clear-cache)
      (clear-cache)
      (let* ((t0 (get-internal-real-time))
             (cold (multiple-value-list (spectral-frame sp 0 target-f)))
             (t1 (get-internal-real-time))
             ;; Warm cache hit on frame 150
             (warm (multiple-value-list (spectral-frame sp 0 target-f)))
             (t2 (get-internal-real-time))
             ;; Jump to frame 200 (block 3 -> resumes from block 2 checkpoint, NOT frame 0!)
             (fwd  (multiple-value-list (spectral-frame sp 0 next-blk-f)))
             (t3 (get-internal-real-time))
             (cold-ms (* 1000.0d0 (/ (- t1 t0) (float internal-time-units-per-second 1.0d0))))
             (warm-ms (* 1000.0d0 (/ (- t2 t1) (float internal-time-units-per-second 1.0d0))))
             (fwd-ms  (* 1000.0d0 (/ (- t3 t2) (float internal-time-units-per-second 1.0d0)))))
        ;; Compare against fresh sequential stream from frame 0
        (let* ((stepper (nami-sound::%make-spectral-stream sp nil))
               (mv (vector (make-array nbins :element-type 'double-float)))
               (pv (vector (make-array nbins :element-type 'double-float)))
               (seq-m150 nil) (seq-p150 nil)
               (seq-m200 nil) (seq-p200 nil))
          (dotimes (f (1+ next-blk-f))
            (funcall stepper f mv pv)
            (when (= f target-f)
              (setf seq-m150 (copy-seq (aref mv 0))
                    seq-p150 (copy-seq (aref pv 0))))
            (when (= f next-blk-f)
              (setf seq-m200 (copy-seq (aref mv 0))
                    seq-p200 (copy-seq (aref pv 0)))))
          (let ((dm150 (loop for a across (first cold) for b across seq-m150 maximize (abs (- a b))))
                (dp150 (loop for a across (second cold) for b across seq-p150 maximize (abs (- a b))))
                (dm200 (loop for a across (first fwd)  for b across seq-m200 maximize (abs (- a b))))
                (dp200 (loop for a across (second fwd) for b across seq-p200 maximize (abs (- a b)))))
            (format t "~&; Task 3 measure (blur replay 3s): cold->f150=~,2F ms, warm f150=~,3F ms, ckpt-resume->f200=~,2F ms | bit-diff f150=(~,2E,~,2E) f200=(~,2E,~,2E)~%"
                    cold-ms warm-ms fwd-ms dm150 dp150 dm200 dp200)
            ;; Bit-for-bit identical between cold jump, warm hit, checkpoint resume, and sequential stream!
            (is equalp (first cold) (first warm))
            (is equalp (second cold) (second warm))
            (is = 0.0d0 dm150)
            (is = 0.0d0 dp150)
            (is = 0.0d0 dm200)
            (is = 0.0d0 dp200)
            ;; DC & Nyquist strictly real (0 or pi)
            (true (or (= (aref (second cold) 0) 0.0d0) (= (aref (second cold) 0) pi)))
            (true (or (= (aref (second cold) (1- nbins)) 0.0d0) (= (aref (second cold) (1- nbins)) pi)))))))))

(define-test freeze-spectrum-coherent-random-stereo-and-async-tests
  :parent nami-sound/engine-tests
  (measure:load-harness-library)
  (let* ((sr 48000)
         (n sr)
         ;; Two-section sound: [0..0.5s] = 437.3 Hz, [0.5..1.0s] = 1511.7 Hz
         (two-arr (make-array n :element-type 'double-float)))
    (dotimes (i (floor n 2))
      (setf (aref two-arr i) (* 0.5d0 (sin (/ (* 2.0d0 pi 437.3d0 i) sr)))))
    (loop for i from (floor n 2) below n
          do (setf (aref two-arr i) (* 0.5d0 (sin (/ (* 2.0d0 pi 1511.7d0 i) sr)))))
    (let* ((s-two (make-sound-from-arrays two-arr :sample-rate sr :format :f64))
           (orig-copy (copy-seq two-arr)))
      ;; 1. Coherent freeze at 0.25 s (437.3 Hz) and 0.75 s (1511.7 Hz) for 1.5 s:
      ;;    exact pitch and steady RMS across 8 slices!
      (dolist (spec '((0.25d0 437.3d0) (0.75d0 1511.7d0)))
        (destructuring-bind (at-sec expected-f) spec
          (let* ((fz-snd (freeze-spectrum s-two :at at-sec :duration 1.5d0 :fft-size 2048 :hop 512))
                 (fz-sp  (freeze-spectrum (analyse s-two :size 2048 :hop 512) :at at-sec :duration 1.5d0))
                 (fz-res (resynthesise fz-sp))
                 (v (aref (sound-samples fz-snd) 0))
                 (vr (aref (sound-samples fz-res) 0))
                 (slice-len 6000)
                 (worst-cents 0.0d0)
                 (min-rms most-positive-double-float)
                 (max-rms 0.0d0))
            (is = 72000 (sound-frames fz-snd))
            (is equalp v vr)
            (dotimes (sl 8)
              (let* ((a (+ 6000 (* sl slice-len)))
                     (b (+ a slice-len))
                     (r (%rms-slice v a b))
                     (fm (%estimate-offbin-freq (subseq v a b) sr expected-f))
                     (ce (abs (* 1200.0d0 (log (/ fm expected-f) 2.0d0)))))
                (when (> ce worst-cents) (setf worst-cents ce))
                (when (< r min-rms) (setf min-rms r))
                (when (> r max-rms) (setf max-rms r))))
            (let ((ripple (/ (- max-rms min-rms) (max 1.0d-12 max-rms))))
              (format t "~&; Task 3 measure (freeze coherent @ ~,2Fs ~,1FHz): worst-cents=~,4F rms=[~,4F..~,4F] ripple=~,2E~%"
                      at-sec expected-f worst-cents min-rms max-rms ripple)
              ;; Approved Task 3 limits: pitch <= 0.01 cents, RMS ripple <= 0.01
              (true (<= worst-cents 0.01d0) "Freeze ~,1FHz pitch err ~,4F cents > 0.01" expected-f worst-cents)
              (true (<= ripple 0.01d0) "Freeze ~,1FHz RMS ripple ~,4F > 0.01" expected-f ripple)))))

      ;; Source immutability
      (is equalp orig-copy (aref (sound-samples s-two) 0))

      ;; 2. Freeze at :at 0 (start edge) and with :span 0.05 s also stay pitch-accurate
      (let* ((fz0 (freeze-spectrum s-two :at 0 :duration 0.5d0 :span 0.05d0 :fft-size 2048 :hop 512))
             (v0 (aref (sound-samples fz0) 0))
             (f0 (%estimate-offbin-freq (subseq v0 4000 20000) sr 437.3d0))
             (c0 (abs (* 1200.0d0 (log (/ f0 437.3d0) 2.0d0)))))
        (format t "~&; Task 3 measure (freeze @ 0 span=50ms): freq=~,3F Hz (~,4F cents)~%" f0 c0)
        (true (<= c0 0.01d0)))

      ;; 3. :phase :random is deterministic by :seed, differs across seeds, and holds spectral peak
      (let* ((r1 (freeze-spectrum s-two :at 0.25d0 :duration 0.5d0 :phase :random :seed 42))
             (r2 (freeze-spectrum s-two :at 0.25d0 :duration 0.5d0 :phase :random :seed 42))
             (r3 (freeze-spectrum s-two :at 0.25d0 :duration 0.5d0 :phase :random :seed 99))
             (v1 (aref (sound-samples r1) 0))
             (v2 (aref (sound-samples r2) 0))
             (v3 (aref (sound-samples r3) 0))
             (m-target (%goertzel-complex v1 sr 437.3d0 :start 4000 :end 20000))
             (m-other  (%goertzel-complex v1 sr 1511.7d0 :start 4000 :end 20000)))
        (format t "~&; Task 3 measure (freeze random): mag@437.3=~,4F mag@1511.7=~,2E~%" m-target m-other)
        (is equalp v1 v2)
        (false (equalp v1 v3))
        ;; Approved Task 3 limit: random target/other >= 50x
        (true (>= m-target (* 50.0d0 (max m-other 1.0d-12)))
              "Freeze random target/other ratio ~,1Fx < 50"
              (/ m-target (max m-other 1.0d-12))))

      ;; 4. O(1) closed-form SPECTRAL-FRAME on a 10 s freeze (frame 500)
      (let* ((fsp (freeze-spectrum (analyse s-two :size 2048 :hop 512) :at 0.25d0 :duration 10.0d0))
             (nbins (spectral-bin-count fsp)))
        (clear-cache)
        (let* ((t0 (get-internal-real-time))
               (fr500 (multiple-value-list (spectral-frame fsp 0 500)))
               (t1 (get-internal-real-time))
               (ms (* 1000.0d0 (/ (- t1 t0) (float internal-time-units-per-second 1.0d0)))))
          (format t "~&; Task 3 measure (freeze O(1) cold frame 500 of 10s): ~,2F ms~%" ms)
          (is = nbins (length (first fr500)))
          (true (or (= (aref (second fr500) 0) 0.0d0) (= (aref (second fr500) 0) pi)))
          (true (or (= (aref (second fr500) (1- nbins)) 0.0d0) (= (aref (second fr500) (1- nbins)) pi)))))

      ;; 5. Stereo :channel-link T preserves 12-sample lag in BOTH :coherent and :random modes;
      ;;    :channel-link NIL with :random decorrelates channels.
      (let* ((base (aref (sound-samples (%make-tone-sound 437.3d0 0.5d0 sr :amp 0.4d0)) 0))
             (len (length base))
             (delay 12)
             (r-del (make-array len :element-type 'double-float :initial-element 0.0d0)))
        (loop for i from delay below len do (setf (aref r-del i) (aref base (- i delay))))
        (let* ((s-del (make-sound-from-arrays (list base r-del) :sample-rate sr :format :f64))
               (ch-coh (sound-samples (freeze-spectrum s-del :at 0.25d0 :duration 0.5d0
                                                             :phase :coherent :channel-link t)))
               (ch-rnd-link (sound-samples (freeze-spectrum s-del :at 0.25d0 :duration 0.5d0
                                                                  :phase :random :seed 7 :channel-link t)))
               (ch-rnd-un   (sound-samples (freeze-spectrum s-del :at 0.25d0 :duration 0.5d0
                                                                  :phase :random :seed 7 :channel-link nil)))
               (lag-coh (%cross-corr-lag (aref ch-coh 0) (aref ch-coh 1) 40 :start 4000 :end 20000))
               (lag-rnd (%cross-corr-lag (aref ch-rnd-link 0) (aref ch-rnd-link 1) 40 :start 4000 :end 20000)))
          (format t "~&; Task 3 measure (freeze stereo 12-sample delay): coherent-lag=~D random-linked-lag=~D~%"
                  lag-coh lag-rnd)
          (is = delay lag-coh)
          (is = delay lag-rnd)
          (false (equalp (aref ch-rnd-link 1) (aref ch-rnd-un 1)))))

      ;; 6. Spectral chain: analyse -> blur -> freeze -> blur -> resynthesise keeps pitch
      (let* ((chain (resynthesise
                     (blur-spectrum
                      (freeze-spectrum
                       (blur-spectrum (analyse s-two :size 2048 :hop 512) 0.05d0)
                       :at 0.25d0 :duration 0.6d0)
                      0.05d0)))
             (vc (aref (sound-samples chain) 0))
             (fc (%estimate-offbin-freq (subseq vc 6000 22000) sr 437.3d0))
             (cc (abs (* 1200.0d0 (log (/ fc 437.3d0) 2.0d0)))))
        (format t "~&; Task 3 measure (chain blur->freeze->blur): freq=~,3F Hz (~,4F cents)~%" fc cc)
        (is = 28800 (sound-frames chain))
        ;; Already-approved off-bin pitch tolerance <= 0.01 cents
        (true (<= cc 0.01d0)))

      ;; 7. :region freeze replaces only the region (changing length cleanly) & eval-async works
      (let* ((reg (list (engine:samples 12000) (engine:samples 24000)))
             (fz-reg (freeze-spectrum s-two :at 0.1d0 :duration 0.5d0 :region reg :crossfade 0))
             (fut (eval-async fz-reg))
             (res (await-sound fut))
             (vr (aref res 0)))
        (is = (+ 12000 24000 24000) (sound-frames fz-reg))
        (is = (+ 12000 24000 24000) (length vr))
        (is = (aref two-arr 1000) (aref vr 1000))
        (is = (aref two-arr 30000) (aref vr (+ 30000 12000))))

      ;; 7b. Mid-run progress & cancellation on blur-spectrum
      (let ((saw-p nil)
            (should-cancel nil)
            (b-can (blur-spectrum s-two 0.2d0 :fft-size 2048 :hop 512)))
        (fail (nami-sound::pull-frames b-can 0 (sound-frames b-can)
                                       :progress-fn (lambda (p)
                                                      (when (> p 0.2d0)
                                                        (setf saw-p t should-cancel t)))
                                       :cancel-check-fn (lambda () should-cancel))
              sound-cancelled)
        (true saw-p))

      ;; 8. Empty & zero-duration edge cases
      (let ((empty (make-silence (engine:samples 0) :sample-rate sr :format :f64)))
        (is = 0 (sound-frames (blur-spectrum empty 0.1d0 :fft-size 64 :hop 16)))
        (is = 0 (sound-frames (freeze-spectrum empty :at 0 :duration 0 :fft-size 64 :hop 16)))
        (is = 0 (sound-frames (freeze-spectrum s-two :at 0 :duration 0 :fft-size 64 :hop 16)))
        (let ((fz-empty (freeze-spectrum empty :at 0 :duration 0.05d0 :fft-size 64 :hop 16)))
          (is = 2400 (sound-frames fz-empty))
          (is = 0.0d0 (%peak-slice (aref (sound-samples fz-empty) 0) 0 2400)))))))

(defun %measure-op-memory-on-sound (s op-fn)
  "Measures (VALUES AFTER-OVERHEAD MID-OVERHEAD) for OP-FN applied to an
already-live 2ch :F32 sound S using a joined worker thread. Supports both
:WHOLE-BUFFER sounds (pull [0, 1) to materialize once) and :LOCAL chunked sounds
(pull [0, OUT-N) so every chunk runs while only cache entries persist afterwards)."
  (clear-cache)
  (sb-ext:gc :full t)
  (let* ((before (sb-kernel:dynamic-usage))
         (cache-before (getf (cache-stats) :bytes))
         (st (funcall op-fn s))
         (out-n (sound-frames st))
         (whole-p (eq (nami-sound::sound-op-kind st) :whole-buffer))
         (pull-end (if whole-p 1 out-n))
         (mid-overhead
           (bt2:join-thread
            (bt2:make-thread
             (lambda ()
               (let ((mid-sampled nil)
                     (mo 0))
                 (nami-sound::pull-frames
                  st 0 pull-end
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
           (retained-out-bytes (if whole-p (* 2 out-n 4) 0))
           (after-overhead (- (- after before) retained-out-bytes cache-after-delta)))
      (assert (and (plusp (sound-frames s))
                   (plusp (sound-frames st))))
      (values after-overhead mid-overhead))))

(define-test blur-and-freeze-time-memory-scaling-tests
  :parent nami-sound/engine-tests
  (measure:load-harness-library)
  ;; Measure T(4s)/T(1s) (fastest of 5 runs, stereo) and after-run / mid-run heap overhead
  ;; using the same protocol as Task 1 & Task 2.
  (dolist (spec (list (cons :blur   (lambda (s) (blur-spectrum s 0.15d0 :fft-size 2048 :hop 512)))
                      (cons :freeze (lambda (s) (freeze-spectrum s :at 0.25d0 :duration (sound-duration s)
                                                                   :fft-size 2048 :hop 512)))))
    (destructuring-bind (name . fn) spec
      (let* ((s1 (%make-offbin-f32-sound 48000 48000))
             (s4 (%make-offbin-f32-sound 192000 48000))
             (t1 (loop repeat 5
                       minimize (let ((t0 (get-internal-real-time)))
                                  (sound-samples (funcall fn s1))
                                  (* 1000.0d0 (/ (- (get-internal-real-time) t0)
                                                 (float internal-time-units-per-second 1.0d0))))))
             (t4 (loop repeat 5
                       minimize (let ((t0 (get-internal-real-time)))
                                  (sound-samples (funcall fn s4))
                                  (* 1000.0d0 (/ (- (get-internal-real-time) t0)
                                                 (float internal-time-units-per-second 1.0d0))))))
             (ratio (/ t4 (max 1.0d-6 t1))))
        (clear-cache)
        (let ((m1-s (bt2:join-thread (bt2:make-thread (lambda () (%make-offbin-f32-sound 48000 48000)))))
              (m4-s (bt2:join-thread (bt2:make-thread (lambda () (%make-offbin-f32-sound 192000 48000))))))
          ;; Warm once so any one-time caches/tables are settled before measuring
          (funcall fn m1-s)
          (multiple-value-bind (after1 mid1) (%measure-op-memory-on-sound m1-s fn)
            (multiple-value-bind (after4 mid4) (%measure-op-memory-on-sound m4-s fn)
              (let ((mid-growth (- mid4 mid1)))
                (format t "~&; Task 3 scaling (~A stereo): 1s=~,1Fms 4s=~,1Fms ratio=~,2Fx | 1s after=~D mid=~D | 4s after=~D mid=~D | mid-growth=~D B~%"
                        name t1 t4 ratio after1 mid1 after4 mid4 mid-growth)
                (true (<= ratio 8.0d0) "~A time scaling ratio ~,2Fx > 8.0" name ratio)
                (true (<= after4 (* 256 1024)) "~A after-run overhead ~D > 256 KB" name after4)
                (true (<= mid-growth (* 1024 1024)) "~A mid-run growth ~D > 1 MB" name mid-growth)))))))))

;;;; ============================================================================
;;;; Post-listening-check regression tests for BLUR-SPECTRUM and FREEZE-SPECTRUM:
;;;; 1. Blur click & short noise burst: no repetition at hop rate in envelope
;;;; 2. Blur steady white noise: no steady tones in long-window DFT
;;;; 3. Freeze gliding voice-like harmonics: steady envelope over 3 seconds
;;;; 4. Freeze & blur held note + white noise: note stays steady, noise stays noise
;;;; 5. Blur & freeze low note (113.7 Hz) and 3-note chord: level and pitch of each
;;;; ============================================================================

(defun %bf-seeded-noise (n seed &optional (rms 0.15d0))
  "Deterministic seeded Gaussian-like noise (sum of 4 uniforms) with exact RMS."
  (let ((arr (make-array n :element-type 'double-float :initial-element 0.0d0))
        (st (logand seed #xFFFFFFFFFFFFFFFF))
        (sum2 0.0d0))
    (flet ((u ()
             (setf st (logand (+ (* st 6364136223846793005) 1442695040888963407)
                              #xFFFFFFFFFFFFFFFF))
             (- (* 2.0d0 (/ (float (ash st -11) 1.0d0) (float (ash 1 53) 1.0d0))) 1.0d0)))
      (dotimes (i n)
        (let ((v (* 0.5d0 (+ (u) (u) (u) (u)))))
          (setf (aref arr i) v)
          (incf sum2 (* v v)))))
    (let ((scale (/ rms (max 1.0d-12 (sqrt (/ sum2 (float (max 1 n) 1.0d0)))))))
      (dotimes (i n arr)
        (setf (aref arr i) (* (aref arr i) scale))))))

(defun %bf-envelope-hop-peak-ratio (vec sr hop &key (start 0) (end (length vec))
                                                    (win 128) (step 32))
  "Computes the short-time RMS envelope over [START, END) and returns
(VALUES HOP-RATIO HOP-MAG MED-MAG) measuring whether the envelope repeats at
the STFT hop rate SR/HOP relative to surrounding envelope frequencies."
  (let* ((len (- end start))
         (nb (max 8 (floor (max 0 (- len win)) step)))
         (env (make-array nb :element-type 'double-float :initial-element 0.0d0))
         (mean 0.0d0))
    (dotimes (b nb)
      (let* ((a (+ start (* b step)))
             (r (%rms-slice vec a (+ a win))))
        (setf (aref env b) r)
        (incf mean r)))
    (setf mean (/ mean (float nb 1.0d0)))
    (dotimes (b nb) (decf (aref env b) mean))
    ;; Independent direct Goertzel magnitude of envelope at hop-rate and surrounding freqs
    (let* ((fs-env (/ (float sr 1.0d0) (float step 1.0d0)))
           (f-hop (/ (float sr 1.0d0) (float hop 1.0d0)))
           (hop-mag (%goertzel-complex env fs-env f-hop :start 0 :end nb))
           (bg-mags (loop for f from 25.0d0 to 350.0d0 by 5.0d0
                          unless (or (< (abs (- f f-hop)) 12.0d0)
                                     (< (abs (- f (* 2.0d0 f-hop))) 12.0d0)
                                     (< (abs (- f (* 3.0d0 f-hop))) 12.0d0))
                            collect (%goertzel-complex env fs-env f :start 0 :end nb)))
           (sorted (sort (copy-list bg-mags) #'<))
           (med (nth (floor (length sorted) 2) sorted)))
      (values (/ hop-mag (max med 1.0d-12)) hop-mag med))))

(defun %bf-long-dft-tonality-crest (vec sr &key (start 0) (fft-len 65536)
                                                (f-min 100.0d0) (f-max 20000.0d0)
                                                (exclude-lo 0.0d0) (exclude-hi 0.0d0))
  "Measures (VALUES MAX-TO-MEAN-POWER BAND-RMS) in a long Hann-windowed DFT of
VEC[START..START+FFT-LEN) over [F-MIN, F-MAX] excluding [EXCLUDE-LO, EXCLUDE-HI].
Pure noise has max/mean power ~11..15; any spurious steady tone spikes to >> 50."
  (let* ((win (measure:window :hann fft-len))
         (buf (make-array fft-len :element-type 'double-float :initial-element 0.0d0))
         (nbins (1+ (floor fft-len 2)))
         (re (make-array nbins :element-type 'double-float))
         (im (make-array nbins :element-type 'double-float))
         (df (/ (float sr 1.0d0) (float fft-len 1.0d0)))
         (sum-p 0.0d0)
         (max-p 0.0d0)
         (cnt 0)
         (w2-sum (loop for x across win sum (* x x))))
    (dotimes (i fft-len)
      (setf (aref buf i) (* (aref vec (+ start i)) (aref win i))))
    (measure:fft-real buf re im)
    (loop for k from 1 below (1- nbins)
          for f = (* k df)
          when (and (>= f f-min) (<= f f-max)
                    (not (and (> exclude-hi exclude-lo)
                              (>= f exclude-lo) (<= f exclude-hi))))
            do (let ((p (+ (* (aref re k) (aref re k))
                           (* (aref im k) (aref im k)))))
                 (incf sum-p p)
                 (incf cnt)
                 (when (> p max-p) (setf max-p p))))
    (let* ((mean-p (/ sum-p (float (max 1 cnt) 1.0d0)))
           ;; Parseval band RMS: sum of one-sided powers * 2 / (fft-len * w2-sum)
           (band-rms (sqrt (/ (* 2.0d0 sum-p) (* (float fft-len 1.0d0) w2-sum)))))
      (values (/ max-p (max mean-p 1.0d-30)) band-rms))))

(define-test blur-click-and-noise-burst-no-hop-repetition-tests
  :parent nami-sound/engine-tests
  (measure:load-harness-library)
  (let* ((sr 48000)
         (n sr)
         (click-arr (make-array n :element-type 'double-float :initial-element 0.0d0))
         (burst-arr (make-array n :element-type 'double-float :initial-element 0.0d0))
         (bn (%bf-seeded-noise 384 101 0.35d0)))
    (setf (aref click-arr 12000) 0.9d0)
    (dotimes (i 384)
      (let ((w (* 0.5d0 (- 1.0d0 (cos (/ (* 2.0d0 pi i) 383.0d0))))))
        (setf (aref burst-arr (+ 12000 i)) (* w (aref bn i)))))
    (dolist (spec (list (cons :click click-arr) (cons :noise-burst burst-arr)))
      (destructuring-bind (tag . arr) spec
        (let* ((s (make-sound-from-arrays arr :sample-rate sr :format :f64))
               (b (blur-spectrum s 0.2d0 :fft-size 2048 :hop 512))
               (vb (aref (sound-samples b) 0)))
          (multiple-value-bind (hop-ratio hop-mag med-mag)
              (%bf-envelope-hop-peak-ratio vb sr 512 :start 12500 :end 21500)
            (format t "~&; Task 3 fix measure (blur ~A 0.2s): hop-rate-ratio=~,2Fx (hop=~,4F med=~,4F)~%"
                    tag hop-ratio hop-mag med-mag)
            (true (< hop-ratio 5.0d0)
                  "Blur ~A repeats at hop rate: ratio=~,2Fx >= 5.0" tag hop-ratio)))))))

(define-test blur-white-noise-no-steady-tones-tests
  :parent nami-sound/engine-tests
  (measure:load-harness-library)
  (let* ((sr 48000)
         (n (* 2 sr))
         (arr (%bf-seeded-noise n 202 0.15d0))
         (s (make-sound-from-arrays arr :sample-rate sr :format :f64))
         (b (blur-spectrum s 0.2d0 :fft-size 2048 :hop 512))
         (vb (aref (sound-samples b) 0)))
    (multiple-value-bind (crest-in rms-in) (%bf-long-dft-tonality-crest arr sr :start 16384)
      (multiple-value-bind (crest-out rms-out) (%bf-long-dft-tonality-crest vb sr :start 16384)
        (let ((lvl-db (* 20.0d0 (log (/ (max rms-out 1.0d-12) (max rms-in 1.0d-12)) 10.0d0))))
          (format t "~&; Task 3 fix measure (blur white noise 0.2s): crest-in=~,1Fx crest-out=~,1Fx lvl=~,2F dB~%"
                  crest-in crest-out lvl-db)
          (true (< crest-out 25.0d0)
                "Blurred white noise grew steady tones: crest=~,1Fx >= 25" crest-out)
          (true (<= (abs lvl-db) 0.5d0)
                "Blurred white noise level drifted: ~,2F dB" lvl-db))))))

(define-test freeze-gliding-voice-steady-envelope-tests
  :parent nami-sound/engine-tests
  (measure:load-harness-library)
  ;; Voice-like sound: 10 formant-weighted harmonics gliding by several percent
  ;; (180 -> 208.8 Hz over 1 s, ~4% over 0.25 s). With peak-region frequency
  ;; tying, the frozen 3 s envelope (50 ms Hann-windowed RMS) stays steady instead
  ;; of beating as sidebins drift apart.
  (let* ((sr 48000)
         (n sr)
         (arr (make-array n :element-type 'double-float :initial-element 0.0d0))
         (ph 0.0d0))
    (dotimes (i n)
      (let* ((tsec (/ (float i 1.0d0) (float sr 1.0d0)))
             (f0 (+ 180.0d0 (* 28.8d0 tsec)))
             (val 0.0d0))
        (incf ph (/ (* 2.0d0 pi f0) (float sr 1.0d0)))
        (loop for h from 1 to 10
              for hf = (* h f0)
              ;; Simple vowel formant emphasis around 600 Hz and 1400 Hz
              for form = (+ 0.35d0
                            (* 0.8d0 (exp (- (expt (/ (- hf 600.0d0) 220.0d0) 2))))
                            (* 0.45d0 (exp (- (expt (/ (- hf 1400.0d0) 320.0d0) 2)))))
              do (incf val (* (/ form (float h 1.0d0)) (sin (* h ph)))))
        (setf (aref arr i) (* 0.22d0 val))))
    (let* ((s (make-sound-from-arrays arr :sample-rate sr :format :f64))
           (fz (freeze-spectrum s :at 0.5d0 :duration 3.0d0 :phase :coherent :fft-size 2048 :hop 512))
           (vf (aref (sound-samples fz) 0))
           ;; 50 ms Hann-windowed RMS every 10 ms across interior of 3 s freeze
           (win-n 2400)
           (win (measure:window :hann win-n))
           (w2sum (loop for w across win sum (* w w)))
           (envs (loop for a from 4800 below (- (length vf) 4800 win-n) by 480
                       collect (sqrt (/ (loop for k below win-n
                                              for x = (aref vf (+ a k))
                                              for w = (aref win k)
                                              sum (* w w x x))
                                        w2sum))))
           (mn (reduce #'min envs))
           (mx (reduce #'max envs))
           (mean (/ (reduce #'+ envs) (float (length envs) 1.0d0)))
           (ripple (/ (- mx mn) (max mean 1.0d-12))))
      (format t "~&; Task 3 fix measure (freeze 3s gliding voice, 50ms Hann RMS): min=~,4F max=~,4F ripple=~,4F~%"
              mn mx ripple)
      (true (< ripple 0.03d0)
            "Frozen gliding voice envelope pulses/beats: ripple=~,4F >= 0.03" ripple))))

(define-test blur-and-freeze-note-plus-noise-tests
  :parent nami-sound/engine-tests
  (measure:load-harness-library)
  (let* ((sr 48000)
         (n (* 2 sr))
         (noise (%bf-seeded-noise n 303 0.10d0))
         (arr (make-array n :element-type 'double-float)))
    (dotimes (i n)
      (setf (aref arr i) (+ (* 0.40d0 (sin (/ (* 2.0d0 pi 997.0d0 i) sr)))
                            (aref noise i))))
    (let* ((s (make-sound-from-arrays arr :sample-rate sr :format :f64))
           (bl (blur-spectrum s 0.2d0 :fft-size 2048 :hop 512))
           (fz (freeze-spectrum s :at 0.8d0 :duration 2.0d0 :phase :coherent :fft-size 2048 :hop 512)))
      (multiple-value-bind (crest-in nrms-in)
          (%bf-long-dft-tonality-crest arr sr :start 16384 :exclude-lo 900.0d0 :exclude-hi 1100.0d0)
        (dolist (spec (list (cons :blur (aref (sound-samples bl) 0))
                            (cons :freeze (aref (sound-samples fz) 0))))
          (destructuring-bind (tag . v) spec
            ;; 1. Note stays steady: Goertzel amplitude across 8 slices + exact pitch
            (let* ((amps (loop for k below 8
                               for a = (+ 16000 (* k 8000))
                               collect (%goertzel-complex v sr 997.0d0 :start a :end (+ a 8000))))
                   (amin (reduce #'min amps))
                   (amax (reduce #'max amps))
                   (amean (/ (reduce #'+ amps) 8.0d0))
                   (aripple (/ (- amax amin) (max amean 1.0d-12)))
                   (f-est (%estimate-offbin-freq (subseq v 20000 70000) sr 997.0d0))
                   (cents (abs (* 1200.0d0 (log (/ f-est 997.0d0) 2.0d0)))))
              (multiple-value-bind (crest-out nrms-out)
                  (%bf-long-dft-tonality-crest v sr :start 16384 :exclude-lo 900.0d0 :exclude-hi 1100.0d0)
                (let ((nlvl-db (* 20.0d0 (log (/ (max nrms-out 1.0d-12) (max nrms-in 1.0d-12)) 10.0d0))))
                  (format t "~&; Task 3 fix measure (~A note+noise): note-amp=~,4F ripple=~,4F pitch=~,4Fc | noise-crest=~,1Fx (in=~,1Fx) noise-lvl=~,2F dB~%"
                          tag amean aripple cents crest-out crest-in nlvl-db)
                  (let ((crest-lim (if (eq tag :blur) 25.0d0 35.0d0)))
                    (true (<= cents 0.5d0) "~A note+noise pitch err ~,4F cents > 0.5" tag cents)
                    (true (< aripple 0.10d0) "~A note+noise note ripple ~,4F >= 0.10" tag aripple)
                    (true (< crest-out crest-lim) "~A note+noise noise turned tonal: crest=~,1Fx >= ~,0F" tag crest-out crest-lim)))))))))))

(define-test blur-and-freeze-low-note-and-chord-tests
  :parent nami-sound/engine-tests
  (measure:load-harness-library)
  (let* ((sr 48000)
         (n sr)
         ;; 1. Low note: 113.7 Hz
         (s-low (%make-tone-sound 113.7d0 1.0d0 sr :amp 0.5d0))
         ;; 2. Three-note chord: C4 (261.63), E4 (329.63), G4 (392.00)
         (chord-freqs '(261.63d0 329.63d0 392.00d0))
         (chord-arr (let ((a (make-array n :element-type 'double-float :initial-element 0.0d0)))
                      (dotimes (i n a)
                        (dolist (f chord-freqs)
                          (incf (aref a i) (* 0.25d0 (sin (/ (* 2.0d0 pi f i) sr))))))))
         (s-chord (make-sound-from-arrays chord-arr :sample-rate sr :format :f64)))
    ;; Low note blur & freeze
    (dolist (spec (list (cons :blur (aref (sound-samples (blur-spectrum s-low 0.2d0 :fft-size 2048 :hop 512)) 0))
                        (cons :freeze (aref (sound-samples (freeze-spectrum s-low :at 0.5d0 :duration 1.5d0 :fft-size 2048 :hop 512)) 0))))
      (destructuring-bind (tag . v) spec
        (let* ((a 16000) (b 40000)
               (rms (%rms-slice v a b))
               (lvl-db (* 20.0d0 (log (/ rms (/ 0.5d0 (sqrt 2.0d0))) 10.0d0)))
               (f-est (%estimate-offbin-freq (subseq v a b) sr 113.7d0))
               (cents (abs (* 1200.0d0 (log (/ f-est 113.7d0) 2.0d0)))))
          (format t "~&; Task 3 fix measure (~A low 113.7Hz): lvl=~,3F dB pitch=~,3F Hz (~,4F cents)~%"
                  tag lvl-db f-est cents)
          (true (<= (abs lvl-db) 0.15d0) "~A low 113.7Hz lvl ~,3F dB" tag lvl-db)
          (true (<= cents 0.05d0) "~A low 113.7Hz pitch ~,4F cents" tag cents))))
    ;; 3-note chord blur & freeze
    (dolist (spec (list (cons :blur (aref (sound-samples (blur-spectrum s-chord 0.2d0 :fft-size 2048 :hop 512)) 0))
                        (cons :freeze (aref (sound-samples (freeze-spectrum s-chord :at 0.5d0 :duration 1.5d0 :fft-size 2048 :hop 512)) 0))))
      (destructuring-bind (tag . v) spec
        (let ((a 16000) (b 40000)
              (cents-lim (if (eq tag :blur) 0.1d0 2.5d0)))
          (dolist (f chord-freqs)
            (let* ((m (%goertzel-complex v sr f :start a :end b))
                   (lvl-db (* 20.0d0 (log (/ (max m 1.0d-12) 0.25d0) 10.0d0)))
                   (f-est (%estimate-offbin-freq (subseq v a b) sr f))
                   (cents (abs (* 1200.0d0 (log (/ f-est f) 2.0d0)))))
              (format t "~&; Task 3 fix measure (~A chord ~,2FHz): lvl=~,3F dB pitch=~,3F Hz (~,4F cents)~%"
                      tag f lvl-db f-est cents)
              (true (<= (abs lvl-db) 0.5d0) "~A chord ~,2FHz lvl ~,3F dB" tag f lvl-db)
              (true (<= cents cents-lim) "~A chord ~,2FHz pitch ~,4F cents" tag f cents))))))))

(define-test blur-long-duration-memory-and-ipd-alloc-tests
  :parent nami-sound/engine-tests
  (measure:load-harness-library)
  ;; 1. S2b Task 2: 0.1 s sound blurred by 600 s caps ring buffer to frame count,
  ;;    uses < 1 MB overhead, and matches blurring by 1.0 s bit-for-bit!
  (let* ((sr 48000)
         (n 4800) ; 0.1 s
         (l (make-array n :element-type 'double-float))
         (r (make-array n :element-type 'double-float)))
    (dotimes (i n)
      (setf (aref l i) (* 0.3d0 (sin (/ (* 2.0d0 pi 443.1d0 i) sr)))
            (aref r i) (* 0.25d0 (cos (/ (* 2.0d0 pi 443.1d0 i) sr)))))
    (let* ((s-mono (make-sound-from-arrays l :sample-rate sr :format :f64))
           (s-st   (make-sound-from-arrays (list l r) :sample-rate sr :format :f64))
           (b1-m   (sound-samples (blur-spectrum s-mono 1.0d0)))
           (b1-s   (sound-samples (blur-spectrum s-st 1.0d0))))
      (clear-cache)
      (sb-ext:gc :full t)
      (let* ((before (sb-kernel:dynamic-usage))
             (b600-m (sound-samples (blur-spectrum s-mono 600.0d0)))
             (b600-s (sound-samples (blur-spectrum s-st 600.0d0))))
        (sb-ext:gc :full t)
        (let ((delta (- (sb-kernel:dynamic-usage) before)))
          (format t "~&; S2b T2 blur 0.1s x 600s heap delta=~D B~%" delta)
          (true (< delta (* 1024 1024)) "0.1s blurred 600s heap delta ~D B >= 1 MB" delta)
          (is equalp (aref b1-m 0) (aref b600-m 0))
          (is equalp (aref b1-s 0) (aref b600-s 0))
          (is equalp (aref b1-s 1) (aref b600-s 1)))))
    ;; 2. IPD rings/sums are NOT allocated for mono, unlinked stereo, or channel 0 of linked stereo
    (let ((st-mono   (nami-sound::%new-blur-state 1 1025 2048 512 10 t   1 1.0d0 (- pi)))
          (st-unlink (nami-sound::%new-blur-state 2 1025 2048 512 10 nil 1 1.0d0 (- pi)))
          (st-link   (nami-sound::%new-blur-state 2 1025 2048 512 10 t   1 1.0d0 (- pi))))
      (false (nami-sound::%blur-state-ring-ir st-mono))
      (false (nami-sound::%blur-state-ring-ii st-mono))
      (false (nami-sound::%blur-state-sum-ir st-mono))
      (false (nami-sound::%blur-state-sum-ii st-mono))
      (false (nami-sound::%blur-state-joint-m st-mono))
      (false (nami-sound::%blur-state-ring-ir st-unlink))
      (false (nami-sound::%blur-state-ring-ii st-unlink))
      (false (nami-sound::%blur-state-sum-ir st-unlink))
      (false (nami-sound::%blur-state-sum-ii st-unlink))
      (false (nami-sound::%blur-state-joint-m st-unlink))
      (true  (vectorp (nami-sound::%blur-state-ring-ir st-link)))
      (false (aref (nami-sound::%blur-state-ring-ir st-link) 0))
      (true  (arrayp (aref (nami-sound::%blur-state-ring-ir st-link) 1)))
      (false (aref (nami-sound::%blur-state-sum-ir st-link) 0))
      (true  (arrayp (aref (nami-sound::%blur-state-sum-ir st-link) 1))))))
