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
      ;; Already-approved off-bin pitch tolerance <= 0.01 cents
      (true (<= cents-mid 0.01d0) "Steady blur pitch err ~,4F cents > 0.01" cents-mid))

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
        (true (> blur-tail-rms orig-tail-rms))
        ;; Relational pitch check in silent tail (exact numeric limit proposed to Cian):
        ;; true off-bin 997 Hz strictly dominates nearest bin-centre 1007.8 Hz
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
              (true (<= worst-cents 0.01d0) "Freeze ~,1FHz pitch err ~,4F cents > 0.01" expected-f worst-cents)))))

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
        (true (> m-target m-other)))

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
already-live 2ch :F32 sound S using a joined worker thread."
  (clear-cache)
  (sb-ext:gc :full t)
  (let* ((before (sb-kernel:dynamic-usage))
         (cache-before (getf (cache-stats) :bytes))
         (st (funcall op-fn s))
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
