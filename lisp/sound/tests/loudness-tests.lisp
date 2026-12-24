(in-package #:nami-sound/tests)

;;;; Tests for S1b Task 2: EBU R128 loudness, 4x true-peak, and normalize-loudness.
;;;; Structural, edge-case, and qualitative tests live here; measured calibration
;;;; bounds are added after Cian approves the measured numbers.

(defun make-sine-sound (freq duration &key (sample-rate 48000) (amplitude 1.0d0)
                                           (channels 1) (phase 0.0d0))
  "Creates an f64 SOUND containing a sine wave at FREQ Hz for DURATION seconds."
  (let* ((n (round (* duration sample-rate)))
         (omega (/ (* 2.0d0 pi freq) (float sample-rate 1.0d0)))
         (amp (float amplitude 1.0d0))
         (ph (float phase 1.0d0))
         (ch-arrays (loop repeat channels
                          collect (let ((v (make-array n :element-type 'double-float)))
                                    (dotimes (i n v)
                                      (setf (aref v i) (* amp (sin (+ ph (* omega i))))))))))
    (make-sound-from-arrays ch-arrays :sample-rate sample-rate :format :f64)))

(define-test loudness-silent-and-short-tests
  :parent nami-sound/tests
  ;; Empty (0-frame) sound: all loudness metrics and true-peak are NIL;
  ;; normalize-loudness leaves it unchanged.
  (let* ((empty (make-silence (engine:samples 0) :sample-rate 48000 :channels 2 :format :f64))
         (l (loudness empty)))
    (is eq nil (getf l :integrated))
    (is eq nil (getf l :momentary-max))
    (is eq nil (getf l :short-term-max))
    (is eq nil (getf l :true-peak))
    (is eq nil (getf l :lra))
    (is = 0 (length (getf l :momentary)))
    (is = 0 (length (getf l :short-term)))
    (multiple-value-bind (tp-db tp-lin) (true-peak empty)
      (is eq nil tp-db)
      (is = 0.0d0 tp-lin))
    (let ((norm (normalize-loudness empty :target-lufs -23.0d0)))
      (is = 0 (sound-frames norm))))

  ;; Silent 4-second stereo sound: all loudness metrics and true-peak are NIL;
  ;; normalize-loudness leaves all samples at 0.0d0.
  (let* ((sil (make-silence 4.0d0 :sample-rate 48000 :channels 2 :format :f64))
         (l (loudness sil)))
    (is eq nil (getf l :integrated))
    (is eq nil (getf l :momentary-max))
    (is eq nil (getf l :short-term-max))
    (is eq nil (getf l :true-peak))
    (is eq nil (getf l :lra))
    (multiple-value-bind (tp-db tp-lin) (true-peak sil)
      (is eq nil tp-db)
      (is = 0.0d0 tp-lin))
    (let* ((norm (normalize-loudness sil :target-lufs -23.0d0))
           (samps (sound-samples norm)))
      (is = 0.0d0 (aref (aref samps 0) 0))
      (is = 0.0d0 (aref (aref samps 1) (1- (sound-frames norm))))))

  ;; Too-short non-silent audio (< 400 ms): integrated/momentary/short-term are NIL,
  ;; true-peak is defined, and normalize-loudness leaves samples unchanged.
  (let* ((short (make-sine-sound 997.0d0 0.2d0 :sample-rate 48000 :amplitude 0.5d0))
         (l (loudness short)))
    (is eq nil (getf l :integrated))
    (is eq nil (getf l :momentary-max))
    (is eq nil (getf l :short-term-max))
    (is = 0 (length (getf l :momentary)))
    (is = 0 (length (getf l :short-term)))
    (true (numberp (getf l :true-peak)))
    (let ((norm (normalize-loudness short :target-lufs -23.0d0)))
      (is equalp (aref (sound-samples short) 0)
          (aref (sound-samples norm) 0))))

  ;; Audio between 400 ms and 3.0 s (1.0 s): integrated and momentary-max are
  ;; defined, short-term-max is NIL.
  (let* ((med (make-sine-sound 997.0d0 1.0d0 :sample-rate 48000 :amplitude 0.5d0))
         (l (loudness med)))
    (true (numberp (getf l :integrated)))
    (true (numberp (getf l :momentary-max)))
    (is eq nil (getf l :short-term-max))
    (is = 0 (length (getf l :short-term))))

  ;; Signal below the -70 LUFS absolute gate (-80 dBFS): integrated is NIL,
  ;; normalize-loudness leaves it unchanged.
  (let* ((quiet (make-sine-sound 997.0d0 1.0d0 :sample-rate 48000 :amplitude 1.0d-4))
         (l (loudness quiet)))
    (is eq nil (getf l :integrated))
    (true (numberp (getf l :momentary-max)))
    (let ((norm (normalize-loudness quiet :target-lufs -23.0d0)))
      (is equalp (aref (sound-samples quiet) 0)
          (aref (sound-samples norm) 0)))))

(define-test loudness-k-weighting-and-channels-tests
  :parent nami-sound/tests
  ;; K-weighting qualitative shape at both 48 kHz and 44.1 kHz:
  ;; high shelf boosts 4 kHz above 997 Hz; RLB high-pass attenuates 30 Hz below 997 Hz.
  (dolist (sr '(48000 44100))
    (let ((l-low (getf (loudness (make-sine-sound 30.0d0 1.0d0 :sample-rate sr :amplitude 0.5d0))
                       :integrated))
          (l-mid (getf (loudness (make-sine-sound 997.0d0 1.0d0 :sample-rate sr :amplitude 0.5d0))
                       :integrated))
          (l-hi  (getf (loudness (make-sine-sound 4000.0d0 1.0d0 :sample-rate sr :amplitude 0.5d0))
                       :integrated)))
      (true (numberp l-low))
      (true (numberp l-mid))
      (true (numberp l-hi))
      (true (< l-low l-mid l-hi))))

  ;; 5.1 channel weighting: LFE (channel 3) is excluded (G_3 = 0);
  ;; surround (channel 4, G_4 = 1.41) is weighted higher than front left (channel 0, G_0 = 1.0).
  (let* ((n 48000)
         (tone (aref (sound-samples (make-sine-sound 997.0d0 1.0d0 :sample-rate 48000 :amplitude 0.5d0)) 0))
         (zeros (make-array n :element-type 'double-float :initial-element 0.0d0))
         (lfe-only (make-sound-from-arrays (list zeros zeros zeros tone zeros zeros)
                                           :sample-rate 48000 :format :f64))
         (front-only (make-sound-from-arrays (list tone zeros zeros zeros zeros zeros)
                                             :sample-rate 48000 :format :f64))
         (surr-only (make-sound-from-arrays (list zeros zeros zeros zeros tone zeros)
                                            :sample-rate 48000 :format :f64)))
    (is eq nil (getf (loudness lfe-only) :integrated))
    (true (> (getf (loudness surr-only) :integrated)
             (getf (loudness front-only) :integrated)))))

(define-test loudness-region-and-normalize-tests
  :parent nami-sound/tests
  ;; :region support on loudness, true-peak, and normalize-loudness
  (let* ((a (make-sine-sound 997.0d0 1.0d0 :sample-rate 48000 :amplitude 0.1d0))
         (b (make-sine-sound 997.0d0 1.0d0 :sample-rate 48000 :amplitude 0.5d0))
         (s (add-region (add-region (join-sounds (list a b))
                                    :quiet (engine:samples 0) (engine:samples 48000))
                        :loud (engine:samples 48000) (engine:samples 96000)))
         (lq (getf (loudness s :region :quiet) :integrated))
         (ll (getf (loudness s :region :loud) :integrated))
         (tpq (true-peak s :region :quiet))
         (tpl (true-peak s :region :loud)))
    (true (< lq ll))
    (true (< tpq tpl))
    ;; Normalising only :quiet with :crossfade 0 leaves :loud samples untouched
    ;; and preserves regions.
    (let* ((n (normalize-loudness s :target-lufs -14.0d0 :region :quiet :crossfade 0))
           (orig-v (aref (sound-samples s) 0))
           (norm-v (aref (sound-samples n) 0)))
      (true (find-region n :quiet))
      (true (find-region n :loud))
      ;; :quiet was boosted, :loud is bit-identical
      (true (> (getf (loudness n :region :quiet) :integrated) lq))
      (is = (aref orig-v 60000) (aref norm-v 60000))
      (is = (aref orig-v 95999) (aref norm-v 95999)))))

(define-test loudness-measured-accuracy-tests
  :parent nami-sound/tests
  ;; Tight measured bounds (measured error + approved margin):
  ;; - 48 kHz 997 Hz sines: measured err <= 0.0014 LU; approved +/- 0.01 LU
  ;; - 44.1 kHz 997 Hz sines: measured err <= 0.005 LU; approved +/- 0.02 LU
  ;; - K-weighting 44.1 kHz vs 48 kHz: measured diff <= 0.004 LU; approved +/- 0.01 LU
  ;; - EBU gating (exact with 3 edge blocks: -20.0640, -23.0656), momentary,
  ;;   short-term, 5.1 weighting (+1.4922 LU), normalize-loudness:
  ;;   measured err <= 0.002 LU; approved +/- 0.01 LU
  (flet ((db->lin (db) (expt 10.0d0 (/ db 20.0d0)))
         (near (actual expected tol)
           (true (<= (abs (- actual expected)) tol))))
    ;; 997 Hz sines at 48 kHz (+/- 0.01 LU) and 44.1 kHz (+/- 0.02 LU)
    (dolist (pair '((48000 0.01d0) (44100 0.02d0)))
      (destructuring-bind (sr tol) pair
        (let* ((st-23 (make-sine-sound 997.0d0 5.0d0 :sample-rate sr :amplitude (db->lin -23.0d0) :channels 2))
               (st-0  (make-sine-sound 997.0d0 5.0d0 :sample-rate sr :amplitude 1.0d0 :channels 2))
               (mo-23 (make-sine-sound 997.0d0 5.0d0 :sample-rate sr :amplitude (db->lin -23.0d0) :channels 1))
               (mo-0  (make-sine-sound 997.0d0 5.0d0 :sample-rate sr :amplitude 1.0d0 :channels 1))
               (l23 (loudness st-23)))
          (near (getf l23 :integrated) -23.0d0 tol)
          (near (getf l23 :momentary-max) -23.0d0 tol)
          (near (getf l23 :short-term-max) -23.0d0 tol)
          (near (getf (loudness st-0) :integrated) 0.0d0 tol)
          (near (getf (loudness mo-23) :integrated) -26.0103d0 tol)
          (near (getf (loudness mo-0) :integrated) -3.0103d0 tol))))

    ;; K-weighting 44.1 kHz vs 48 kHz (+/- 0.01 LU)
    (dolist (freq '(100.0d0 997.0d0 4000.0d0))
      (let ((l48 (getf (loudness (make-sine-sound freq 3.0d0 :sample-rate 48000 :amplitude 0.5d0 :channels 2)) :integrated))
            (l44 (getf (loudness (make-sine-sound freq 3.0d0 :sample-rate 44100 :amplitude 0.5d0 :channels 2)) :integrated)))
        (near l44 l48 0.01d0)))

    ;; EBU Tech 3341-style gating against exact expected values (including 3 boundary blocks) (+/- 0.01 LU)
    (let* ((hi (make-sine-sound 997.0d0 10.0d0 :sample-rate 48000 :amplitude (db->lin -20.0d0) :channels 2))
           (lo (make-sine-sound 997.0d0 10.0d0 :sample-rate 48000 :amplitude (db->lin -36.0d0) :channels 2)))
      (near (getf (loudness (join-sounds (list hi lo))) :integrated) -20.0640d0 0.01d0))
    (let* ((hi (make-sine-sound 997.0d0 10.0d0 :sample-rate 48000 :amplitude (db->lin -23.0d0) :channels 2))
           (lo (make-sine-sound 997.0d0 10.0d0 :sample-rate 48000 :amplitude (db->lin -75.0d0) :channels 2)))
      (near (getf (loudness (join-sounds (list hi lo))) :integrated) -23.0656d0 0.01d0))
    (let* ((a (make-sine-sound 997.0d0 3.0d0 :sample-rate 48000 :amplitude (db->lin -20.0d0) :channels 2))
           (b (make-sine-sound 997.0d0 3.0d0 :sample-rate 48000 :amplitude (db->lin -26.0d0) :channels 2))
           (exp-db (* 10.0d0 (log (* 0.5d0 (+ (expt 10.0d0 -2.0d0) (expt 10.0d0 -2.6d0))) 10.0d0))))
      (near (getf (loudness (join-sounds (list a b))) :integrated) exp-db 0.01d0))

    ;; Momentary (400 ms / 200 ms) and short-term (3.0 s / 1.5 s) bursts (+/- 0.01 LU)
    (let* ((sil1 (make-silence 1.0d0 :sample-rate 48000 :channels 2 :format :f64))
           (b400 (make-sine-sound 997.0d0 0.4d0 :sample-rate 48000 :amplitude (db->lin -23.0d0) :channels 2))
           (b200 (make-sine-sound 997.0d0 0.2d0 :sample-rate 48000 :amplitude (db->lin -23.0d0) :channels 2))
           (b3s  (make-sine-sound 997.0d0 3.0d0 :sample-rate 48000 :amplitude (db->lin -23.0d0) :channels 2))
           (b15s (make-sine-sound 997.0d0 1.5d0 :sample-rate 48000 :amplitude (db->lin -23.0d0) :channels 2)))
      (near (getf (loudness (join-sounds (list sil1 b400 sil1))) :momentary-max) -23.0d0 0.01d0)
      (near (getf (loudness (join-sounds (list sil1 b200 sil1))) :momentary-max) -26.0103d0 0.01d0)
      (near (getf (loudness (join-sounds (list sil1 b3s sil1))) :short-term-max) -23.0d0 0.01d0)
      (near (getf (loudness (join-sounds (list sil1 b15s sil1))) :short-term-max) -26.0103d0 0.01d0))

    ;; 5.1 surround vs front weight diff: 10 log10(1.41) = +1.4922 LU (+/- 0.01 LU)
    (let* ((n 48000)
           (tone (aref (sound-samples (make-sine-sound 997.0d0 1.0d0 :sample-rate 48000 :amplitude 0.5d0)) 0))
           (zeros (make-array n :element-type 'double-float :initial-element 0.0d0))
           (front (make-sound-from-arrays (list tone zeros zeros zeros zeros zeros) :sample-rate 48000 :format :f64))
           (surr  (make-sound-from-arrays (list zeros zeros zeros zeros tone zeros) :sample-rate 48000 :format :f64)))
      (near (- (getf (loudness surr) :integrated) (getf (loudness front) :integrated))
            (* 10.0d0 (log 1.41d0 10.0d0))
            0.01d0))

    ;; Pin the -70 LUFS absolute gate: a -75 LUFS tone must give NIL integrated loudness
    (let ((quiet75 (make-sine-sound 997.0d0 2.0d0 :sample-rate 48000 :amplitude (db->lin -75.0d0) :channels 2)))
      (is eq nil (getf (loudness quiet75) :integrated)))

    ;; normalize-loudness round-trip at 48 kHz and 44.1 kHz (+/- 0.01 LU)
    (dolist (sr '(48000 44100))
      (let* ((s (make-sine-sound 997.0d0 2.0d0 :sample-rate sr :amplitude (db->lin -30.0d0) :channels 2))
             (n23 (normalize-loudness s :target-lufs -23.0d0))
             (n14 (normalize-loudness s :target-lufs -14.0d0)))
        (near (getf (loudness n23) :integrated) -23.0d0 0.01d0)
        (near (getf (loudness n14) :integrated) -14.0d0 0.01d0)))))

(define-test loudness-ebu-r128-compliance-tests
  :parent nami-sound/tests
  ;; Documented EBU R128 / Tech 3341 standard compliance checks against nominal
  ;; targets at the standard's +/- 0.1 LU tolerance.
  (flet ((db->lin (db) (expt 10.0d0 (/ db 20.0d0)))
         (near (actual expected tol)
           (true (<= (abs (- actual expected)) tol))))
    (dolist (sr '(48000 44100))
      (let ((s23 (make-sine-sound 997.0d0 5.0d0 :sample-rate sr :amplitude (db->lin -23.0d0) :channels 2)))
        (near (getf (loudness s23) :integrated) -23.0d0 0.1d0)))
    ;; Nominal gating targets (-20 LUFS and -23 LUFS within EBU R128 +/- 0.1 LU)
    (let* ((hi20 (make-sine-sound 997.0d0 10.0d0 :sample-rate 48000 :amplitude (db->lin -20.0d0) :channels 2))
           (lo36 (make-sine-sound 997.0d0 10.0d0 :sample-rate 48000 :amplitude (db->lin -36.0d0) :channels 2))
           (hi23 (make-sine-sound 997.0d0 10.0d0 :sample-rate 48000 :amplitude (db->lin -23.0d0) :channels 2))
           (lo75 (make-sine-sound 997.0d0 10.0d0 :sample-rate 48000 :amplitude (db->lin -75.0d0) :channels 2)))
      (near (getf (loudness (join-sounds (list hi20 lo36))) :integrated) -20.0d0 0.1d0)
      (near (getf (loudness (join-sounds (list hi23 lo75))) :integrated) -23.0d0 0.1d0))))

(define-test true-peak-measured-tests
  :parent nami-sound/tests
  ;; Inter-sample peak detection on fs/4 at 45 deg phase: samples sit ~3.01 dB
  ;; below the continuous peak. Assert both sample peak and true peak so a meter
  ;; returning sample peak fails.
  ;; Measured: faded 0 dBTP -> sp=-3.0103, tp=-0.0002 (approved +/- 0.01 dB);
  ;;           hard-cut 0 dBTP -> sp=-3.0103, tp=+0.1136 (approved +/- 0.02 dB).
  (flet ((near (actual expected tol)
           (true (<= (abs (- actual expected)) tol))))
    (dolist (sr '(48000 44100))
      ;; Faded edges (steady-state inter-sample peak): +/- 0.01 dB
      (let* ((s0 (fade (make-sine-sound (/ sr 4.0d0) 0.1d0 :sample-rate sr :amplitude 1.0d0 :phase (/ pi 4.0d0))
                       :in 0.01d0 :out 0.01d0))
             (s6 (fade (make-sine-sound (/ sr 4.0d0) 0.1d0 :sample-rate sr :amplitude 0.5d0 :phase (/ pi 4.0d0))
                       :in 0.01d0 :out 0.01d0))
             (sp0 (getf (stat s0) :peak-db))
             (tp0 (true-peak s0))
             (sp6 (getf (stat s6) :peak-db))
             (tp6 (true-peak s6)))
        (near sp0 -3.0103d0 0.01d0)
        (near tp0 0.0d0 0.01d0)
        (near (- tp0 sp0) 3.0103d0 0.02d0)
        (near sp6 -9.0309d0 0.01d0)
        (near tp6 -6.0206d0 0.01d0)
        (near (- tp6 sp6) 3.0103d0 0.02d0))
      ;; Hard-cut edges (real band-limited overshoot at step: +0.1136 dBTP): +/- 0.02 dB
      (let* ((h0 (make-sine-sound (/ sr 4.0d0) 0.1d0 :sample-rate sr :amplitude 1.0d0 :phase (/ pi 4.0d0)))
             (h6 (make-sine-sound (/ sr 4.0d0) 0.1d0 :sample-rate sr :amplitude 0.5d0 :phase (/ pi 4.0d0)))
             (sp0 (getf (stat h0) :peak-db))
             (tp0 (true-peak h0))
             (sp6 (getf (stat h6) :peak-db))
             (tp6 (true-peak h6)))
        (near sp0 -3.0103d0 0.01d0)
        (near tp0 0.1136d0 0.02d0)
        (near sp6 -9.0309d0 0.01d0)
        (near tp6 -5.9070d0 0.02d0)))))

(define-test lra-measured-tests
  :parent nami-sound/tests
  ;; EBU Tech 3342 loudness range (LRA) measured tests:
  ;; Measured errors <= 0.002 LU across steady (0.0), 10 LU, 5 LU, relative-gated
  ;; (10.0), absolute-gated (5.0), and 60 s ramp (measured 8.0750 vs exact 8.0750);
  ;; approved +/- 0.01 LU, and < 2 short-term blocks -> NIL.
  (flet ((db->lin (db) (expt 10.0d0 (/ db 20.0d0)))
         (near (actual expected tol)
           (true (<= (abs (- actual expected)) tol))))
    ;; Steady 10 s @ -23 LUFS -> 0.0 LU
    (near (getf (loudness (make-sine-sound 997.0d0 10.0d0 :sample-rate 48000
                                           :amplitude (db->lin -23.0d0) :channels 2))
                :lra)
          0.0d0 0.01d0)
    ;; 10 LU range (48 kHz & 44.1 kHz)
    (dolist (sr '(48000 44100))
      (let ((a (make-sine-sound 997.0d0 20.0d0 :sample-rate sr :amplitude (db->lin -20.0d0) :channels 2))
            (b (make-sine-sound 997.0d0 20.0d0 :sample-rate sr :amplitude (db->lin -30.0d0) :channels 2)))
        (near (getf (loudness (join-sounds (list a b))) :lra) 10.0d0 0.01d0)))
    ;; 5 LU range
    (let ((a (make-sine-sound 997.0d0 20.0d0 :sample-rate 48000 :amplitude (db->lin -20.0d0) :channels 2))
          (b (make-sine-sound 997.0d0 20.0d0 :sample-rate 48000 :amplitude (db->lin -25.0d0) :channels 2)))
      (near (getf (loudness (join-sounds (list a b))) :lra) 5.0d0 0.01d0))
    ;; Relative gate (-20 LU): -45 LUFS segment gated out -> 10.0 LU
    (let ((a (make-sine-sound 997.0d0 20.0d0 :sample-rate 48000 :amplitude (db->lin -15.0d0) :channels 2))
          (b (make-sine-sound 997.0d0 20.0d0 :sample-rate 48000 :amplitude (db->lin -25.0d0) :channels 2))
          (c (make-sine-sound 997.0d0 20.0d0 :sample-rate 48000 :amplitude (db->lin -45.0d0) :channels 2)))
      (near (getf (loudness (join-sounds (list a b c))) :lra) 10.0d0 0.01d0))
    ;; Absolute gate (-70 LUFS): -75 LUFS segment gated out -> 5.0 LU
    (let ((a (make-sine-sound 997.0d0 20.0d0 :sample-rate 48000 :amplitude (db->lin -20.0d0) :channels 2))
          (b (make-sine-sound 997.0d0 20.0d0 :sample-rate 48000 :amplitude (db->lin -25.0d0) :channels 2))
          (c (make-sine-sound 997.0d0 20.0d0 :sample-rate 48000 :amplitude (db->lin -75.0d0) :channels 2)))
      (near (getf (loudness (join-sounds (list a b c))) :lra) 5.0d0 0.01d0))
    ;; Percentile calculation: 60 s linear-dB ramp from -30 to -20 LUFS at 48 kHz.
    ;; 571 short-term 3 s blocks span 57/60 * 10 = 9.5 LU linearly; all pass both gates;
    ;; P95 - P10 = 0.85 * 9.5 = 8.0750 LU.
    (let* ((sr 48000)
           (dur 60.0d0)
           (n (round (* dur sr)))
           (omega (/ (* 2.0d0 pi 997.0d0) (float sr 1.0d0)))
           (l (make-array n :element-type 'double-float))
           (r (make-array n :element-type 'double-float)))
      (dotimes (i n)
        (let* ((t-sec (/ (float i 1.0d0) (float sr 1.0d0)))
               (db (+ -30.0d0 (/ (* 10.0d0 t-sec) dur)))
               (amp (db->lin db))
               (v (* amp (sin (* omega i)))))
          (setf (aref l i) v (aref r i) v)))
      (near (getf (loudness (make-sound-from-arrays (list l r) :sample-rate sr :format :f64)) :lra)
            8.0750d0 0.01d0))
    ;; Fewer than 2 short-term blocks (exact 3.0 s = 1 block) -> NIL
    (is eq nil (getf (loudness (make-sine-sound 997.0d0 3.0d0 :sample-rate 48000
                                                :amplitude (db->lin -23.0d0) :channels 2))
                     :lra))
    (clear-cache)))
