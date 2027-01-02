(in-package #:nami-sound/engine-tests)

;;;; Engine/harness DSP tests for S2c Task 2: CROSS-SYNTHESISE.
;;;; Independent known-answer checks (off-bin frequencies throughout), carrier-support
;;;; ("m" / out-of-band energy & muffled modulator), flutter limits locked by Cian,
;;;; onset gain & low-modulator immunity, :dynamics scaling, all 7 signal classes,
;;;; exact static :amount 0, linear dry/wet blend, sweeps, :region, stereo, short
;;;; sounds, chunk-size invariance, spectral chains, laziness, concurrency, cancel,
;;;; and validation errors.

(defun %xs-db20 (x)
  (* 20.0d0 (log (max 1.0d-15 (float x 1.0d0)) 10.0d0)))

(defun %xs-rms-slice (arr start end)
  (let ((acc 0.0d0)
        (len (max 1 (- end start))))
    (loop for i from start below end
          for v = (aref arr i)
          do (incf acc (* v v)))
    (sqrt (/ acc (float len 1.0d0)))))

(defun %xs-max-diff (a b &key (start 0) end)
  (let* ((sa (sound-samples a))
         (sb (sound-samples b))
         (nch (length sa))
         (n (length (aref sa 0)))
         (e (if end (min n end) n))
         (md 0.0d0))
    (dotimes (c nch md)
      (let ((ca (aref sa c)) (cb (aref sb c)))
        (loop for i from start below e
              for d = (abs (- (aref ca i) (aref cb i)))
              when (> d md) do (setf md d))))))

(defun %xs-band-rms-db (arr sr start len f-lo f-hi)
  "Independent Hann-windowed FFT band RMS (dBFS) over [START, START+LEN)."
  (let* ((nfft (ash 1 (ceiling (log (max 64 len) 2.0d0))))
         (nbins (1+ (floor nfft 2)))
         (df (/ (float sr 1.0d0) (float nfft 1.0d0)))
         (win (measure:window :hann len))
         (w2-sum (loop for i below len sum (let ((w (aref win i))) (* w w))))
         (buf (make-array nfft :element-type 'double-float :initial-element 0.0d0))
         (re (make-array nbins :element-type 'double-float :initial-element 0.0d0))
         (im (make-array nbins :element-type 'double-float :initial-element 0.0d0))
         (last (1- nbins))
         (acc 0.0d0))
    (dotimes (i len)
      (setf (aref buf i) (* (aref arr (+ start i)) (aref win i))))
    (measure:fft-real buf re im)
    (dotimes (k nbins)
      (let ((fk (* k df)))
        (when (and (>= fk f-lo) (< fk f-hi))
          (let ((w (if (or (= k 0) (= k last)) 1.0d0 2.0d0))
                (rv (aref re k))
                (iv (aref im k)))
            (incf acc (* w (+ (* rv rv) (* iv iv))))))))
    (%xs-db20 (sqrt (/ acc (* (float nfft 1.0d0) w2-sum))))))

(defun %xs-formant-gain (f)
  (flet ((res (fc bw amp)
           (let ((d (/ (- f fc) bw)))
             (/ amp (sqrt (+ 1.0d0 (* d d)))))))
    (+ (res 687.3d0 85.0d0 1.0d0)
       (res 1353.7d0 120.0d0 0.65d0)
       (res 2681.9d0 170.0d0 0.35d0))))

(defun %xs-make-harmonic-buzz (sr dur f0 &key (max-freq 12000.0d0) (amp 0.15d0) gain-fn)
  (let* ((n (round (* dur sr)))
         (arr (make-array n :element-type 'double-float :initial-element 0.0d0))
         (two-pi (* 2.0d0 pi))
         (inv-sr (/ 1.0d0 (float sr 1.0d0))))
    (loop for h from 1
          for fh = (* h f0)
          while (< fh max-freq)
          do (let ((a (* amp (/ (if gain-fn (funcall gain-fn fh) 1.0d0)
                                (sqrt (float h 1.0d0)))))
                   (w (* two-pi fh inv-sr))
                   (phi (* 0.73d0 h h)))
               (dotimes (i n)
                 (incf (aref arr i) (* a (sin (+ (* w i) phi)))))))
    (make-sound-from-arrays arr :sample-rate sr :format :f64)))

(defun %xs-make-seeded-noise (sr dur &key (seed 123456789))
  (let* ((n (round (* dur sr)))
         (arr (make-array n :element-type 'double-float))
         (state seed))
    (declare (type (unsigned-byte 64) state))
    (dotimes (i n)
      (setf state (logand #xFFFFFFFFFFFFFFFF (logxor state (ash state 13))))
      (setf state (logand #xFFFFFFFFFFFFFFFF (logxor state (ash state -7))))
      (setf state (logand #xFFFFFFFFFFFFFFFF (logxor state (ash state 17))))
      (setf (aref arr i)
            (* 0.2d0 (- (* 2.0d0 (/ (float (logand state #xFFFFFFFF) 1.0d0) 4294967296.0d0)) 1.0d0))))
    (make-sound-from-arrays arr :sample-rate sr :format :f64)))

(defun %xs-make-harmonic-voice (sr dur f0 &key vibrato-p)
  (let* ((n (round (* dur sr)))
         (arr (make-array n :element-type 'double-float :initial-element 0.0d0))
         (phase 0.0d0)
         (two-pi (* 2.0d0 pi))
         (inv-sr (/ 1.0d0 (float sr 1.0d0))))
    (dotimes (i n)
      (let* ((tsec (* (float i 1.0d0) inv-sr))
             (fi (if vibrato-p
                     (* f0 (+ 1.0d0 (* 0.05d0 (sin (* two-pi 6.0d0 tsec)))))
                     (float f0 1.0d0)))
             (val 0.0d0))
        (incf phase (* two-pi fi inv-sr))
        (loop for h from 1 to 60
              for fh = (* h fi)
              while (< fh 12000.0d0)
              do (incf val (* (/ (%xs-formant-gain fh) (sqrt (float h 1.0d0)))
                              (sin (+ (* h phase) (* 0.73d0 h h))))))
        (setf (aref arr i) (* 0.12d0 val))))
    (make-sound-from-arrays arr :sample-rate sr :format :f64)))

(defun %xs-make-saw (sr dur f0)
  (let* ((n (round (* dur sr)))
         (arr (make-array n :element-type 'double-float :initial-element 0.0d0))
         (two-pi (* 2.0d0 pi))
         (inv-sr (/ 1.0d0 (float sr 1.0d0))))
    (loop for h from 1
          for fh = (* h f0)
          while (< fh 16000.0d0)
          do (let ((a (/ 0.25d0 (float h 1.0d0)))
                   (w (* two-pi fh inv-sr)))
               (dotimes (i n) (incf (aref arr i) (* a (sin (* w i)))))))
    (make-sound-from-arrays arr :sample-rate sr :format :f64)))

(defun %xs-make-pulse (sr dur f0 duty)
  (let* ((n (round (* dur sr)))
         (arr (make-array n :element-type 'double-float :initial-element 0.0d0))
         (two-pi (* 2.0d0 pi))
         (inv-sr (/ 1.0d0 (float sr 1.0d0))))
    (loop for h from 1
          for fh = (* h f0)
          while (< fh 16000.0d0)
          do (let ((a (* 0.35d0 (/ (sin (* pi h duty)) (* pi h))))
                   (w (* two-pi fh inv-sr)))
               (dotimes (i n) (incf (aref arr i) (* a (cos (* w i)))))))
    (make-sound-from-arrays arr :sample-rate sr :format :f64)))

(define-test cross-synthesise-tests
  :parent nami-sound/engine-tests)

;;; ---------------------------------------------------------------------------
;;; 1. Known-answer envelope transfer, carrier phase preservation, scale
;;;    invariance, out-of-band ("m") immunity, and muffled modulator check
;;; ---------------------------------------------------------------------------

(define-test cross-synthesise-known-answer-and-envelope-transfer
  :parent cross-synthesise-tests
  (measure:load-harness-library)
  (let* ((sr 44100)
         (dur 0.45d0)
         (n (round (* dur sr)))
         (noise-carr (%xs-make-seeded-noise sr dur :seed 20270101))
         ;; Two crisp off-bin formants at 687.3 Hz and 2113.7 Hz with deep valley at 1350 Hz
         (mod-formant (%xs-make-harmonic-buzz
                       sr dur 153.7d0 :max-freq 9000.0d0
                       :gain-fn (lambda (f)
                                  (flet ((peak (fc bw)
                                           (let ((d (/ (- f fc) bw)))
                                             (/ 1.0d0 (sqrt (+ 1.0d0 (* d d d d)))))))
                                    (+ (peak 687.3d0 120.0d0)
                                       (* 0.85d0 (peak 2113.7d0 180.0d0)))))))
         (out-f (cross-synthesise noise-carr mod-formant :amount 1.0d0 :fft-size 2048 :hop 512))
         (out-arr (aref (sound-samples out-f) 0))
         (mod-arr (aref (sound-samples mod-formant) 0))
         (mid (floor n 4))
         (wlen 4096))
    ;; Independent check: formant bands vs valley and high-band rolloff
    (let ((o-f1 (%xs-band-rms-db out-arr sr mid wlen 550 850))
          (o-val (%xs-band-rms-db out-arr sr mid wlen 1200 1550))
          (o-f2 (%xs-band-rms-db out-arr sr mid wlen 1900 2350))
          (o-hi (%xs-band-rms-db out-arr sr mid wlen 5000 9000))
          (m-f1 (%xs-band-rms-db mod-arr sr mid wlen 550 850))
          (m-f2 (%xs-band-rms-db mod-arr sr mid wlen 1900 2350)))
      (format t "~&; S2c T2 formant transfer: F1=~,1F val=~,1F F2=~,1F hi=~,1F dB (mod F1-F2=~,1F, out F1-F2=~,1F dB)~%"
              o-f1 o-val o-f2 o-hi (- m-f1 m-f2) (- o-f1 o-f2))
      (true (>= (- o-f1 o-val) 15.0d0) "F1 peak over valley ~,1F < 15 dB" (- o-f1 o-val))
      (true (>= (- o-f2 o-val) 12.0d0) "F2 peak over valley ~,1F < 12 dB" (- o-f2 o-val))
      (true (>= (- o-f1 o-hi) 40.0d0) "F1 over high rolloff ~,1F < 40 dB" (- o-f1 o-hi))
      (true (<= (abs (- (- o-f1 o-f2) (- m-f1 m-f2))) 1.5d0)
            "F1-F2 balance error ~,2F > 1.5 dB" (abs (- (- o-f1 o-f2) (- m-f1 m-f2)))))

    ;; Carrier phase preservation in spectral-to-spectral path (exact 0 phase error)
    (let* ((sp-c (analyse noise-carr :size 2048 :hop 512))
           (sp-m (analyse mod-formant :size 2048 :hop 512))
           (sp-x (cross-synthesise sp-c sp-m :amount 1.0d0))
           (max-ph-err 0.0d0))
      (loop for m from 4 to 12
            do (multiple-value-bind (mc pc) (spectral-frame sp-c 0 m)
                 (declare (ignore mc))
                 (multiple-value-bind (mx px) (spectral-frame sp-x 0 m)
                   (dotimes (k (length mx))
                     (when (> (aref mx k) 1.0d-9)
                       (let ((d (abs (- (aref px k) (aref pc k)))))
                         (when (> d max-ph-err) (setf max-ph-err d))))))))
      (is = 0.0d0 max-ph-err))

    ;; Carrier scale invariance at :amount 1 (-40 dB and +20 dB)
    (let* ((out-down (cross-synthesise (gain noise-carr -40.0d0) mod-formant :amount 1.0d0 :fft-size 2048 :hop 512))
           (out-up   (cross-synthesise (gain noise-carr 20.0d0)  mod-formant :amount 1.0d0 :fft-size 2048 :hop 512))
           (d-down (%xs-max-diff out-f out-down))
           (d-up   (%xs-max-diff out-f out-up)))
      (format t "~&; S2c T2 carrier scale invariance: -40dB diff=~,3E, +20dB diff=~,3E~%" d-down d-up)
      (true (<= d-down 1.0d-12))
      (true (<= d-up   1.0d-12)))

    ;; Out-of-band modulator energy ("m" fix): strong 123.7 Hz tone toggling on/off over a
    ;; carrier with nothing below 250 Hz must not make the playable 800-1500 Hz band jump!
    (let* ((dur-m 0.6d0)
           (nm (round (* dur-m sr)))
           (half (floor nm 2))
           (carr-hi (%xs-make-harmonic-buzz sr dur-m 317.3d0 :max-freq 8000.0d0))
           (m-arr (make-array nm :element-type 'double-float :initial-element 0.0d0))
           (two-pi (* 2.0d0 pi))
           (inv-sr (/ 1.0d0 (float sr 1.0d0))))
      (dotimes (i nm)
        (let ((tsec (* (float i 1.0d0) inv-sr)))
          ;; Quiet formant tones inside carrier's playable band (800-1500 Hz)
          (incf (aref m-arr i) (* 0.025d0 (sin (* two-pi 953.7d0 tsec))))
          (incf (aref m-arr i) (* 0.020d0 (sin (* two-pi 1271.3d0 tsec))))
          ;; Strong 123.7 Hz energy ONLY in the second half (out of carrier's band!)
          (when (>= i half)
            (incf (aref m-arr i) (* 0.45d0 (sin (* two-pi 123.7d0 tsec)))))))
      (let* ((mod-oob (make-sound-from-arrays m-arr :sample-rate sr :format :f64))
             (out-oob (aref (sound-samples (cross-synthesise carr-hi mod-oob :amount 1.0d0 :fft-size 2048 :hop 512)) 0))
             (b-first (%xs-band-rms-db out-oob sr 3072 4096 800 1500))
             (b-second (%xs-band-rms-db out-oob sr (+ half 3072) 4096 800 1500))
             (b-mod (%xs-band-rms-db m-arr sr 3072 4096 800 1500))
             (jump (abs (- b-second b-first)))
             (track-err (abs (- b-first b-mod))))
        (format t "~&; S2c T2 out-of-band 123.7Hz toggle: jump=~,2FdB, band track err=~,2FdB~%"
                jump track-err)
        (true (<= jump 0.5d0) "Out-of-band toggle jump ~,2F > 0.5 dB" jump)
        (true (<= track-err 0.75d0) "Playable-band level error ~,2F > 0.75 dB" track-err)))

    ;; Muffled modulator (nothing above 900 Hz) over bright carrier stays muffled
    (let* ((carr-bright (%xs-make-harmonic-buzz sr dur 317.3d0 :max-freq 10000.0d0))
           (mod-muffled (%xs-make-harmonic-buzz sr dur 153.7d0 :max-freq 850.0d0))
           (out-muf (aref (sound-samples (cross-synthesise carr-bright mod-muffled :amount 1.0d0 :fft-size 2048 :hop 512)) 0))
           (lo-db (%xs-band-rms-db out-muf sr mid wlen 300 950))
           (hi-db (%xs-band-rms-db out-muf sr mid wlen 2000 6000)))
      (format t "~&; S2c T2 muffled modulator: lo(300-950)=~,1FdB, hi(2k-6k)=~,1FdB (diff=~,1FdB)~%"
              lo-db hi-db (- lo-db hi-db))
      (true (>= (- lo-db hi-db) 90.0d0) "Muffled output hi suppression ~,1F < 90 dB" (- lo-db hi-db)))))

;;; ---------------------------------------------------------------------------
;;; 2. Flutter check across sparse harmonic carriers (Cian's locked limits:
;;;    span <= 0.5 dB, largest step <= 0.1 dB/frame across all 8 cases)
;;; ---------------------------------------------------------------------------

(define-test cross-synthesise-carrier-support-flutter
  :parent cross-synthesise-tests
  (measure:load-harness-library)
  (let* ((sr 44100)
         (dur 2.0d0)
         (n (round (* dur sr)))
         (two-pi (* 2.0d0 pi))
         (inv-sr (/ 1.0d0 (float sr 1.0d0))))
    (labels ((formant-ref (f)
             (flet ((res (fc bw amp)
                      (let ((d (/ (- f fc) bw)))
                        (/ amp (sqrt (+ 1.0d0 (* d d)))))))
               (+ (res 700.0d0 90.0d0 1.0d0)
                  (res 1350.0d0 130.0d0 0.65d0)
                  (res 2700.0d0 180.0d0 0.35d0))))
           (make-mod (mode)
             (let ((arr (make-array n :element-type 'double-float :initial-element 0.0d0))
                   (phase 0.0d0))
               (dotimes (i n)
                 (let* ((tsec (* (float i 1.0d0) inv-sr))
                        (f0 (ecase mode
                              (:glide (* 110.0d0 (expt 2.0d0 (/ tsec dur))))
                              (:vibrato (* 155.0d0 (+ 1.0d0 (* 0.06d0 (sin (* two-pi 6.0d0 tsec))))))))
                        (val 0.0d0))
                   (incf phase (* two-pi f0 inv-sr))
                   (loop for h from 1 to 60
                         for fh = (* h f0)
                         while (< fh 14000.0d0)
                         do (incf val (* (/ (formant-ref fh) (sqrt (float h 1.0d0)))
                                         (sin (* h phase)))))
                   (setf (aref arr i) (* 0.12d0 val))))
               (make-sound-from-arrays arr :sample-rate sr :format :f64)))
           (make-carr (f0)
             (let ((arr (make-array n :element-type 'double-float :initial-element 0.0d0)))
               (loop for h from 1 to 60
                     for fh = (* h f0)
                     while (< fh 15000.0d0)
                     do (let ((a (/ 0.20d0 (sqrt (float h 1.0d0))))
                              (w (* two-pi fh inv-sr)))
                          (dotimes (i n) (incf (aref arr i) (* a (sin (* w i)))))))
               (make-sound-from-arrays arr :sample-rate sr :format :f64)))
           (frame-band-db (mag f-lo f-hi)
             (let* ((nbins (length mag))
                    (df (/ (float sr 1.0d0) 2048.0d0))
                    (last (1- nbins))
                    (acc 0.0d0))
               (dotimes (k nbins)
                 (let ((fk (* k df)))
                   (when (and (>= fk f-lo) (< fk f-hi))
                     (let ((w (if (or (= k 0) (= k last)) 1.0d0 2.0d0))
                           (mk (aref mag k)))
                       (incf acc (* w mk mk))))))
               (%xs-db20 (sqrt (/ acc (* 2048.0d0 0.375d0 2048.0d0)))))))
      (let ((m-glide (make-mod :glide))
            (m-vib   (make-mod :vibrato)))
        (dolist (f0 '(220.0d0 300.0d0 500.0d0 900.0d0))
          (let ((carr (make-carr f0)))
            (dolist (pair (list (cons :glide m-glide) (cons :vibrato m-vib)))
              (let* ((mod (cdr pair))
                     (out (cross-synthesise carr mod :amount 1.0d0 :dynamics 0.0d0 :fft-size 2048 :hop 512))
                     (sp-m (analyse mod :size 2048 :hop 512))
                     (sp-o (analyse out :size 2048 :hop 512))
                     (mc (spectral-frame-count sp-o))
                     (f-lo (max 0.0d0 (- f0 50.0d0)))
                     (diffs nil))
                (loop for m from 0 below mc
                      for ts = (nami-sound::%s2c-frame-time m 2048 512 sr dur)
                      when (<= 0.15d0 ts 1.85d0)
                        do (let ((dm (frame-band-db (spectral-frame sp-m 0 m) f-lo 15000.0d0))
                                 (do-v (frame-band-db (spectral-frame sp-o 0 m) f-lo 15000.0d0)))
                             (push (- do-v dm) diffs)))
                (setf diffs (nreverse diffs))
                (let ((span (- (reduce #'max diffs) (reduce #'min diffs)))
                      (max-step (loop for (a b) on diffs while b maximize (abs (- b a)))))
                  (true (<= span 0.5d0)
                        "Flutter span ~,3F dB > 0.5 dB (f0=~,1F ~A)" span f0 (car pair))
                  (true (<= max-step 0.1d0)
                        "Flutter step ~,3F dB/frame > 0.1 dB (f0=~,1F ~A)" max-step f0 (car pair)))))))))))

;;; ---------------------------------------------------------------------------
;;; 3. Onset gain: exact 1.0 on steady voices (80-250 Hz) and held low
;;;    modulators (41/55 Hz saw, 41 Hz 5%-duty pulse, 808 kick body);
;;;    pre-echo suppression & attack preservation on isolated transient;
;;;    spectral-to-spectral path does not apply onset gain
;;; ---------------------------------------------------------------------------

(define-test cross-synthesise-onset-gain-and-low-modulators
  :parent cross-synthesise-tests
  (measure:load-harness-library)
  (let* ((sr 44100)
         (dur 0.7d0)
         (n (round (* dur sr)))
         (carr (%xs-make-harmonic-buzz sr dur 110.3d0 :max-freq 12000.0d0))
         (sp-c (analyse carr :size 2048 :hop 512))
         (pad-s 4410))
    ;; 3a. Steady harmonic voices at 80, 110, 155, 250 Hz, with & without vibrato: exact g = 1.0
    (dolist (f0 '(80.3d0 110.7d0 155.3d0 250.7d0))
      (dolist (vib '(nil t))
        (let* ((v (%xs-make-harmonic-voice sr dur f0 :vibrato-p vib))
               (gated (cross-synthesise carr v :amount 1.0d0 :fft-size 2048 :hop 512))
               (ungat (resynthesise (cross-synthesise sp-c (analyse v :size 2048 :hop 512) :amount 1.0d0)))
               (md (%xs-max-diff gated ungat :start pad-s :end (- n pad-s))))
          (is = 0.0d0 md "Steady voice f0=~,1F vib=~A max-diff=~,3E" f0 vib md))))

    ;; 3b. Held low modulators: 41 Hz saw, 55 Hz saw, 41 Hz 5%-duty pulse, 808 kick body -> exact g = 1.0
    (dolist (pair (list (cons "41Hz saw" (%xs-make-saw sr dur 41.203d0))
                        (cons "55Hz saw" (%xs-make-saw sr dur 55.0d0))
                        (cons "41Hz 5% pulse" (%xs-make-pulse sr dur 41.203d0 0.05d0))))
      (let* ((m (cdr pair))
             (gated (cross-synthesise carr m :amount 1.0d0 :fft-size 2048 :hop 512))
             (ungat (resynthesise (cross-synthesise sp-c (analyse m :size 2048 :hop 512) :amount 1.0d0)))
             (md (%xs-max-diff gated ungat :start pad-s :end (- n pad-s))))
        (is = 0.0d0 md "Low modulator ~A max-diff=~,3E" (car pair) md)))

    ;; 808 kick body [onset+5ms .. onset+350ms]
    (let* ((k-arr (make-array n :element-type 'double-float :initial-element 0.0d0))
           (onset (round (* 0.15d0 sr)))
           (ph 0.0d0))
      (loop for i from onset below n
            for dt = (/ (float (- i onset) 1.0d0) (float sr 1.0d0))
            for f = (+ 45.0d0 (* 85.0d0 (exp (* -28.0d0 dt))))
            for env = (exp (* -5.5d0 dt))
            do (incf ph (/ (* 2.0d0 pi f) (float sr 1.0d0)))
               (setf (aref k-arr i) (* 0.8d0 env (sin ph))))
      (let* ((kick (make-sound-from-arrays k-arr :sample-rate sr :format :f64))
             (gated (cross-synthesise carr kick :amount 1.0d0 :fft-size 2048 :hop 512))
             (ungat (resynthesise (cross-synthesise sp-c (analyse kick :size 2048 :hop 512) :amount 1.0d0)))
             (md (%xs-max-diff gated ungat :start (+ onset 220) :end (+ onset (round (* 0.35d0 sr))))))
        (is = 0.0d0 md "808 kick body max-diff=~,3E" md)))

    ;; 3c. Isolated percussive transient: pre-echo killed, attack preserved, spectral path ungated
    (let* ((hit-i (round (* 0.25d0 sr)))
           (d-arr (make-array n :element-type 'double-float :initial-element 0.0d0)))
      (loop for i from hit-i below n
            for dt = (/ (float (- i hit-i) 1.0d0) (float sr 1.0d0))
            do (setf (aref d-arr i)
                     (* 0.8d0 (exp (* -35.0d0 dt))
                        (+ (sin (* 2.0d0 pi 183.7d0 dt))
                           (* 0.5d0 (sin (* 2.0d0 pi 853.1d0 dt)))))))
      (let* ((ds (make-sound-from-arrays d-arr :sample-rate sr :format :f64))
             (gated (aref (sound-samples (cross-synthesise carr ds :amount 1.0d0 :fft-size 2048 :hop 512)) 0))
             (ungat (aref (sound-samples (resynthesise (cross-synthesise sp-c (analyse ds :size 2048 :hop 512) :amount 1.0d0))) 0))
             (pre20-u (%xs-db20 (%xs-rms-slice ungat (- hit-i 992) (- hit-i 772))))
             (pre20-g (%xs-db20 (%xs-rms-slice gated (- hit-i 992) (- hit-i 772))))
             (pre10-u (%xs-db20 (%xs-rms-slice ungat (- hit-i 551) (- hit-i 331))))
             (pre10-g (%xs-db20 (%xs-rms-slice gated (- hit-i 551) (- hit-i 331))))
             (atk-u   (%xs-db20 (%xs-rms-slice ungat hit-i (+ hit-i 441))))
             (atk-g   (%xs-db20 (%xs-rms-slice gated hit-i (+ hit-i 441)))))
        (format t "~&; S2c T2 isolated hit: pre-20ms ~,1F->~,1F dB, pre-10ms ~,1F->~,1F dB, atk diff=~+,3F dB~%"
                pre20-u pre20-g pre10-u pre10-g (- atk-g atk-u))
        (true (>= pre20-u -40.0d0) "Spectral ungated path should show STFT pre-echo (~,1F dB)" pre20-u)
        (true (<= pre20-g -60.0d0) "Gated pre-20ms ~,1F > -60 dB" pre20-g)
        (true (<= pre10-g -60.0d0) "Gated pre-10ms ~,1F > -60 dB" pre10-g)
        (true (<= (abs (- atk-g atk-u)) 0.1d0) "Attack level diff ~,3F > 0.1 dB" (abs (- atk-g atk-u)))))))

;;; ---------------------------------------------------------------------------
;;; 4. :DYNAMICS exponent (0 / 0.5 / 1) and relative carrier silence
;;; ---------------------------------------------------------------------------

(define-test cross-synthesise-dynamics-and-silence
  :parent cross-synthesise-tests
  (measure:load-harness-library)
  (let* ((sr 44100)
         (dur 0.6d0)
         (n (round (* dur sr)))
         (half (floor n 2))
         (mod (%xs-make-harmonic-buzz sr dur 153.7d0 :max-freq 8000.0d0))
         (base-carr (aref (sound-samples (%xs-make-harmonic-buzz sr dur 223.1d0 :max-freq 8000.0d0)) 0))
         ;; Carrier drops -12 dB (0.2512x) in the second half
         (step-arr (make-array n :element-type 'double-float))
         (g12 (expt 10.0d0 (/ -12.0d0 20.0d0)))
         ;; Carrier silent (-90 dB) in the first half, full in second half
         (sil-arr (make-array n :element-type 'double-float))
         (g90 (expt 10.0d0 (/ -90.0d0 20.0d0))))
    (dotimes (i n)
      (setf (aref step-arr i) (* (aref base-carr i) (if (< i half) 1.0d0 g12))
            (aref sil-arr i)  (* (aref base-carr i) (if (< i half) g90 1.0d0))))
    (let* ((c-step (make-sound-from-arrays step-arr :sample-rate sr :format :f64))
           (c-sil  (make-sound-from-arrays sil-arr  :sample-rate sr :format :f64))
           (o-def  (aref (sound-samples (cross-synthesise c-step mod :fft-size 2048 :hop 512)) 0))
           (o-d0   (aref (sound-samples (cross-synthesise c-step mod :dynamics 0.0d0 :fft-size 2048 :hop 512)) 0))
           (o-d5   (aref (sound-samples (cross-synthesise c-step mod :dynamics 0.5d0 :fft-size 2048 :hop 512)) 0))
           (o-d1   (aref (sound-samples (cross-synthesise c-step mod :dynamics 1.0d0 :fft-size 2048 :hop 512)) 0)))
      ;; Default :dynamics is exact 0.0
      (is equalp o-def o-d0)
      (flet ((half-drop (arr)
               (- (%xs-db20 (%xs-rms-slice arr (+ half 3072) (- n 3072)))
                  (%xs-db20 (%xs-rms-slice arr 3072 (- half 3072))))))
        (let ((dr0 (half-drop o-d0))
              (dr5 (half-drop o-d5))
              (dr1 (half-drop o-d1)))
          (format t "~&; S2c T2 dynamics drop on -12dB carrier step: d0=~+,2FdB d0.5=~+,2FdB d1=~+,2FdB~%"
                  dr0 dr5 dr1)
          (true (<= (abs dr0) 0.5d0) ":dynamics 0 drop ~,2F > 0.5 dB" dr0)
          (true (<= (abs (+ dr5 6.0d0)) 0.7d0) ":dynamics 0.5 drop ~,2F not near -6 dB" dr5)
          (true (<= (abs (+ dr1 12.0d0)) 0.7d0) ":dynamics 1.0 drop ~,2F not near -12 dB" dr1)))

      ;; Relative carrier silence: -90 dB half is silenced even when carrier is gained +20 dB or -40 dB
      (dolist (gdb '(0.0d0 20.0d0 -40.0d0))
        (let* ((res (aref (sound-samples (cross-synthesise (gain c-sil gdb) mod :amount 1.0d0 :fft-size 2048 :hop 512)) 0))
               (pk-sil (reduce #'max (subseq res 2048 (- half 3072)) :key #'abs :initial-value 0.0d0))
               (rms-act (%xs-rms-slice res (+ half 3072) (- n 3072))))
          (true (<= pk-sil 1.0d-12) "Relative carrier silence leak ~,3E at gain ~,0F dB" pk-sil gdb)
          (true (> rms-act 0.01d0)))))))

;;; ---------------------------------------------------------------------------
;;; 5. All 7 signal classes (low note, chord, hit, noise, glide, voice-like, fading)
;;; ---------------------------------------------------------------------------

(define-test cross-synthesise-seven-signal-classes
  :parent cross-synthesise-tests
  (measure:load-harness-library)
  (let* ((sr 44100)
         (dur 0.35d0)
         (n (round (* dur sr)))
         (two-pi (* 2.0d0 pi))
         (inv-sr (/ 1.0d0 (float sr 1.0d0)))
         (carr (%xs-make-harmonic-buzz sr dur 147.3d0 :max-freq 12000.0d0))
         (classes
           (list
            (cons :low-note (%xs-make-saw sr dur 45.3d0))
            (cons :chord
                  (let ((a (make-array n :element-type 'double-float :initial-element 0.0d0)))
                    (dolist (f '(221.3d0 278.9d0 331.7d0))
                      (dotimes (i n) (incf (aref a i) (* 0.15d0 (sin (* two-pi f i inv-sr))))))
                    (make-sound-from-arrays a :sample-rate sr :format :f64)))
            (cons :hit
                  (let ((a (make-array n :element-type 'double-float :initial-element 0.0d0))
                        (h0 (floor n 3)))
                    (loop for i from h0 below n
                          for dt = (* (float (- i h0) 1.0d0) inv-sr)
                          do (setf (aref a i) (* 0.7d0 (exp (* -40.0d0 dt)) (sin (* two-pi 613.7d0 dt)))))
                    (make-sound-from-arrays a :sample-rate sr :format :f64)))
            (cons :noise (%xs-make-seeded-noise sr dur :seed 987654321))
            (cons :glide
                  (let ((a (make-array n :element-type 'double-float :initial-element 0.0d0))
                        (ph 0.0d0))
                    (dotimes (i n)
                      (let ((f (+ 203.1d0 (* 404.0d0 (/ (float i 1.0d0) (float n 1.0d0))))))
                        (incf ph (* two-pi f inv-sr))
                        (setf (aref a i) (* 0.2d0 (+ (sin ph) (* 0.5d0 (sin (* 2.0d0 ph))))))))
                    (make-sound-from-arrays a :sample-rate sr :format :f64)))
            (cons :voice-like (%xs-make-harmonic-voice sr dur 153.7d0 :vibrato-p t))
            (cons :fading
                  (let ((a (make-array n :element-type 'double-float :initial-element 0.0d0)))
                    (dotimes (i n)
                      (let ((env (exp (* -8.0d0 (* (float i 1.0d0) inv-sr)))))
                        (setf (aref a i) (* 0.3d0 env (sin (* two-pi 443.7d0 i inv-sr))))))
                    (make-sound-from-arrays a :sample-rate sr :format :f64))))))
    (dolist (entry classes)
      (let* ((res (cross-synthesise carr (cdr entry) :amount 1.0d0 :fft-size 2048 :hop 512))
             (arr (aref (sound-samples res) 0)))
        (is = n (sound-frames res))
        (true (every (lambda (x) (not (or (sb-ext:float-nan-p x) (sb-ext:float-infinity-p x)))) arr)
              "Non-finite sample in class ~A" (car entry))
        (true (> (%xs-rms-slice arr 0 n) 1.0d-4) "Silent output in class ~A" (car entry))))))

;;; ---------------------------------------------------------------------------
;;; 6. Amounts (0 exact, 0<a<1, sweeps, symbol fn), :region, short sounds,
;;;    stereo, chunk-size invariance, chains, concurrency, cancel, validation
;;; ---------------------------------------------------------------------------

(defun %xs-test-amount-fn (tsec)
  (max 0.0d0 (min 1.0d0 (* 2.0d0 tsec))))

(define-test cross-synthesise-invariants-and-edge-cases
  :parent cross-synthesise-tests
  (measure:load-harness-library)
  (let* ((sr 44100)
         (dur 0.25d0)
         (n (round (* dur sr)))
         (c-mono (%xs-make-harmonic-buzz sr dur 223.1d0 :max-freq 8000.0d0))
         (m-mono (%xs-make-harmonic-voice sr dur 153.7d0))
         (c-st (to-stereo c-mono))
         (m-st (to-stereo m-mono)))

    ;; Static :amount 0 exact, modulator unread, both annotations carried, :length :min/:max
    (let* ((mod-read-p nil)
           (c-ann (add-mark (add-region c-mono :ca (engine:samples 100) (engine:samples 400))
                            :mc (engine:samples 200)))
           (m-spy (nami-sound::%make-sound
                   :frames (floor n 2) :rate sr :channels 1 :format :f64 :op-kind :root
                   :operation '(:source :generator)
                   :regions (list (make-region :mb 50 300))
                   :marks (list (make-mark :mm 150))
                   :source (list :generator (lambda (s e) (declare (ignore s e)) (setf mod-read-p t) (error "mod read!")))))
           (z-min (cross-synthesise c-ann m-spy :amount 0.0d0 :length :min :fft-size 2048 :hop 512))
           (z-max (cross-synthesise c-ann m-spy :amount 0.0d0 :length :max :fft-size 2048 :hop 512)))
      (is = (floor n 2) (sound-frames z-min))
      (is = n (sound-frames z-max))
      (is = 0.0d0 (%xs-max-diff (trim c-ann (engine:samples 0) (engine:samples (floor n 2))) z-min))
      (is = 0.0d0 (%xs-max-diff c-ann z-max))
      (is eq nil mod-read-p)
      (true (find-region z-min :ca))
      (true (find-region z-min :mb))
      (true (find-mark z-min :mc))
      (true (find-mark z-min :mm)))

    ;; Amounts 0.25, 0.5, 0.75: exact linear blend; silent modulator leaves dry untouched
    (let* ((full (cross-synthesise c-st m-st :amount 1.0d0 :fft-size 2048 :hop 512))
           (sa (sound-samples c-st))
           (sf (sound-samples full))
           (sil (make-silence (engine:samples n) :sample-rate sr :channels 2 :format :f64)))
      (dolist (amt '(0.25d0 0.5d0 0.75d0))
        (let* ((sm (sound-samples (cross-synthesise c-st m-st :amount amt :fft-size 2048 :hop 512)))
               (md 0.0d0))
          (dotimes (c 2)
            (dotimes (i n)
              (let ((d (abs (- (aref (aref sm c) i)
                               (+ (* (- 1.0d0 amt) (aref (aref sa c) i))
                                  (* amt (aref (aref sf c) i)))))))
                (when (> d md) (setf md d)))))
          (true (<= md 1.0d-12) "Amount ~,2F blend err ~,3E" amt md)))
      (let* ((sm (sound-samples (cross-synthesise c-st sil :amount 0.5d0 :fft-size 2048 :hop 512)))
             (md 0.0d0))
        (dotimes (c 2)
          (dotimes (i n)
            (let ((d (abs (- (aref (aref sm c) i) (* 0.5d0 (aref (aref sa c) i))))))
              (when (> d md) (setf md d)))))
        (is = 0.0d0 md)))

    ;; Sweep via envelope, lambda, and symbol naming function
    (let* ((env (make-envelope '(0.0d0 0.5d0) (list dur)))
           (sw-e (cross-synthesise c-mono m-mono :amount env :fft-size 2048 :hop 512))
           (sw-f (cross-synthesise c-mono m-mono :amount (lambda (tt) (max 0.0d0 (min 1.0d0 (* 2.0d0 tt))))
                                   :fft-size 2048 :hop 512))
           (sw-s (cross-synthesise c-mono m-mono :amount '%xs-test-amount-fn :fft-size 2048 :hop 512)))
      (true (<= (%xs-max-diff sw-e sw-f) 1.0d-12))
      (is = 0.0d0 (%xs-max-diff sw-f sw-s)))

    ;; :region (single channel on stereo sound, preserves length, refuses shorter modulator)
    (let* ((reg (make-region :r0 2000 7000 :channels '(0)))
           (m-fit (trim m-st (engine:samples 0) (engine:samples 5000)))
           (m-too-short (trim m-st (engine:samples 0) (engine:samples 4000)))
           (res (cross-synthesise c-st m-fit :amount 1.0d0 :fft-size 2048 :hop 512
                                  :region reg :crossfade (engine:samples 0)))
           (sr-a (sound-samples c-st))
           (sr-r (sound-samples res))
           (md-ch1 0.0d0) (md-out 0.0d0))
      (is = n (sound-frames res))
      (dotimes (i n)
        (let ((d1 (abs (- (aref (aref sr-a 1) i) (aref (aref sr-r 1) i)))))
          (when (> d1 md-ch1) (setf md-ch1 d1)))
        (when (or (< i 2000) (>= i 7000))
          (let ((d0 (abs (- (aref (aref sr-a 0) i) (aref (aref sr-r 0) i)))))
            (when (> d0 md-out) (setf md-out d0)))))
      (is = 0.0d0 md-ch1)
      (is = 0.0d0 md-out)
      (fail (cross-synthesise c-st m-too-short :region reg :fft-size 2048 :hop 512) sound-error))

    ;; Short & empty sounds
    (dolist (nf '(0 1 16 100 512))
      (let* ((sa (make-sound-from-arrays (make-array nf :element-type 'double-float :initial-element 0.25d0)
                                         :sample-rate sr :format :f64))
             (sb (make-sound-from-arrays (make-array nf :element-type 'double-float :initial-element 0.25d0)
                                         :sample-rate sr :format :f64))
             (r1 (cross-synthesise sa sb :fft-size 2048 :hop 512))
             (r2 (cross-synthesise sa sb :amount 0.5d0 :fft-size 64 :hop 16))
             (s1 (aref (sound-samples r1) 0))
             (s2 (aref (sound-samples r2) 0)))
        (is = nf (length s1))
        (is = nf (length s2))
        (true (every (lambda (x) (not (or (sb-ext:float-nan-p x) (sb-ext:float-infinity-p x)))) s1))
        (true (every (lambda (x) (not (or (sb-ext:float-nan-p x) (sb-ext:float-infinity-p x)))) s2))))

    ;; Stereo channel independence (L-only modulator leaves R exact 0 at amt 1 and exact 0.5*dry at amt 0.5)
    (let* ((m0 (aref (sound-samples m-mono) 0))
           (zch (make-array n :element-type 'double-float :initial-element 0.0d0))
           (m-lonly (make-sound-from-arrays (list m0 zch) :sample-rate sr :format :f64))
           (r1-ch1 (aref (sound-samples (cross-synthesise c-st m-lonly :amount 1.0d0 :fft-size 2048 :hop 512)) 1))
           (r5-ch1 (aref (sound-samples (cross-synthesise c-st m-lonly :amount 0.5d0 :fft-size 2048 :hop 512)) 1))
           (a-ch1  (aref (sound-samples c-st) 1))
           (md-r5 0.0d0))
      (is = 0.0d0 (reduce #'max r1-ch1 :key #'abs :initial-value 0.0d0))
      (dotimes (i n)
        (let ((d (abs (- (aref r5-ch1 i) (* 0.5d0 (aref a-ch1 i))))))
          (when (> d md-r5) (setf md-r5 d))))
      (is = 0.0d0 md-r5))

    ;; Chunk-size invariance (exact 0.0 across 257, 512, 1024, 4096, 65536)
    (dolist (amt (list 1.0d0 0.5d0 (make-envelope '(0.0d0 1.0d0) (list dur))))
      (let* ((ref (let ((*chunk-frames* 65536))
                    (clear-cache)
                    (sound-samples (cross-synthesise c-st m-st :amount amt :fft-size 2048 :hop 512))))
             (worst 0.0d0))
        (dolist (cs '(257 512 1024 4096))
          (let* ((got (let ((*chunk-frames* cs))
                        (clear-cache)
                        (sound-samples (cross-synthesise c-st m-st :amount amt :fft-size 2048 :hop 512)))))
            (dotimes (c 2)
              (dotimes (i n)
                (let ((d (abs (- (aref (aref ref c) i) (aref (aref got c) i)))))
                  (when (> d worst) (setf worst d)))))))
        (is = 0.0d0 worst)))

    ;; Spectral chain + concurrent eval-async / spectral-frame safety + cancellation
    (let* ((sp-x (cross-synthesise (analyse c-mono :size 1024 :hop 256)
                                   (analyse m-mono :size 1024 :hop 256) :amount 1.0d0))
           (chained (resynthesise (blur-spectrum sp-x 0.05d0)))
           (ref (sound-samples chained))
           (futures (loop repeat 4 collect (eval-async chained))))
      (dolist (f futures)
        (is equalp ref (await-sound f)))
      ;; Concurrent spectral-frame reads (exercises 64-frame checkpoint cache under lock)
      (let* ((mc (spectral-frame-count sp-x))
             (m-ref (spectral-frame sp-x 0 (1- mc)))
             (threads (loop repeat 4
                            collect (bt2:make-thread
                                     (lambda ()
                                       (equalp m-ref (spectral-frame sp-x 0 (1- mc))))))))
        (dolist (th threads)
          (true (bt2:join-thread th)))))

    ;; Validation errors
    (let ((nan (sb-kernel:make-double-float #x7ff80000 0)))
      (fail (cross-synthesise c-mono m-mono :amount -0.01d0) sound-error)
      (fail (cross-synthesise c-mono m-mono :amount 1.01d0) sound-error)
      (fail (cross-synthesise c-mono m-mono :amount nan) sound-error)
      (fail (cross-synthesise c-mono m-mono :dynamics -0.1d0) sound-error)
      (fail (cross-synthesise c-mono m-mono :dynamics 1.1d0) sound-error)
      (fail (cross-synthesise c-mono m-mono :dynamics nan) sound-error)
      (fail (cross-synthesise c-mono m-mono :order 3) sound-error)
      (fail (cross-synthesise c-mono m-mono :length :bad) sound-error)
      (fail (cross-synthesise c-mono c-st) sound-error)
      (fail (cross-synthesise c-mono (make-silence 0.1d0 :sample-rate 48000 :format :f64)) sound-error)
      (fail (cross-synthesise c-mono (analyse m-mono :size 1024 :hop 256)) sound-error)
      (fail (cross-synthesise (analyse c-mono :size 1024 :hop 256)
                              (analyse m-mono :size 2048 :hop 512)) sound-error)
      (fail (sound-samples (cross-synthesise c-mono m-mono
                                             :amount (lambda (tt) (declare (ignore tt)) 1.2d0)
                                             :fft-size 2048 :hop 512))
            sound-error)
      (fail (sound-samples (cross-synthesise c-mono m-mono
                                             :amount (lambda (tt) (declare (ignore tt)) nan)
                                             :fft-size 2048 :hop 512))
            sound-error))))
