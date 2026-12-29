(in-package #:nami-sound/engine-tests)

;;;; Engine/harness DSP tests for S2a Task 5:
;;;; - PITCH-SHIFT :METHOD :PHASE-VOCODER (intervals -24..+24 st & +100 cents,
;;;;   0-shift identity, :transient-reset nil/t/list, :formants :keep vs :shift
;;;;   on low & high multi-formant voices + sparse high-note odd/even harmonics,
;;;;   noise & consonant level/colour preservation, anti-aliasing up, smooth top
;;;;   roll-off & non-tonal air down, stereo image with & without :formants :keep,
;;;;   hit/noise/glide coverage, :region, eval-async/cancel, scaling).
;;;; - SHIFT-SPECTRUM (comparison against independent whole-sound single-sideband
;;;;   FFT reference on whole-bin, fractional, <1 Hz, and negative shifts; 0 Hz
;;;;   identity; up-then-down round-trip; DC/Nyquist anti-foldover; piece-by-piece
;;;;   :local streaming & concurrency; blur/freeze chaining; hit/noise/glide; scaling).

(defparameter *t5-voice-formants*
  '((700.0d0 160.0d0 1.0d0)
    (1800.0d0 220.0d0 0.85d0)
    (3200.0d0 300.0d0 0.65d0)))

(defun %t5-make-formant-voice (f0 dur sr &key (formants *t5-voice-formants*))
  "Synthetic 3-formant voice-like signal (harmonic source through 3 parallel
biquad resonators at 700, 1800, 3200 Hz, normalized to 0.25 RMS)."
  (let* ((n (round (* dur sr)))
         (exc (make-array n :element-type 'double-float :initial-element 0.0d0))
         (out (make-array n :element-type 'double-float :initial-element 0.0d0))
         (nharm (floor (* 0.45d0 sr) f0)))
    (loop for h from 1 to nharm
          for f = (* h f0)
          for amp = (/ 1.0d0 (expt (float h 1.0d0) 0.35d0))
          do (dotimes (i n)
               (incf (aref exc i) (* amp (sin (/ (* 2.0d0 pi f i) sr))))))
    (dolist (fm formants)
      (destructuring-bind (fc bw gain) fm
        (let* ((r (exp (/ (* (- pi) bw) sr)))
               (a1 (* -2.0d0 r (cos (/ (* 2.0d0 pi fc) sr))))
               (a2 (* r r))
               (b0 (* gain (- 1.0d0 r)))
               (y1 0.0d0) (y2 0.0d0))
          (dotimes (i n)
            (let ((y (- (* b0 (aref exc i)) (* a1 y1) (* a2 y2))))
              (setf y2 y1 y1 y)
              (incf (aref out i) y))))))
    (let* ((rms (%rms-slice out 0 n))
           (sc (/ 0.25d0 (max rms 1.0d-12))))
      (dotimes (i n out) (setf (aref out i) (* (aref out i) sc))))))

(defun %t5-analytical-formant-db (f sr &key (formants *t5-voice-formants*))
  (let* ((w (/ (* 2.0d0 pi f) sr))
         (z1 (complex (cos w) (- (sin w))))
         (z2 (* z1 z1))
         (h-tot #C(0.0d0 0.0d0)))
    (dolist (fm formants)
      (destructuring-bind (fc bw gain) fm
        (let* ((r (exp (/ (* (- pi) bw) sr)))
               (a1 (* -2.0d0 r (cos (/ (* 2.0d0 pi fc) sr))))
               (a2 (* r r))
               (b0 (* gain (- 1.0d0 r))))
          (incf h-tot (/ b0 (+ 1.0d0 (* a1 z1) (* a2 z2)))))))
    (* 20.0d0 (log (max 1.0d-12 (* (abs h-tot) (expt (max f 50.0d0) -0.35d0))) 10.0d0))))

(defun %t5-formant-curve-rmse (vec f0-out sr)
  "RMS error (dB) of output harmonics (<= 4500 Hz) against the true analytical
formant transfer curve (up to constant overall offset)."
  (let ((a 8000) (b (- (length vec) 8000))
        (errs '()) (rows '()))
    (loop for h from 1
          for f = (* h f0-out)
          while (<= f 4500.0d0)
          do (let* ((m (%goertzel-complex vec sr f :start a :end b))
                    (db (* 20.0d0 (log (max m 1.0d-12) 10.0d0)))
                    (ref (%t5-analytical-formant-db f sr)))
               (push (- db ref) errs)
               (push (list h f (- db ref)) rows)))
    (let* ((mean (/ (reduce #'+ errs) (max 1 (length errs))))
           (mse (/ (loop for e in errs sum (expt (- e mean) 2)) (max 1 (length errs)))))
      (values (sqrt mse)
              (mapcar (lambda (row) (list (first row) (second row) (- (third row) mean)))
                      (nreverse rows))))))

(defun %t5-make-resonant-consonant (n sr seed)
  "Realistic /s/ fricative: white noise through a 2nd-order bandpass at 6.5 kHz
(Q=1.4, smooth -12 dB/oct skirts rather than a zero-energy brick wall)."
  (let* ((w (%ps-make-white n seed))
         (out (make-array n :element-type 'double-float :initial-element 0.0d0))
         (w0 (* 2.0d0 pi (/ 6500.0d0 (float sr 1.0d0))))
         (alpha (/ (sin w0) (* 2.0d0 1.4d0)))
         (b0 alpha) (b2 (- alpha))
         (a0 (+ 1.0d0 alpha)) (a1 (* -2.0d0 (cos w0))) (a2 (- 1.0d0 alpha))
         (x1 0.0d0) (x2 0.0d0) (y1 0.0d0) (y2 0.0d0))
    (dotimes (i n)
      (let* ((x0 (aref w i))
             (y0 (/ (- (+ (* b0 x0) (* b2 x2)) (+ (* a1 y1) (* a2 y2))) a0)))
        (setf (aref out i) y0 x2 x1 x1 x0 y2 y1 y1 y0)))
    (let ((rms (%rms-slice out 2000 (- n 2000))))
      (dotimes (i n out)
        (setf (aref out i) (* (aref out i) (/ 0.25d0 (max rms 1.0d-12))))))))

(defun %t5-make-saw (f0 dur sr &key (amp 0.35d0) (max-hz 10000.0d0))
  (let* ((n (round (* dur sr)))
         (a (make-array n :element-type 'double-float :initial-element 0.0d0))
         (kmax (min 40 (floor (min (* 0.45d0 sr) max-hz) f0)))
         (norm 0.0d0))
    (loop for h from 1 to kmax for w = (/ 1.0d0 h)
          do (incf norm (* w w))
             (dotimes (i n) (incf (aref a i) (* w (sin (/ (* 2.0d0 pi h f0 i) sr))))))
    (let ((g (/ amp (sqrt (max 1.0d-12 norm)))))
      (dotimes (i n a) (setf (aref a i) (* (aref a i) g))))))

(defun %t5-make-plucked (f0 dur sr &key (amp 0.40d0) (tau0 0.85d0) (damp 0.25d0))
  (let* ((n (round (* dur sr)))
         (a (make-array n :element-type 'double-float :initial-element 0.0d0))
         (kmax (min 24 (floor (* 0.42d0 sr) f0)))
         (att (max 1 (round (* 0.004d0 sr))))
         (norm 0.0d0))
    (loop for h from 1 to kmax
          for w = (/ 1.0d0 (expt (float h 1.0d0) 1.15d0))
          for tau = (/ tau0 (+ 1.0d0 (* damp (1- h))))
          do (incf norm (* w w))
             (dotimes (i n)
               (let ((env (* (if (< i att) (/ (float i 1.0d0) att) 1.0d0)
                             (exp (- (/ (/ (float i 1.0d0) sr) tau))))))
                 (incf (aref a i) (* w env (sin (/ (* 2.0d0 pi h f0 i) sr)))))))
    (let ((g (/ amp (sqrt (max 1.0d-12 norm)))))
      (dotimes (i n a) (setf (aref a i) (* (aref a i) g))))))

(defun %t5-make-two-note-bass (f1 f2 dur sr)
  (let* ((a1 (%t5-make-plucked f1 (* 0.5d0 dur) sr :amp 0.38d0 :tau0 0.70d0 :damp 0.30d0))
         (a2 (%t5-make-plucked f2 (* 0.5d0 dur) sr :amp 0.38d0 :tau0 0.70d0 :damp 0.30d0))
         (n1 (length a1)) (n2 (length a2))
         (out (make-array (+ n1 n2) :element-type 'double-float)))
    (replace out a1)
    (replace out a2 :start1 n1)
    out))

(defun %t5-make-fading-chord (f0s dur sr)
  (let* ((n (round (* dur sr)))
         (out (make-array n :element-type 'double-float :initial-element 0.0d0)))
    (dolist (f0 f0s)
      (let ((nt (%t5-make-plucked f0 dur sr :amp 0.18d0 :tau0 1.2d0 :damp 0.45d0)))
        (dotimes (i n) (incf (aref out i) (aref nt i)))))
    out))

(defun %t5-measure-partials-vs-ref (got ref f0-out sr s0 s1 &key (n-p 6))
  (let ((sl-g (subseq got s0 s1))
        (sl-r (subseq ref s0 s1))
        (max-db 0.0d0)
        (max-ct 0.0d0))
    (loop for h from 1 to n-p
          for fh = (* h f0-out)
          when (< fh (* 0.42d0 sr))
            do (let* ((mr (%goertzel-complex sl-r sr fh))
                      (mg (%goertzel-complex sl-g sr fh)))
                 (when (> mr 1.0d-4)
                   (let* ((db (abs (* 20.0d0 (log (/ (max mg 1.0d-12) mr) 10.0d0))))
                          (fg (%estimate-offbin-freq sl-g sr fh))
                          (ct (abs (* 1200.0d0 (log (/ (max fg 1.0d-6) fh) 2.0d0)))))
                     (setf max-db (max max-db db)
                           max-ct (max max-ct ct))))))
    (values max-db max-ct)))

(defun %t5-env-flutter-vs-ref (got ref sr &key (s0 0.20d0) (s1 2.20d0) (win-ms 80.0d0) (step-ms 40.0d0))
  "Measures high-pass 2nd-difference flutter (dB) of GOT's fading envelope relative
to the synthesized shifted REF in 80 ms windows."
  (let* ((w (round (* win-ms 0.001d0 sr)))
         (step (round (* step-ms 0.001d0 sr)))
         (a (round (* s0 sr)))
         (b (min (- (length got) w) (round (* s1 sr))))
         (diffs (coerce (loop for p from a to b by step
                              for rg = (%rms-slice got p (+ p w))
                              for rr = (%rms-slice ref p (+ p w))
                              when (> rr 1.0d-4)
                                collect (* 20.0d0 (log (/ (max rg 1.0d-12) rr) 10.0d0)))
                        'vector))
         (m (length diffs))
         (mx 0.0d0)
         (s2 0.0d0))
    (loop for i from 1 below (1- m)
          for d = (abs (- (aref diffs i) (* 0.5d0 (+ (aref diffs (1- i)) (aref diffs (1+ i))))))
          do (when (> d mx) (setf mx d))
             (incf s2 (* d d)))
    (values mx (sqrt (/ s2 (max 1 (- m 2)))))))

(defun %t5-make-hit-train (n sr positions)
  "Generates crisp broadband decaying drum-like bursts at POSITIONS (sample indices)."
  (declare (ignore sr))
  (let ((a (make-array n :element-type 'double-float :initial-element 0.0d0))
        (rng (%ps-make-white 2400 717)))
    (dolist (pos positions a)
      (dotimes (k (min 2400 (- n pos)))
        (let ((env (exp (/ (float (- k) 1.0d0) 320.0d0))))
          (incf (aref a (+ pos k)) (* 2.5d0 env (aref rng k))))))))

(defun %t5-find-hit-onset-sample (vec center-guess &key (search-radius 2400) (win 96))
  "Finds the peak short-time RMS center of a hit near CENTER-GUESS."
  (let* ((n (length vec))
         (lo (max 0 (- center-guess search-radius)))
         (hi (min (- n win) (+ center-guess search-radius)))
         (best-i lo)
         (best-r -1.0d0))
    (loop for i from lo to hi by 4
          for r = (%rms-slice vec i (+ i win))
          when (> r best-r) do (setf best-r r best-i i))
    (+ best-i (floor win 2))))

(defun %t5-ssb-shift-whole-fft (vec sr hz)
  "Independent reference single-sideband frequency shift using ONE single
zero-padded FFT of the whole signal (2x power-of-two length, zero circular wrap)."
  (let* ((n (length vec))
         (nfft (loop for p = 2 then (* p 2) while (< p (* 2 n)) finally (return p)))
         (nbins (1+ (floor nfft 2)))
         (last (1- nbins))
         (buf (make-array nfft :element-type 'double-float :initial-element 0.0d0))
         (re (make-array nbins :element-type 'double-float))
         (im (make-array nbins :element-type 'double-float))
         (h-re (make-array nbins :element-type 'double-float :initial-element 0.0d0))
         (h-im (make-array nbins :element-type 'double-float :initial-element 0.0d0))
         (x (make-array nfft :element-type 'double-float))
         (h (make-array nfft :element-type 'double-float))
         (out (make-array n :element-type 'double-float))
         (delta (float hz 1.0d0))
         (nyq (* 0.5d0 (float sr 1.0d0)))
         (df (/ (float sr 1.0d0) nfft)))
    (when (>= (abs delta) nyq) (return-from %t5-ssb-shift-whole-fft out))
    (replace buf vec)
    (measure:fft-real buf re im)
    ;; Mute bins that would cross 0 Hz or Nyquist (matching anti-foldover spec)
    (dotimes (k nbins)
      (let ((fk (* k df)))
        (when (or (and (> delta 0.0d0) (>= (+ fk delta) nyq))
                  (and (< delta 0.0d0) (<= (+ fk delta) 0.0d0)))
          (setf (aref re k) 0.0d0 (aref im k) 0.0d0))))
    (setf (aref im 0) 0.0d0 (aref im last) 0.0d0)
    (measure:ifft-real re im x)
    (loop for k from 1 below last
          do (setf (aref h-re k) (aref im k)
                   (aref h-im k) (- (aref re k))))
    (measure:ifft-real h-re h-im h)
    (let ((dth (/ (* 2.0d0 pi delta) (float sr 1.0d0))))
      (dotimes (i n out)
        (let ((th (* dth (float i 1.0d0))))
          (setf (aref out i) (- (* (aref x i) (cos th)) (* (aref h i) (sin th)))))))))

(defun %t5-snr-db (ref got &key (start 0) (end (min (length ref) (length got))))
  (let ((sig 0.0d0) (err 0.0d0))
    (loop for i from start below end
          for r = (aref ref i)
          for g = (aref got i)
          for d = (- g r)
          do (incf sig (* r r))
             (incf err (* d d)))
    (if (<= err 1.0d-30)
        300.0d0
        (* 10.0d0 (log (/ (max sig 1.0d-30) err) 10.0d0)))))

(define-test pv-pitch-shift-intervals-unity-and-hits-tests
  :parent nami-sound/engine-tests
  (measure:load-harness-library)
  (let* ((sr 48000)
         (n (* 1 sr))
         (f0 997.0d0)
         (s (%make-tone-sound f0 1.0d0 sr :amp 0.45d0))
         (orig (copy-seq (aref (sound-samples s) 0)))
         (in-rms (%rms-slice orig 6000 (- n 6000))))

    ;; 1. Empty & short sounds + immutability
    (let ((empty (make-silence (engine:samples 0) :sample-rate sr :format :f64))
          (short (%make-tone-sound 437.3d0 (/ 128.0d0 sr) sr)))
      (is = 0 (sound-frames (pitch-shift empty 7 :method :phase-vocoder)))
      (is = 0 (length (aref (sound-samples (pitch-shift empty 7 :method :phase-vocoder)) 0)))
      (is = 128 (sound-frames (pitch-shift short 7 :method :phase-vocoder :formants :keep)))
      (is = 128 (length (aref (sound-samples (pitch-shift short 7 :method :phase-vocoder :formants :keep)) 0))))

    ;; 2. 0-shift returns the input almost exactly (both :shift and :keep)
    (dolist (fm '(:shift :keep))
      (let* ((ps0 (pitch-shift s 0 :method :phase-vocoder :formants fm))
             (v0 (aref (sound-samples ps0) 0))
             (snr (%t5-snr-db orig v0)))
        (format t "~&; Task 5 PV 0-shift (:formants ~A): SNR=~,1F dB~%" fm snr)
        (is = n (sound-frames ps0))
        (is = n (length v0))
        (true (>= snr 250.0d0) "0-shift SNR ~,1F dB < 250 dB" snr)))

    ;; 3. Intervals: -24, -12, -5, +7, +12, +24 semitones, +100 cents, 1.5 ratio
    (dolist (spec '((-24 :semitones) (-12 :semitones) (-5 :semitones)
                    (7 :semitones) (12 :semitones) (24 :semitones)
                    (100 :cents) (1.5d0 :ratio)))
      (destructuring-bind (amt unit) spec
        (let* ((scale (ecase unit
                        (:semitones (expt 2.0d0 (/ (float amt 1.0d0) 12.0d0)))
                        (:cents     (expt 2.0d0 (/ (float amt 1.0d0) 1200.0d0)))
                        (:ratio     (float amt 1.0d0))))
               (exp-f (* f0 scale))
               (ps (pitch-shift s amt :unit unit :method :phase-vocoder))
               (v (aref (sound-samples ps) 0))
               (meas-f (%estimate-offbin-freq (subseq v 6000 (- n 6000)) sr exp-f))
               (cents (abs (* 1200.0d0 (log (/ meas-f exp-f) 2.0d0))))
               (out-rms (%rms-slice v 6000 (- n 6000)))
               (lvl-db (* 20.0d0 (log (/ (max out-rms 1.0d-12) in-rms) 10.0d0))))
          (format t "~&; Task 5 PV pitch-shift (~A ~A): exp=~,1FHz meas=~,2FHz err=~,4F cents | lvl=~,2F dB~%"
                  amt unit exp-f meas-f cents lvl-db)
          (is = n (sound-frames ps))
          (is = n (length v))
          (true (<= cents 0.01d0) "pitch-shift (~A ~A) err ~,4F cents > 0.01" amt unit cents)
          (true (<= (abs lvl-db) 0.05d0) "pitch-shift (~A ~A) lvl ~,3F dB > 0.05" amt unit lvl-db))))

    ;; 4. Hits & :transient-reset (default nil vs explicit hit list in original sound coords)
    (let* ((hit-pos '(12000 28800)) ;; 0.25 s and 0.60 s
           (hit-times '(0.25d0 0.60d0))
           (h-arr (%t5-make-hit-train n sr hit-pos))
           (h-snd (make-sound-from-arrays h-arr :sample-rate sr :format :f64))
           (ref-onsets (mapcar (lambda (p) (%t5-find-hit-onset-sample h-arr p)) hit-pos)))
      ;; Default equals :transient-reset nil bit-for-bit
      (is equalp
          (aref (sound-samples (pitch-shift h-snd 7 :method :phase-vocoder)) 0)
          (aref (sound-samples (pitch-shift h-snd 7 :method :phase-vocoder :transient-reset nil)) 0))
      ;; Hit landing times across -24, -12, -5, +7, +12, +24 st with hit-time list
      (dolist (st '(-24 -12 -5 7 12 24))
        (let* ((ps-lst (pitch-shift h-snd st :method :phase-vocoder :transient-reset hit-times))
               (vl (aref (sound-samples ps-lst) 0))
               (max-ms (loop for pos in hit-pos
                             for ref-o in ref-onsets
                             for got-o = (%t5-find-hit-onset-sample vl pos)
                             maximize (* 1000.0d0 (/ (abs (- got-o ref-o)) (float sr 1.0d0)))))
               (pk-lst (%peak-slice vl 11000 14000))
               (pk-nil (%peak-slice (aref (sound-samples (pitch-shift h-snd st :method :phase-vocoder)) 0)
                                    11000 14000)))
          (format t "~&; Task 5 PV hit landing (~3@Dst): max-timing-err=~,2F ms | peak list=~,3F vs nil=~,3F~%"
                  st max-ms pk-lst pk-nil)
          (is = n (length vl))
          (true (<= max-ms 1.0d0) "hit landing (~@Dst) err ~,2F ms > 1.0" st max-ms)))
      ;; :transient-reset t runs cleanly on percussive hits
      (let ((vt (aref (sound-samples (pitch-shift h-snd 7 :method :phase-vocoder :transient-reset t)) 0)))
        (is = n (length vt))
        (true (> (%peak-slice vt 11000 14000) 0.1d0))))

    ;; 4b. Hit times with :region refer to the original sound; outside hits are ignored.
    ;;     Includes the reviewer's recipe: hit at 1.2 s inside :region '(0.5 2.5) at -24 st,
    ;;     plus marks before (0.2 s) and after (2.7 s) the region.
    (let* ((nr (* 3 sr))
           (h-pos (list (round (* 0.20d0 sr)) (round (* 1.20d0 sr)) (round (* 2.70d0 sr))))
           (h-arr (%t5-make-hit-train nr sr h-pos))
           (s0 (make-sound-from-arrays h-arr :sample-rate sr :format :f64))
           (s-mk (add-mark (add-mark (add-mark s0 :m1 0.20d0) :m2 1.20d0) :m3 2.70d0))
           (all-marks (mapcar (lambda (m) (engine:samples (mark-position m))) (sound-marks s-mk)))
           (reg '(0.50d0 2.50d0))
           (ref-in (%t5-find-hit-onset-sample h-arr (second h-pos))))
      ;; Out-of-original-sound hit time still signals SOUND-ERROR
      (fail (pitch-shift s-mk -24 :method :phase-vocoder :transient-reset '(-0.01d0) :region reg) sound-error)
      (fail (pitch-shift s-mk -24 :method :phase-vocoder :transient-reset '(3.50d0) :region reg) sound-error)
      ;; Only out-of-region hits match :transient-reset nil bit-for-bit
      (is equalp
          (aref (sound-samples (pitch-shift s-mk -24 :method :phase-vocoder
                                            :transient-reset '(0.20d0 2.70d0) :region reg :crossfade 0)) 0)
          (aref (sound-samples (pitch-shift s-mk -24 :method :phase-vocoder
                                            :transient-reset nil :region reg :crossfade 0)) 0))
      ;; Passing all marks (or just '(1.2d0)) lands the 1.2 s hit within <= 1.0 ms
      (dolist (spec (list (cons :all-marks all-marks) (cons :single '(1.20d0))))
        (let* ((ps (pitch-shift s-mk -24 :method :phase-vocoder
                                :transient-reset (cdr spec) :region reg :crossfade 0))
               (v (aref (sound-samples ps) 0))
               (got (%t5-find-hit-onset-sample v (second h-pos)))
               (err-ms (* 1000.0d0 (/ (abs (- got ref-in)) (float sr 1.0d0)))))
          (format t "~&; Point 2 pitch-shift -24st :region (~A): hit-err=~,2F ms~%" (car spec) err-ms)
          (true (<= err-ms 1.0d0)
                "pitch-shift -24st :region (~A) hit err ~,2F ms > 1.0 ms" (car spec) err-ms))))

    ;; 5. :region, eval-async + cancel, and source immutability
    (let* ((reg (list (engine:samples 12000) (engine:samples 36000)))
           (ps-reg (pitch-shift s 7 :method :phase-vocoder :formants :keep :region reg :crossfade 0))
           (v-reg (aref (await-sound (eval-async ps-reg)) 0)))
      (is = n (sound-frames ps-reg))
      (is = (aref orig 1000) (aref v-reg 1000))
      (is = (aref orig 42000) (aref v-reg 42000))
      (let ((saw-p nil) (should-cancel nil)
            (p-can (pitch-shift s 7 :method :phase-vocoder :formants :keep)))
        (fail (nami-sound::pull-frames p-can 0 n
                                       :progress-fn (lambda (p) (when (> p 0.2d0) (setf saw-p t should-cancel t)))
                                       :cancel-check-fn (lambda () should-cancel))
              sound-cancelled)
        (true saw-p)))
    (is equalp orig (aref (sound-samples s) 0))))

(define-test pv-pitch-shift-formants-and-noise-tests
  :parent nami-sound/engine-tests
  (measure:load-harness-library)
  (let ((sr 48000))
    ;; 1. Multi-formant voice (F1=700, F2=1800, F3=3200 Hz) at low (113.7, 223.7 Hz)
    ;;    and high (443.1, 587.3 Hz) notes, shifted down (-12, -5) and up (+7, +12).
    (dolist (f0 '(113.7d0 223.7d0 443.1d0 587.3d0))
      (let* ((v (%t5-make-formant-voice f0 0.75d0 sr))
             (s (make-sound-from-arrays v :sample-rate sr :format :f64)))
        (dolist (st '(-12 -5 7 12))
          (let* ((scale (expt 2.0d0 (/ (float st 1.0d0) 12.0d0)))
                 (f0-out (* f0 scale))
                 (v-sh (aref (sound-samples (pitch-shift s st :method :phase-vocoder :formants :shift)) 0))
                 (v-kp (aref (sound-samples (pitch-shift s st :method :phase-vocoder :formants :keep)) 0))
                 (e-sh (%t5-formant-curve-rmse v-sh f0-out sr))
                 (e-kp (%t5-formant-curve-rmse v-kp f0-out sr)))
            (format t "~&; Task 5 formants (f0=~5,1FHz ~3@Dst): SHIFT rmse=~,2F dB | KEEP rmse=~,2F dB~%"
                    f0 st e-sh e-kp)
            (true (<= e-kp 4.0d0)
                  "Expected :formants :keep RMSE ~,2F dB <= 4.0 at f0=~,1F ~@Dst"
                  e-kp f0 st)
            (true (< e-kp e-sh)
                  "Expected :formants :keep (~,2F dB) < :shift (~,2F dB) at f0=~,1F ~@Dst"
                  e-kp e-sh f0 st)))))

    ;; 2. High-note sparse-harmonic check (443.1 Hz shifted -12 st -> 221.55 Hz):
    ;;    Odd harmonics (newly created halfway between original 443 Hz partials) must NOT
    ;;    be systematically crushed relative to even harmonics (proves formant tracking,
    ;;    not single-harmonic tracking!).
    (let* ((v (%t5-make-formant-voice 443.1d0 0.75d0 sr))
           (s (make-sound-from-arrays v :sample-rate sr :format :f64))
           (v-kp (aref (sound-samples (pitch-shift s -12 :method :phase-vocoder :formants :keep)) 0)))
      (multiple-value-bind (rmse rows) (%t5-formant-curve-rmse v-kp 221.55d0 sr)
        (let* ((odd-errs  (loop for r in rows when (and (>= (first r) 3) (oddp (first r))) collect (third r)))
               (even-errs (loop for r in rows when (and (>= (first r) 2) (evenp (first r))) collect (third r)))
               (odd-mean  (/ (reduce #'+ odd-errs) (length odd-errs)))
               (even-mean (/ (reduce #'+ even-errs) (length even-errs)))
               (gap (abs (- even-mean odd-mean))))
          (format t "~&; Task 5 high-note 443.1Hz -12st odd-vs-even: rmse=~,2F dB odd-mean=~,2F dB even-mean=~,2F dB gap=~,2F dB~%"
                  rmse odd-mean even-mean gap)
          (true (<= gap 2.5d0) "443.1Hz -12st odd/even gap ~,2F dB > 2.5" gap))))

    ;; 3. Noise & resonant /s/ consonant level and passband spectral colour under
    ;;    pure True-Envelope filtering (no voiced/unvoiced switching, no original mixing!)
    (let* ((n (* 1 sr))
           (octs '((125.0d0 . 250.0d0) (250.0d0 . 500.0d0) (500.0d0 . 1000.0d0)
                   (1000.0d0 . 2000.0d0) (2000.0d0 . 4000.0d0) (4000.0d0 . 8000.0d0)))
           (s-band '((4000.0d0 . 6000.0d0) (6000.0d0 . 8000.0d0) (8000.0d0 . 10000.0d0)))
           (w (%ps-make-white n 1234))
           (p (%ps-make-pink n 5678))
           (cons-s (%t5-make-resonant-consonant n sr 9191)))
      (dolist (spec (list (list :white w octs)
                          (list :pink  p octs)
                          (list :consonant-s cons-s s-band)))
        (destructuring-bind (tag arr bands) spec
          (let* ((s (make-sound-from-arrays arr :sample-rate sr :format :f64))
                 (in-rms (%rms-slice arr 6000 (- n 6000)))
                 (in-db (%ps-welch-band-db (list (subseq arr 6000 (- n 6000))) sr bands :nfft 4096 :step 2048)))
            (dolist (st '(-12 -5 7 12))
              (let* ((v (aref (sound-samples (pitch-shift s st :method :phase-vocoder :formants :keep)) 0))
                     (out-rms (%rms-slice v 6000 (- n 6000)))
                     (lvl-db (* 20.0d0 (log (/ (max out-rms 1.0d-12) in-rms) 10.0d0)))
                     (out-db (%ps-welch-band-db (list (subseq v 6000 (- n 6000))) sr bands :nfft 4096 :step 2048))
                     (max-col (reduce #'max (mapcar #'- out-db in-db) :key #'abs)))
                (format t "~&; Task 5 ~11A ~3@Dst :keep -> lvl=~5,2@F dB max-band=~,2F dB~%"
                        tag st lvl-db max-col)
                (true (< max-col (if (eq tag :pink) 4.0d0 2.0d0))
                      "~A ~@Dst max-band ~,2F dB exceeded limit" tag st max-col)
                (true (< (abs lvl-db) (if (and (eq tag :white) (= st -12)) 4.0d0 3.0d0))
                      "~A ~@Dst lvl ~,2F dB exceeded limit" tag st lvl-db)))))))))

(define-test pv-pitch-shift-high-note-keep-fade-tests
  :parent nami-sound/engine-tests
  (measure:load-harness-library)
  ;; High-note :formants :keep tests (PR #37 blocker fix):
  ;; Pitch follower sees up to min(4500 Hz, Nyquist) and fades formant correction
  ;; smoothly out across 700..1000 Hz so notes above 1000 Hz behave like :shift.
  ;;
  ;; Known overshoot note (accepted for S2a, scheduled as S2b's first task):
  ;; %pv-true-envelope-log applies its sub-f0 flat hold after cepstral liftering,
  ;; which leaves a ~+3..+7.6 dB overshoot on pure 1/h tones whose fundamental is
  ;; the strongest partial. Keeping %pv-true-envelope-log unchanged preserves the
  ;; approved voice (< 0.01 dB) and bass (0.00 dB) listening results; the asymmetric
  ;; bounds below (-2.5 dB .. +8.5 dB below 700 Hz; -2.5 dB below min(exp,:shift)
  ;; .. +4.5 dB above max(exp,:shift) in 700..1000 Hz) catch real level drops without
  ;; hiding the known overshoot.
  (flet ((make-1-over-h (f0 dur sr)
           (let* ((n (round (* dur sr)))
                  (nyq (* 0.48d0 sr))
                  (a (make-array n :element-type 'double-float :initial-element 0.0d0))
                  (max-h (max 1 (floor nyq f0))))
             (dotimes (i n)
               (let ((sum 0.0d0) (tsec (/ (float i 1.0d0) sr)))
                 (loop for h from 1 to max-h
                       do (incf sum (/ (sin (* 2.0d0 pi f0 h tsec)) (float h 1.0d0))))
                 (setf (aref a i) (* 0.3d0 sum))))
             (make-sound-from-arrays a :sample-rate sr :format :f64)))
         (make-vibrato-1-over-h (f0 cents rate dur sr)
           (let* ((n (round (* dur sr)))
                  (nyq (* 0.48d0 sr))
                  (a (make-array n :element-type 'double-float :initial-element 0.0d0))
                  (ph 0.0d0)
                  (max-h (max 1 (floor nyq (* f0 (expt 2.0d0 (/ cents 1200.0d0)))))))
             (dotimes (i n)
               (let* ((tsec (/ (float i 1.0d0) sr))
                      (f (* f0 (expt 2.0d0 (/ (* cents (sin (* 2.0d0 pi rate tsec))) 1200.0d0)))))
                 (incf ph (/ (* 2.0d0 pi f) sr))
                 (let ((sum 0.0d0))
                   (loop for h from 1 to max-h
                         do (incf sum (/ (sin (* h ph)) (float h 1.0d0))))
                   (setf (aref a i) (* 0.3d0 sum)))))
             (make-sound-from-arrays a :sample-rate sr :format :f64)))
         (make-glide-1-over-h (f-start f-end dur sr)
           (let* ((n (round (* dur sr)))
                  (nyq (* 0.48d0 sr))
                  (a (make-array n :element-type 'double-float :initial-element 0.0d0))
                  (ph 0.0d0))
             (dotimes (i n)
               (let* ((u (/ (float i 1.0d0) (max 1 (1- n))))
                      (f (* f-start (expt (/ f-end f-start) u)))
                      (max-h (max 1 (floor nyq f))))
                 (incf ph (/ (* 2.0d0 pi f) sr))
                 (let ((sum 0.0d0))
                   (loop for h from 1 to max-h
                         do (incf sum (/ (sin (* h ph)) (float h 1.0d0))))
                   (setf (aref a i) (* 0.3d0 sum)))))
             (make-sound-from-arrays a :sample-rate sr :format :f64)))
         (db-ratio (a b)
           (* 20.0d0 (log (/ (max a 1.0d-12) (max b 1.0d-12)) 10.0d0)))
         (short-term-stats (in-arr out-arr sr)
           (let* ((n (length in-arr))
                  (w (max 32 (round (* 0.050d0 sr))))
                  (step (max 16 (round (* 0.020d0 sr))))
                  (margin (max w (round (* 0.080d0 sr))))
                  (vals '()))
             (loop for pos from margin to (- n margin w) by step
                   do (let ((ri (%rms-slice in-arr pos (+ pos w)))
                            (ro (%rms-slice out-arr pos (+ pos w))))
                        (when (> ri 1.0d-6)
                          (push (* 20.0d0 (log (/ (max ro 1.0d-12) ri) 10.0d0)) vals))))
             (setf vals (nreverse vals))
             (let ((mn (reduce #'min vals))
                   (mx (reduce #'max vals))
                   (max-step 0.0d0))
               (loop for (a b) on vals while b
                     do (setf max-step (max max-step (abs (- b a)))))
               (values mn mx max-step)))))
    (dolist (sr '(8000 44100 48000 96000))
      (let* ((low-sr-p (= sr 8000))
             (hi-lim (if low-sr-p 2.0d0 1.0d0))
             (b5-levels (make-hash-table))
             (c6-levels (make-hash-table)))
        ;; 1. Steady 1/h notes from 400 to 4000 Hz at -5, +3, +7, +12 st
        (dolist (f0 '(400.3d0 523.3d0 659.3d0 700.3d0
                      740.3d0 850.3d0 932.3d0 987.8d0
                      1046.5d0 1568.0d0 2000.3d0 3000.3d0 3999.7d0))
          (when (< f0 (* 0.45d0 sr))
            (let* ((s (make-1-over-h f0 0.40d0 sr))
                   (in-arr (aref (sound-samples s) 0))
                   (n (length in-arr))
                   (lo (floor n 5))
                   (hi (- n lo))
                   (in-rms (%rms-slice in-arr lo hi)))
              (dolist (st '(-5 3 7 12))
                (let* ((ratio (expt 2.0d0 (/ (float st 1.0d0) 12.0d0)))
                       (exp-db (* -20.0d0 (log ratio 10.0d0))))
                  (when (< (* f0 ratio) (* 0.45d0 sr))
                    (let* ((v-kp (aref (sound-samples
                                        (pitch-shift s st :method :phase-vocoder :formants :keep)) 0))
                           (kp-db (db-ratio (%rms-slice v-kp lo hi) in-rms)))
                      (when (= f0 987.8d0) (setf (gethash st b5-levels) kp-db))
                      (when (= f0 1046.5d0) (setf (gethash st c6-levels) kp-db))
                      (cond
                        ;; Below fade (400..700 Hz): error from known answer -20*log10(ratio)
                        ((<= f0 701.0d0)
                         (let ((err (- kp-db exp-db)))
                           (format t "~&; High-note :keep @~5DHz f0=~6,1F ~3@Dst: lvl=~6,2@FdB (exp ~5,2@F, err=~5,2@FdB)~%"
                                   sr f0 st kp-db exp-db err)
                           (true (and (>= err -2.5d0) (<= err 8.5d0))
                                 "@~DHz f0=~,1F ~@Dst err ~,2F dB outside [-2.5, +8.5] (lvl=~,2F, exp=~,2F)"
                                 sr f0 st err kp-db exp-db)))
                        ;; Inside fade (700..1000 Hz): between known answer and :shift
                        ((< f0 1000.0d0)
                         (let* ((v-sh (aref (sound-samples
                                             (pitch-shift s st :method :phase-vocoder :formants :shift)) 0))
                                (sh-db (db-ratio (%rms-slice v-sh lo hi) in-rms))
                                (lo-b (min exp-db sh-db))
                                (hi-b (max exp-db sh-db)))
                           (format t "~&; High-note :keep @~5DHz f0=~6,1F ~3@Dst: lvl=~6,2@FdB (range [~5,2@F..~5,2@F])~%"
                                   sr f0 st kp-db lo-b hi-b)
                           (true (and (>= kp-db (- lo-b 2.5d0)) (<= kp-db (+ hi-b 4.5d0)))
                                 "@~DHz f0=~,1F ~@Dst lvl ~,2F dB outside [~,2F-2.5, ~,2F+4.5]"
                                 sr f0 st kp-db lo-b hi-b)))
                        ;; Above fade (> 1000 Hz): behaves like :shift (~0 dB)
                        (t
                         (format t "~&; High-note :keep @~5DHz f0=~6,1F ~3@Dst: lvl=~6,2@FdB (lim +-~,1FdB)~%"
                                 sr f0 st kp-db hi-lim)
                         (true (<= (abs kp-db) hi-lim)
                               "@~DHz f0=~,1F ~@Dst |lvl| ~,2F dB > ~,1F dB"
                               sr f0 st (abs kp-db) hi-lim))))))))))
        ;; 2. No level jump across 988 Hz (B5) -> 1047 Hz (C6) boundary (<= 0.5 dB)
        (dolist (st '(-5 3 7 12))
          (let ((lb (gethash st b5-levels))
                (lc (gethash st c6-levels)))
            (when (and lb lc)
              (let ((jump (abs (- lc lb))))
                (format t "~&; High-note B5->C6 jump @~5DHz ~3@Dst: B5=~5,2@F C6=~5,2@F jump=~,2F dB~%"
                        sr st lb lc jump)
                (true (<= jump 0.5d0)
                      "@~DHz ~@Dst B5->C6 jump ~,2F dB > 0.5 dB" sr st jump)))))
        ;; 3. Vibrato (+-50 cents, 5 Hz) around 1000 Hz & slow glide 500 -> 2000 Hz
        (let* ((sv (make-vibrato-1-over-h 1000.0d0 50.0d0 5.0d0 0.80d0 sr))
               (va (aref (sound-samples sv) 0))
               (f-end-g (min 2000.0d0 (* 0.42d0 sr)))
               (sg (make-glide-1-over-h 500.0d0 f-end-g 1.50d0 sr))
               (ga (aref (sound-samples sg) 0))
               (vib-span-lim (if low-sr-p 1.5d0 0.5d0))
               (vib-step-lim (if low-sr-p 0.75d0 0.25d0))
               (glide-step-lim (if low-sr-p 2.0d0 1.5d0)))
          (dolist (st '(-5 3 7 12))
            (let ((ratio (expt 2.0d0 (/ (float st 1.0d0) 12.0d0))))
              (when (< (* 1050.0d0 ratio) (* 0.46d0 sr))
                (let ((out (aref (sound-samples
                                  (pitch-shift sv st :method :phase-vocoder :formants :keep)) 0)))
                  (multiple-value-bind (mn mx ms) (short-term-stats va out sr)
                    (let ((span (- mx mn)))
                      (format t "~&; High-note vib1000 @~5DHz ~3@Dst: [~5,2@F..~5,2@F] span=~,2F step=~,2F dB~%"
                              sr st mn mx span ms)
                      (true (<= span vib-span-lim)
                            "@~DHz vib1000 ~@Dst span ~,2F dB > ~,2F" sr st span vib-span-lim)
                      (true (<= ms vib-step-lim)
                            "@~DHz vib1000 ~@Dst step ~,2F dB > ~,2F" sr st ms vib-step-lim)))))
              (when (< (* f-end-g ratio) (* 0.46d0 sr))
                (let ((out (aref (sound-samples
                                  (pitch-shift sg st :method :phase-vocoder :formants :keep)) 0)))
                  (multiple-value-bind (mn mx ms) (short-term-stats ga out sr)
                    (format t "~&; High-note glide   @~5DHz ~3@Dst: [~5,2@F..~5,2@F] step=~,2F dB~%"
                            sr st mn mx ms)
                    (true (<= ms glide-step-lim)
                          "@~DHz glide ~@Dst step ~,2F dB > ~,2F" sr st ms glide-step-lim)
                    (true (>= mn -6.5d0)
                          "@~DHz glide ~@Dst min ~,2F dB < -6.5" sr st mn)))))))))))

(define-test pv-pitch-shift-aliasing-top-edge-and-stereo-tests
  :parent nami-sound/engine-tests
  (measure:load-harness-library)
  (let* ((sr 48000)
         (n (* 1 sr)))
    ;; 1. Anti-aliasing when shifting UP: 18 kHz tone shifted +12 st (36 kHz > 24 kHz Nyquist)
    ;;    must be rejected cleanly with zero aliased foldback at 12 kHz!
    (let* ((hi-s (%make-tone-sound 18000.0d0 0.5d0 sr :amp 0.5d0))
           (v-up (aref (sound-samples (pitch-shift hi-s 12 :method :phase-vocoder)) 0))
           (rms-up (%rms-slice v-up 4000 20000))
           (fold-m (%goertzel-complex v-up sr 12000.0d0 :start 4000 :end 20000))
           (rms-db (* 20.0d0 (log (max rms-up 1.0d-12) 10.0d0))))
      (format t "~&; Task 5 anti-aliasing (18kHz +12st): out-rms=~,1F dB fold-12kHz=~,2E~%" rms-db fold-m)
      (true (<= rms-db -140.0d0) "anti-aliasing ~,1F dB > -140" rms-db)
      (true (< fold-m 1.0d-4)))

    ;; 2. Shifting DOWN top edge:
    ;;    Both :shift and :keep roll off smoothly across [10.2..12.0 kHz] and stay
    ;;    silent above 12 kHz (NO brick-wall cliff and NO refill from original!).
    (let* ((w (%ps-make-white n 4242))
           (sw (make-sound-from-arrays w :sample-rate sr :format :f64))
           (v-sh (aref (sound-samples (pitch-shift sw -12 :method :phase-vocoder :formants :shift)) 0))
           (v-kp (aref (sound-samples (pitch-shift sw -12 :method :phase-vocoder :formants :keep)) 0))
           (edge-bands '((8000.0d0 . 9000.0d0) (10500.0d0 . 11500.0d0) (13000.0d0 . 18000.0d0)))
           (sh-e (%ps-welch-band-db (list (subseq v-sh 4000 (- n 4000))) sr edge-bands :nfft 4096 :step 2048))
           (kp-e (%ps-welch-band-db (list (subseq v-kp 4000 (- n 4000))) sr edge-bands :nfft 4096 :step 2048))
           (sh-taper (- (second sh-e) (first sh-e)))
           (kp-taper (- (second kp-e) (first kp-e)))
           (kp-above (- (third kp-e) (first kp-e))))
      (format t "~&; Task 5 -12st top-edge: :shift taper=~,2F dB | :keep taper=~,2F dB, above-13k=~,1F dB~%"
              sh-taper kp-taper kp-above)
      (true (< -18.0d0 sh-taper -2.5d0))
      (true (< -18.0d0 kp-taper -2.5d0))
      (true (<= kp-above -110.0d0) "top roll-off above 13kHz ~,1F dB > -110" kp-above))
    (let* ((t15 (%make-tone-sound 15017.3d0 0.5d0 sr :amp 0.45d0))
           (vk (aref (sound-samples (pitch-shift t15 -12 :method :phase-vocoder :formants :keep)) 0))
           (m-shifted (%goertzel-complex vk sr 7508.65d0 :start 4000 :end 20000))
           (m-ghost   (%goertzel-complex vk sr 15017.3d0 :start 4000 :end 20000))
           (rej-db (* 20.0d0 (log (/ (max m-ghost 1.0d-12) (max m-shifted 1.0d-12)) 10.0d0))))
      (format t "~&; Task 5 15kHz tone -12st :keep: shifted-7.5k=~,4F ghost-15k=~,2E (rej=~,1F dB)~%"
              m-shifted m-ghost rej-db)
      (true (> m-shifted 0.04d0))
      (true (<= rej-db -150.0d0) "15kHz ghost rejection ~,1F dB > -150" rej-db))

    ;; 3. Stereo image preservation with AND without :formants :keep
    (let* ((base (%t5-make-formant-voice 223.7d0 0.6d0 sr))
           (len (length base))
           (delay 12)
           (r-del (make-array len :element-type 'double-float :initial-element 0.0d0))
           (r-pan (make-array len :element-type 'double-float)))
      (loop for i from delay below len do (setf (aref r-del i) (aref base (- i delay))))
      (dotimes (i len) (setf (aref r-pan i) (* 0.25d0 (aref base i))))
      (let ((s-mono2 (make-sound-from-arrays (list base (copy-seq base)) :sample-rate sr :format :f64))
            (s-del   (make-sound-from-arrays (list base r-del) :sample-rate sr :format :f64))
            (s-pan   (make-sound-from-arrays (list base r-pan) :sample-rate sr :format :f64)))
        (dolist (fm '(:shift :keep))
          (let* ((c-mono (sound-samples (pitch-shift s-mono2 7 :method :phase-vocoder :formants fm)))
                 (c-del  (sound-samples (pitch-shift s-del   7 :method :phase-vocoder :formants fm)))
                 (c-pan  (sound-samples (pitch-shift s-pan   7 :method :phase-vocoder :formants fm)))
                 (lag (%cross-corr-lag (aref c-del 0) (aref c-del 1) 40 :start 6000 :end (- len 6000)))
                 (ild-in (* 20.0d0 (log 4.0d0 10.0d0)))
                 (ild-out (* 20.0d0 (log (/ (max (%rms-slice (aref c-pan 0) 6000 (- len 6000)) 1.0d-12)
                                            (max (%rms-slice (aref c-pan 1) 6000 (- len 6000)) 1.0d-12))
                                         10.0d0)))
                 (ild-err (abs (- ild-out ild-in))))
            ;; Linked PV preserves IPD (phase angle), so carrier lag scales by 1/scale (= round(12/1.498) = 8)
            ;; and stays identical with and without :formants :keep, while ILD stays within 0.01 dB!
            (let ((exp-lag (round (/ (float delay 1.0d0) (expt 2.0d0 (/ 7.0d0 12.0d0))))))
              (format t "~&; Task 5 stereo (:formants ~A +7st): delay-lag=~D (exp ~D) ild-err=~,4F dB~%"
                      fm lag exp-lag ild-err)
              (is equalp (aref c-mono 0) (aref c-mono 1))
              (is = exp-lag lag)
              (true (<= ild-err 0.01d0) "stereo ILD error ~,4F dB > 0.01" ild-err))))))

    ;; 4. Standing-rule signal coverage: gliding harmonic sound (+7st, -5st, :shift & :keep)
    (let* ((glide (let ((a (make-array n :element-type 'double-float)) (ph 0.0d0))
                    (dotimes (i n a)
                      (let ((f (+ 220.0d0 (* 220.0d0 (/ (float i 1.0d0) n)))))
                        (incf ph (/ (* 2.0d0 pi f) sr))
                        (setf (aref a i) (+ (* 0.25d0 (sin ph)) (* 0.15d0 (sin (* 2.0d0 ph)))
                                            (* 0.10d0 (sin (* 3.0d0 ph)))))))))
           (sg (make-sound-from-arrays glide :sample-rate sr :format :f64)))
      (dolist (fm '(:shift :keep))
        (dolist (st '(-5 7))
          (let* ((vg (aref (sound-samples (pitch-shift sg st :method :phase-vocoder :formants fm)) 0))
                 (rms-in (%rms-slice glide 6000 (- n 6000)))
                 (rms-out (%rms-slice vg 6000 (- n 6000)))
                 (lvl (* 20.0d0 (log (/ (max rms-out 1.0d-12) rms-in) 10.0d0))))
            (format t "~&; Task 5 glide (~3@Dst :formants ~A): lvl=~,2F dB~%" st fm lvl)
            (false (some (lambda (x) (or (sb-ext:float-nan-p x) (sb-ext:float-infinity-p x))) vg))
            (true (<= (abs lvl) (if (eq fm :shift) 0.1d0 2.5d0))
                  "glide (~@Dst :formants ~A) lvl ~,2F dB exceeded limit" st fm lvl)))))))

(define-test shift-spectrum-ssb-reference-and-piecewise-tests
  :parent nami-sound/engine-tests
  (measure:load-harness-library)
  (let* ((sr 48000)
         (n (* 1 sr))
         ;; Off-bin 2-tone complex: 437.3 Hz + 874.6 Hz
         (arr (let ((a (make-array n :element-type 'double-float)))
                (dotimes (i n a)
                  (setf (aref a i) (+ (* 0.40d0 (sin (/ (* 2.0d0 pi 437.3d0 i) sr)))
                                      (* 0.30d0 (sin (/ (* 2.0d0 pi 874.6d0 i) sr))))))))
         (orig (copy-seq arr))
         (s (make-sound-from-arrays arr :sample-rate sr :format :f64)))

    ;; 1. 0 Hz shift returns the input exact to <= 1e-14 (f64)
    (let* ((v0 (aref (sound-samples (shift-spectrum s 0.0d0 :fft-size 2048 :hop 512)) 0))
           (max-err (loop for i below n maximize (abs (- (aref v0 i) (aref orig i))))))
      (format t "~&; Task 5 shift-spectrum 0 Hz: max-err=~,3E~%" max-err)
      (true (<= max-err 1.0d-14)))

    ;; 2. Compare against independent whole-sound single-sideband FFT reference across:
    ;;    whole-bin (+23.4375, +93.75), fractional (+10.0, +85.0, +120.0), sub-1-Hz (+0.35, -0.50),
    ;;    and negative (-37.3, -85.0) shifts!
    (dolist (hz '(23.4375d0 93.75d0 10.0d0 85.0d0 120.0d0 0.35d0 -0.50d0 -37.3d0 -85.0d0))
      (let* ((got (aref (sound-samples (shift-spectrum s hz :fft-size 2048 :hop 512)) 0))
             (ref (%t5-ssb-shift-whole-fft orig sr hz))
             ;; Compare interior [4096..n-4096) (away from whole-FFT boundary transient)
             (snr (%t5-snr-db ref got :start 4096 :end (- n 4096)))
             (f1-exp (+ 437.3d0 hz))
             (f2-exp (+ 874.6d0 hz))
             (f1-got (%estimate-offbin-freq (subseq got 4096 (- n 4096)) sr f1-exp))
             (f2-got (%estimate-offbin-freq (subseq got 4096 (- n 4096)) sr f2-exp))
             (df-max (max (abs (- f1-got f1-exp)) (abs (- f2-got f2-exp)))))
        (format t "~&; Task 5 shift-spectrum (~8,4@F Hz): SNR-vs-SSB=~,1F dB | freq-err=~,4F Hz~%"
                hz snr df-max)
        (true (>= snr 60.0d0) "shift-spectrum ~,2F Hz SNR ~,1F dB < 60.0 vs SSB ref" hz snr)
        (true (<= df-max 0.01d0) "shift-spectrum ~,2F Hz freq err ~,4F Hz > 0.01" hz df-max)))

    ;; 3. Up-then-down round-trip (+85 Hz then -85 Hz) restores in-band content cleanly
    (let* ((rt (aref (sound-samples (shift-spectrum (shift-spectrum s 85.0d0) -85.0d0)) 0))
           (snr (%t5-snr-db orig rt :start 4096 :end (- n 4096))))
      (format t "~&; Task 5 shift-spectrum (+85 then -85 Hz round-trip): SNR=~,1F dB~%" snr)
      (true (>= snr 100.0d0) "shift-spectrum round-trip SNR ~,1F dB < 100" snr))

    ;; 4. Anti-foldover at 0 Hz (50 Hz tone shifted -85 Hz) and Nyquist (23950 Hz shifted +85 Hz),
    ;;    plus |hz| >= Nyquist -> silence
    (let* ((low-s (%make-tone-sound 50.0d0 0.5d0 sr :amp 0.5d0))
           (v-lo (aref (sound-samples (shift-spectrum low-s -85.0d0)) 0))
           (r-lo (%rms-slice v-lo 4096 20000))
           (hi-s (%make-tone-sound 23950.0d0 0.5d0 sr :amp 0.5d0))
           (v-hi (aref (sound-samples (shift-spectrum hi-s 85.0d0)) 0))
           (r-hi (%rms-slice v-hi 4096 20000))
           (v-out (aref (sound-samples (shift-spectrum s 25000.0d0)) 0)))
      (format t "~&; Task 5 shift-spectrum edge muting: 50Hz-85Hz rms=~,2E | 23950Hz+85Hz rms=~,2E~%"
              r-lo r-hi)
      (true (<= r-lo 2.0d-4) "low-edge rms ~,2E > 2e-4" r-lo)
      (true (<= r-hi 2.0d-4) "high-edge rms ~,2E > 2e-4" r-hi)
      (is = 0.0d0 (%peak-slice v-out 0 n)))

    ;; 5. Standing-rule signals vs SSB reference: hit, white noise, and gliding harmonic sound
    (let* ((hit (%t5-make-hit-train n sr '(24000)))
           (wn (%ps-make-white n 8888))
           (glide (let ((a (make-array n :element-type 'double-float)) (ph 0.0d0))
                    (dotimes (i n a)
                      (let ((f (+ 220.0d0 (* 220.0d0 (/ (float i 1.0d0) n)))))
                        (incf ph (/ (* 2.0d0 pi f) sr))
                        (setf (aref a i) (+ (* 0.25d0 (sin ph)) (* 0.15d0 (sin (* 2.0d0 ph))))))))))
      (dolist (spec (list (list :hit hit 30.0d0)
                          (list :white-noise wn 27.0d0)
                          (list :glide glide 55.0d0)))
        (destructuring-bind (tag arr snr-lim) spec
          (let* ((snd (make-sound-from-arrays arr :sample-rate sr :format :f64))
                 (got (aref (sound-samples (shift-spectrum snd 85.0d0)) 0))
                 (ref (%t5-ssb-shift-whole-fft arr sr 85.0d0))
                 (snr (%t5-snr-db ref got :start 4096 :end (- n 4096))))
            (format t "~&; Task 5 shift-spectrum +85Hz (~11A): SNR-vs-SSB=~,1F dB~%" tag snr)
            (false (some (lambda (x) (or (sb-ext:float-nan-p x) (sb-ext:float-infinity-p x))) got))
            (true (>= snr snr-lim) "shift-spectrum +85Hz ~A SNR ~,1F < ~,1F" tag snr snr-lim)))))

    ;; 6. Piece-by-piece (:local) streaming, :region, reverse-sound, concurrency, upstream-once,
    ;;    spectral-frame DC/Nyquist invariant, and blur/freeze chaining!
    (let ((maker (lambda () (shift-spectrum s 85.0d0 :fft-size 2048 :hop 512))))
      (is eq :local (nami-sound::sound-op-kind (funcall maker)))
      (%assert-slices-match-whole
       maker
       (list (cons 0 5000) (cons 12000 22000) (cons (- n 5000) n)))
      (%assert-slices-match-whole
       (lambda () (reverse-sound (funcall maker)))
       (list (cons 0 5000) (cons 12000 22000) (cons (- n 5000) n)))
      (%assert-slices-match-whole
       (lambda () (shift-spectrum s 85.0d0 :region (list (engine:samples 12000) (engine:samples 24000))))
       (list (cons 0 5000) (cons 10000 26000) (cons (- n 5000) n))))
    ;; Concurrency on same :local shift-spectrum sound
    (clear-cache)
    (let* ((sh1 (shift-spectrum s 85.0d0))
           (ref-a (nami-sound::pull-frames sh1 0 20000))
           (ref-b (nami-sound::pull-frames sh1 24000 44000)))
      (clear-cache)
      (let* ((sh2 (shift-spectrum s 85.0d0))
             (fa (eval-async sh2 :start (engine:samples 0) :end (engine:samples 20000)))
             (fb (eval-async sh2 :start (engine:samples 24000) :end (engine:samples 44000))))
        (is equalp (aref ref-a 0) (aref (await-sound fa) 0))
        (is equalp (aref ref-b 0) (aref (await-sound fb) 0))))
    ;; Counted expensive upstream evaluated once across 4 disjoint chunk pulls
    (clear-cache)
    (let* ((cnt 0)
           (lock (bt2:make-lock :name "shift-counted"))
           (up (nami-sound::make-whole-buffer-sound
                s '(:counted-shift-up) (nami-sound::identity-map s)
                (lambda (parent cc)
                  (declare (ignore cc))
                  (bt2:with-lock-held (lock) (incf cnt))
                  (nami-sound::pull-frames parent 0 (sound-frames parent)))
                :frames n :rate sr :channels 1 :format :f64))
           (sh (shift-spectrum up 85.0d0)))
      (dolist (pos '(0 16384 32768 40000))
        (nami-sound::pull-frames sh pos (+ pos 4000)))
      (is = 1 cnt))
    ;; Spectral chains: blur -> shift and freeze -> shift + spectral-frame DC/Nyquist check
    (let* ((sp (analyse s :size 2048 :hop 512))
           (sh-sp (shift-spectrum sp 85.0d0))
           (b-sh (resynthesise (shift-spectrum (blur-spectrum sp 0.05d0) 85.0d0)))
           (f-sh (resynthesise (shift-spectrum (freeze-spectrum sp :at 0.2d0 :duration 0.5d0) 85.0d0))))
      (is = n (length (aref (sound-samples b-sh) 0)))
      (is = 24000 (length (aref (sound-samples f-sh) 0)))
      (is eq :local (nami-sound::sound-op-kind f-sh))
      (multiple-value-bind (m p) (spectral-frame sh-sp 0 10)
        (is = 1025 (length m))
        (true (or (= (aref p 0) 0.0d0) (= (aref p 0) pi)))
        (true (or (= (aref p 1024) 0.0d0) (= (aref p 1024) pi)))))
    ;; Source immutability
    (is equalp orig (aref (sound-samples s) 0))))

(define-test pv-default-fft-size-and-known-answer-low-notes-tests
  :parent nami-sound/engine-tests
  (measure:load-harness-library)
  ;; 1. Rate-adaptive default FFT sizes:
  ;;    time-stretch (:phase-vocoder) and pitch-shift (:formants :keep) -> 43 ms;
  ;;    pitch-shift (:formants :shift) -> 85 ms.
  (dolist (spec '((22050 1024 256 2048 512)
                  (44100 2048 512 4096 1024)
                  (48000 2048 512 4096 1024)
                  (96000 4096 1024 8192 2048)))
    (destructuring-bind (sr n43 h43 n85 h85) spec
      (let* ((s (make-silence 0.1d0 :sample-rate sr :format :f64))
             (ts (time-stretch s 1.5d0 :method :phase-vocoder))
             (ps-sh (pitch-shift s 7 :method :phase-vocoder :formants :shift))
             (ps-kp (pitch-shift s 7 :method :phase-vocoder :formants :keep))
             (ps-exp (pitch-shift s 7 :method :phase-vocoder :fft-size 1024)))
        (is = n43 (getf (sound-metadata ts) :fft-size))
        (is = h43 (getf (sound-metadata ts) :hop))
        (is = n85 (getf (sound-metadata ps-sh) :fft-size))
        (is = h85 (getf (sound-metadata ps-sh) :hop))
        (is = n43 (getf (sound-metadata ps-kp) :fft-size))
        (is = h43 (getf (sound-metadata ps-kp) :hop))
        (is = 1024 (getf (sound-metadata ps-exp) :fft-size))
        (is = 256 (getf (sound-metadata ps-exp) :hop)))))

  ;; 2. Known-answer low notes & chord tests (ALL fail on e4000ad!):
  ;;    Saws & plucked notes at 41.2, 55, 73.4, 98, 220 Hz, two-note bass,
  ;;    and fading 4-note piano chord at -5, +7, +12 st (:shift & :keep).
  (let ((sr 48000))
    ;; 2a. Saws
    (dolist (f0 '(41.2d0 55.0d0 73.4d0 98.0d0 220.0d0))
      (let* ((saw (%t5-make-saw f0 1.2d0 sr))
             (s (make-sound-from-arrays saw :sample-rate sr :format :f64)))
        (dolist (st '(-5 7 12))
          (let* ((sc (expt 2.0d0 (/ (float st 1.0d0) 12.0d0)))
                 (f0o (* f0 sc))
                 (ref (%t5-make-saw f0o 1.2d0 sr))
                 (vsh (aref (sound-samples (pitch-shift s st :method :phase-vocoder :formants :shift)) 0))
                 ;; Bass (< 100 Hz) uses :fft-size 4096 with :formants :keep as documented; 220 Hz uses default 2048
                 (vkp (aref (sound-samples (if (< f0 100.0d0)
                                               (pitch-shift s st :method :phase-vocoder :formants :keep :fft-size 4096)
                                               (pitch-shift s st :method :phase-vocoder :formants :keep))) 0)))
            (multiple-value-bind (dbs cts) (%t5-measure-partials-vs-ref vsh ref f0o sr 12000 46000)
              (let* ((sl (subseq vkp 12000 46000))
                     (leak (* 20.0d0 (log (/ (max (%goertzel-complex sl sr f0) 1.0d-12)
                                             (max (%goertzel-complex sl sr f0o) 1.0d-12)) 10.0d0))))
                (format t "~&; Task 5 SAW ~5,1FHz ~3@Dst: :shift ~,2FdB/~,2Fct | :keep leak@f0=~,1FdB~%"
                        f0 st dbs cts leak)
                (true (<= dbs 0.5d0) "SAW/PLUCK ~,1FHz ~@Dst dbs ~,2F > 0.5" f0 st dbs)
                (true (<= cts 0.1d0) "SAW/PLUCK ~,1FHz ~@Dst cts ~,3F > 0.1" f0 st cts)
                (true (<= leak -43.0d0) "SAW/PLUCK ~,1FHz ~@Dst leak ~,1F > -43" f0 st leak)))))))

    ;; 2b. Plucked notes
    (dolist (f0 '(41.2d0 55.0d0 73.4d0 98.0d0 220.0d0))
      (let* ((pl (%t5-make-plucked f0 1.2d0 sr))
             (s (make-sound-from-arrays pl :sample-rate sr :format :f64)))
        (dolist (st '(-5 7 12))
          (let* ((sc (expt 2.0d0 (/ (float st 1.0d0) 12.0d0)))
                 (f0o (* f0 sc))
                 (ref (%t5-make-plucked f0o 1.2d0 sr))
                 (vsh (aref (sound-samples (pitch-shift s st :method :phase-vocoder :formants :shift)) 0))
                 ;; Bass (< 100 Hz) uses :fft-size 4096 with :formants :keep as documented; 220 Hz uses default 2048
                 (vkp (aref (sound-samples (if (< f0 100.0d0)
                                               (pitch-shift s st :method :phase-vocoder :formants :keep :fft-size 4096)
                                               (pitch-shift s st :method :phase-vocoder :formants :keep))) 0)))
            (multiple-value-bind (dbs cts) (%t5-measure-partials-vs-ref vsh ref f0o sr 8000 36000)
              (let* ((sl (subseq vkp 8000 36000))
                     (leak (* 20.0d0 (log (/ (max (%goertzel-complex sl sr f0) 1.0d-12)
                                             (max (%goertzel-complex sl sr f0o) 1.0d-12)) 10.0d0))))
                (format t "~&; Task 5 PLUCK ~5,1FHz ~3@Dst: :shift ~,2FdB/~,2Fct | :keep leak@f0=~,1FdB~%"
                        f0 st dbs cts leak)
                (true (<= dbs 0.5d0) "SAW/PLUCK ~,1FHz ~@Dst dbs ~,2F > 0.5" f0 st dbs)
                (true (<= cts 0.1d0) "SAW/PLUCK ~,1FHz ~@Dst cts ~,3F > 0.1" f0 st cts)
                (true (<= leak -43.0d0) "SAW/PLUCK ~,1FHz ~@Dst leak ~,1F > -43" f0 st leak)))))))

    ;; 2c. Two-note bass (55.0 -> 73.4 Hz)
    (let* ((b2 (%t5-make-two-note-bass 55.0d0 73.4d0 2.0d0 sr))
           (s (make-sound-from-arrays b2 :sample-rate sr :format :f64)))
      (dolist (st '(-5 7 12))
        (let* ((sc (expt 2.0d0 (/ (float st 1.0d0) 12.0d0)))
               (ref (%t5-make-two-note-bass (* 55.0d0 sc) (* 73.4d0 sc) 2.0d0 sr))
               (vsh (aref (sound-samples (pitch-shift s st :method :phase-vocoder :formants :shift)) 0))
               (vkp (aref (sound-samples (pitch-shift s st :method :phase-vocoder :formants :keep :fft-size 4096)) 0)))
          (multiple-value-bind (d1 c1) (%t5-measure-partials-vs-ref vsh ref (* 55.0d0 sc) sr 8000 38000)
            (multiple-value-bind (d2 c2) (%t5-measure-partials-vs-ref vsh ref (* 73.4d0 sc) sr 56000 86000)
              (let* ((lk1 (* 20.0d0 (log (/ (max (%goertzel-complex (subseq vkp 8000 38000) sr 55.0d0) 1.0d-12)
                                            (max (%goertzel-complex (subseq vkp 8000 38000) sr (* 55.0d0 sc)) 1.0d-12)) 10.0d0)))
                     (lk2 (* 20.0d0 (log (/ (max (%goertzel-complex (subseq vkp 56000 86000) sr 73.4d0) 1.0d-12)
                                            (max (%goertzel-complex (subseq vkp 56000 86000) sr (* 73.4d0 sc)) 1.0d-12)) 10.0d0))))
                (format t "~&; Task 5 2NOTE-BASS ~3@Dst: :shift n1=~,2FdB/~,2Fct n2=~,2FdB/~,2Fct | :keep leak=~,1F/~,1FdB~%"
                        st d1 c1 d2 c2 lk1 lk2)
                (true (<= (max d1 d2) 0.5d0) "2NOTE-BASS ~@Dst dB ~,2F > 0.5" st (max d1 d2))
                (true (<= (max c1 c2) 0.1d0) "2NOTE-BASS ~@Dst ct ~,3F > 0.1" st (max c1 c2))
                (true (<= (max lk1 lk2) -43.0d0) "2NOTE-BASS ~@Dst leak ~,1F > -43" st (max lk1 lk2))))))))

    ;; 2d. Fading 4-note piano chord: pitch, zero original leak, and no fading flutter
    (let* ((f0s '(130.81d0 164.81d0 196.00d0 246.94d0))
           (ch (%t5-make-fading-chord f0s 2.5d0 sr))
           (s (make-sound-from-arrays ch :sample-rate sr :format :f64)))
      (dolist (st '(-5 7 12))
        (let* ((sc (expt 2.0d0 (/ (float st 1.0d0) 12.0d0)))
               (ref (%t5-make-fading-chord (mapcar (lambda (f) (* f sc)) f0s) 2.5d0 sr))
               (vsh (aref (sound-samples (pitch-shift s st :method :phase-vocoder :formants :shift)) 0))
               (vkp (aref (sound-samples (pitch-shift s st :method :phase-vocoder :formants :keep :fft-size 4096)) 0)))
          (multiple-value-bind (fm-s fr-s) (%t5-env-flutter-vs-ref vsh ref sr)
            (multiple-value-bind (fm-k fr-k) (%t5-env-flutter-vs-ref vkp ref sr)
              (let ((lk (* 20.0d0 (log (/ (max (%goertzel-complex (subseq vkp 24000 96000) sr 130.81d0) 1.0d-12)
                                          (max (%goertzel-complex (subseq vkp 24000 96000) sr (* 130.81d0 sc)) 1.0d-12)) 10.0d0))))
                (format t "~&; Task 5 FADING-CHORD ~3@Dst: :shift flt=~,2F/~,2FdB | :keep flt=~,2F/~,2FdB leak@130.8=~,1FdB~%"
                        st fm-s fr-s fm-k fr-k lk)
                (true (<= fr-s 0.6d0) "FADING-CHORD ~@Dst :shift flutter ~,2F > 0.6" st fr-s)
                (true (<= fr-k 0.6d0) "FADING-CHORD ~@Dst :keep flutter ~,2F > 0.6" st fr-k)
                (true (<= lk -43.0d0) "FADING-CHORD ~@Dst leak ~,1F > -43" st lk)))))))))

(define-test task5-time-and-memory-scaling-tests
  :parent nami-sound/engine-tests
  (measure:load-harness-library)
  (dolist (spec (list (cons :pv-pitch-shift
                            (lambda (s) (pitch-shift s 7 :method :phase-vocoder :formants :shift)))
                      (cons :pv-pitch-keep
                            (lambda (s) (pitch-shift s 7 :method :phase-vocoder :formants :keep)))
                      (cons :shift-spectrum
                            (lambda (s) (shift-spectrum s 85.0d0 :fft-size 2048 :hop 512)))))
    (destructuring-bind (name . fn) spec
      (let* ((s1 (%make-offbin-f32-sound 48000 48000))
             (s4 (%make-offbin-f32-sound 192000 48000))
             (t1 (loop repeat 3
                       minimize (let ((t0 (get-internal-real-time)))
                                  (sound-samples (funcall fn s1))
                                  (* 1000.0d0 (/ (- (get-internal-real-time) t0)
                                                 (float internal-time-units-per-second 1.0d0))))))
             (t4 (loop repeat 3
                       minimize (let ((t0 (get-internal-real-time)))
                                  (sound-samples (funcall fn s4))
                                  (* 1000.0d0 (/ (- (get-internal-real-time) t0)
                                                 (float internal-time-units-per-second 1.0d0))))))
             (ratio (/ t4 (max 1.0d-6 t1))))
        (clear-cache)
        (let ((m1-s (bt2:join-thread (bt2:make-thread (lambda () (%make-offbin-f32-sound 48000 48000)))))
              (m4-s (bt2:join-thread (bt2:make-thread (lambda () (%make-offbin-f32-sound 192000 48000))))))
          (funcall fn m1-s)
          (multiple-value-bind (after1 mid1) (%measure-op-memory-on-sound m1-s fn)
            (multiple-value-bind (after4 mid4) (%measure-op-memory-on-sound m4-s fn)
              (let ((mid-growth (- mid4 mid1)))
                (format t "~&; Task 5 scaling (~A stereo): 1s=~,1Fms 4s=~,1Fms ratio=~,2Fx | 1s after=~D mid=~D | 4s after=~D mid=~D | mid-growth=~D B~%"
                        name t1 t4 ratio after1 mid1 after4 mid4 mid-growth)
                (true (<= ratio 8.0d0) "~A time scaling ratio ~,2Fx > 8.0" name ratio)
                (true (<= after4 (* 256 1024)) "~A after-run overhead ~D > 256 KB" name after4)
                (true (<= mid-growth (* 2 1024 1024)) "~A mid-run growth ~D > 2 MB" name mid-growth)))))))))
