(in-package #:nami-sound)

;;;; Shared spectral envelope module (S2b Task 1):
;;;; Used by PITCH-SHIFT :METHOD :PHASE-VOCODER (:FORMANTS :KEEP) now and by
;;;; S2c's CROSS-SYNTHESISE later.
;;;;
;;;; Implemented cleanly from scratch from published descriptions:
;;;; - Röbel & Rodet (2005), "Efficient Spectral Envelope Estimation and its
;;;;   Application to Pitch Shifting and Envelope Preservation", DAFx-05
;;;;   (accelerated True Envelope via cepstral liftering, enhanced with
;;;;   resolution-aware smooth peak-gap bridging for wide polyphonic chasms)
;;;; - Oversampled autocorrelation period estimation (4x at <= 16 kHz, 2x at
;;;;   <= 32 kHz) with parabolic lag refinement so narrow fractional-lag peaks
;;;;   on bright tones at low sample rates are never read an octave low
;;;; - Per-bin local peak-spacing fade (700-1000 Hz) replacing a global pitch
;;;;   switch so high notes stay unaffected when a lower note plays underneath.

(declaim (inline %smoothstep))
(defun %smoothstep (x)
  "Smooth C1 Hermite ramp mapping <=0 to 0.0d0 and >=1 to 1.0d0."
  (declare (type double-float x))
  (let ((u (cond ((<= x 0.0d0) 0.0d0)
                 ((>= x 1.0d0) 1.0d0)
                 (t x))))
    (* u u (- 3.0d0 (* 2.0d0 u)))))

(defun %spectral-envelope-oversample (sr)
  "Returns autocorrelation zero-padding oversample factor for sample rate SR:
4x at <= 16 kHz, 2x at <= 32 kHz, 1x above."
  (cond ((<= sr 16000) 4)
        ((<= sr 32000) 2)
        (t 1)))

(declaim (inline %dc-skirt-start-bin))
(defun %dc-skirt-start-bin (mag nbins)
  "Returns 2 when DC bin 0 is dominant enough to leak a Hann sidelobe into bin 1
(mag[0] > 1.5*mag[1] and mag[0] > 0.5*max(mag[2..])), otherwise 1 (always
excluding DC bin 0 itself)."
  (declare (type (simple-array double-float (*)) mag)
           (type fixnum nbins))
  (if (and (> nbins 2)
           (> (aref mag 0) (* 1.5d0 (aref mag 1))))
      (let ((m2 0.0d0))
        (declare (type double-float m2))
        (loop for k from 2 below nbins
              for mk = (aref mag k)
              when (> mk m2) do (setf m2 mk))
        (if (> (aref mag 0) (* 0.5d0 m2)) 2 1))
      1))

(defun %spectral-envelope-est-period (mag nfft sr pow-buf im0-buf ac-buf)
  "Estimates the fundamental period T0 (in samples, 65 Hz to min(4500 Hz, Nyquist))
from magnitude spectrum MAG via power-spectrum IFFT autocorrelation with
parabolic lag refinement. Zero-pads the power spectrum to AC-FFT = (length AC-BUF)
(4x oversampled at <= 16 kHz, 2x at <= 32 kHz) so narrow fractional-lag peaks on
very bright tones at low sample rates are never missed or read an octave low.
Returns NIL when no clear periodicity is present."
  (declare (type (simple-array double-float (*)) mag pow-buf im0-buf ac-buf)
           (type fixnum nfft sr))
  (let* ((nbins (length mag))
         (ac-fft (length ac-buf))
         (ac-bins (length pow-buf))
         (oversamp (max 1 (floor ac-fft nfft)))
         (lag-min-hi (max 2 (floor (* sr oversamp) 4500)))
         (lag-min-lo (max (* 4 oversamp) (floor (* sr oversamp) 1000)))
         (lag-max (min (floor ac-fft 2) (ceiling (* sr oversamp) 65)))
         (df (/ (float sr 1.0d0) (float nfft 1.0d0)))
         (p-tot 0.0d0)
         (max-p 0.0d0)
         (k-max 0))
    (when (<= lag-max (+ lag-min-hi 2))
      (return-from %spectral-envelope-est-period nil))
    (fill pow-buf 0.0d0)
    (let ((k-start (%dc-skirt-start-bin mag nbins)))
      (loop for k from k-start below nbins
            do (let* ((mk (aref mag k))
                      (pk (* mk mk)))
                 (setf (aref pow-buf k) pk)
                 (incf p-tot pk)
                 (when (> pk max-p)
                   (setf max-p pk k-max k)))))
    (when (<= p-tot 1.0d-24)
      (return-from %spectral-envelope-est-period nil))
    (fill im0-buf 0.0d0)
    (when (< nbins ac-bins)
      (setf (aref pow-buf (1- ac-bins)) 0.0d0))
    (nami-engine/measure:ifft-real pow-buf im0-buf ac-buf)
    (let ((r0 (aref ac-buf 0)))
      (when (<= r0 1.0d-24)
        (return-from %spectral-envelope-est-period nil))
      (let ((inv-r0 (/ 1.0d0 r0))
            (inv-os (/ 1.0d0 (float oversamp 1.0d0))))
        (flet ((refine-lag (lag)
                 (let* ((ym (aref ac-buf (1- lag)))
                        (y0 (aref ac-buf lag))
                        (yp (aref ac-buf (1+ lag)))
                        (den (+ ym (* -2.0d0 y0) yp))
                        (delta (if (< den -1.0d-24)
                                   (max -0.5d0 (min 0.5d0 (/ (* 0.5d0 (- ym yp)) den)))
                                   0.0d0)))
                   (* (+ (float lag 1.0d0) delta) inv-os)))
               (sub-energy-ratio (f-cand)
                 (let ((k-cut (min (1- nbins) (floor (* 0.65d0 f-cand) df)))
                       (p-sub 0.0d0))
                   (loop for k from 1 to k-cut do (incf p-sub (aref pow-buf k)))
                   (/ p-sub p-tot))))
          ;; 1. Single-partial high-frequency tone above sr/4 (e.g. 2000..3900 Hz at 8 kHz):
          ;;    where 2*f0 >= Nyquist, integer-lag autocorrelation can alias onto a period
          ;;    multiple. Detect a concentrated tonal peak with negligible sub-f0 energy.
          (let ((f-max (* (float k-max 1.0d0) df)))
            (when (and (>= f-max (* 0.24d0 (float sr 1.0d0)))
                       (>= f-max 600.0d0))
              (let ((p-peak 0.0d0)
                    (klo (max 1 (- k-max 4)))
                    (khi (min (1- nbins) (+ k-max 4))))
                (loop for k from klo to khi do (incf p-peak (aref pow-buf k)))
                (when (and (>= (/ p-peak p-tot) 0.75d0)
                           (< (sub-energy-ratio f-max) 0.15d0))
                  (return-from %spectral-envelope-est-period (/ (float sr 1.0d0) f-max))))))
          ;; 2. First autocorrelation dip < 0.25
          (let ((dip-lag nil))
            (loop for lag from 1 below lag-max
                  when (< (* (aref ac-buf lag) inv-r0) 0.25d0)
                    do (setf dip-lag lag) (return))
            (unless dip-lag
              (return-from %spectral-envelope-est-period nil))
            ;; 3. Short lags (high pitch, lag < lag-min-lo): require strong periodicity
            ;;    at both t0 and round(2*t0) plus low sub-fundamental energy.
            (let ((hi-start (max lag-min-hi dip-lag))
                  (hi-end (min (1- lag-max) (1+ lag-min-lo))))
              (when (< (1+ hi-start) hi-end)
                (loop for lag from (1+ hi-start) below hi-end
                      for v = (* (aref ac-buf lag) inv-r0)
                      when (and (> v 0.65d0)
                                (>= v (* (aref ac-buf (1- lag)) inv-r0))
                                (>= v (* (aref ac-buf (1+ lag)) inv-r0)))
                        do (let* ((t0 (refine-lag lag))
                                  (lag2 (round (* 2.0d0 t0 (float oversamp 1.0d0))))
                                  (f0 (/ (float sr 1.0d0) t0)))
                             (when (and (< lag2 (1- lag-max))
                                        (> (* (aref ac-buf lag2) inv-r0) 0.55d0)
                                        (< (sub-energy-ratio f0) 0.15d0))
                               (return-from %spectral-envelope-est-period t0))))))
            ;; 4. Standard pitch range [lag-min-lo, lag-max) (65..1000 Hz)
            (let ((start-lag (max lag-min-lo dip-lag))
                  (best-lag nil)
                  (best-val 0.0d0))
              (loop for lag from (1+ start-lag) below (1- lag-max)
                    for v = (* (aref ac-buf lag) inv-r0)
                    when (and (> v 0.35d0)
                              (>= v (* (aref ac-buf (1- lag)) inv-r0))
                              (>= v (* (aref ac-buf (1+ lag)) inv-r0)))
                      do (when (> v best-val)
                           (setf best-val v best-lag lag)))
              (when best-lag
                ;; Prefer the first peak >= 80% of the global max to avoid subharmonic doubling.
                (let ((chosen best-lag))
                  (loop for lag from (1+ start-lag) below best-lag
                        for v = (* (aref ac-buf lag) inv-r0)
                        when (and (>= v (* 0.80d0 best-val))
                                  (>= v (* (aref ac-buf (1- lag)) inv-r0))
                                  (>= v (* (aref ac-buf (1+ lag)) inv-r0)))
                          do (setf chosen lag) (return))
                  (refine-lag chosen))))))))))

(defun %spectral-envelope-true-log (mag nfft order dst-env raw-save a0-buf a-buf im0-buf cep-buf im-out
                                    &key (prev-env nil) (prev-max-lv nil))
  "Computes the Röbel & Rodet (2005) accelerated true log-magnitude spectral
envelope of MAG into DST-ENV at full FFT resolution with cepstral order ORDER
(in samples at the sound's sample rate), using engine FFT/IFFT.
Smoothly bridges wide empty inter-peak chasms (> 1.45..2.0x cepstral width)
before liftering so polyphonic chords and low+high combinations do not collapse
into the -50 dB floor while single-voice formant valleys stay untouched.
Warm-starts from PREV-ENV when supplied, saves the raw converged envelope into
RAW-SAVE, and holds DST-ENV flat below the lowest significant partial peak.
Returns (VALUES DST-ENV MAX-LV)."
  (declare (type (simple-array double-float (*)) mag dst-env raw-save a0-buf a-buf im0-buf cep-buf im-out)
           (type fixnum nfft order))
  (let* ((nbins (length mag))
         (k-start (%dc-skirt-start-bin mag nbins))
         (max-m (loop for k from k-start below nbins maximize (aref mag k)))
         (floor-m (max 1.0d-14 (* max-m 3.16d-3)))
         (max-lv (log (max max-m 1.0d-14))))
    (when (<= max-m 1.0d-14)
      (fill dst-env (log 1.0d-14))
      (fill raw-save (log 1.0d-14))
      (return-from %spectral-envelope-true-log (values dst-env (log 1.0d-14))))
    (if (= k-start 2)
        (let ((log-floor (log floor-m)))
          (setf (aref a0-buf 0) log-floor
                (aref a0-buf 1) log-floor))
        (setf (aref a0-buf 0) (log (max (min (aref mag 0) max-m) floor-m))))
    (loop for k from k-start below nbins
          do (setf (aref a0-buf k) (log (max (aref mag k) floor-m))))
    ;; Lowest significant partial peak (-26 dB below frame peak)
    (let ((k-low nil)
          (thr (* max-m 0.05d0)))
      (loop for k from 1 below (1- nbins)
            for mk = (aref mag k)
            when (and (>= mk thr)
                      (>= mk (aref mag (1- k)))
                      (>= mk (aref mag (1+ k))))
              do (setf k-low k) (return))
      ;; Smoothly bridge empty gaps between spectral peaks when the gap exceeds
      ;; the cepstral resolution width (~1.45..2.0 * nfft / order).
      (let* ((prev-p nil)
             (prev-v 0.0d0)
             (last-in (- nbins 2))
             (cep-w (/ (float nfft 1.0d0) (float (max 4 order) 1.0d0)))
             (gap-lo (max 5.0d0 (* 1.45d0 cep-w)))
             (gap-hi (max (+ gap-lo 2.0d0) (* 2.00d0 cep-w)))
             (inv-gspan (/ 1.0d0 (- gap-hi gap-lo))))
        (declare (type double-float prev-v cep-w gap-lo gap-hi inv-gspan)
                 (type fixnum last-in))
        (loop for k from 1 to last-in
              for mk = (aref mag k)
              when (and (> mk floor-m)
                        (>= mk (aref mag (1- k)))
                        (>= mk (aref mag (1+ k))))
                do (let ((near-max mk)
                         (lo (max 1 (- k 3)))
                         (hi (min last-in (+ k 3))))
                     (loop for j from lo to hi
                           for mj = (aref mag j)
                           when (> mj near-max) do (setf near-max mj))
                     (when (>= mk (* 0.04d0 near-max))
                       (let ((vk (aref a0-buf k)))
                         (when prev-p
                           (let ((gap (float (- k prev-p) 1.0d0)))
                             (when (> gap gap-lo)
                               (let* ((w (%smoothstep (* (- gap gap-lo) inv-gspan)))
                                      (one-m-w (- 1.0d0 w))
                                      (dv (/ (- vk prev-v) gap)))
                                 (declare (type double-float w one-m-w dv))
                                 (loop for j from (1+ prev-p) below k
                                       for step from 1
                                       do (let* ((cur (aref a0-buf j))
                                                 (bv (+ prev-v (* dv (float step 1.0d0)))))
                                            (when (> bv cur)
                                              (setf (aref a0-buf j)
                                                    (+ (* one-m-w cur) (* w bv))))))))))
                         (setf prev-p k prev-v vk))))))
      ;; Warm-start from previous frame's raw envelope (capped at local peak ceiling) or cold-start
      (if (and prev-env prev-max-lv)
          (let* ((pe (the (simple-array double-float (*)) prev-env))
                 (dlv (- max-lv (the double-float prev-max-lv)))
                 (hw (max 2 (min 24 (floor nfft (* 2 (max 4 order))))))
                 (last-k (1- nbins)))
            (declare (type fixnum hw last-k) (type double-float dlv))
            (dotimes (k nbins)
              (let ((l (max 0 (- k hw)))
                    (r (min last-k (+ k hw)))
                    (cm (aref a0-buf k)))
                (declare (type fixnum l r) (type double-float cm))
                (loop for j from l to r
                      do (let ((vj (aref a0-buf j))) (when (> vj cm) (setf cm vj))))
                (let* ((v0 (aref a0-buf k))
                       (pw (+ (aref pe k) dlv))
                       (init (if (> pw (+ cm 0.05d0))
                                 v0
                                 (+ (* 0.90d0 (min cm (- pw 0.05d0))) (* 0.10d0 v0)))))
                  (setf (aref a-buf k) (if (> v0 init) v0 init))))))
          (replace a-buf a0-buf))
      (fill im0-buf 0.0d0)
      (let* ((q-hi (max 4 (min (1- (floor nfft 2)) order)))
             (q-lo (max 2 (floor (* q-hi 3) 4)))
             (span (float (max 1 (- q-hi q-lo)) 1.0d0))
             (sig-lv (- max-lv 3.45d0)))
        (declare (type fixnum q-hi q-lo) (type double-float span sig-lv))
        (dotimes (iter 10)
          (nami-engine/measure:ifft-real a-buf im0-buf cep-buf)
          (loop for i from q-lo below nfft
                do (let ((dist (min i (- nfft i))))
                     (cond
                       ((< dist q-lo) nil)
                       ((>= dist q-hi) (setf (aref cep-buf i) 0.0d0))
                       (t (let ((w (* 0.5d0 (+ 1.0d0 (cos (* pi (/ (float (- dist q-lo) 1.0d0) span)))))))
                            (setf (aref cep-buf i) (* (aref cep-buf i) w)))))))
          (nami-engine/measure:fft-real cep-buf dst-env im-out)
          (let ((max-diff 0.0d0))
            (declare (type double-float max-diff))
            (dotimes (k nbins)
              (let* ((v0 (aref a0-buf k))
                     (vc (min max-lv (aref dst-env k)))
                     (va (aref a-buf k))
                     (d (- v0 vc)))
                (when (and (>= v0 sig-lv) (> d max-diff))
                  (setf max-diff d))
                (let* ((vn (min max-lv (+ va (* 1.8d0 (- vc va)))))
                       (nv (if (> v0 vn) v0 vn)))
                  (setf (aref a-buf k) nv
                        (aref dst-env k) vc))))
            (when (<= max-diff 0.08d0)
              (return)))))
      ;; Preserve raw envelope for next frame's warm-start before applying sub-fundamental hold
      (replace raw-save dst-env)
      (when (and k-low (> k-low 0))
        (let ((ev-low (aref dst-env k-low)))
          (dotimes (k k-low)
            (setf (aref dst-env k) ev-low))))
      (values dst-env max-lv))))

(defun %spectral-envelope-local-kw (mo nbins df scale f-lo f-hi
                                    pk-bin pk-freq pk-mag pk-kw kw-mo kw-out)
  "Computes per-bin local formant-correction weight KW-OUT[0..NBINS-1] in [0, 1]
from original magnitude spectrum MO, replacing the global 700-1000 Hz pitch switch.
Each prominent peak's local spacing is the distance in Hz to its nearest comparable
neighbour peak (>= -16 dB relative to the peak, or DC on the left). Peaks with
spacing <= F-LO (700 Hz) get weight 1.0 (full formant preservation); sparse high
partials with spacing >= F-HI (1000 Hz) fade smoothly to 0.0 even when a lower note
plays simultaneously. Maps MO's local weights to shifted bin K via K / SCALE.
Returns MAX-KW across KW-OUT."
  (declare (type (simple-array double-float (*)) mo pk-freq pk-mag pk-kw kw-mo kw-out)
           (type (simple-array fixnum (*)) pk-bin)
           (type fixnum nbins)
           (type double-float df scale f-lo f-hi))
  (let* ((last-in (- nbins 2))
         (k-start (%dc-skirt-start-bin mo nbins))
         (max-m (loop for k from k-start below nbins maximize (aref mo k)))
         (floor-m (max 1.0d-14 (* max-m 3.16d-3)))
         (np 0)
         (inv-fspan (/ 1.0d0 (max 1.0d-6 (- f-hi f-lo)))))
    (declare (type fixnum last-in np) (type double-float max-m floor-m inv-fspan))
    (when (<= max-m 1.0d-14)
      (fill kw-out 1.0d0)
      (return-from %spectral-envelope-local-kw 1.0d0))
    ;; 1. Collect prominent local peaks with parabolic log-magnitude frequency refinement
    (loop for k from 1 to last-in
          for mk = (aref mo k)
          when (and (> mk floor-m)
                    (>= mk (aref mo (1- k)))
                    (>= mk (aref mo (1+ k))))
            do (let ((near-max mk)
                     (lo (max 1 (- k 3)))
                     (hi (min last-in (+ k 3))))
                 (loop for j from lo to hi
                       for mj = (aref mo j)
                       when (> mj near-max) do (setf near-max mj))
                 (when (>= mk (* 0.04d0 near-max))
                   (let* ((l0 (log mk))
                          (lm (log (max (aref mo (1- k)) 1.0d-14)))
                          (lp (log (max (aref mo (1+ k)) 1.0d-14)))
                          (den (+ lm (* -2.0d0 l0) lp))
                          (delta (if (< den -1.0d-12)
                                     (max -0.5d0 (min 0.5d0 (/ (* 0.5d0 (- lm lp)) den)))
                                     0.0d0)))
                     (setf (aref pk-bin np) k
                           (aref pk-freq np) (* (+ (float k 1.0d0) delta) df)
                           (aref pk-mag np) mk)
                     (incf np)))))
    (when (zerop np)
      (fill kw-out 1.0d0)
      (return-from %spectral-envelope-local-kw 1.0d0))
    ;; 2. Compute each peak's local comparable-neighbour spacing and raised-cosine kw
    (dotimes (i np)
      (let* ((fi (aref pk-freq i))
             (mi (aref pk-mag i))
             (thr (* 0.16d0 mi))
             (gap-l fi)
             (gap-r 1.0d9))
        (declare (type double-float fi mi thr gap-l gap-r))
        (loop for j from (1- i) downto 0
              for d = (- fi (aref pk-freq j))
              while (<= d f-hi)
              when (>= (aref pk-mag j) thr)
                do (setf gap-l d) (return))
        (loop for j from (1+ i) below np
              for d = (- (aref pk-freq j) fi)
              while (<= d f-hi)
              when (>= (aref pk-mag j) thr)
                do (setf gap-r d) (return))
        (let ((mg (min gap-l gap-r)))
          (setf (aref pk-kw i)
                (cond
                  ((<= mg f-lo) 1.0d0)
                  ((>= mg f-hi) 0.0d0)
                  (t (* 0.5d0 (+ 1.0d0 (cos (* pi (* (- mg f-lo) inv-fspan)))))))))))
    ;; 3. Interpolate peak weights across MO bins (hold flat outside [pk0..pk-last])
    (let ((p0 (aref pk-bin 0))
          (w0 (aref pk-kw 0)))
      (dotimes (k (1+ p0))
        (setf (aref kw-mo k) w0)))
    (loop for i from 0 below (1- np)
          for b0 = (aref pk-bin i)
          for b1 = (aref pk-bin (1+ i))
          for w0 = (aref pk-kw i)
          for w1 = (aref pk-kw (1+ i))
          for span = (float (max 1 (- b1 b0)) 1.0d0)
          for dw = (/ (- w1 w0) span)
          do (loop for k from b0 to b1
                   for step from 0
                   do (setf (aref kw-mo k) (+ w0 (* dw (float step 1.0d0))))))
    (let ((plast (aref pk-bin (1- np)))
          (wlast (aref pk-kw (1- np))))
      (loop for k from plast below nbins
            do (setf (aref kw-mo k) wlast)))
    ;; 4. Map MO's local weights to shifted bins via k_src = k / scale
    (let ((inv-scale (/ 1.0d0 (max 1.0d-6 scale)))
          (last-k (1- nbins))
          (max-kw 0.0d0))
      (declare (type double-float inv-scale max-kw) (type fixnum last-k))
      (dotimes (k nbins max-kw)
        (let* ((ks (* (float k 1.0d0) inv-scale))
               (i0 (min last-k (max 0 (floor ks))))
               (i1 (min last-k (1+ i0)))
               (frac (- ks (float i0 1.0d0)))
               (wk (+ (aref kw-mo i0) (* frac (- (aref kw-mo i1) (aref kw-mo i0))))))
          (setf (aref kw-out k) wk)
          (when (> wk max-kw) (setf max-kw wk)))))))

;;; Reusable high-level envelope extractor (ready for S2c CROSS-SYNTHESISE)

(defstruct (%spectral-envelope-state (:constructor %make-spectral-envelope-state-raw))
  "Pre-allocated per-stream workspace for pitch-following True Envelope extraction."
  (fft-size 2048 :type fixnum :read-only t)
  (nbins 1025 :type fixnum :read-only t)
  (rate 48000 :type fixnum :read-only t)
  (ord-min 8 :type fixnum :read-only t)
  (ord-max 264 :type fixnum :read-only t)
  (ord-def 96 :type fixnum :read-only t)
  (a0-buf #() :type (simple-array double-float (*)) :read-only t)
  (a-buf #() :type (simple-array double-float (*)) :read-only t)
  (im0-buf #() :type (simple-array double-float (*)) :read-only t)
  (cep-buf #() :type (simple-array double-float (*)) :read-only t)
  (im-out #() :type (simple-array double-float (*)) :read-only t)
  (ac-pow #() :type (simple-array double-float (*)) :read-only t)
  (ac-im0 #() :type (simple-array double-float (*)) :read-only t)
  (ac-out #() :type (simple-array double-float (*)) :read-only t)
  (prev-env #() :type (simple-array double-float (*)) :read-only t)
  (prev-max-lv nil))

(defun %make-spectral-envelope-state (fft-size sr)
  "Allocates a reusable %SPECTRAL-ENVELOPE-STATE for FFT-SIZE and sample rate SR."
  (let* ((nbins (1+ (floor fft-size 2)))
         (ord-max (max 4 (min (floor fft-size 4) (round (* 5.5d-3 (float sr 1.0d0))))))
         (ord-min (min ord-max (max 8 (round (* 0.9d-3 (float sr 1.0d0))))))
         (ord-def (max ord-min (min ord-max (round (* 2.0d-3 (float sr 1.0d0))))))
         (ac-os (%spectral-envelope-oversample sr))
         (ac-fft (* fft-size ac-os))
         (ac-bins (1+ (floor ac-fft 2)))
         (a0 (make-array nbins :element-type 'double-float :initial-element 0.0d0))
         (im0 (make-array nbins :element-type 'double-float :initial-element 0.0d0))
         (cep (make-array fft-size :element-type 'double-float :initial-element 0.0d0)))
    (%make-spectral-envelope-state-raw
     :fft-size fft-size :nbins nbins :rate sr
     :ord-min ord-min :ord-max ord-max :ord-def ord-def
     :a0-buf a0
     :a-buf (make-array nbins :element-type 'double-float :initial-element 0.0d0)
     :im0-buf im0
     :cep-buf cep
     :im-out (make-array nbins :element-type 'double-float :initial-element 0.0d0)
     :ac-pow (if (= ac-os 1) a0 (make-array ac-bins :element-type 'double-float :initial-element 0.0d0))
     :ac-im0 (if (= ac-os 1) im0 (make-array ac-bins :element-type 'double-float :initial-element 0.0d0))
     :ac-out (if (= ac-os 1) cep (make-array ac-fft :element-type 'double-float :initial-element 0.0d0))
     :prev-env (make-array nbins :element-type 'double-float :initial-element 0.0d0)
     :prev-max-lv nil)))

(defun %spectral-envelope-extract-log (state mag dst-env &key order (use-warm t))
  "Extracts the smooth log-magnitude spectral envelope of MAG into DST-ENV using
STATE's scratch buffers. When ORDER is NIL, automatically estimates the period
via %SPECTRAL-ENVELOPE-EST-PERIOD to pick a pitch-following cepstral order.
Returns (VALUES DST-ENV MAX-LV ORDER-USED)."
  (let* ((nfft (%spectral-envelope-state-fft-size state))
         (sr (%spectral-envelope-state-rate state))
         (eff-ord (or order
                      (let ((t0 (%spectral-envelope-est-period
                                 mag nfft sr
                                 (%spectral-envelope-state-ac-pow state)
                                 (%spectral-envelope-state-ac-im0 state)
                                 (%spectral-envelope-state-ac-out state))))
                        (if t0
                            (max (%spectral-envelope-state-ord-min state)
                                 (min (%spectral-envelope-state-ord-max state)
                                      (round (* 0.7d0 t0))))
                            (%spectral-envelope-state-ord-def state))))))
    (multiple-value-bind (env max-lv)
        (%spectral-envelope-true-log
         mag nfft eff-ord dst-env
         (%spectral-envelope-state-prev-env state)
         (%spectral-envelope-state-a0-buf state)
         (%spectral-envelope-state-a-buf state)
         (%spectral-envelope-state-im0-buf state)
         (%spectral-envelope-state-cep-buf state)
         (%spectral-envelope-state-im-out state)
         :prev-env (when use-warm (%spectral-envelope-state-prev-env state))
         :prev-max-lv (when use-warm (%spectral-envelope-state-prev-max-lv state)))
      (setf (%spectral-envelope-state-prev-max-lv state) max-lv)
      (values env max-lv eff-ord))))

;;; Backward-compatible internal aliases
(defun %pv-est-period-for-order (mag nfft sr pow-buf im0-buf ac-buf)
  (%spectral-envelope-est-period mag nfft sr pow-buf im0-buf ac-buf))

(defun %pv-true-envelope-log (mag nfft order dst-env raw-save a0-buf a-buf im0-buf cep-buf im-out
                              &key (prev-env nil) (prev-max-lv nil))
  (%spectral-envelope-true-log mag nfft order dst-env raw-save a0-buf a-buf im0-buf cep-buf im-out
                               :prev-env prev-env :prev-max-lv prev-max-lv))

;;; Smooth overlapping log-frequency band-power note-leap detector (Blocker 2)

(defun %make-leap-band-table (nbins sr fft-size &key (step-st 3.0d0) (f-lo 60.0d0))
  "Builds overlapping triangular log-frequency bands spaced by STEP-ST semitones
(default 3.0 st, 4 bands/octave, linear partition of unity) from F-LO to 0.48*SR.
Returns (VALUES NBANDS BIN-BAND0 BIN-W0) where bin K contributes W0[K] to band
B0[K] and (1 - W0[K]) to band (1 + B0[K]). Eliminates hard band-edge vibrato
mistriggers while separating octave/harmonic leaps cleanly."
  (let* ((df (/ (float sr 1.0d0) (float fft-size 1.0d0)))
         (f-hi (max (* 2.0d0 f-lo) (* 0.48d0 (float sr 1.0d0))))
         (span-st (* 12.0d0 (log (/ f-hi f-lo) 2.0d0)))
         (nbands (max 4 (1+ (ceiling span-st step-st))))
         (last-seg (- nbands 2))
         (b0-arr (make-array nbins :element-type 'fixnum :initial-element 0))
         (w0-arr (make-array nbins :element-type 'double-float :initial-element 1.0d0))
         (inv-step (/ 12.0d0 (* step-st (log 2.0d0)))))
    (dotimes (k nbins)
      (let* ((fk (max f-lo (* (float k 1.0d0) df)))
             (u (* (log (/ fk f-lo)) inv-step)))
        (cond
          ((<= u 0.0d0)
           (setf (aref b0-arr k) 0 (aref w0-arr k) 1.0d0))
          ((>= u (float (1- nbands) 1.0d0))
           (setf (aref b0-arr k) last-seg (aref w0-arr k) 0.0d0))
          (t
           (let* ((b (min last-seg (floor u)))
                  (frac (- u (float b 1.0d0))))
             (setf (aref b0-arr k) b
                   (aref w0-arr k) (- 1.0d0 frac)))))))
    (values nbands b0-arr w0-arr)))

(defun %leap-band-spec-change (mo nbins nbands b0-arr w0-arr cur-vec ring lcnt ring-len primed
                               &key t0 t0-ring)
  "Computes L2-normalized overlapping-band amplitude (sqrt(band-power)) cosine
distance CHG in [0, 1] between current frame MO and the frame RING-LEN hops
(~1 FFT window) earlier, plus double-gated pitch-leap detection when T0 and
T0-RING are supplied. Returns (VALUES CHG REL-FLUX).
Smooth 3-semitone overlapping triangular bands eliminate hard band-edge vibrato
mistriggers (<= 0.195 across 200-4000 Hz at +-100c) and stay quiet on steady
voice vowels (threshold 0.45..0.75), while the double-gated pitch-jump term
(CHG >= 0.25 and |log2(T0/old-T0)| in 0.50..0.90 oct) catches +12/+19/+24 st
octave/harmonic leaps cleanly in both directions without false triggers."
  (declare (type (simple-array double-float (*)) mo w0-arr cur-vec)
           (type (simple-array fixnum (*)) b0-arr)
           (type (simple-array double-float (* *)) ring)
           (type fixnum nbins nbands lcnt ring-len))
  (fill cur-vec 0.0d0)
  (loop for k from 1 below nbins
        for mk = (aref mo k)
        for p = (* mk mk)
        for b = (aref b0-arr k)
        for w0 = (aref w0-arr k)
        do (incf (aref cur-vec b) (* w0 p))
           (incf (aref cur-vec (1+ b)) (* (- 1.0d0 w0) p)))
  (let ((bnorm 0.0d0))
    (declare (type double-float bnorm))
    (dotimes (b nbands)
      (let ((v (sqrt (aref cur-vec b))))
        (setf (aref cur-vec b) v)
        (incf bnorm (* v v))))
    (setf bnorm (sqrt bnorm))
    (when (> bnorm 1.0d-12)
      (let ((inv-b (/ 1.0d0 bnorm)))
        (dotimes (b nbands)
          (setf (aref cur-vec b) (* (aref cur-vec b) inv-b)))))
    (let ((chg 0.0d0)
          (old-slot (mod lcnt ring-len))
          (dpitch 0.0d0))
      (when (and primed (>= lcnt ring-len) (> bnorm 1.0d-12))
        (let ((dot 0.0d0)
              (old-norm2 0.0d0))
          (declare (type double-float dot old-norm2))
          (dotimes (b nbands)
            (let ((ov (aref ring old-slot b)))
              (incf old-norm2 (* ov ov))
              (incf dot (* (aref cur-vec b) ov))))
          (when (> old-norm2 1.0d-12)
            (setf chg (max 0.0d0 (- 1.0d0 dot)))))
        (when (and t0 t0-ring)
          (let ((old-t0 (aref t0-ring old-slot)))
            (when (and old-t0 (> old-t0 1.0d-6) (> t0 1.0d-6))
              (setf dpitch (abs (log (/ t0 old-t0) 2.0d0)))))))
      (dotimes (b nbands)
        (setf (aref ring old-slot b) (aref cur-vec b)))
      (when t0-ring
        (setf (aref t0-ring old-slot) t0))
      (let* ((rel-spec (cond ((<= chg 0.48d0) 0.0d0)
                             ((>= chg 0.78d0) 1.0d0)
                             (t (/ (- chg 0.48d0) 0.30d0))))
             ;; Double-gated pitch leap (6..10.8 st) only fires when spectrum also changed (>= 0.25)
             (rel-pitch (if (< chg 0.25d0)
                            0.0d0
                            (cond ((<= dpitch 0.50d0) 0.0d0)
                                  ((>= dpitch 0.90d0) 1.0d0)
                                  (t (/ (- dpitch 0.50d0) 0.40d0)))))
             (rel-flux (max rel-spec rel-pitch)))
        (values chg rel-flux)))))
