(in-package #:nami-sound)

;;;; Paulstretch and NessStretch time-stretching (S2a Task 4).
;;;;
;;;; Implemented cleanly from scratch under GPL-3.0-or-later using the engine's
;;;; FFT/IFFT and windows (NAMI-ENGINE/MEASURE: FFT-REAL, IFFT-REAL, WINDOW):
;;;; - :PAULSTRETCH: Nasca Octavian Paul (2006) published algorithm description
;;;;   (large windowed FFT, uniform random bin phases, 50%-overlap WOLA).
;;;; - :NESSSTRETCH: Alex Ness & Sam Pluta, "The NessStretch: This Paul Stretch
;;;;   Goes to 9" (ICMC) published octave-band multi-resolution STFT description.
;;;;   No external NessStretch source code was read or copied.
;;;;
;;;; Explicit design choices for details left open by the published NessStretch
;;;; description (documented as ours):
;;;; 1. Octave-band FFT ladder: powers of two N_b = MIN-FFT-SIZE * 2^b from
;;;;    MIN-FFT-SIZE (default 512, top octave) up to MAX-FFT-SIZE (default 65536,
;;;;    bottom band down to DC).
;;;; 2. Power-complementary crossover: sin/cos taper over +/- 2 upper-band bins
;;;;    around each octave boundary f_c = Nyquist / 2^(b+1) so g_lo^2 + g_hi^2 = 1
;;;;    for uncorrelated random-phase bands.
;;;; 3. Per-band synthesis hop: N_b / 2 when valid for WINDOW, otherwise the
;;;;    largest power-of-two hop <= N_b / 2 meeting +WOLA-MIN-OVERLAP-RATIO+.
;;;; 4. Incoherent RMS WOLA normalization: each band divides its accumulated
;;;;    output by sqrt(mean(w^2) * sum_m w[n - m*H]^2) for flat 0 dB unity RMS
;;;;    without hop-rate pumping.
;;;; 5. Stateless SplitMix64 phases keyed by (seed, band-idx, ch-key, frame, bin);
;;;;    :CHANNEL-LINK T shares random phase across channels while preserving each
;;;;    bin's input inter-channel phase difference (IPD); :CHANNEL-LINK NIL
;;;;    decorrelates channels independently. DC and Nyquist stay strictly real.

(defun %ps-random-phase (seed64 band-idx ch-key frame-idx bin)
  "Stateless SplitMix64 uniform phase in [-pi, pi) keyed by
(SEED64, BAND-IDX, CH-KEY, FRAME-IDX, BIN)."
  (declare (type (unsigned-byte 64) seed64)
           (type fixnum band-idx ch-key frame-idx bin)
           (optimize (speed 3) (safety 1)))
  (let* ((h (logand (logxor seed64
                            (logand (* (+ band-idx 1) #xD1B54A32D192ED03)
                                    #xFFFFFFFFFFFFFFFF))
                    #xFFFFFFFFFFFFFFFF))
         (h (%splitmix64 (logand (logxor h
                                         (logand (* (+ ch-key 1) #x9E3779B97F4A7C15)
                                                 #xFFFFFFFFFFFFFFFF))
                                 #xFFFFFFFFFFFFFFFF)))
         (h (%splitmix64 (logand (logxor h
                                         (logand (* (+ frame-idx 1) #xBF58476D1CE4E5B9)
                                                 #xFFFFFFFFFFFFFFFF))
                                 #xFFFFFFFFFFFFFFFF)))
         (h (%splitmix64 (logand (logxor h
                                         (logand (* (+ bin 1) #x94D049BB133111EB)
                                                 #xFFFFFFFFFFFFFFFF))
                                 #xFFFFFFFFFFFFFFFF)))
         (u (%u64->unit-double h)))
    (- (* 2.0d0 pi u) pi)))

(defun %ps-band-hop (win-vec fft-size)
  "Selects synthesis hop for a Paulstretch/NessStretch band: FFT-SIZE/2 when its
WOLA overlap ratio meets +WOLA-MIN-OVERLAP-RATIO+, else largest valid power-of-two hop."
  (let ((half (max 1 (floor fft-size 2))))
    (multiple-value-bind (d dmin dmax ratio) (%compute-wola-denom-period win-vec half)
      (declare (ignore d dmin dmax))
      (if (>= ratio +wola-min-overlap-ratio+)
          half
          (min half (%suggest-valid-hop win-vec fft-size))))))

(defun %ps-incoherent-rms-denom (win-vec hop)
  "Returns periodic incoherent-RMS WOLA denominator sqrt(mean(w^2) * sum_m w[n - m*H]^2)
of length HOP, giving exact unity RMS gain for random-phase WOLA."
  (declare (type (simple-array double-float (*)) win-vec)
           (type fixnum hop))
  (let* ((n (length win-vec))
         (w2-sum (loop for k below n sum (let ((v (aref win-vec k))) (* v v))))
         (mean-w2 (if (plusp n) (/ w2-sum (float n 1.0d0)) 1.0d0))
         (d-coh (%compute-wola-denom-period win-vec hop))
         (d-rms (make-array hop :element-type 'double-float :initial-element 1.0d0)))
    (dotimes (r hop d-rms)
      (let ((v (* mean-w2 (aref d-coh r))))
        (setf (aref d-rms r) (if (> v 1.0d-30) (sqrt v) 1.0d0))))))

(defun %ps-build-band-gain-table (nbins sr fft-size band-idx num-bands)
  "Builds power-complementary gain vector G[0..NBINS-1] for NessStretch band BAND-IDX
out of NUM-BANDS (0 = highest octave with smallest FFT, NUM-BANDS-1 = lowest band down
to DC). Returns (VALUES GAIN-VEC ACTIVE-LO ACTIVE-HI)."
  (let ((g (make-array nbins :element-type 'double-float :initial-element 0.0d0)))
    (when (= num-bands 1)
      (fill g 1.0d0)
      (return-from %ps-build-band-gain-table (values g 0 (1- nbins))))
    (let* ((nyq (* 0.5d0 (float sr 1.0d0)))
           (df (/ (float sr 1.0d0) (float fft-size 1.0d0)))
           (f-hi (if (zerop band-idx) nyq (/ nyq (float (ash 1 band-idx) 1.0d0))))
           (f-lo (if (= band-idx (1- num-bands)) 0.0d0 (/ nyq (float (ash 1 (1+ band-idx)) 1.0d0))))
           ;; Upper crossover uses upper band's (band-idx - 1) bin width = 2*df;
           ;; lower crossover uses this band's bin width = df.
           (tw-hi (if (zerop band-idx) 0.0d0 (* 4.0d0 df)))
           (tw-lo (if (= band-idx (1- num-bands)) 0.0d0 (* 2.0d0 df)))
           (active-lo nbins)
           (active-hi -1))
      (dotimes (k nbins)
        (let* ((fk (* (float k 1.0d0) df))
               (w-lo (cond
                       ((= band-idx (1- num-bands)) 1.0d0)
                       ((<= fk (- f-lo tw-lo)) 0.0d0)
                       ((>= fk (+ f-lo tw-lo)) 1.0d0)
                       (t (let ((u (/ (- fk (- f-lo tw-lo)) (* 2.0d0 tw-lo))))
                            (sin (* u (* 0.5d0 pi)))))))
               (w-hi (cond
                       ((zerop band-idx) 1.0d0)
                       ((<= fk (- f-hi tw-hi)) 1.0d0)
                       ((>= fk (+ f-hi tw-hi)) 0.0d0)
                       (t (let ((u (/ (- fk (- f-hi tw-hi)) (* 2.0d0 tw-hi))))
                            (cos (* u (* 0.5d0 pi)))))))
               (val (* w-lo w-hi)))
          (when (> val 1.0d-12)
            (setf (aref g k) val)
            (when (< k active-lo) (setf active-lo k))
            (when (> k active-hi) (setf active-hi k)))))
      (if (< active-hi active-lo)
          (values g 0 -1)
          (values g active-lo active-hi)))))

(defun %ps-accumulate-band (sound out out-frames fft-size window
                            seed64 channel-link band-idx num-bands
                            prog-base prog-span cancel-check)
  "Runs one streaming random-phase WOLA band of size FFT-SIZE over SOUND and
accumulates its normalized output directly into OUT (NCH x OUT-FRAMES).
Working memory is O(NCH * FFT-SIZE + chunk)."
  (let* ((nch (sound-channels sound))
         (in-frames (sound-frames sound))
         (sr (sound-rate sound))
         (win-vec (handler-case (nami-engine/measure:window window fft-size)
                    (error (e)
                      (error 'sound-error
                             :message (format nil "Invalid spectral window ~S (size ~D): ~A"
                                              window fft-size e)))))
         (hop (%ps-band-hop win-vec fft-size))
         (d-rms (%ps-incoherent-rms-denom win-vec hop))
         (nbins (1+ (floor fft-size 2)))
         (last-bin (1- nbins))
         (m-out (%stft-frame-count out-frames fft-size hop))
         (half-n (floor fft-size 2))
         (ratio (/ (float out-frames 1.0d0) (float in-frames 1.0d0)))
         (inv-ratio (/ 1.0d0 ratio))
         (linked-p (and channel-link (> nch 1)))
         (reader (%new-audio-window-reader sound fft-size))
         (buf (make-array fft-size :element-type 'double-float :initial-element 0.0d0))
         (re (make-array nbins :element-type 'double-float :initial-element 0.0d0))
         (im (make-array nbins :element-type 'double-float :initial-element 0.0d0))
         (syn (make-array fft-size :element-type 'double-float :initial-element 0.0d0))
         (mags (allocate-f64-channels nch nbins))
         (phases (allocate-f64-channels nch nbins))
         (inv-d-rms (let ((v (make-array hop :element-type 'double-float)))
                      (dotimes (r hop v) (setf (aref v r) (/ 1.0d0 (aref d-rms r))))))
         (init-r (mod (- fft-size hop) hop))
         (m-out-f (float (max 1 m-out) 1.0d0)))
    (declare (type (simple-array double-float (*)) win-vec d-rms inv-d-rms buf re im syn)
             (type fixnum hop nbins last-bin m-out half-n init-r))
    (multiple-value-bind (gain active-lo active-hi)
        (%ps-build-band-gain-table nbins sr fft-size band-idx num-bands)
      (declare (type (simple-array double-float (*)) gain)
               (type fixnum active-lo active-hi))
      (when (<= active-lo active-hi)
        (dotimes (m m-out)
          (%check-cancel cancel-check)
          (when (zerop (logand m 3))
            (%report-progress (+ prog-base (* prog-span (/ (float m 1.0d0) m-out-f)))))
          (let* ((out-start (%stft-frame-start m fft-size hop))
                 (out-center (+ out-start half-n))
                 (in-center (max (- half-n) (min (+ in-frames half-n)
                                                 (round (* (float out-center 1.0d0) inv-ratio)))))
                 (in-start (- in-center half-n))
                 (lo (max 0 (- out-start)))
                 (hi (min fft-size (- out-frames out-start))))
            (when (< lo hi)
              ;; Analysis pass across channels at exact input position
              (%reader-ensure-range reader in-start (+ in-start fft-size) cancel-check)
              (dotimes (c nch)
                (%reader-fill-windowed-frame reader in-start fft-size win-vec c buf cancel-check)
                (nami-engine/measure:fft-real buf re im)
                (%cartesian->polar re im (aref mags c) (aref phases c) nbins))
              ;; Band-limit, randomize phases (preserving IPD when linked), IFFT & OLA
              (let ((ph0 (aref phases 0)))
                (declare (type (simple-array double-float (*)) ph0))
                (dotimes (c nch)
                  (let ((mc (aref mags c))
                        (pc (aref phases c))
                        (dst (aref out c))
                        (ch-key (if linked-p 0 c)))
                    (declare (type (simple-array double-float (*)) mc pc dst))
                    (fill re 0.0d0)
                    (fill im 0.0d0)
                    ;; DC (bin 0) stays strictly real if active in this band
                    (when (zerop active-lo)
                      (let ((g0 (aref gain 0)))
                        (when (> g0 0.0d0)
                          (setf (aref re 0)
                                (* g0 (aref mc 0) (if (< (cos (aref pc 0)) 0.0d0) -1.0d0 1.0d0))
                                (aref im 0) 0.0d0))))
                    ;; Interior active bins
                    (let ((k-lo (max 1 active-lo))
                          (k-hi (min (1- last-bin) active-hi)))
                      (loop for k from k-lo to k-hi
                            do (let ((gk (aref gain k)))
                                 (when (> gk 0.0d0)
                                   (let* ((amp (* gk (aref mc k)))
                                          (rp (%ps-random-phase seed64 band-idx ch-key m k))
                                          (ph (if linked-p
                                                  (%princarg (+ rp (- (aref pc k) (aref ph0 k))))
                                                  rp)))
                                     (setf (aref re k) (* amp (cos ph))
                                           (aref im k) (* amp (sin ph))))))))
                    ;; Nyquist (bin N/2) stays strictly real if active in this band
                    (when (= active-hi last-bin)
                      (let ((gn (aref gain last-bin)))
                        (when (> gn 0.0d0)
                          (setf (aref re last-bin)
                                (* gn (aref mc last-bin) (if (< (cos (aref pc last-bin)) 0.0d0) -1.0d0 1.0d0))
                                (aref im last-bin) 0.0d0))))
                    (nami-engine/measure:ifft-real re im syn)
                    ;; Accumulate directly into OUT with per-sample incoherent-RMS normalization
                    ;; (zero extra out-frames allocation even for multi-band NessStretch!).
                    (let ((r (mod (+ init-r (+ out-start lo)) hop)))
                      (declare (type fixnum r))
                      (loop for k from lo below hi
                            for idx = (+ out-start k)
                            do (incf (aref dst idx)
                                     (* (aref syn k) (aref win-vec k) (aref inv-d-rms r)))
                               (incf r)
                               (when (= r hop) (setf r 0))))))))))))))

(defun %paulstretch-sound (sound out-frames fft-size window seed channel-link
                           &optional cancel-check)
  "Streams SOUND through single-resolution Paulstretch (large windowed FFT,
uniform SplitMix64 random phases, incoherent-RMS WOLA), returning NCH f64 arrays."
  (let* ((nch (sound-channels sound))
         (in-frames (sound-frames sound))
         (out (allocate-f64-channels nch out-frames)))
    (when (or (zerop nch) (zerop in-frames) (zerop out-frames))
      (%report-progress 1.0d0)
      (return-from %paulstretch-sound out))
    (%ensure-harness-loaded :if-missing :error)
    (let ((seed64 (logand seed #xFFFFFFFFFFFFFFFF)))
      (%ps-accumulate-band sound out out-frames fft-size window
                           seed64 channel-link 0 1 0.0d0 0.98d0 cancel-check)
      (%report-progress 1.0d0)
      out)))

(defun %nessstretch-sound (sound out-frames min-fft-size max-fft-size window seed channel-link
                           &optional cancel-check)
  "Streams SOUND through multi-resolution octave-band NessStretch (parallel
powers-of-two bands from MIN-FFT-SIZE for the top octave up to MAX-FFT-SIZE for
the bottom band, power-complementary sin/cos crossovers, SplitMix64 random
phases, summed into OUT). Working memory is O(NCH * MAX-FFT-SIZE + chunk)."
  (let* ((nch (sound-channels sound))
         (in-frames (sound-frames sound))
         (out (allocate-f64-channels nch out-frames)))
    (when (or (zerop nch) (zerop in-frames) (zerop out-frames))
      (%report-progress 1.0d0)
      (return-from %nessstretch-sound out))
    (%ensure-harness-loaded :if-missing :error)
    (let* ((seed64 (logand seed #xFFFFFFFFFFFFFFFF))
           (sizes (loop for sz = min-fft-size then (* sz 2)
                        while (<= sz max-fft-size)
                        collect sz))
           (num-bands (length sizes))
           ;; Progress weights roughly proportional to frames * N log N (~ constant per band,
           ;; slightly higher for larger FFTs).
           (weights (mapcar (lambda (sz) (float (integer-length sz) 1.0d0)) sizes))
           (w-total (reduce #'+ weights))
           (prog 0.0d0))
      (loop for sz in sizes
            for w in weights
            for b from 0
            do (let ((span (* 0.98d0 (/ w w-total))))
                 (%ps-accumulate-band sound out out-frames sz window
                                      seed64 channel-link b num-bands
                                      prog span cancel-check)
                 (incf prog span)))
      (%report-progress 1.0d0)
      out)))
