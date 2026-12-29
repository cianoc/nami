(in-package #:nami-sound)

;;;; Paulstretch and NessStretch time-stretching (S2a Task 4 & Section 3).
;;;;
;;;; Implemented cleanly from scratch under GPL-3.0-or-later using the engine's
;;;; FFT/IFFT and windows (NAMI-ENGINE/MEASURE: FFT-REAL, IFFT-REAL, WINDOW):
;;;; - :PAULSTRETCH: Nasca Octavian Paul (2006) published algorithm description
;;;;   (large windowed FFT, uniform random bin phases, 50%-overlap WOLA).
;;;; - :NESSSTRETCH: Alex Ness & Sam Pluta, "The NessStretch: This Paul Stretch
;;;;   Goes to 9" (ICMC) published octave-band multi-resolution STFT description.
;;;;   No external NessStretch source code was read or copied.
;;;;
;;;; Piece-by-piece range evaluation:
;;;; Because bin phases are stateless SplitMix64 hashes of (seed, band, ch, m, k),
;;;; any output chunk [c-start, c-end) depends only on the STFT frames whose
;;;; support overlaps [c-start, c-end). Both methods run as :LOCAL sounds with
;;;; :PULL-PARENT-P NIL so chunks live only in the normal LRU *AUDIO-CACHE* and
;;;; extreme stretches (20x-200x) hold O(N_max) working memory instead of the
;;;; full output buffer.
;;;;
;;;; Large NessStretch frames (N > *CHUNK-FRAMES*, notably 32768 and 65536) span
;;;; multiple 16384-frame chunks and are therefore computed more than once during
;;;; a straight sequential pass (~1.6x vs whole-buffer at 20x). We leave them
;;;; uncached on purpose: keeping evaluation stateless avoids per-sound frame
;;;; caches and lock contention, keeps working memory flat across extreme ratios,
;;;; and stays fast as the engine FFT is optimized.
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

;;; Read-only band plan (cached once per sound; O(N_max) total, independent of ratio)

(defstruct (%ps-band-spec (:constructor %make-ps-band-spec))
  (fft-size 2048 :type fixnum :read-only t)
  (hop 1024 :type fixnum :read-only t)
  (half-n 1024 :type fixnum :read-only t)
  (nbins 1025 :type fixnum :read-only t)
  (init-r 0 :type fixnum :read-only t)
  (band-idx 0 :type fixnum :read-only t)
  (active-lo 0 :type fixnum :read-only t)
  (active-hi -1 :type fixnum :read-only t)
  (win-vec #() :type (simple-array double-float (*)) :read-only t)
  (inv-d-rms #() :type (simple-array double-float (*)) :read-only t)
  (gain #() :type (simple-array double-float (*)) :read-only t)
  (prog-base 0.0d0 :type double-float :read-only t)
  (prog-span 1.0d0 :type double-float :read-only t))

(defun %build-ps-band-plan (sr sizes window)
  "Builds an immutable vector of %PS-BAND-SPEC entries for SIZES using WINDOW."
  (%ensure-harness-loaded :if-missing :error)
  (let* ((num-bands (length sizes))
         (weights (mapcar (lambda (sz) (float (integer-length sz) 1.0d0)) sizes))
         (w-total (reduce #'+ weights))
         (prog 0.0d0)
         (specs (make-array num-bands)))
    (loop for sz in sizes
          for w in weights
          for b from 0
          do (let* ((win-vec (handler-case (nami-engine/measure:window window sz)
                               (error (e)
                                 (error 'sound-error
                                        :message (format nil "Invalid spectral window ~S (size ~D): ~A"
                                                         window sz e)))))
                    (hop (%ps-band-hop win-vec sz))
                    (d-rms (%ps-incoherent-rms-denom win-vec hop))
                    (inv-d-rms (let ((v (make-array hop :element-type 'double-float)))
                                 (dotimes (r hop v) (setf (aref v r) (/ 1.0d0 (aref d-rms r))))))
                    (nbins (1+ (floor sz 2)))
                    (span (* 0.98d0 (/ w w-total))))
               (multiple-value-bind (gain active-lo active-hi)
                   (%ps-build-band-gain-table nbins sr sz b num-bands)
                 (setf (aref specs b)
                       (%make-ps-band-spec
                        :fft-size sz
                        :hop hop
                        :half-n (floor sz 2)
                        :nbins nbins
                        :init-r (mod (- sz hop) hop)
                        :band-idx b
                        :active-lo active-lo
                        :active-hi active-hi
                        :win-vec win-vec
                        :inv-d-rms inv-d-rms
                        :gain gain
                        :prog-base prog
                        :prog-span span))
                 (incf prog span))))
    specs))

(defun %ps-accumulate-band-range (sound out c-start c-end out-frames band-spec
                                  seed64 channel-link &optional cancel-check)
  "Computes one random-phase WOLA band over the exact STFT frames overlapping
output range [C-START, C-END) and accumulates directly into OUT (NCH x (C-END - C-START)).
Thread-safe (all scratch buffers are local) and bit-for-bit identical to whole-buffer
evaluation. Working memory is O(NCH * FFT-SIZE + chunk)."
  (let* ((active-lo (%ps-band-spec-active-lo band-spec))
         (active-hi (%ps-band-spec-active-hi band-spec)))
    (when (> active-lo active-hi)
      (return-from %ps-accumulate-band-range nil))
    (let* ((nch (sound-channels sound))
           (in-frames (sound-frames sound))
           (fft-size (%ps-band-spec-fft-size band-spec))
           (hop (%ps-band-spec-hop band-spec))
           (half-n (%ps-band-spec-half-n band-spec))
           (nbins (%ps-band-spec-nbins band-spec))
           (last-bin (1- nbins))
           (init-r (%ps-band-spec-init-r band-spec))
           (band-idx (%ps-band-spec-band-idx band-spec))
           (win-vec (%ps-band-spec-win-vec band-spec))
           (inv-d-rms (%ps-band-spec-inv-d-rms band-spec))
           (gain (%ps-band-spec-gain band-spec))
           (prog-base (%ps-band-spec-prog-base band-spec))
           (prog-span (%ps-band-spec-prog-span band-spec))
           (m-out (%stft-frame-count out-frames fft-size hop))
           (m-lo (max 0 (floor c-start hop)))
           (m-hi (min (1- m-out) (floor (+ (1- c-end) (- fft-size hop)) hop)))
           (m-count (max 1 (1+ (- m-hi m-lo))))
           (inv-ratio (/ (float in-frames 1.0d0) (float out-frames 1.0d0)))
           (linked-p (and channel-link (> nch 1)))
           (reader (%new-audio-window-reader sound fft-size))
           (buf (make-array fft-size :element-type 'double-float :initial-element 0.0d0))
           (re (make-array nbins :element-type 'double-float :initial-element 0.0d0))
           (im (make-array nbins :element-type 'double-float :initial-element 0.0d0))
           (syn (make-array fft-size :element-type 'double-float :initial-element 0.0d0))
           (mags (allocate-f64-channels nch nbins))
           (phases (allocate-f64-channels nch nbins))
           (prev-in-start nil)
           (m-count-f (float m-count 1.0d0)))
      (declare (type (simple-array double-float (*)) win-vec inv-d-rms gain buf re im syn)
               (type fixnum fft-size hop half-n nbins last-bin init-r band-idx
                     active-lo active-hi m-out m-lo m-hi))
      (when (<= m-lo m-hi)
        (loop for m from m-lo to m-hi
              for step-idx from 0
              do (%check-cancel cancel-check)
                 (when (zerop (logand step-idx 3))
                   (%report-progress (+ prog-base (* prog-span (/ (float step-idx 1.0d0) m-count-f)))))
                 (let* ((out-start (%stft-frame-start m fft-size hop))
                        (out-center (+ out-start half-n))
                        (in-center (max (- half-n)
                                        (min (+ in-frames half-n)
                                             (round (* (float out-center 1.0d0) inv-ratio)))))
                        (in-start (- in-center half-n))
                        (lo (max 0 (- c-start out-start)))
                        (hi (min fft-size (- c-end out-start))))
                   (when (< lo hi)
                     ;; Analysis pass (reused verbatim when high ratio repeats the exact in-start)
                     (unless (eql in-start prev-in-start)
                       (%reader-ensure-range reader in-start (+ in-start fft-size) cancel-check)
                       (dotimes (c nch)
                         (%reader-fill-windowed-frame reader in-start fft-size win-vec c buf cancel-check)
                         (nami-engine/measure:fft-real buf re im)
                         (%cartesian->polar re im (aref mags c) (aref phases c) nbins))
                       (setf prev-in-start in-start))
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
                           ;; Accumulate clipped slice into local chunk OUT[0..CLEN-1]
                           (let ((r (mod (+ init-r (+ out-start lo)) hop))
                                 (dst-base (- (+ out-start lo) c-start)))
                             (declare (type fixnum r dst-base))
                             (loop for k from lo below hi
                                   for dst-idx from dst-base
                                   do (incf (aref dst dst-idx)
                                            (* (aref syn k) (aref win-vec k) (aref inv-d-rms r)))
                                      (incf r)
                                      (when (= r hop) (setf r 0))))))))))))))

(defun %make-ps-chunk-fn (sound out-frames sizes window seed channel-link)
  "Creates a thread-safe piece-by-piece chunk evaluator (LAMBDA (IN START END))
for Paulstretch (1 band) or NessStretch (octave ladder SIZES). Band windows and
gain tables are constructed lazily once under a lock; each chunk pull computes
only the overlapping STFT frames and holds O(NCH * MAX-FFT-SIZE + chunk)."
  (let* ((nch (sound-channels sound))
         (in-frames (sound-frames sound))
         (sr (sound-rate sound))
         (seed64 (logand seed #xFFFFFFFFFFFFFFFF))
         (plan-lock (bt2:make-lock :name "paulstretch band-plan"))
         (plan-cache nil))
    (flet ((ensure-plan ()
             (or plan-cache
                 (bt2:with-lock-held (plan-lock)
                   (or plan-cache
                       (setf plan-cache (%build-ps-band-plan sr sizes window)))))))
      (lambda (in-ignored c-start c-end)
        (declare (ignore in-ignored))
        (let* ((clen (- c-end c-start))
               (out (allocate-f64-channels nch clen)))
          (if (or (zerop nch) (zerop in-frames) (zerop out-frames) (zerop clen))
              (progn
                (%report-progress 1.0d0)
                out)
              (let ((plan (ensure-plan)))
                (dotimes (b (length plan))
                  (%ps-accumulate-band-range sound out c-start c-end out-frames
                                             (aref plan b) seed64 channel-link nil))
                (%report-progress 1.0d0)
                out)))))))

(defun %make-paulstretch-chunk-fn (sound out-frames fft-size window seed channel-link)
  (%make-ps-chunk-fn sound out-frames (list fft-size) window seed channel-link))

(defun %make-nessstretch-chunk-fn (sound out-frames min-fft-size max-fft-size window seed channel-link)
  (let ((sizes (loop for sz = min-fft-size then (* sz 2)
                     while (<= sz max-fft-size)
                     collect sz)))
    (%make-ps-chunk-fn sound out-frames sizes window seed channel-link)))
