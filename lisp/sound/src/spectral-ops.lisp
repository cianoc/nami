(in-package #:nami-sound)

;;;; Spectral transforms (S2a Task 3): BLUR-SPECTRUM and FREEZE-SPECTRUM.
;;;;
;;;; Both operations are polymorphic (SOUND -> lazy SOUND, SPECTRAL -> lazy
;;;; SPECTRAL), support :REGION on SOUND via APPLY-TO-REGION, preserve
;;;; immutability, enforce DC/Nyquist zero-imaginary invariants, and keep
;;;; working memory bounded while streaming.
;;;;
;;;; Tonal vs. transient/noise phase handling (shared by both ops):
;;;; - Steady partials share a single instantaneous frequency across neighbouring
;;;;   bins and stand out above the local spectral floor; hits and noise have
;;;;   neighbouring bins diverging toward their own bin centres or varying
;;;;   erratically. A smooth tonality weight alpha in [0, 1] separates the two
;;;;   without hard switching or flickering.
;;;; - Coherent bins carry phases forward (tying each peak's mainlobe to the
;;;;   peak's single frequency so bins never drift apart or beat, and in blur
;;;;   locking mainlobe sidebins to the steady centered-window phase so attacks
;;;;   cannot repeat at the hop rate).
;;;; - Non-tonal bins receive deterministic seeded SplitMix64 random phases
;;;;   scaled by the WOLA incoherent-gain factor sqrt(mean(D_coh)/mean(w^2))
;;;;   so noise keeps its true RMS level without sprouting steady tones.
;;;; - Fractional alpha blends both components via power-complementary complex
;;;;   phasors: Z = M * (sqrt(alpha)*exp(i*phi_coh) + sqrt(1-alpha)*g*exp(i*phi_rnd)).

;;; Shared helpers

(defun %default-spectral-fft-size (sample-rate)
  "Returns the power of two nearest 85 ms at SAMPLE-RATE
(2048 at 22.05 kHz, 4096 at 44.1/48 kHz, 8192 at 96 kHz)."
  (let ((target (max 64.0d0 (* 0.085d0 (float sample-rate 1.0d0)))))
    (max 64 (min 65536 (ash 1 (round (log target 2.0d0)))))))

(defun %resolve-spectral-input (input who fft-size fft-size-p hop hop-p window window-p region
                                &key (default-by-time nil))
  "Validates polymorphic INPUT (SOUND or SPECTRAL) for WHO.
When INPUT is SPECTRAL, signals SOUND-ERROR if SOUND-only options (:REGION,
:FFT-SIZE, :HOP, :WINDOW) were supplied. When DEFAULT-BY-TIME is true and
:FFT-SIZE was omitted on a SOUND, chooses the power of two nearest 85 ms.
Returns (VALUES PARENT-SPECTRAL RETURN-SOUND-P)."
  (cond
    ((spectralp input)
     (when region
       (error 'sound-error
              :message (format nil "~A: :REGION applies only when input is a SOUND, not a SPECTRAL." who)))
     (when (or fft-size-p hop-p window-p)
       (error 'sound-error
              :message (format nil "~A: :FFT-SIZE, :HOP, and :WINDOW apply only when input is a SOUND; SPECTRAL input already carries its STFT parameters."
                               who)))
     (values input nil))
    ((soundp input)
     (let* ((eff-size (cond
                        (fft-size-p fft-size)
                        (default-by-time (%default-spectral-fft-size (sound-rate input)))
                        (t (or fft-size 2048))))
            (eff-hop (or hop (if (and (integerp eff-size) (>= eff-size 4))
                                 (floor eff-size 4)
                                 (max 1 (if (integerp eff-size) (floor eff-size 2) 1))))))
       (values (analyse input :size eff-size :hop eff-hop :window window) t)))
    (t
     (error 'sound-error
            :message (format nil "~A: expected a SOUND or SPECTRAL, got ~S." who input)))))

(defun %blur-seed-phase-u64 (seed channel frame-idx bin)
  "Stateless SplitMix64 uniform phase in [-pi, pi) keyed by (SEED, CHANNEL, FRAME-IDX, BIN)."
  (declare (type (unsigned-byte 64) seed)
           (type fixnum channel frame-idx bin))
  (let* ((h seed)
         (h (%splitmix64 (logand (logxor h (logand (* (+ channel 1) #x9E3779B97F4A7C15)
                                                   #xFFFFFFFFFFFFFFFF))
                                 #xFFFFFFFFFFFFFFFF)))
         (h (%splitmix64 (logand (logxor h (logand (* (+ frame-idx 1) #xBF58476D1CE4E5B9)
                                                   #xFFFFFFFFFFFFFFFF))
                                 #xFFFFFFFFFFFFFFFF)))
         (h (%splitmix64 (logand (logxor h (logand (* (+ bin 1) #x94D049BB133111EB)
                                                   #xFFFFFFFFFFFFFFFF))
                                 #xFFFFFFFFFFFFFFFF)))
         (u (%u64->unit-double h)))
    (- (* 2.0d0 pi u) pi)))

(declaim (inline %smoothstep))
(defun %smoothstep (x)
  "Smooth C1 Hermite ramp mapping <=0 to 0.0d0 and >=1 to 1.0d0."
  (declare (type double-float x))
  (let ((u (cond ((<= x 0.0d0) 0.0d0)
                 ((>= x 1.0d0) 1.0d0)
                 (t x))))
    (* u u (- 3.0d0 (* 2.0d0 u)))))

(defun %wola-incoherent-gain (win-vec denom-period)
  "Returns sqrt(mean(DENOM-PERIOD) / mean(WIN-VEC^2)), the exact amplitude scale
for random-phase spectral bins so resynthesis through coherent WOLA normalization
preserves unity (0 dB) RMS noise level."
  (declare (type (simple-array double-float (*)) win-vec denom-period))
  (let* ((n (length win-vec))
         (h (length denom-period))
         (w2-sum (loop for k below n sum (let ((v (aref win-vec k))) (* v v))))
         (d-sum  (loop for r below h sum (aref denom-period r)))
         (mean-w2 (if (plusp n) (/ w2-sum (float n 1.0d0)) 1.0d0))
         (mean-d  (if (plusp h) (/ d-sum (float h 1.0d0)) 1.0d0)))
    (if (and (> mean-w2 1.0d-30) (> mean-d 1.0d-30))
        (sqrt (/ mean-d mean-w2))
        1.0d0)))

(defun %window-centroid-phase-step (win-vec)
  "Returns -2*pi*n_c/N where n_c is the centroid of WIN-VEC, giving the exact
cross-bin phase step arg(X[k]) - arg(X[k-1]) inside the mainlobe of a steady
sinusoid analysed with WIN-VEC (approx -pi for symmetric windows)."
  (declare (type (simple-array double-float (*)) win-vec))
  (let* ((n (length win-vec))
         (wsum 0.0d0)
         (nwsum 0.0d0))
    (dotimes (i n)
      (let ((w (aref win-vec i)))
        (incf wsum w)
        (incf nwsum (* (float i 1.0d0) w))))
    (let ((nc (if (> wsum 1.0d-30) (/ nwsum wsum) (* 0.5d0 (float n 1.0d0)))))
      (- (* (/ (* 2.0d0 pi) (float (max 1 n) 1.0d0)) nc)))))

(defun %blur-find-peaks (mag-arr nbins peaks-out)
  "Finds local maxima in MAG-ARR[2..NBINS-2], leaving DC and bin 1 outside peak regions."
  (declare (type (simple-array double-float (*)) mag-arr)
           (type (simple-array fixnum (*)) peaks-out)
           (type fixnum nbins))
  (let ((np 0))
    (loop for k from 2 below (1- nbins)
          do (let ((v (aref mag-arr k)))
               (when (and (> v 1.0d-12)
                          (>= v (aref mag-arr (1- k)))
                          (>= v (aref mag-arr (1+ k)))
                          (or (<= k 2) (>= v (aref mag-arr (- k 2))))
                          (or (>= k (- nbins 3)) (>= v (aref mag-arr (+ k 2)))))
                 (setf (aref peaks-out np) k)
                 (incf np))))
    np))

(defun %compute-tonality-map (mag omega fft-size peaks-scratch flanks-scratch
                              alpha-out owner-out
                              &key om-prev2 om-prev om-next om-next2
                                   m-prev2 m-prev m-next m-next2
                                   (skirt-max 2)
                                   (d-lo 0.16d0) (d-hi 0.40d0)
                                   (p-lo 2.0d0) (p-hi 2.9d0))
  "Computes smooth per-bin tonality ALPHA-OUT in [0, 1] and peak ownership
OWNER-OUT (owning peak bin or -1) from MAG and instantaneous frequency OMEGA.
Steady partials share one frequency across neighbouring bins and stand above the
local spectral floor; hits and noise diverge toward bin centres and get alpha=0.
Optional 3-frame backward (PREV2/PREV/0) and forward (0/NEXT/NEXT2) arrays add
onset/offset-safe local stability for single-frame freeze snapshots."
  (declare (type (simple-array double-float (*)) mag omega flanks-scratch alpha-out)
           (type (simple-array fixnum (*)) peaks-scratch owner-out)
           (type fixnum fft-size skirt-max))
  (let* ((nbins (length mag))
         (inv-df (/ (float fft-size 1.0d0) (* 2.0d0 pi)))
         (np (%blur-find-peaks mag nbins peaks-scratch))
         (has-freeze-nb (or om-prev2 om-prev om-next om-next2)))
    (fill alpha-out 0.0d0)
    (fill owner-out -1)
    (labels ((nb-dfreq (om-arr p mlo mhi)
             (declare (type (simple-array double-float (*)) om-arr)
                      (type fixnum p)
                      (type double-float mlo mhi))
             (let* ((omp (aref om-arr p))
                    (d-lo-n (* (abs (- omp (aref om-arr (1- p)))) inv-df))
                    (d-hi-n (* (abs (- (aref om-arr (1+ p)) omp)) inv-df))
                    (msum (+ mlo mhi)))
               (if (> msum 1.0d-30)
                   (/ (+ (* mlo d-lo-n) (* mhi d-hi-n)) msum)
                   (* 0.5d0 (+ d-lo-n d-hi-n)))))
           (dir-score (p mp omp d0 mlo mhi om1 om2 m1 m2)
             ;; Evaluates coherent stability across a 3-frame one-sided window (0, 1, 2)
             (declare (type (simple-array double-float (*)) om1))
             (let* ((d1 (nb-dfreq om1 p mlo mhi))
                    (d2 (if om2 (nb-dfreq om2 p mlo mhi) d1))
                    (df (max d0 d1 (* 0.85d0 d2)))
                    (af (%smoothstep (/ (- d-hi df) (- d-hi d-lo)))))
               (if (<= af 1.0d-6)
                   0.0d0
                   (let* ((dt1 (* (abs (- omp (aref om1 p))) inv-df))
                          (dt2 (if om2 (* (abs (- omp (aref (the (simple-array double-float (*)) om2) p))) inv-df) dt1))
                          (dt (max dt1 (* 0.70d0 dt2)))
                          (at (%smoothstep (/ (- 0.36d0 dt) (- 0.36d0 0.12d0)))))
                     (if (<= at 1.0d-6)
                         0.0d0
                         (let* ((v1 (if m1 (aref (the (simple-array double-float (*)) m1) p) mp))
                                (v2 (if m2 (aref (the (simple-array double-float (*)) m2) p) v1))
                                (mn (min mp v1 v2))
                                (mx (max mp v1 v2 1.0d-15))
                                (am (%smoothstep (/ (- (/ mn mx) 0.30d0) (- 0.60d0 0.30d0)))))
                           (* af at am))))))))
      (dotimes (pi-idx np np)
        (let* ((p (aref peaks-scratch pi-idx))
               (mp (aref mag p))
               (omp (aref omega p))
               (mlo (aref mag (1- p)))
               (mhi (aref mag (1+ p)))
               (d0 (nb-dfreq omega p mlo mhi))
               (a-stab (if has-freeze-nb
                           (max (if om-prev (dir-score p mp omp d0 mlo mhi om-prev om-prev2 m-prev m-prev2) 0.0d0)
                                (if om-next (dir-score p mp omp d0 mlo mhi om-next om-next2 m-next m-next2) 0.0d0))
                           (%smoothstep (/ (- d-hi d0) (- d-hi d-lo))))))
          (when (> a-stab 1.0d-6)
            ;; Local prominence: peak / median of flanking bins [p-6..p-2] U [p+2..p+6]
            (let ((nf 0)
                  (j-lo (max 1 (- p 6)))
                  (j-hi (min (- nbins 2) (+ p 6))))
              (loop for j from j-lo to j-hi
                    when (>= (abs (- j p)) 2)
                      do (setf (aref flanks-scratch nf) (aref mag j))
                         (incf nf))
              (loop for i from 1 below nf
                    for key = (aref flanks-scratch i)
                    do (let ((j (1- i)))
                         (loop while (and (>= j 0) (> (aref flanks-scratch j) key))
                               do (setf (aref flanks-scratch (1+ j)) (aref flanks-scratch j))
                                  (decf j))
                         (setf (aref flanks-scratch (1+ j)) key)))
              (let* ((med (cond ((zerop nf) 0.0d0)
                                ((oddp nf) (aref flanks-scratch (floor nf 2)))
                                (t (* 0.5d0 (+ (aref flanks-scratch (1- (floor nf 2)))
                                               (aref flanks-scratch (floor nf 2)))))))
                     (prom (/ mp (max med 1.0d-15)))
                     (a-prom (%smoothstep (/ (- prom p-lo) (- p-hi p-lo))))
                     (ap (* a-stab a-prom)))
                (when (> ap 1.0d-6)
                  ;; Walk monotonically descending skirt outward from peak p up to SKIRT-MAX bins,
                  ;; stopping at valleys or halfway to neighbour peaks.
                  (let ((lo-lim (max 2 (- p skirt-max)
                                     (if (zerop pi-idx) 2 (1+ (floor (+ (aref peaks-scratch (1- pi-idx)) p) 2)))))
                        (hi-lim (min (- nbins 2) (+ p skirt-max)
                                     (if (= pi-idx (1- np)) (- nbins 2) (floor (+ p (aref peaks-scratch (1+ pi-idx))) 2)))))
                    (when (> ap (aref alpha-out p))
                      (setf (aref alpha-out p) ap (aref owner-out p) p))
                    (loop for k from (1- p) downto lo-lim
                          while (<= (aref mag k) (aref mag (1+ k)))
                          do (when (> ap (aref alpha-out k))
                               (setf (aref alpha-out k) ap (aref owner-out k) p)))
                    (loop for k from (1+ p) to hi-lim
                          while (<= (aref mag k) (aref mag (1- k)))
                          do (when (> ap (aref alpha-out k))
                               (setf (aref alpha-out k) ap (aref owner-out k) p)))))))))))))

;;; ============================================================================
;;; BLUR-SPECTRUM
;;; ============================================================================

(defstruct (%blur-state (:constructor %make-blur-state))
  (nch 1 :type fixnum :read-only t)
  (nbins 1025 :type fixnum :read-only t)
  (fft-size 2048 :type fixnum :read-only t)
  (hop 512 :type fixnum :read-only t)
  (w-frames 1 :type fixnum :read-only t)
  (channel-link t :read-only t)
  (seed64 0 :type (unsigned-byte 64) :read-only t)
  (incoh-gain 1.0d0 :type double-float :read-only t)
  (win-dphi (- pi) :type double-float :read-only t)
  (prev-ph #() :type simple-vector :read-only t)
  (syn-ph  #() :type simple-vector :read-only t)
  (smooth-alpha #() :type simple-vector :read-only t)
  ;; Per-channel 2D ring buffers: vector of (simple-array double-float (w-frames nbins))
  (ring-m2 #() :type simple-vector :read-only t)
  (ring-m2v #() :type simple-vector :read-only t) ; valid-omega power (0 on frame 0)
  (ring-w  #() :type simple-vector :read-only t)
  ;; Cross-channel IPD ring buffers (used when channel-link T and nch > 1)
  (ring-ir #() :type simple-vector :read-only t)
  (ring-ii #() :type simple-vector :read-only t)
  ;; Per-channel running sums: vector of (simple-array double-float (nbins))
  (sum-m2  #() :type simple-vector :read-only t)
  (sum-m2v #() :type simple-vector :read-only t)
  (sum-m2w #() :type simple-vector :read-only t)
  (sum-ir  #() :type simple-vector :read-only t)
  (sum-ii  #() :type simple-vector :read-only t)
  ;; Per-frame scratch
  (avg-m   #() :type simple-vector :read-only t)
  (avg-om  #() :type simple-vector :read-only t)
  (joint-m #() :type (simple-array double-float (*)) :read-only t)
  (joint-om #() :type (simple-array double-float (*)) :read-only t)
  (raw-alpha #() :type (simple-array double-float (*)) :read-only t)
  (owner   #() :type (simple-array fixnum (*)) :read-only t)
  (peaks   #() :type (simple-array fixnum (*)) :read-only t)
  (flanks  #() :type (simple-array double-float (*)) :read-only t))

(defun %new-blur-state (nch nbins fft-size hop w-frames channel-link seed64 incoh-gain win-dphi)
  (flet ((mk-2d ()
           (let ((v (make-array nch)))
             (dotimes (c nch v)
               (setf (aref v c)
                     (make-array (list w-frames nbins)
                                 :element-type 'double-float
                                 :initial-element 0.0d0))))))
    (%make-blur-state
     :nch nch :nbins nbins :fft-size fft-size :hop hop
     :w-frames w-frames :channel-link (and channel-link (> nch 1))
     :seed64 seed64 :incoh-gain incoh-gain :win-dphi win-dphi
     :prev-ph (allocate-f64-channels nch nbins)
     :syn-ph  (allocate-f64-channels nch nbins)
     :smooth-alpha (allocate-f64-channels nch nbins)
     :ring-m2 (mk-2d)
     :ring-m2v (mk-2d)
     :ring-w  (mk-2d)
     :ring-ir (mk-2d)
     :ring-ii (mk-2d)
     :sum-m2  (allocate-f64-channels nch nbins)
     :sum-m2v (allocate-f64-channels nch nbins)
     :sum-m2w (allocate-f64-channels nch nbins)
     :sum-ir  (allocate-f64-channels nch nbins)
     :sum-ii  (allocate-f64-channels nch nbins)
     :avg-m   (allocate-f64-channels nch nbins)
     :avg-om  (allocate-f64-channels nch nbins)
     :joint-m (make-array nbins :element-type 'double-float :initial-element 0.0d0)
     :joint-om (make-array nbins :element-type 'double-float :initial-element 0.0d0)
     :raw-alpha (make-array nbins :element-type 'double-float :initial-element 0.0d0)
     :owner   (make-array nbins :element-type 'fixnum :initial-element -1)
     :peaks   (make-array nbins :element-type 'fixnum :initial-element 0)
     :flanks  (make-array 12 :element-type 'double-float :initial-element 0.0d0))))

(defun %blur-refresh-sums (st m)
  "Recomputes running sums directly from the ring buffer in canonical oldest-to-newest
order so incremental floating-point drift never accumulates and checkpoint restarts
match continuous streaming bit-for-bit."
  (let* ((nch (%blur-state-nch st))
         (nbins (%blur-state-nbins st))
         (w (%blur-state-w-frames st))
         (link-p (%blur-state-channel-link st))
         (cnt (min (1+ m) w))
         (start-f (max 0 (1+ (- m w)))))
    (dotimes (c nch)
      (let ((rm2 (aref (%blur-state-ring-m2 st) c))
            (rmv (aref (%blur-state-ring-m2v st) c))
            (rw  (aref (%blur-state-ring-w st) c))
            (rir (aref (%blur-state-ring-ir st) c))
            (rii (aref (%blur-state-ring-ii st) c))
            (sm2 (aref (%blur-state-sum-m2 st) c))
            (smv (aref (%blur-state-sum-m2v st) c))
            (smw (aref (%blur-state-sum-m2w st) c))
            (sir (aref (%blur-state-sum-ir st) c))
            (sii (aref (%blur-state-sum-ii st) c)))
        (declare (type (simple-array double-float (* *)) rm2 rmv rw rir rii)
                 (type (simple-array double-float (*)) sm2 smv smw sir sii))
        (dotimes (k nbins)
          (setf (aref sm2 k) 0.0d0
                (aref smv k) 0.0d0
                (aref smw k) 0.0d0
                (aref sir k) 0.0d0
                (aref sii k) 0.0d0))
        (dotimes (j cnt)
          (let ((slot (mod (+ start-f j) w)))
            (dotimes (k nbins)
              (let ((m2 (aref rm2 slot k))
                    (mv (aref rmv slot k)))
                (incf (aref sm2 k) m2)
                (incf (aref smv k) mv)
                (incf (aref smw k) (* mv (aref rw slot k)))
                (when (and link-p (> c 0))
                  (incf (aref sir k) (aref rir slot k))
                  (incf (aref sii k) (aref rii slot k)))))))))))

(defun %blur-push-input-frame (st m in-mags in-phases &key refresh-sums-p)
  "Pushes raw upstream frame M (IN-MAGS, IN-PHASES) into ST's ring buffer and updates
PREV-PH and running sums without advancing synthesis phase."
  (let* ((nch (%blur-state-nch st))
         (nbins (%blur-state-nbins st))
         (fft-size (%blur-state-fft-size st))
         (hop (%blur-state-hop st))
         (w (%blur-state-w-frames st))
         (link-p (%blur-state-channel-link st))
         (slot (mod m w))
         (two-pi-n (/ (* 2.0d0 pi) (float fft-size 1.0d0)))
         (inv-hop (/ 1.0d0 (float hop 1.0d0)))
         (evict-p (and (not refresh-sums-p) (>= m w)))
         (m0 (aref in-mags 0))
         (p0 (aref in-phases 0)))
    (declare (type (simple-array double-float (*)) m0 p0))
    (dotimes (c nch)
      (let ((cm  (aref in-mags c))
            (cp  (aref in-phases c))
            (pph (aref (%blur-state-prev-ph st) c))
            (rm2 (aref (%blur-state-ring-m2 st) c))
            (rmv (aref (%blur-state-ring-m2v st) c))
            (rw  (aref (%blur-state-ring-w st) c))
            (rir (aref (%blur-state-ring-ir st) c))
            (rii (aref (%blur-state-ring-ii st) c))
            (sm2 (aref (%blur-state-sum-m2 st) c))
            (smv (aref (%blur-state-sum-m2v st) c))
            (smw (aref (%blur-state-sum-m2w st) c))
            (sir (aref (%blur-state-sum-ir st) c))
            (sii (aref (%blur-state-sum-ii st) c)))
        (declare (type (simple-array double-float (*)) cm cp pph sm2 smv smw sir sii)
                 (type (simple-array double-float (* *)) rm2 rmv rw rir rii))
        (dotimes (k nbins)
          (let* ((mk (aref cm k))
                 (m2 (* mk mk))
                 ;; Frame 0 has no prior frame for instantaneous frequency; exclude it from omega average!
                 (mv (if (zerop m) 0.0d0 m2))
                 (pk (aref cp k))
                 (om-bin (* two-pi-n (float k 1.0d0)))
                 (om (cond
                       ((zerop k) 0.0d0)
                       ((= k (1- nbins)) (if (oddp hop) (* pi inv-hop) 0.0d0))
                       ((zerop m) om-bin)
                       (t (+ om-bin (* inv-hop (%princarg (- pk (aref pph k) (* om-bin hop))))))))
                 (ir 0.0d0)
                 (ii 0.0d0))
            (when (and link-p (> c 0) (> k 0) (< k (1- nbins)))
              (let ((wipd (sqrt (* mk (aref m0 k))))
                    (dipd (- pk (aref p0 k))))
                (setf ir (* wipd (cos dipd))
                      ii (* wipd (sin dipd)))))
            (when evict-p
              (let ((om2 (aref rm2 slot k))
                    (omv (aref rmv slot k)))
                (decf (aref sm2 k) om2)
                (decf (aref smv k) omv)
                (decf (aref smw k) (* omv (aref rw slot k)))
                (when (and link-p (> c 0))
                  (decf (aref sir k) (aref rir slot k))
                  (decf (aref sii k) (aref rii slot k)))))
            (setf (aref rm2 slot k) m2
                  (aref rmv slot k) mv
                  (aref rw  slot k) om
                  (aref rir slot k) ir
                  (aref rii slot k) ii)
            (unless refresh-sums-p
              (incf (aref sm2 k) m2)
              (incf (aref smv k) mv)
              (incf (aref smw k) (* mv om))
              (when (and link-p (> c 0))
                (incf (aref sir k) ir)
                (incf (aref sii k) ii)))))
        (replace pph cp)))
    (when refresh-sums-p
      (%blur-refresh-sums st m))))

(defun %blur-step-frame (st m in-mags in-phases out-mags out-phases)
  "Advances BLUR state ST by one frame M, writing blurred magnitudes and phases
into OUT-MAGS and OUT-PHASES. Steady tonal partials carry their peak-locked
frequency forward; hits and noise smoothly transition to seeded random phases."
  (let* ((nch (%blur-state-nch st))
         (nbins (%blur-state-nbins st))
         (last (1- nbins))
         (fft-size (%blur-state-fft-size st))
         (hop (%blur-state-hop st))
         (w (%blur-state-w-frames st))
         (cnt (float (min (1+ m) w) 1.0d0))
         (two-pi-n (/ (* 2.0d0 pi) (float fft-size 1.0d0)))
         (link-p (%blur-state-channel-link st))
         (seed64 (%blur-state-seed64 st))
         (incoh-g (%blur-state-incoh-gain st))
         (win-dphi (%blur-state-win-dphi st))
         (peaks (%blur-state-peaks st))
         (flanks (%blur-state-flanks st))
         (raw-alpha (%blur-state-raw-alpha st))
         (owner (%blur-state-owner st))
         (refresh-p (zerop (mod m +spectral-cache-block-frames+))))
    ;; Push upstream frame into ring buffer (refreshing sums on every 64-frame boundary
    ;; so checkpoint resumes match continuous streaming bit-for-bit).
    (%blur-push-input-frame st m in-mags in-phases :refresh-sums-p refresh-p)
    ;; Compute blurred RMS magnitudes & power-weighted tracked frequencies per channel
    (dotimes (c nch)
      (let ((sm2 (aref (%blur-state-sum-m2 st) c))
            (smv (aref (%blur-state-sum-m2v st) c))
            (smw (aref (%blur-state-sum-m2w st) c))
            (am  (aref (%blur-state-avg-m st) c))
            (aom (aref (%blur-state-avg-om st) c)))
        (declare (type (simple-array double-float (*)) sm2 smv smw am aom))
        (dotimes (k nbins)
          (let ((s2 (max 0.0d0 (aref sm2 k)))
                (sv (max 0.0d0 (aref smv k))))
            (setf (aref am k) (sqrt (/ s2 cnt))
                  (aref aom k) (cond
                                 ((zerop k) 0.0d0)
                                 ((= k last) (if (oddp hop) (/ pi (float hop 1.0d0)) 0.0d0))
                                 ((> sv 1.0d-30) (/ (aref smw k) sv))
                                 (t (* two-pi-n (float k 1.0d0)))))))))
    (cond
      ((zerop m)
       ;; Frame 0 has no prior frame for instantaneous frequency; initialize syn-ph and alpha=0
       (dotimes (c nch)
         (replace (aref (%blur-state-syn-ph st) c) (aref in-phases c))
         (fill (aref (%blur-state-smooth-alpha st) c) 0.0d0)
         (replace (aref out-mags c) (aref (%blur-state-avg-m st) c))
         (replace (aref out-phases c) (aref in-phases c))
         (%sanitize-dc-nyquist-polar (aref out-mags c) (aref out-phases c) nbins)))
      (link-p
       ;; Joint-power tonality & shared peak frequency carry -> preserves stereo IPD
       (let ((jm (%blur-state-joint-m st))
             (jom (%blur-state-joint-om st)))
         (declare (type (simple-array double-float (*)) jm jom))
         (dotimes (k nbins)
           (let ((ptot 0.0d0)
                 (acc 0.0d0))
             (dotimes (c nch)
               (let* ((mk (aref (the (simple-array double-float (*)) (aref (%blur-state-avg-m st) c)) k))
                      (p (* mk mk)))
                 (incf ptot p)
                 (incf acc (* p (aref (the (simple-array double-float (*)) (aref (%blur-state-avg-om st) c)) k)))))
             (setf (aref jm k) (sqrt ptot)
                   (aref jom k) (if (> ptot 1.0d-30)
                                    (/ acc ptot)
                                    (aref (the (simple-array double-float (*)) (aref (%blur-state-avg-om st) 0)) k)))))
         (%compute-tonality-map jm jom fft-size peaks flanks raw-alpha owner :skirt-max 2)
         ;; Smooth tonality over time (init at frame 1 so steady tones start immediately at 1.0)
         (dotimes (c nch)
           (let ((sa (aref (%blur-state-smooth-alpha st) c)))
             (declare (type (simple-array double-float (*)) sa))
             (if (= m 1)
                 (replace sa raw-alpha)
                 (dotimes (k nbins)
                   (let ((v (+ (* 0.65d0 (aref sa k)) (* 0.35d0 (aref raw-alpha k)))))
                     (setf (aref sa k) (cond ((>= v 0.995d0) 1.0d0)
                                             ((<= v 0.005d0) 0.0d0)
                                             (t v))))))))
         ;; Advance coherent phases: peaks advance by hop*jom[p], mainlobe locks to steady
         ;; centered-window phase (win-dphi*(k-p)), preventing attack repetition at the hop rate!
         (dotimes (c nch)
           (let ((sph (aref (%blur-state-syn-ph st) c)))
             (declare (type (simple-array double-float (*)) sph))
             (dotimes (k nbins)
               (let ((own (aref owner k)))
                 (when (or (< own 0) (= own k))
                   (setf (aref sph k) (%princarg (+ (aref sph k) (* hop (aref jom k))))))))
             (loop for k from 2 below last
                   do (let ((own (aref owner k)))
                        (when (and (>= own 0) (/= own k))
                          (setf (aref sph k)
                                (%princarg (+ (aref sph own) (* win-dphi (float (- k own) 1.0d0))))))))))
         ;; Synthesize power-complementary tonal + seeded random-phase output per channel
         (dotimes (c nch)
           (let ((am  (aref (%blur-state-avg-m st) c))
                 (sph (aref (%blur-state-syn-ph st) c))
                 (sa  (aref (%blur-state-smooth-alpha st) c))
                 (sir (aref (%blur-state-sum-ir st) c))
                 (sii (aref (%blur-state-sum-ii st) c))
                 (om  (aref out-mags c))
                 (op  (aref out-phases c)))
             (declare (type (simple-array double-float (*)) am sph sa sir sii om op))
             (setf (aref om 0) (aref am 0)
                   (aref op 0) (aref sph 0)
                   (aref om last) (aref am last)
                   (aref op last) (aref sph last))
             (loop for k from 1 below last
                   do (let ((mk (aref am k))
                            (ak (aref sa k)))
                        (cond
                          ((<= mk 1.0d-30)
                           (setf (aref om k) 0.0d0 (aref op k) 0.0d0))
                          ((>= ak 0.9999d0)
                           (setf (aref om k) mk (aref op k) (aref sph k)))
                          (t
                           (let* ((rp0 (%blur-seed-phase-u64 seed64 0 m k))
                                  (rp (if (zerop c)
                                          rp0
                                          (let ((ir (aref sir k)) (ii (aref sii k)))
                                            (if (> (+ (* ir ir) (* ii ii)) 1.0d-24)
                                                (%princarg (+ rp0 (atan ii ir)))
                                                rp0)))))
                             (if (<= ak 1.0d-4)
                                 (setf (aref om k) (* mk incoh-g)
                                       (aref op k) rp)
                                 (let* ((wc (* mk (sqrt ak)))
                                        (wr (* mk incoh-g (sqrt (- 1.0d0 ak))))
                                        (phc (aref sph k))
                                        (re (+ (* wc (cos phc)) (* wr (cos rp))))
                                        (im (+ (* wc (sin phc)) (* wr (sin rp)))))
                                   (setf (aref om k) (sqrt (+ (* re re) (* im im)))
                                         (aref op k) (atan im re)))))))))
             (%sanitize-dc-nyquist-polar om op nbins)))))
      (t
       ;; Independent per-channel tonality, phase carry, and smooth random-phase blend
       (dotimes (c nch)
         (let ((am  (aref (%blur-state-avg-m st) c))
               (aom (aref (%blur-state-avg-om st) c))
               (sph (aref (%blur-state-syn-ph st) c))
               (sa  (aref (%blur-state-smooth-alpha st) c))
               (om  (aref out-mags c))
               (op  (aref out-phases c)))
           (declare (type (simple-array double-float (*)) am aom sph sa om op))
           (%compute-tonality-map am aom fft-size peaks flanks raw-alpha owner :skirt-max 2)
           (if (= m 1)
               (replace sa raw-alpha)
               (dotimes (k nbins)
                 (let ((v (+ (* 0.65d0 (aref sa k)) (* 0.35d0 (aref raw-alpha k)))))
                   (setf (aref sa k) (cond ((>= v 0.995d0) 1.0d0)
                                           ((<= v 0.005d0) 0.0d0)
                                           (t v))))))
           (dotimes (k nbins)
             (let ((own (aref owner k)))
               (when (or (< own 0) (= own k))
                 (setf (aref sph k) (%princarg (+ (aref sph k) (* hop (aref aom k))))))))
           (loop for k from 2 below last
                 do (let ((own (aref owner k)))
                      (when (and (>= own 0) (/= own k))
                        (setf (aref sph k)
                              (%princarg (+ (aref sph own) (* win-dphi (float (- k own) 1.0d0))))))))
           (setf (aref om 0) (aref am 0)
                 (aref op 0) (aref sph 0)
                 (aref om last) (aref am last)
                 (aref op last) (aref sph last))
           (loop for k from 1 below last
                 do (let ((mk (aref am k))
                          (ak (aref sa k)))
                      (cond
                        ((<= mk 1.0d-30)
                         (setf (aref om k) 0.0d0 (aref op k) 0.0d0))
                        ((>= ak 0.9999d0)
                         (setf (aref om k) mk (aref op k) (aref sph k)))
                        (t
                         (let ((rp (%blur-seed-phase-u64 seed64 c m k)))
                           (if (<= ak 1.0d-4)
                               (setf (aref om k) (* mk incoh-g)
                                     (aref op k) rp)
                               (let* ((wc (* mk (sqrt ak)))
                                      (wr (* mk incoh-g (sqrt (- 1.0d0 ak))))
                                      (phc (aref sph k))
                                      (re (+ (* wc (cos phc)) (* wr (cos rp))))
                                      (im (+ (* wc (sin phc)) (* wr (sin rp)))))
                                 (setf (aref om k) (sqrt (+ (* re re) (* im im)))
                                       (aref op k) (atan im re)))))))))
           (%sanitize-dc-nyquist-polar om op nbins)))))))

(defun %blur-fetch-upstream-frame (parent reader win-vec buf re im frame-idx dst-mags dst-phases)
  "Fetches single upstream frame FRAME-IDX of PARENT into DST-MAGS and DST-PHASES.
Fast path when PARENT is :ANALYSE (direct random-access window read); general path
uses SPECTRAL-FRAME on PARENT."
  (let ((nch (spectral-channels parent))
        (fft-size (spectral-fft-size parent))
        (hop (spectral-hop parent))
        (nbins (spectral-bin-count parent)))
    (if (eq (spectral-stream-kind parent) :analyse)
        (let ((start (%stft-frame-start frame-idx fft-size hop)))
          (%reader-ensure-range reader start (+ start fft-size) nil)
          (dotimes (c nch)
            (%reader-fill-windowed-frame reader start fft-size win-vec c buf nil)
            (nami-engine/measure:fft-real buf re im)
            (%cartesian->polar re im (aref dst-mags c) (aref dst-phases c) nbins)))
        (dotimes (c nch)
          (multiple-value-bind (m p) (spectral-frame parent c frame-idx)
            (replace (aref dst-mags c) m)
            (replace (aref dst-phases c) p))))))

(defun %copy-f64-channels (ch-vec)
  (let* ((nch (length ch-vec))
         (out (make-array nch)))
    (dotimes (c nch out)
      (let* ((src (aref ch-vec c))
             (dst (make-array (length src) :element-type 'double-float)))
        (replace dst src)
        (setf (aref out c) dst)))))

(defun %blur-compute-checkpointed-block (spec channel block-idx parent w-frames channel-link seed64)
  "Computes block BLOCK-IDX of a BLUR-SPECTRUM object using cached 64-frame phase
checkpoints in *AUDIO-CACHE*. Populates checkpoints and block entries for every
traversed block so repeated or forward queries do not replay from frame 0."
  (multiple-value-bind (spec-win spec-denom) (%ensure-spectral-window spec)
    (let* ((spec-id (spectral-id spec))
           (nch (spectral-channels spec))
           (nbins (spectral-bin-count spec))
           (fft-size (spectral-fft-size spec))
           (hop (spectral-hop spec))
           (mcount (spectral-frame-count spec))
           (fmt (spectral-format spec))
           (bps (if (eq fmt :f64) 8 4))
           (incoh-g (%wola-incoherent-gain spec-win spec-denom))
           (win-dphi (%window-centroid-phase-step spec-win))
           (st (%new-blur-state nch nbins fft-size hop w-frames channel-link seed64 incoh-g win-dphi))
           ;; Find nearest cached prior checkpoint < block-idx
           (ckpt-block -1)
           (ckpt-data nil))
      (loop for b from (1- block-idx) downto 0
            do (multiple-value-bind (hit found-p)
                   (cache-get (list :spectral-blur-ckpt spec-id b))
                 (when found-p
                   (setf ckpt-block b ckpt-data hit)
                   (return))))
      (let* ((start-block (1+ ckpt-block))
             (resume-frame (* start-block +spectral-cache-block-frames+))
             (in-mags (allocate-f64-channels nch nbins))
             (in-phases (allocate-f64-channels nch nbins))
             (out-mags (allocate-f64-channels nch nbins))
             (out-phases (allocate-f64-channels nch nbins))
             (analyse-p (eq (spectral-stream-kind parent) :analyse))
             (win-vec (when analyse-p (nth-value 0 (%ensure-spectral-window parent))))
             (reader (when analyse-p (%new-audio-window-reader (spectral-source-sound parent) fft-size)))
             (buf (when analyse-p (make-array fft-size :element-type 'double-float :initial-element 0.0d0)))
             (re (when analyse-p (make-array nbins :element-type 'double-float :initial-element 0.0d0)))
             (im (when analyse-p (make-array nbins :element-type 'double-float :initial-element 0.0d0)))
             (result-block nil))
        ;; If resuming from a checkpoint >= 0, warm up ring buffer with the W-1 prior frames
        ;; (plus 1 earlier frame for prev-ph) and restore saved syn-ph, prev-ph & smooth-alpha.
        (when (>= ckpt-block 0)
          (let ((warm-start (max 0 (- resume-frame w-frames))))
            (when (> warm-start 0)
              (%blur-fetch-upstream-frame parent reader win-vec buf re im
                                          (1- warm-start) in-mags in-phases)
              (dotimes (c nch)
                (replace (aref (%blur-state-prev-ph st) c) (aref in-phases c))))
            (loop for f from warm-start below resume-frame
                  do (%blur-fetch-upstream-frame parent reader win-vec buf re im
                                                 f in-mags in-phases)
                     (%blur-push-input-frame st f in-mags in-phases :refresh-sums-p nil)))
          ;; Restore exact end-of-checkpoint syn-ph, prev-ph & smooth-alpha
          (destructuring-bind (saved-syn saved-prev saved-alpha) ckpt-data
            (dotimes (c nch)
              (replace (aref (%blur-state-syn-ph st) c) (aref saved-syn c))
              (replace (aref (%blur-state-prev-ph st) c) (aref saved-prev c))
              (replace (aref (%blur-state-smooth-alpha st) c) (aref saved-alpha c)))))
        ;; Step forward block by block from start-block through block-idx
        (loop for b from start-block to block-idx
              for bf-start = (* b +spectral-cache-block-frames+)
              for bf-end = (min mcount (+ bf-start +spectral-cache-block-frames+))
              for blen = (- bf-end bf-start)
              do (let ((ch-mags (make-array nch))
                       (ch-phases (make-array nch)))
                   (dotimes (c nch)
                     (setf (aref ch-mags c) (make-array blen)
                           (aref ch-phases c) (make-array blen)))
                   (loop for f from bf-start below bf-end
                         for idx from 0
                         do (%blur-fetch-upstream-frame parent reader win-vec buf re im
                                                        f in-mags in-phases)
                            (%blur-step-frame st f in-mags in-phases out-mags out-phases)
                            (dotimes (c nch)
                              (setf (aref (aref ch-mags c) idx)
                                    (%store-polar-array (aref out-mags c) fmt)
                                    (aref (aref ch-phases c) idx)
                                    (%store-polar-array (aref out-phases c) fmt))))
                   ;; Store checkpoint at end of block b
                   (let ((ckpt (list (%copy-f64-channels (%blur-state-syn-ph st))
                                     (%copy-f64-channels (%blur-state-prev-ph st))
                                     (%copy-f64-channels (%blur-state-smooth-alpha st))))
                         (ckpt-bytes (* nch nbins 3 8)))
                     (cache-put (list :spectral-blur-ckpt spec-id b) ckpt ckpt-bytes))
                   ;; Cache intermediate blocks for all channels (and capture target block)
                   (let ((blk-bytes (* blen nbins 2 bps)))
                     (dotimes (c nch)
                       (let ((pair (cons (aref ch-mags c) (aref ch-phases c))))
                         (if (and (= b block-idx) (= c channel))
                             (setf result-block pair)
                             (cache-put (list :spectral-block spec-id c b) pair blk-bytes)))))))
        result-block))))

(defun %make-blurred-spectral (parent w-frames duration channel-link seed)
  (let* ((nch (spectral-channels parent))
         (nbins (spectral-bin-count parent))
         (fft-size (spectral-fft-size parent))
         (hop (spectral-hop parent))
         (seed64 (logand seed #xFFFFFFFFFFFFFFFF))
         (win-vec (spectral-window-vec parent))
         (denom (spectral-wola-denom-period parent))
         (sp nil))
    (setf sp
          (%make-spectral
           :source-sound (spectral-source-sound parent)
           :parent parent
           :operation (list :blur-spectrum (float duration 1.0d0) :frames w-frames
                            :channel-link (and channel-link t) :seed seed)
           :rate (spectral-rate parent)
           :channels nch
           :audio-frames (spectral-audio-frames parent)
           :fft-size fft-size
           :hop hop
           :window (spectral-window parent)
           :frame-count (spectral-frame-count parent)
           :bin-count nbins
           :format (spectral-format parent)
           ;; In-place op: preserves upstream map-kind (:identity or :synthetic)
           :map-kind (spectral-map-kind parent)
           :stream-kind :blur
           :stream-maker
           (lambda (cancel-check)
             (multiple-value-bind (sw sd) (%ensure-spectral-window sp)
               (let ((up-stepper (%make-spectral-stream parent cancel-check))
                     (st (%new-blur-state nch nbins fft-size hop w-frames channel-link seed64
                                          (%wola-incoherent-gain sw sd)
                                          (%window-centroid-phase-step sw)))
                     (in-mags (allocate-f64-channels nch nbins))
                     (in-phases (allocate-f64-channels nch nbins)))
                 (lambda (frame-idx out-mags out-phases)
                   (funcall up-stepper frame-idx in-mags in-phases)
                   (%blur-step-frame st frame-idx in-mags in-phases out-mags out-phases)))))
           :block-fn
           (lambda (spec channel block-idx)
             (%blur-compute-checkpointed-block spec channel block-idx parent w-frames channel-link seed64))
           :window-vec win-vec
           :wola-denom-period denom))
    sp))

(defun blur-spectrum (input duration &key (channel-link t)
                                          (seed 20261220)
                                          (fft-size nil fft-size-p)
                                          (hop nil hop-p)
                                          (window :hann window-p)
                                          region (crossfade *default-crossfade*))
  "Blurs INPUT in time over DURATION (any time spec accepted by TIME->FRAMES)
by averaging RMS magnitudes and power-weighted instantaneous frequencies across
a causal sliding window of STFT frames. Looks backwards only, so its result
arrives late by about half the blur time.

Steady tonal partials carry their tracked frequency forward (keeping exact pitch
in decaying tails and 0 dB steady-tone level), while transients and noise bins
smoothly transition to deterministic seeded random phases (from :SEED, default
20261220) so hits smear cleanly without hop-rate repetition and noise stays
free of steady tones.

When INPUT is a SOUND, :FFT-SIZE defaults to the power of two nearest 85 ms
(2048 at 22.05 kHz, 4096 at 44.1/48 kHz, 8192 at 96 kHz) with :HOP FFT-SIZE/4;
at 44.1/48 kHz use :FFT-SIZE 8192 for close steady notes (about 23-33 Hz apart,
which can otherwise turn to noise) and for single notes up to about 60 Hz.

Polymorphic: accepts a SOUND (returning a lazy SOUND, optionally scoped by
:REGION with :CROSSFADE) or a SPECTRAL (returning a lazy SPECTRAL; :REGION,
:FFT-SIZE, :HOP, and :WINDOW signal SOUND-ERROR on SPECTRAL input).
:CHANNEL-LINK T (default) shares tonality detection, frequency advance, and
blurred inter-channel phase differences across channels.

Regions, marks, labels, and loops stay in place (or remain dropped if upstream
was frozen). PCM exactness is dropped.

Examples (engine):
(let* ((s (make-sound-from-arrays #(0.5d0 -0.5d0 0.25d0 -0.25d0) :sample-rate 48000 :format :f64))
       (b (blur-spectrum s 0.05d0 :fft-size 64 :hop 16)))
  (list (soundp b) (sound-frames b)))
=> (T 4)"
  (unless (integerp seed)
    (error 'sound-error
           :message (format nil "blur-spectrum: :SEED must be an integer, got ~S." seed)))
  (when (and (soundp input) region)
    (let* ((eff-size (if fft-size-p fft-size (%default-spectral-fft-size (sound-rate input))))
           (eff-hop (or hop (if (and (integerp eff-size) (>= eff-size 4))
                                (floor eff-size 4)
                                (max 1 (if (integerp eff-size) (floor eff-size 2) 1))))))
      (%validate-fft-size-and-hop eff-size eff-hop "blur-spectrum")
      (return-from blur-spectrum
        (apply-to-region
         input region
         (lambda (sub)
           (blur-spectrum sub duration
                          :channel-link channel-link
                          :seed seed
                          :fft-size eff-size
                          :hop eff-hop
                          :window window))
         :crossfade crossfade))))
  (multiple-value-bind (parent return-sound-p)
      (%resolve-spectral-input input "blur-spectrum"
                               fft-size fft-size-p hop hop-p window window-p region
                               :default-by-time t)
    (let* ((sr (spectral-rate parent))
           (dur-frames (handler-case (time->frames duration sr)
                         (error (e)
                           (error 'sound-error
                                  :message (format nil "blur-spectrum: invalid DURATION ~S: ~A" duration e))))))
      (when (< dur-frames 0)
        (error 'sound-error
               :message (format nil "blur-spectrum: DURATION must be non-negative, got ~S." duration)))
      (let* ((hop-eff (spectral-hop parent))
             (w-frames (max 1 (1+ (round dur-frames hop-eff))))
             (dur-sec (/ (float dur-frames 1.0d0) (float sr 1.0d0)))
             (blurred (%make-blurred-spectral parent w-frames dur-sec channel-link seed)))
        (if return-sound-p
            (resynthesise blurred)
            blurred)))))

;;; ============================================================================
;;; FREEZE-SPECTRUM
;;; ============================================================================

(defstruct (%freeze-snapshot (:constructor %make-freeze-snapshot))
  (mags  #() :type simple-vector :read-only t)
  (phi0  #() :type simple-vector :read-only t)
  (omega #() :type simple-vector :read-only t)
  (alpha #() :type simple-vector :read-only t)
  (ipd   #() :type simple-vector :read-only t)
  (incoh-gain 1.0d0 :type double-float :read-only t))

(defun %compute-freeze-snapshot (parent at-samples span-samples channel-link cancel-check)
  "Extracts frozen RMS magnitudes, peak-tied instantaneous frequencies, initial
phases, smooth tonality weights ALPHA, and channel IPDs around AT-SAMPLES
(averaging over SPAN-SAMPLES if > 0). Tonal peaks tie their mainlobe bins to the
peak's single frequency while keeping each bin's starting phase; non-tonal/noisy
bins get low alpha so they resynthesise with seeded random phases."
  (multiple-value-bind (pwin pdenom) (%ensure-spectral-window parent)
    (let* ((nch (spectral-channels parent))
           (nbins (spectral-bin-count parent))
           (fft-size (spectral-fft-size parent))
           (hop (spectral-hop parent))
           (in-frames (spectral-audio-frames parent))
           (pmcount (spectral-frame-count parent))
           (incoh-g (%wola-incoherent-gain pwin pdenom))
           (mags (allocate-f64-channels nch nbins))
           (phi0 (allocate-f64-channels nch nbins))
           (omega (allocate-f64-channels nch nbins))
           (alpha (allocate-f64-channels nch nbins))
           (ipd (allocate-f64-channels nch nbins))
           (two-pi-n (/ (* 2.0d0 pi) (float fft-size 1.0d0)))
           (inv-hop (/ 1.0d0 (float hop 1.0d0))))
      (when (or (zerop in-frames) (zerop pmcount))
        (return-from %compute-freeze-snapshot
          (%make-freeze-snapshot :mags mags :phi0 phi0 :omega omega
                                 :alpha alpha :ipd ipd :incoh-gain incoh-g)))
      ;; Choose center frame f0 inside fully-filled interior when sound is long enough
      (let* ((f-ideal (round (+ at-samples (- (floor fft-size 2) hop)) hop))
             (f-min-full (1+ (ceiling (- fft-size hop) hop)))
             (f-max-full (floor (- in-frames hop) hop))
             (f0 (if (<= f-min-full f-max-full)
                     (max f-min-full (min f-max-full f-ideal))
                     (max 0 (min (1- pmcount) f-ideal))))
             (half-span (if (plusp span-samples)
                            (max 0 (floor (round span-samples hop) 2))
                            0))
             (f-lo (max (if (<= f-min-full f-max-full) f-min-full 0) (- f0 half-span)))
             (f-hi (min (if (<= f-min-full f-max-full) f-max-full (1- pmcount)) (+ f0 half-span)))
             (span-cnt (max 1 (1+ (- f-hi f-lo))))
             (sum-m2 (allocate-f64-channels nch nbins))
             (sum-m2w (allocate-f64-channels nch nbins))
             (analyse-p (eq (spectral-stream-kind parent) :analyse))
             (reader (when analyse-p (%new-audio-window-reader (spectral-source-sound parent) fft-size)))
             (buf (when analyse-p (make-array fft-size :element-type 'double-float :initial-element 0.0d0)))
             (re (when analyse-p (make-array nbins :element-type 'double-float :initial-element 0.0d0)))
             (im (when analyse-p (make-array nbins :element-type 'double-float :initial-element 0.0d0)))
             (cur-m (allocate-f64-channels nch nbins))
             (cur-p (allocate-f64-channels nch nbins))
             (prev-m (allocate-f64-channels nch nbins))
             (prev-p (allocate-f64-channels nch nbins))
             ;; Local stability neighbourhood around f0 for tonal-vs-noise check
             (nb-lo (max 0 (- f0 2)))
             (nb-hi (min (1- pmcount) (+ f0 2)))
             (f-start (min f-lo nb-lo))
             (f-end   (max f-hi nb-hi))
             (m-prev2-ch nil) (om-prev2-ch nil)
             (m-prev-ch nil) (om-prev-ch nil)
             (m-next-ch nil) (om-next-ch nil)
             (m-next2-ch nil) (om-next2-ch nil)
             (cur-om (allocate-f64-channels nch nbins)))
        (flet ((grab (f dm dp)
                 (%check-cancel cancel-check)
                 (if analyse-p
                     (let ((start (%stft-frame-start f fft-size hop)))
                       (%reader-ensure-range reader start (+ start fft-size) cancel-check)
                       (dotimes (c nch)
                         (%reader-fill-windowed-frame reader start fft-size pwin c buf cancel-check)
                         (nami-engine/measure:fft-real buf re im)
                         (%cartesian->polar re im (aref dm c) (aref dp c) nbins)))
                     (dotimes (c nch)
                       (multiple-value-bind (m p) (spectral-frame parent c f)
                         (replace (aref dm c) m)
                         (replace (aref dp c) p))))))
          (let ((has-prev (> f-start 0)))
            (when has-prev
              (grab (1- f-start) prev-m prev-p))
            (loop for f from f-start to f-end
                  do (grab f cur-m cur-p)
                     (when (= f f0)
                       (dotimes (c nch)
                         (replace (aref phi0 c) (aref cur-p c))))
                     (let ((next-p nil))
                       (when (and (not has-prev) (< (1+ f) pmcount))
                         (setf next-p (allocate-f64-channels nch nbins))
                         (grab (1+ f) prev-m next-p))
                       (dotimes (c nch)
                         (let ((cm  (aref cur-m c))
                               (cp  (aref cur-p c))
                               (pp  (aref prev-p c))
                               (com (aref cur-om c))
                               (sm2 (aref sum-m2 c))
                               (smw (aref sum-m2w c)))
                           (declare (type (simple-array double-float (*)) cm cp pp com sm2 smw))
                           (dotimes (k nbins)
                             (let* ((mk (aref cm k))
                                    (m2 (* mk mk))
                                    (om-bin (* two-pi-n (float k 1.0d0)))
                                    (om (cond
                                          ((zerop k) 0.0d0)
                                          ((= k (1- nbins)) (if (oddp hop) (* pi inv-hop) 0.0d0))
                                          (has-prev
                                           (+ om-bin (* inv-hop (%princarg (- (aref cp k) (aref pp k) (* om-bin hop))))))
                                          (next-p
                                           (+ om-bin (* inv-hop (%princarg (- (aref (the (simple-array double-float (*)) (aref next-p c)) k)
                                                                              (aref cp k)
                                                                              (* om-bin hop))))))
                                          (t om-bin))))
                               (setf (aref com k) om)
                               (when (and (>= f f-lo) (<= f f-hi))
                                 (incf (aref sm2 k) m2)
                                 (incf (aref smw k) (* m2 om))))))))
                     ;; Capture local stability frames (only when inside interior valid frames)
                     (when (and (= f (- f0 2)) (>= f 1))
                       (setf m-prev2-ch (%copy-f64-channels cur-m)
                             om-prev2-ch (%copy-f64-channels cur-om)))
                     (when (and (= f (1- f0)) (>= f 1))
                       (setf m-prev-ch (%copy-f64-channels cur-m)
                             om-prev-ch (%copy-f64-channels cur-om)))
                     (when (= f (1+ f0))
                       (setf m-next-ch (%copy-f64-channels cur-m)
                             om-next-ch (%copy-f64-channels cur-om)))
                     (when (= f (+ f0 2))
                       (setf m-next2-ch (%copy-f64-channels cur-m)
                             om-next2-ch (%copy-f64-channels cur-om)))
                     (dotimes (c nch)
                       (replace (aref prev-p c) (aref cur-p c)))
                     (setf has-prev t))))
        ;; Finalize magnitudes and raw per-bin frequencies
        (let ((f-cnt (float span-cnt 1.0d0)))
          (dotimes (c nch)
            (let ((mg  (aref mags c))
                  (om  (aref omega c))
                  (p0  (aref phi0 c))
                  (sm2 (aref sum-m2 c))
                  (smw (aref sum-m2w c)))
              (declare (type (simple-array double-float (*)) mg om p0 sm2 smw))
              (dotimes (k nbins)
                (let ((s2 (max 0.0d0 (aref sm2 k))))
                  (setf (aref mg k) (sqrt (/ s2 f-cnt))
                        (aref om k) (cond
                                      ((zerop k) 0.0d0)
                                      ((= k (1- nbins)) (if (oddp hop) (* pi inv-hop) 0.0d0))
                                      ((> s2 1.0d-30) (/ (aref smw k) s2))
                                      (t (* two-pi-n (float k 1.0d0)))))))
              (%sanitize-dc-nyquist-polar mg p0 nbins))))
        ;; Channel linking: shared joint-power omega & stored IPD relative to channel 0
        (let ((link-p (and channel-link (> nch 1)))
              (peaks (make-array nbins :element-type 'fixnum :initial-element 0))
              (flanks (make-array 12 :element-type 'double-float :initial-element 0.0d0))
              (owner (make-array nbins :element-type 'fixnum :initial-element -1)))
          (cond
            (link-p
             (let ((jm (make-array nbins :element-type 'double-float :initial-element 0.0d0))
                   (jom (make-array nbins :element-type 'double-float :initial-element 0.0d0))
                   (ja (make-array nbins :element-type 'double-float :initial-element 0.0d0))
                   (jm-prev2 (when m-prev2-ch (make-array nbins :element-type 'double-float)))
                   (jom-prev2 (when om-prev2-ch (make-array nbins :element-type 'double-float)))
                   (jm-prev (when m-prev-ch (make-array nbins :element-type 'double-float)))
                   (jom-prev (when om-prev-ch (make-array nbins :element-type 'double-float)))
                   (jm-next (when m-next-ch (make-array nbins :element-type 'double-float)))
                   (jom-next (when om-next-ch (make-array nbins :element-type 'double-float)))
                   (jm-next2 (when m-next2-ch (make-array nbins :element-type 'double-float)))
                   (jom-next2 (when om-next2-ch (make-array nbins :element-type 'double-float))))
               (flet ((collapse-joint (m-ch om-ch dst-m dst-om)
                        (dotimes (k nbins)
                          (let ((ptot 0.0d0) (acc 0.0d0))
                            (dotimes (c nch)
                              (let* ((mk (aref (the (simple-array double-float (*)) (aref m-ch c)) k))
                                     (p (* mk mk)))
                                (incf ptot p)
                                (incf acc (* p (aref (the (simple-array double-float (*)) (aref om-ch c)) k)))))
                            (setf (aref dst-m k) (sqrt ptot)
                                  (aref dst-om k) (if (> ptot 1.0d-30)
                                                      (/ acc ptot)
                                                      (aref (the (simple-array double-float (*)) (aref om-ch 0)) k)))))))
                 (collapse-joint mags omega jm jom)
                 (when m-prev2-ch (collapse-joint m-prev2-ch om-prev2-ch jm-prev2 jom-prev2))
                 (when m-prev-ch (collapse-joint m-prev-ch om-prev-ch jm-prev jom-prev))
                 (when m-next-ch (collapse-joint m-next-ch om-next-ch jm-next jom-next))
                 (when m-next2-ch (collapse-joint m-next2-ch om-next2-ch jm-next2 jom-next2)))
               (%compute-tonality-map jm jom fft-size peaks flanks ja owner
                                      :skirt-max 4
                                      :om-prev2 jom-prev2 :om-prev jom-prev :om-next jom-next :om-next2 jom-next2
                                      :m-prev2 jm-prev2 :m-prev jm-prev :m-next jm-next :m-next2 jm-next2)
               ;; Tie every tonal peak's region to that peak's single frequency across all channels
               (dotimes (k nbins)
                 (let* ((own (aref owner k))
                        (om-k (if (>= own 0) (aref jom own) (aref jom k))))
                   (dotimes (c nch)
                     (setf (aref (the (simple-array double-float (*)) (aref omega c)) k) om-k
                           (aref (the (simple-array double-float (*)) (aref alpha c)) k) (aref ja k)))))
               ;; Store IPD relative to channel 0
               (let ((p0-ref (aref phi0 0)))
                 (declare (type (simple-array double-float (*)) p0-ref))
                 (dotimes (c nch)
                   (let ((p0c (aref phi0 c))
                         (ic  (aref ipd c)))
                     (declare (type (simple-array double-float (*)) p0c ic))
                     (dotimes (k nbins)
                       (setf (aref ic k) (%princarg (- (aref p0c k) (aref p0-ref k))))))))))
            (t
             (dotimes (c nch)
               (let ((mg (aref mags c))
                     (om (aref omega c))
                     (al (aref alpha c)))
                 (declare (type (simple-array double-float (*)) mg om al))
                 (%compute-tonality-map mg om fft-size peaks flanks al owner
                                        :skirt-max 4
                                        :om-prev2 (when om-prev2-ch (aref om-prev2-ch c))
                                        :om-prev (when om-prev-ch (aref om-prev-ch c))
                                        :om-next (when om-next-ch (aref om-next-ch c))
                                        :om-next2 (when om-next2-ch (aref om-next2-ch c))
                                        :m-prev2 (when m-prev2-ch (aref m-prev2-ch c))
                                        :m-prev (when m-prev-ch (aref m-prev-ch c))
                                        :m-next (when m-next-ch (aref m-next-ch c))
                                        :m-next2 (when m-next2-ch (aref m-next2-ch c)))
                 ;; Copy peak frequency before mutating om so sidebins read peak's true omega
                 (let ((om-orig (copy-seq om)))
                   (loop for k from 2 below (1- nbins)
                         do (let ((own (aref owner k)))
                              (when (and (>= own 0) (/= own k))
                                (setf (aref om k) (aref om-orig own))))))))))
          (%make-freeze-snapshot :mags mags :phi0 phi0 :omega omega
                                 :alpha alpha :ipd ipd :incoh-gain incoh-g))))))

(defun %freeze-fill-frame (snap channel frame-idx hop phase-mode seed64 link-p dst-mag dst-phase)
  "Closed-form O(N) single-frame generator for FREEZE-SPECTRUM (zero replay)."
  (declare (type (simple-array double-float (*)) dst-mag dst-phase)
           (type fixnum channel frame-idx hop)
           (type (unsigned-byte 64) seed64))
  (let* ((mg  (aref (%freeze-snapshot-mags snap) channel))
         (p0  (aref (%freeze-snapshot-phi0 snap) channel))
         (om  (aref (%freeze-snapshot-omega snap) channel))
         (al  (aref (%freeze-snapshot-alpha snap) channel))
         (ic  (aref (%freeze-snapshot-ipd snap) channel))
         (incoh-g (%freeze-snapshot-incoh-gain snap))
         (nbins (length mg))
         (last (1- nbins))
         (fh (float (* frame-idx hop) 1.0d0))
         (ch-key (if link-p 0 channel)))
    (declare (type (simple-array double-float (*)) mg p0 om al ic))
    (setf (aref dst-mag 0) (aref mg 0)
          (aref dst-phase 0) (aref p0 0)
          (aref dst-mag last) (aref mg last)
          (aref dst-phase last) (aref p0 last))
    (if (eq phase-mode :random)
        ;; :PHASE :RANDOM forces seeded random phases everywhere
        (loop for k from 1 below last
              do (let* ((rp (%blur-seed-phase-u64 seed64 ch-key frame-idx k))
                        (ph (if link-p (%princarg (+ rp (aref ic k))) rp)))
                   (setf (aref dst-mag k) (* (aref mg k) incoh-g)
                         (aref dst-phase k) ph)))
        ;; :PHASE :COHERENT carries tonal peak regions at peak frequency with starting
        ;; phase differences preserved, and smoothly blends non-tonal bins to seeded random phases
        (loop for k from 1 below last
              do (let ((mk (aref mg k))
                       (ak (aref al k)))
                   (cond
                     ((<= mk 1.0d-30)
                      (setf (aref dst-mag k) 0.0d0 (aref dst-phase k) 0.0d0))
                     ((>= ak 0.9999d0)
                      (setf (aref dst-mag k) mk
                            (aref dst-phase k) (%princarg (+ (aref p0 k) (* fh (aref om k))))))
                     (t
                      (let* ((rp0 (%blur-seed-phase-u64 seed64 ch-key frame-idx k))
                             (rp (if link-p (%princarg (+ rp0 (aref ic k))) rp0)))
                        (if (<= ak 1.0d-4)
                            (setf (aref dst-mag k) (* mk incoh-g)
                                  (aref dst-phase k) rp)
                            (let* ((phc (%princarg (+ (aref p0 k) (* fh (aref om k)))))
                                   (wc (* mk (sqrt ak)))
                                   (wr (* mk incoh-g (sqrt (- 1.0d0 ak))))
                                   (re (+ (* wc (cos phc)) (* wr (cos rp))))
                                   (im (+ (* wc (sin phc)) (* wr (sin rp)))))
                              (setf (aref dst-mag k) (sqrt (+ (* re re) (* im im)))
                                    (aref dst-phase k) (atan im re))))))))))
    (%sanitize-dc-nyquist-polar dst-mag dst-phase nbins)))

(defun %make-frozen-spectral (parent at-samples out-frames span-samples phase-mode seed channel-link)
  (let* ((nch (spectral-channels parent))
         (nbins (spectral-bin-count parent))
         (fft-size (spectral-fft-size parent))
         (hop (spectral-hop parent))
         (mcount (%stft-frame-count out-frames fft-size hop))
         (seed64 (logand seed #xFFFFFFFFFFFFFFFF))
         (link-p (and channel-link (> nch 1)))
         (snap-lock (bt2:make-lock :name "freeze-spectrum snapshot"))
         (snap-cache nil))
    (flet ((ensure-snap (cancel-check)
             (or snap-cache
                 (bt2:with-lock-held (snap-lock)
                   (or snap-cache
                       (setf snap-cache
                             (%compute-freeze-snapshot parent at-samples span-samples
                                                       channel-link cancel-check)))))))
      (%make-spectral
       :source-sound (spectral-source-sound parent)
       :parent parent
       :operation (list :freeze-spectrum
                        :at at-samples :frames out-frames :span span-samples
                        :phase phase-mode :seed seed :channel-link (and channel-link t))
       :rate (spectral-rate parent)
       :channels nch
       :audio-frames out-frames
       :fft-size fft-size
       :hop hop
       :window (spectral-window parent)
       :frame-count mcount
       :bin-count nbins
       :format (spectral-format parent)
       ;; Freeze ALWAYS transitions map-kind to :SYNTHETIC (drops annotations & warns on loops)
       :map-kind :synthetic
       :stream-kind :freeze
       :stream-maker
       (lambda (cancel-check)
         (let ((snap (ensure-snap cancel-check)))
           (lambda (frame-idx out-mags out-phases)
             (dotimes (c nch)
               (%freeze-fill-frame snap c frame-idx hop phase-mode seed64 link-p
                                   (aref out-mags c) (aref out-phases c))))))
       :frame-fn
       (lambda (channel frame-idx dst-mag dst-phase)
         (let ((snap (ensure-snap nil)))
           (%freeze-fill-frame snap channel frame-idx hop phase-mode seed64 link-p
                               dst-mag dst-phase)))
       :window-vec (spectral-window-vec parent)
       :wola-denom-period (spectral-wola-denom-period parent)))))

(defun freeze-spectrum (input &key (at 0)
                                   (duration nil)
                                   (span 0)
                                   (phase :coherent)
                                   (seed 20261220)
                                   (channel-link t)
                                   (fft-size nil fft-size-p)
                                   (hop nil hop-p)
                                   (window :hann window-p)
                                   region (crossfade *default-crossfade*))
  "Freezes the spectrum of INPUT at time AT (any time spec accepted by
TIME->FRAMES, default 0; relative to the start of the region when :REGION is
given) for DURATION (defaults to INPUT's duration).
:SPAN (default 0) optionally averages RMS magnitudes and tracked frequencies
over a small time span around AT.

To avoid zero-padded boundary frames (which attenuate level and skew tracked
frequencies), capture clamps to the first/last fully filled STFT frame. At the
default :FFT-SIZE 4096 and :HOP 1024 (48 kHz), :AT 0 captures about 64 ms in
(skipping the first ~21 ms; the end behaves the same way). Pass a smaller
:FFT-SIZE to capture closer to the start or end.

:PHASE selects how synthesis phases evolve:
- :COHERENT (default) — ties each tonal peak's mainlobe to the peak's tracked
  instantaneous frequency while preserving starting phase differences (steady
  envelope and exact pitch without inter-bin beating), and smoothly blends
  non-tonal/noisy bins to seeded random phases (from :SEED) so noise stays
  diffuse without ringing;
- :RANDOM — assigns deterministic uniform random phases from :SEED (SplitMix64)
  across all bins for a diffuse texture.
:CHANNEL-LINK T (default) preserves inter-channel phase differences across
channels in both :COHERENT and :RANDOM modes.

When INPUT is a SOUND, :FFT-SIZE defaults to the power of two nearest 85 ms
(2048 at 22.05 kHz, 4096 at 44.1/48 kHz, 8192 at 96 kHz) with :HOP FFT-SIZE/4;
at 44.1/48 kHz use :FFT-SIZE 8192 for close steady notes (about 23-33 Hz apart,
which can otherwise turn to noise) and for single notes up to about 60 Hz.

Polymorphic: accepts a SOUND (returning a lazy SOUND, optionally scoped by
:REGION with :CROSSFADE) or a SPECTRAL (returning a lazy SPECTRAL with
O(1) closed-form SPECTRAL-FRAME; :REGION, :FFT-SIZE, :HOP, and :WINDOW signal
SOUND-ERROR on SPECTRAL input).

Whole-sound freeze drops regions, marks, labels, exactness, and emits one
warning for dropped loops. Inside :REGION, prefix annotations stay in place,
suffix annotations shift by the length change, interior annotations are dropped,
straddling regions/labels split at the frozen region, and any loop touching the
frozen region drops with one warning.

Examples (engine):
(let* ((s (make-silence 0.1d0 :sample-rate 48000 :format :f64))
       (f (freeze-spectrum s :at 0.02d0 :duration 0.25d0 :fft-size 64 :hop 16)))
  (list (soundp f) (sound-frames f)))
=> (T 12000)"
  (unless (member phase '(:coherent :random))
    (error 'sound-error
           :message (format nil "freeze-spectrum: :PHASE must be :COHERENT or :RANDOM, got ~S." phase)))
  (unless (integerp seed)
    (error 'sound-error
           :message (format nil "freeze-spectrum: :SEED must be an integer, got ~S." seed)))
  (when (and (soundp input) region)
    (let* ((eff-size (if fft-size-p fft-size (%default-spectral-fft-size (sound-rate input))))
           (eff-hop (or hop (if (and (integerp eff-size) (>= eff-size 4))
                                (floor eff-size 4)
                                (max 1 (if (integerp eff-size) (floor eff-size 2) 1))))))
      (%validate-fft-size-and-hop eff-size eff-hop "freeze-spectrum")
      (return-from freeze-spectrum
        (apply-to-region
         input region
         (lambda (sub)
           (freeze-spectrum sub
                            :at at
                            :duration duration
                            :span span
                            :phase phase
                            :seed seed
                            :channel-link channel-link
                            :fft-size eff-size
                            :hop eff-hop
                            :window window))
         :crossfade crossfade))))
  (multiple-value-bind (parent return-sound-p)
      (%resolve-spectral-input input "freeze-spectrum"
                               fft-size fft-size-p hop hop-p window window-p region
                               :default-by-time t)
    (let* ((sr (spectral-rate parent))
           (in-frames (spectral-audio-frames parent))
           (at-frames (handler-case (time->frames at sr)
                        (error (e)
                          (error 'sound-error
                                 :message (format nil "freeze-spectrum: invalid :AT ~S: ~A" at e)))))
           (span-frames (handler-case (time->frames span sr)
                          (error (e)
                            (error 'sound-error
                                   :message (format nil "freeze-spectrum: invalid :SPAN ~S: ~A" span e)))))
           (out-frames (if (null duration)
                           in-frames
                           (handler-case (time->frames duration sr)
                             (error (e)
                               (error 'sound-error
                                      :message (format nil "freeze-spectrum: invalid :DURATION ~S: ~A"
                                                       duration e)))))))
      (when (or (< at-frames 0) (> at-frames in-frames))
        (error 'sound-error
               :message (format nil "freeze-spectrum: :AT (~D frames) out of range [0, ~D]."
                                at-frames in-frames)))
      (when (< span-frames 0)
        (error 'sound-error
               :message (format nil "freeze-spectrum: :SPAN must be non-negative, got ~S." span)))
      (when (< out-frames 0)
        (error 'sound-error
               :message (format nil "freeze-spectrum: :DURATION must be non-negative, got ~S." duration)))
      (let ((frozen (%make-frozen-spectral parent at-frames out-frames span-frames
                                           phase seed channel-link)))
        (if return-sound-p
            (resynthesise frozen)
            frozen)))))

;;; ============================================================================
;;; SHIFT-SPECTRUM (Analytic-signal STFT frequency shift in Hz, piece-by-piece)
;;; ============================================================================

(defun %shift-build-edge-gain (nbins sr fft-size hz)
  "Builds anti-foldover bin gain vector G[0..NBINS-1] for linear frequency shift HZ.
Mutes content that would be pushed below 0 Hz (HZ < 0) or above Nyquist (HZ > 0)
with a smooth 2-bin raised-cosine taper just inside the boundary."
  (let ((g (make-array nbins :element-type 'double-float :initial-element 1.0d0))
        (delta (float hz 1.0d0))
        (nyq (* 0.5d0 (float sr 1.0d0)))
        (df (/ (float sr 1.0d0) (float fft-size 1.0d0)))
        (last (1- nbins)))
    (cond
      ((= delta 0.0d0) g)
      ((>= (abs delta) nyq)
       (fill g 0.0d0)
       g)
      ((> delta 0.0d0)
       (let* ((f-cut (- nyq delta))
              (taper (* 2.0d0 df))
              (f-lo (max 0.0d0 (- f-cut taper))))
         (dotimes (k nbins)
           (let ((fk (* (float k 1.0d0) df)))
             (setf (aref g k)
                   (cond
                     ((<= fk f-lo) 1.0d0)
                     ((>= fk f-cut) 0.0d0)
                     (t (* 0.5d0 (+ 1.0d0 (cos (* pi (/ (- fk f-lo)
                                                        (max 1.0d-9 (- f-cut f-lo))))))))))))
         (setf (aref g last) 0.0d0)
         g))
      (t
       (let* ((f-cut (- delta))
              (taper (* 2.0d0 df))
              (f-hi (min nyq (+ f-cut taper))))
         (dotimes (k nbins)
           (let ((fk (* (float k 1.0d0) df)))
             (setf (aref g k)
                   (cond
                     ((<= fk f-cut) 0.0d0)
                     ((>= fk f-hi) 1.0d0)
                     (t (* 0.5d0 (- 1.0d0 (cos (* pi (/ (- fk f-cut)
                                                        (max 1.0d-9 (- f-hi f-cut))))))))))))
         (setf (aref g 0) 0.0d0)
         g)))))

(defun %shift-modulate-frame (in-mag in-phase out-mag out-phase
                              frame-idx fft-size hop sr delta edge-gain
                              re im h-re h-im x-buf h-buf y-buf)
  "Shifts one STFT frame's spectrum linearly by DELTA Hz using analytic-signal
modulation with exact global sample-index phase theta_m[n] = 2*pi*DELTA*(s_m+n)/sr."
  (declare (type (simple-array double-float (*))
                 in-mag in-phase out-mag out-phase edge-gain
                 re im h-re h-im x-buf h-buf y-buf)
           (type fixnum frame-idx fft-size hop sr)
           (type double-float delta)
           (optimize (speed 3) (safety 1)))
  (let* ((nbins (length in-mag))
         (last (1- nbins))
         (nyq (* 0.5d0 (float sr 1.0d0))))
    (cond
      ((= delta 0.0d0)
       (replace out-mag in-mag)
       (replace out-phase in-phase)
       (%sanitize-dc-nyquist-polar out-mag out-phase nbins))
      ((>= (abs delta) nyq)
       (fill out-mag 0.0d0)
       (fill out-phase 0.0d0))
      (t
       (%polar->cartesian in-mag in-phase re im nbins)
       (dotimes (k nbins)
         (let ((gk (aref edge-gain k)))
           (setf (aref re k) (* (aref re k) gk)
                 (aref im k) (* (aref im k) gk))))
       (setf (aref im 0) 0.0d0
             (aref im last) 0.0d0)
       ;; Real signal x[n] via ifft-real
       (nami-engine/measure:ifft-real re im x-buf)
       ;; Discrete Hilbert transform h[n] = ifft-real(-i * X[k]) for 1 <= k < N/2
       (setf (aref h-re 0) 0.0d0 (aref h-im 0) 0.0d0
             (aref h-re last) 0.0d0 (aref h-im last) 0.0d0)
       (loop for k from 1 below last
             do (setf (aref h-re k) (aref im k)
                      (aref h-im k) (- (aref re k))))
       (nami-engine/measure:ifft-real h-re h-im h-buf)
       ;; Modulate analytic signal z[n] = x[n] + i*h[n] by exp(i * 2*pi*delta*(s_m + n)/sr)
       (let* ((s-m (%stft-frame-start frame-idx fft-size hop))
              (two-pi (* 2.0d0 pi))
              (inv-sr (/ 1.0d0 (float sr 1.0d0)))
              (dtheta (* two-pi delta inv-sr))
              ;; Wrap starting phase accurately via fractional cycles to avoid large-angle loss
              (cycles (* delta (float s-m 1.0d0) inv-sr))
              (frac-cycles (- cycles (ftruncate cycles)))
              (theta0 (* two-pi frac-cycles)))
         (declare (type double-float two-pi inv-sr dtheta cycles frac-cycles theta0))
         (dotimes (n fft-size)
           (let ((th (+ theta0 (* (float n 1.0d0) dtheta))))
             (setf (aref y-buf n)
                   (- (* (aref x-buf n) (cos th))
                      (* (aref h-buf n) (sin th)))))))
       (nami-engine/measure:fft-real y-buf re im)
       (%cartesian->polar re im out-mag out-phase nbins)))))

(defun %make-shifted-spectral (parent hz)
  (let* ((nch (spectral-channels parent))
         (nbins (spectral-bin-count parent))
         (fft-size (spectral-fft-size parent))
         (hop (spectral-hop parent))
         (sr (spectral-rate parent))
         (out-frames (spectral-audio-frames parent))
         (mcount (spectral-frame-count parent))
         (delta (float hz 1.0d0))
         (edge-gain (%shift-build-edge-gain nbins sr fft-size delta))
         (analyse-p (eq (spectral-stream-kind parent) :analyse))
         (parent-frame-fn (spectral-frame-fn parent))
         (stateless-p (or analyse-p parent-frame-fn))
         (src-sound (spectral-source-sound parent)))
    (%make-spectral
     :source-sound src-sound
     :parent parent
     :operation (list :shift-spectrum delta)
     :rate sr
     :channels nch
     :audio-frames out-frames
     :fft-size fft-size
     :hop hop
     :window (spectral-window parent)
     :frame-count mcount
     :bin-count nbins
     :format (spectral-format parent)
     ;; In-place frequency shift preserves upstream map-kind (:identity or :synthetic)
     :map-kind (spectral-map-kind parent)
     :stream-kind :shift
     :stream-maker
     (lambda (cancel-check)
       (let ((up (%make-spectral-stream parent cancel-check))
             (in-m (allocate-f64-channels nch nbins))
             (in-p (allocate-f64-channels nch nbins))
             (re (make-array nbins :element-type 'double-float :initial-element 0.0d0))
             (im (make-array nbins :element-type 'double-float :initial-element 0.0d0))
             (h-re (make-array nbins :element-type 'double-float :initial-element 0.0d0))
             (h-im (make-array nbins :element-type 'double-float :initial-element 0.0d0))
             (x-buf (make-array fft-size :element-type 'double-float :initial-element 0.0d0))
             (h-buf (make-array fft-size :element-type 'double-float :initial-element 0.0d0))
             (y-buf (make-array fft-size :element-type 'double-float :initial-element 0.0d0)))
         (lambda (frame-idx out-mags out-phases)
           (funcall up frame-idx in-m in-p)
           (dotimes (c nch)
             (%shift-modulate-frame (aref in-m c) (aref in-p c)
                                    (aref out-mags c) (aref out-phases c)
                                    frame-idx fft-size hop sr delta edge-gain
                                    re im h-re h-im x-buf h-buf y-buf)))))
     ;; Stateless piece-by-piece frame-fn whenever upstream needs no earlier frames
     ;; (:analyse, :freeze, or another stateless :shift), so RESYNTHESISE runs as :LOCAL!
     :frame-fn
     (when stateless-p
       (lambda (channel frame-idx dst-mag dst-phase)
         (let ((tmp-m (make-array nbins :element-type 'double-float :initial-element 0.0d0))
               (tmp-p (make-array nbins :element-type 'double-float :initial-element 0.0d0))
               (re (make-array nbins :element-type 'double-float :initial-element 0.0d0))
               (im (make-array nbins :element-type 'double-float :initial-element 0.0d0))
               (h-re (make-array nbins :element-type 'double-float :initial-element 0.0d0))
               (h-im (make-array nbins :element-type 'double-float :initial-element 0.0d0))
               (x-buf (make-array fft-size :element-type 'double-float :initial-element 0.0d0))
               (h-buf (make-array fft-size :element-type 'double-float :initial-element 0.0d0))
               (y-buf (make-array fft-size :element-type 'double-float :initial-element 0.0d0)))
           (if parent-frame-fn
               (funcall parent-frame-fn channel frame-idx tmp-m tmp-p)
               ;; Analyse parent directly from source-sound for [s_m, s_m + N)
               (multiple-value-bind (win-vec denom-ignored) (%ensure-spectral-window parent)
                 (declare (ignore denom-ignored))
                 (let* ((start (%stft-frame-start frame-idx fft-size hop))
                        (total (sound-frames src-sound))
                        (a (max 0 start))
                        (b (min total (+ start fft-size)))
                        (pulled (when (< a b) (pull-frames src-sound a b))))
                   (fill x-buf 0.0d0)
                   (when pulled
                     (let ((src-ch (aref pulled channel))
                           (lo (- a start))
                           (hi (- b start)))
                       (declare (type (simple-array double-float (*)) src-ch win-vec x-buf)
                                (type fixnum lo hi))
                       (loop for k from lo below hi
                             for si from 0
                             do (setf (aref x-buf k) (* (aref src-ch si) (aref win-vec k))))))
                   (nami-engine/measure:fft-real x-buf re im)
                   (%cartesian->polar re im tmp-m tmp-p nbins))))
           (%shift-modulate-frame tmp-m tmp-p dst-mag dst-phase
                                  frame-idx fft-size hop sr delta edge-gain
                                  re im h-re h-im x-buf h-buf y-buf))))
     :window-vec (spectral-window-vec parent)
     :wola-denom-period (spectral-wola-denom-period parent))))

(defun shift-spectrum (input hz &key (fft-size 2048 fft-size-p)
                                     (hop nil hop-p)
                                     (window :hann window-p)
                                     region (crossfade *default-crossfade*))
  "Shifts all frequencies of INPUT linearly by HZ Hz (positive shifts up,
negative shifts down, producing an inharmonic frequency shift rather than a
musical pitch transposition). Uses analytic-signal STFT modulation with exact
global sample-index phase so fractional and sub-1-Hz shifts stay phase-continuous
across frames without bin-quantization artifacts.

Content pushed below 0 Hz (when HZ < 0) or above Nyquist (when HZ > 0) is
smoothly attenuated to silence over a 2-bin boundary taper before modulation so
it does not fold back (alias) into the audible band. A shift of 0 Hz returns
the input unchanged; shifting up and then down by the same amount restores all
content that was not pushed out of range.

Needs no earlier frames: when applied to a SOUND, ANALYSE, FREEZE-SPECTRUM, or
another SHIFT-SPECTRUM, resynthesis runs piece by piece as a :LOCAL chunked
sound. Polymorphic: accepts a SOUND (returning a lazy SOUND, optionally scoped
by :REGION with :CROSSFADE) or a SPECTRAL (returning a lazy SPECTRAL; :REGION,
:FFT-SIZE, :HOP, and :WINDOW signal SOUND-ERROR on SPECTRAL input).

Regions, marks, labels, and loops stay in place (or remain dropped if upstream
was frozen). PCM exactness is dropped.

Examples (engine):
(let* ((s (make-silence 0.1d0 :sample-rate 48000 :format :f64))
       (sh (shift-spectrum s 85.0d0 :fft-size 64 :hop 16)))
  (list (soundp sh) (sound-frames sh)))
=> (T 4800)"
  (unless (and (realp hz) (not (sb-ext:float-nan-p (float hz 1.0d0)))
               (not (sb-ext:float-infinity-p (float hz 1.0d0))))
    (error 'sound-error
           :message (format nil "shift-spectrum: HZ must be a finite real number, got ~S." hz)))
  (when (and (soundp input) region)
    (let ((eff-hop (or hop (if (and (integerp fft-size) (>= fft-size 4))
                               (floor fft-size 4)
                               (max 1 (if (integerp fft-size) (floor fft-size 2) 1))))))
      (%validate-fft-size-and-hop fft-size eff-hop "shift-spectrum")
      (return-from shift-spectrum
        (apply-to-region
         input region
         (lambda (sub)
           (shift-spectrum sub hz
                           :fft-size fft-size
                           :hop eff-hop
                           :window window))
         :crossfade crossfade))))
  (multiple-value-bind (parent return-sound-p)
      (%resolve-spectral-input input "shift-spectrum"
                               fft-size fft-size-p hop hop-p window window-p region)
    (let ((shifted (%make-shifted-spectral parent hz)))
      (if return-sound-p
          (resynthesise shifted)
          shifted))))

;;; ============================================================================
;;; PHASE-VOCODER PITCH SHIFT (True Envelope formants & smooth top roll-off)
;;; ============================================================================

(defun %pv-est-period-for-order (mag nfft sr pow-buf im0-buf ac-buf)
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
      (return-from %pv-est-period-for-order nil))
    (fill pow-buf 0.0d0)
    (loop for k from 1 below nbins
          do (let* ((mk (aref mag k))
                    (pk (* mk mk)))
               (setf (aref pow-buf k) pk)
               (incf p-tot pk)
               (when (> pk max-p)
                 (setf max-p pk k-max k))))
    (when (<= p-tot 1.0d-24)
      (return-from %pv-est-period-for-order nil))
    (fill im0-buf 0.0d0)
    (when (< nbins ac-bins)
      ;; Ensure zero-padded tail stays strictly zero (already filled above)
      (setf (aref pow-buf (1- ac-bins)) 0.0d0))
    (nami-engine/measure:ifft-real pow-buf im0-buf ac-buf)
    (let ((r0 (aref ac-buf 0)))
      (when (<= r0 1.0d-24)
        (return-from %pv-est-period-for-order nil))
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
                  (return-from %pv-est-period-for-order (/ (float sr 1.0d0) f-max))))))
          ;; 2. First autocorrelation dip < 0.25
          (let ((dip-lag nil))
            (loop for lag from 1 below lag-max
                  when (< (* (aref ac-buf lag) inv-r0) 0.25d0)
                    do (setf dip-lag lag) (return))
            (unless dip-lag
              (return-from %pv-est-period-for-order nil))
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
                               (return-from %pv-est-period-for-order t0))))))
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

(defun %pv-true-envelope-log (mag nfft order dst-env raw-save a0-buf a-buf im0-buf cep-buf im-out
                              &key (prev-env nil) (prev-max-lv nil))
  "Computes the Röbel & Rodet (2005) accelerated true log-magnitude spectral
envelope of MAG into DST-ENV at full FFT resolution with cepstral order ORDER
(in samples at the sound's sample rate), using engine FFT/IFFT.
Warm-starts from the previous frame's raw envelope PREV-ENV (shifted by peak
level change and capped by the current frame's local peak ceiling so disappeared
partials drop immediately) with accelerated update (lambda = 1.8, max 10
iterations, early stop at 0.08 nepers on audible bins). Saves the raw converged
envelope into RAW-SAVE, then holds DST-ENV flat below the lowest significant
partial peak so the envelope does not fall into the sub-fundamental gap.
Returns (VALUES DST-ENV MAX-LV)."
  (declare (type (simple-array double-float (*)) mag dst-env raw-save a0-buf a-buf im0-buf cep-buf im-out)
           (type fixnum nfft order))
  (let* ((nbins (length mag))
         (max-m (loop for k below nbins maximize (aref mag k)))
         (floor-m (max 1.0d-14 (* max-m 3.16d-3)))
         (max-lv (log (max max-m 1.0d-14))))
    (when (<= max-m 1.0d-14)
      (fill dst-env (log 1.0d-14))
      (fill raw-save (log 1.0d-14))
      (return-from %pv-true-envelope-log (values dst-env (log 1.0d-14))))
    (dotimes (k nbins)
      (setf (aref a0-buf k) (log (max (aref mag k) floor-m))))
    ;; Lowest significant partial peak (-26 dB below frame peak)
    (let ((k-low nil)
          (thr (* max-m 0.05d0)))
      (loop for k from 1 below (1- nbins)
            for mk = (aref mag k)
            when (and (>= mk thr)
                      (>= mk (aref mag (1- k)))
                      (>= mk (aref mag (1+ k))))
              do (setf k-low k) (return))
      ;; Step 1c: smoothly bridge empty gaps between spectral peaks when the gap
      ;; exceeds the cepstral resolution width (~1.25..1.75 * nfft / order). Normal
      ;; single-voice harmonics (~0.7 * nfft / order) and continuous noise stay
      ;; untouched so vocal formant valleys remain sharp, while wide polyphonic
      ;; chasms (e.g. 784+988 Hz or 98+1568 Hz) no longer collapse into the -50 dB floor.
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

(defun %pv-compute-local-kw (mo nbins df scale f-lo f-hi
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
         (max-m (loop for k below nbins maximize (aref mo k)))
         (floor-m (max 1.0d-14 (* max-m 3.16d-3)))
         (np 0)
         (inv-fspan (/ 1.0d0 (max 1.0d-6 (- f-hi f-lo)))))
    (declare (type fixnum last-in np) (type double-float max-m floor-m inv-fspan))
    (when (<= max-m 1.0d-14)
      (fill kw-out 1.0d0)
      (return-from %pv-compute-local-kw 1.0d0))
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
      (return-from %pv-compute-local-kw 1.0d0))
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

(defun %pv-pitch-post-pass (orig shifted in-frames sr scale fft-size hop window
                            formants channel-link cancel-check)
  "Pure-filtering WOLA post-pass for :PHASE-VOCODER pitch shifting:
- Never mixes original audio back in.
- When FORMANTS is :KEEP: filters SHIFTED by the ratio of original to shifted
  pitch-following Röbel & Rodet (2005) true envelopes using one uniform
  estimator on every frame (pitch sets only the cepstral order; no voiced/unvoiced
  switching), 20 ms gain smoothing that releases on broadband attacks, and flat
  envelope hold below the lowest partial. With :CHANNEL-LINK T, computes one
  shared joint envelope across channels so stereo image stays locked.
- When SCALE < 1 (shifting down): applies a smooth raised-cosine roll-off over
  [0.85..1.0]*Nyquist*SCALE and zeroes above the cutoff (no refill from original)."
  (multiple-value-bind (win-vec denom-period)
      (%validate-wola-window-and-hop window fft-size hop)
    (let* ((nch (length shifted))
           (nbins (1+ (floor fft-size 2)))
           (last-bin (1- nbins))
           (ord-min (max 8 (round (* 0.9d-3 (float sr 1.0d0)))))
           (ord-max (min (floor fft-size 4) (round (* 5.5d-3 (float sr 1.0d0)))))
           (ord-def (max ord-min (min ord-max (round (* 2.0d-3 (float sr 1.0d0))))))
           ;; Raised-cosine formant fade-out on high pitched notes: 1.0 <= 700 Hz -> 0.0 >= 1000 Hz
           (f-fade-lo 700.0d0)
           (f-fade-hi 1000.0d0)
           (mcount (%stft-frame-count in-frames fft-size hop))
           (out (allocate-f64-channels nch in-frames))
           (linked-p (and channel-link (> nch 1)))
           (keep-p (eq formants :keep))
           (down-p (< scale 1.0d0))
           (df (/ (float sr 1.0d0) (float fft-size 1.0d0)))
           (nyq (* 0.5d0 (float sr 1.0d0)))
           (f-cut (* nyq (min 1.0d0 scale)))
           (f-xlo (* 0.85d0 f-cut))
           ;; 20 ms exponential gain smoothing (released on broadband attacks) & 30 ms order EMA
           (alpha-base (exp (- (/ (float hop 1.0d0) (* 0.020d0 (float sr 1.0d0))))))
           (alpha-ord  (exp (- (/ (float hop 1.0d0) (* 0.030d0 (float sr 1.0d0))))))
           ;; Clamp formant filter gain to +-18 dB
           (max-nep (* 18.0d0 (/ (log 10.0d0) 20.0d0)))
           (init-r (mod (- fft-size hop) hop))
           (m-total (float (max 1 mcount) 1.0d0))
           ;; Estimate envelopes per channel even when linked-p, then blend gains by
           ;; inter-channel spectral similarity so panned/delayed stereo stays locked
           ;; while different high notes on L & R never create a fake difference tone.
           (slots nch)
           (ac-os (cond ((<= sr 16000) 4) ((<= sr 32000) 2) (t 1)))
           (ac-fft (* fft-size ac-os))
           (ac-bins (1+ (floor ac-fft 2)))
           (re-s-ch (allocate-f64-channels nch nbins))
           (im-s-ch (allocate-f64-channels nch nbins))
           (mag-o-ch (when keep-p (allocate-f64-channels nch nbins)))
           (mag-s-ch (when keep-p (allocate-f64-channels nch nbins)))
           (smooth-de-ch (when keep-p (allocate-f64-channels slots nbins)))
           (primed-ch (when keep-p (make-array slots :initial-element nil)))
           (cur-ord-ch (when keep-p (make-array slots :element-type 'double-float
                                                      :initial-element (float ord-def 1.0d0))))
           (cur-ords-ch (when keep-p (make-array slots :element-type 'double-float
                                                       :initial-element (float ord-def 1.0d0))))
           (cur-kw-ch (when keep-p
                        (let ((v (make-array slots)))
                          (dotimes (s slots v)
                            (setf (aref v s)
                                  (make-array nbins :element-type 'double-float :initial-element 1.0d0))))))
           (pk-bin-scr  (when keep-p (make-array nbins :element-type 'fixnum :initial-element 0)))
           (pk-freq-scr (when keep-p (make-array nbins :element-type 'double-float :initial-element 0.0d0)))
           (pk-mag-scr  (when keep-p (make-array nbins :element-type 'double-float :initial-element 0.0d0)))
           (pk-kw-scr   (when keep-p (make-array nbins :element-type 'double-float :initial-element 1.0d0)))
           (kw-mo-scr   (when keep-p (make-array nbins :element-type 'double-float :initial-element 1.0d0)))
           (kw-tgt-scr  (when keep-p (make-array nbins :element-type 'double-float :initial-element 1.0d0)))
           (prev-rms-ch (when keep-p (make-array slots :element-type 'double-float :initial-element 0.0d0)))
           ;; 4-frame ring of coarse 16-band normalized log-frequency energies for note-leap release
           ;; (insensitive to +-50 cent vibrato and smooth glides, ~1.0 on note leaps across full window).
           (leap-bands 16)
           (leap-ring-len 4)
           (leap-ring-ch (when keep-p
                           (let ((v (make-array slots)))
                             (dotimes (s slots v)
                               (setf (aref v s)
                                     (make-array (list 4 16) :element-type 'double-float :initial-element 0.0d0))))))
           (leap-count-ch (when keep-p (make-array slots :element-type 'fixnum :initial-element 0)))
           (leap-cur-vec (when keep-p (make-array 16 :element-type 'double-float :initial-element 0.0d0)))
           (leap-bin-band (when keep-p
                            (let* ((arr (make-array nbins :element-type 'fixnum :initial-element 0))
                                   (f-lo 60.0d0)
                                   (f-hi (max 120.0d0 (* 0.48d0 (float sr 1.0d0))))
                                   (inv-span (/ 16.0d0 (log (/ f-hi f-lo)))))
                              (dotimes (k nbins arr)
                                (let* ((fk (max f-lo (* (float k 1.0d0) df)))
                                       (b (min 15 (max 0 (floor (* (log (/ fk f-lo)) inv-span))))))
                                  (setf (aref arr k) b))))))
           (ch-pow (when (and keep-p linked-p) (make-array nch :element-type 'double-float :initial-element 0.0d0)))
           (shared-de (when (and keep-p linked-p) (make-array nbins :element-type 'double-float :initial-element 0.0d0)))
           (prev-eo-ch (when keep-p (allocate-f64-channels slots nbins)))
           (prev-es-ch (when keep-p (allocate-f64-channels slots nbins)))
           (prev-lo-ch (when keep-p (make-array slots :initial-element nil)))
           (prev-ls-ch (when keep-p (make-array slots :initial-element nil)))
           (buf (make-array fft-size :element-type 'double-float :initial-element 0.0d0))
           (syn (make-array fft-size :element-type 'double-float :initial-element 0.0d0))
           (re-o (when keep-p (make-array nbins :element-type 'double-float :initial-element 0.0d0)))
           (im-o (when keep-p (make-array nbins :element-type 'double-float :initial-element 0.0d0)))
           (env-o (when keep-p (make-array nbins :element-type 'double-float :initial-element 0.0d0)))
           (env-s (when keep-p (make-array nbins :element-type 'double-float :initial-element 0.0d0)))
           (a0-buf (when keep-p (make-array nbins :element-type 'double-float :initial-element 0.0d0)))
           (a-buf  (when keep-p (make-array nbins :element-type 'double-float :initial-element 0.0d0)))
           (im0-buf (when keep-p (make-array nbins :element-type 'double-float :initial-element 0.0d0)))
           (cep-buf (when keep-p (make-array fft-size :element-type 'double-float :initial-element 0.0d0)))
           (im-out  (when keep-p (make-array nbins :element-type 'double-float :initial-element 0.0d0)))
           (ac-pow-buf (when keep-p (if (= ac-os 1) a0-buf (make-array ac-bins :element-type 'double-float :initial-element 0.0d0))))
           (ac-im0-buf (when keep-p (if (= ac-os 1) im0-buf (make-array ac-bins :element-type 'double-float :initial-element 0.0d0))))
           (ac-out-buf (when keep-p (if (= ac-os 1) cep-buf (make-array ac-fft :element-type 'double-float :initial-element 0.0d0))))
           (roll-w (make-array nbins :element-type 'double-float :initial-element 1.0d0))
           (gain-w (make-array nbins :element-type 'double-float :initial-element 1.0d0)))
      (setf (aref gain-w 0) 0.0d0
            (aref gain-w last-bin) 0.0d0)
      (when down-p
        (dotimes (k nbins)
          (let ((fk (* (float k 1.0d0) df)))
            (cond
              ((>= fk f-cut)
               (setf (aref roll-w k) 0.0d0
                     (aref gain-w k) 0.0d0))
              ((> fk f-xlo)
               (let* ((u (/ (- fk f-xlo) (max 1.0d-9 (- f-cut f-xlo))))
                      (w (* 0.5d0 (+ 1.0d0 (cos (* pi u))))))
                 (setf (aref roll-w k) w
                       (aref gain-w k) w)))))))
      (flet ((update-gain (mo ms slot)
               (let* ((sm (aref smooth-de-ch slot))
                      (lring (aref leap-ring-ch slot))
                      (lcnt (aref leap-count-ch slot))
                      (peak-o (loop for k below nbins maximize (aref mo k)))
                      (peak-s (loop for k below nbins maximize (aref ms k)))
                      (sum-sq (loop for k below nbins sum (* (aref mo k) (aref mo k))))
                      (rms-o (sqrt (/ sum-sq (float nbins 1.0d0))))
                      (prev-rms (aref prev-rms-ch slot))
                      (primed (aref primed-ch slot))
                      ;; Coarse 16-band energy cosine distance vs 4 frames (~1 window) earlier:
                      ;; < 0.08 on +-50c vibrato and smooth glides; > 0.80 on note leaps.
                      (spec-change
                        (progn
                          (fill leap-cur-vec 0.0d0)
                          (loop for k from 1 below nbins
                                for mk = (aref mo k)
                                do (incf (aref leap-cur-vec (aref leap-bin-band k)) (* mk mk)))
                          (let ((bnorm 0.0d0))
                            (dotimes (b leap-bands)
                              (let ((v (sqrt (aref leap-cur-vec b))))
                                (setf (aref leap-cur-vec b) v)
                                (incf bnorm (* v v))))
                            (setf bnorm (sqrt bnorm))
                            (when (> bnorm 1.0d-12)
                              (let ((inv-b (/ 1.0d0 bnorm)))
                                (dotimes (b leap-bands)
                                  (setf (aref leap-cur-vec b) (* (aref leap-cur-vec b) inv-b)))))
                            (let ((chg 0.0d0))
                              (when (and primed (>= lcnt leap-ring-len) (> bnorm 1.0d-12))
                                (let ((old-slot (mod lcnt leap-ring-len))
                                      (dot 0.0d0))
                                  (dotimes (b leap-bands)
                                    (incf dot (* (aref leap-cur-vec b) (aref lring old-slot b))))
                                  (setf chg (max 0.0d0 (- 1.0d0 dot)))))
                              (let ((cur-slot (mod lcnt leap-ring-len)))
                                (dotimes (b leap-bands)
                                  (setf (aref lring cur-slot b) (aref leap-cur-vec b))))
                              (setf (aref leap-count-ch slot) (1+ lcnt))
                              chg)))))
                 (declare (type (simple-array double-float (*)) sm mo ms))
                 (setf (aref prev-rms-ch slot) rms-o)
                 (if (or (<= peak-o 1.0d-7) (<= peak-s 1.0d-7))
                     ;; Quiet frame: clear warm-start and relax log-gain smoothly toward 0 dB
                     (progn
                       (setf (aref prev-lo-ch slot) nil
                             (aref prev-ls-ch slot) nil)
                       (dotimes (k nbins sm)
                         (setf (aref sm k) (* alpha-base (aref sm k)))))
                     (let* ((t0 (%pv-est-period-for-order mo fft-size sr ac-pow-buf ac-im0-buf ac-out-buf))
                            (target-ord-o (if t0
                                              (max (float ord-min 1.0d0)
                                                   (min (float ord-max 1.0d0) (* 0.7d0 t0)))
                                              (float ord-def 1.0d0)))
                            ;; Scale shifted order by 1/scale only when periodic (pitched) so
                            ;; unpitched noise & consonants use equal orders with zero bias.
                            (target-ord-s (if t0
                                              (max (float ord-min 1.0d0)
                                                   (min (float ord-max 1.0d0) (/ (* 0.7d0 t0) scale)))
                                              (float ord-def 1.0d0)))
                            (jump-db (if (and primed (> prev-rms 1.0d-12))
                                         (* 20.0d0 (log (/ rms-o prev-rms) 10.0d0))
                                         0.0d0))
                            ;; Attack & leap release: broadband energy jump (+3..+9 dB) OR
                            ;; 4-frame coarse-band spectral jump (0.45..0.75) releases gain, order, and kw EMAs.
                            (rel-rms (cond ((<= jump-db 3.0d0) 0.0d0)
                                           ((>= jump-db 9.0d0) 1.0d0)
                                           (t (/ (- jump-db 3.0d0) 6.0d0))))
                            (rel-flux (cond ((<= spec-change 0.45d0) 0.0d0)
                                            ((>= spec-change 0.75d0) 1.0d0)
                                            (t (/ (- spec-change 0.45d0) 0.30d0))))
                            (rel (max rel-rms rel-flux))
                            (eff-alpha (* alpha-base (- 1.0d0 rel)))
                            (eff-alpha-ord (* alpha-ord (- 1.0d0 rel)))
                            (one-m-a (- 1.0d0 eff-alpha))
                            (one-m-ao (- 1.0d0 eff-alpha-ord))
                            (sm-ord-o (if primed
                                          (+ (* eff-alpha-ord (aref cur-ord-ch slot))
                                             (* one-m-ao target-ord-o))
                                          target-ord-o))
                            (sm-ord-s (if primed
                                          (+ (* eff-alpha-ord (aref cur-ords-ch slot))
                                             (* one-m-ao target-ord-s))
                                          target-ord-s))
                            (ord-o (max ord-min (min ord-max (round sm-ord-o))))
                            (ord-s (max ord-min (min ord-max (round sm-ord-s))))
                            (use-warm (and (< (abs jump-db) 3.0d0) (< spec-change 0.45d0)))
                            (kw-cur (aref cur-kw-ch slot))
                            (max-kw 0.0d0))
                       (declare (type (simple-array double-float (*)) kw-cur))
                       (%pv-compute-local-kw mo nbins df scale f-fade-lo f-fade-hi
                                             pk-bin-scr pk-freq-scr pk-mag-scr pk-kw-scr
                                             kw-mo-scr kw-tgt-scr)
                       (if primed
                           (dotimes (k nbins)
                             (let ((wk (+ (* eff-alpha-ord (aref kw-cur k))
                                          (* one-m-ao (aref kw-tgt-scr k)))))
                               (setf (aref kw-cur k) wk)
                               (when (> wk max-kw) (setf max-kw wk))))
                           (dotimes (k nbins)
                             (let ((wk (aref kw-tgt-scr k)))
                               (setf (aref kw-cur k) wk)
                               (when (> wk max-kw) (setf max-kw wk)))))
                       (setf (aref cur-ord-ch slot) sm-ord-o
                             (aref cur-ords-ch slot) sm-ord-s
                             (aref primed-ch slot) t)
                       (if (<= max-kw 1.0d-6)
                           ;; Entire frame is sparse high notes > 1000 Hz: behave like :SHIFT (0 dB)
                           (progn
                             (setf (aref prev-lo-ch slot) nil
                                   (aref prev-ls-ch slot) nil)
                             (dotimes (k nbins sm)
                               (setf (aref sm k) (if primed (* eff-alpha (aref sm k)) 0.0d0))))
                           (progn
                             (multiple-value-bind (_eo lo)
                                 (%pv-true-envelope-log mo fft-size ord-o env-o (aref prev-eo-ch slot)
                                                        a0-buf a-buf im0-buf cep-buf im-out
                                                        :prev-env (when use-warm (aref prev-eo-ch slot))
                                                        :prev-max-lv (when use-warm (aref prev-lo-ch slot)))
                               (declare (ignore _eo))
                               (setf (aref prev-lo-ch slot) lo))
                             (multiple-value-bind (_es ls)
                                 (%pv-true-envelope-log ms fft-size ord-s env-s (aref prev-es-ch slot)
                                                        a0-buf a-buf im0-buf cep-buf im-out
                                                        :prev-env (when use-warm (aref prev-es-ch slot))
                                                        :prev-max-lv (when use-warm (aref prev-ls-ch slot)))
                               (declare (ignore _es))
                               (setf (aref prev-ls-ch slot) ls))
                             (dotimes (k nbins sm)
                               (let* ((raw (* (aref kw-cur k) (- (aref env-o k) (aref env-s k))))
                                      (clamped (max (- max-nep) (min max-nep (* raw (aref gain-w k))))))
                                 (setf (aref sm k)
                                       (if primed
                                           (+ (* eff-alpha (aref sm k)) (* one-m-a clamped))
                                           clamped)))))))))))
        (dotimes (m mcount)
          (%check-cancel cancel-check)
          (when (zerop (logand m 3))
            (%report-progress (* 0.95d0 (/ (float m 1.0d0) m-total))))
          (let* ((start (%stft-frame-start m fft-size hop))
                 (lo (max 0 (- start)))
                 (hi (min fft-size (- in-frames start))))
            (when (< lo hi)
              ;; 1. Forward FFTs of shifted (and orig magnitudes when keep-p)
              (dotimes (c nch)
                (let ((ss (aref shifted c))
                      (re-s (aref re-s-ch c))
                      (im-s (aref im-s-ch c)))
                  (declare (type (simple-array double-float (*)) ss re-s im-s))
                  (fill buf 0.0d0)
                  (loop for k from lo below hi
                        do (setf (aref buf k) (* (aref ss (+ start k)) (aref win-vec k))))
                  (nami-engine/measure:fft-real buf re-s im-s)
                  (when keep-p
                    (let ((ms (aref mag-s-ch c)))
                      (declare (type (simple-array double-float (*)) ms))
                      (dotimes (k nbins)
                        (setf (aref ms k) (sqrt (+ (* (aref re-s k) (aref re-s k))
                                                   (* (aref im-s k) (aref im-s k)))))))))
                (when keep-p
                  (let ((so (aref orig c))
                        (mo (aref mag-o-ch c)))
                    (declare (type (simple-array double-float (*)) so mo))
                    (fill buf 0.0d0)
                    (loop for k from lo below hi
                          do (setf (aref buf k) (* (aref so (+ start k)) (aref win-vec k))))
                    (nami-engine/measure:fft-real buf re-o im-o)
                    (dotimes (k nbins)
                      (setf (aref mo k) (sqrt (+ (* (aref re-o k) (aref re-o k))
                                                 (* (aref im-o k) (aref im-o k)))))))))
              ;; 2. Pure filtering of shifted spectrum (never mix original audio!)
              (cond
                ((and keep-p linked-p)
                 ;; Compute per-channel envelopes independently, then blend gains by
                 ;; inter-channel spectral similarity (1.0 for panned/delayed stereo,
                 ;; 0.0 for independent notes on L & R).
                 (let ((p-sum 0.0d0))
                   (dotimes (c nch)
                     (let* ((mo (aref mag-o-ch c))
                            (pc (loop for k below nbins sum (* (aref mo k) (aref mo k)))))
                       (update-gain mo (aref mag-s-ch c) c)
                       (setf (aref ch-pow c) pc)
                       (incf p-sum pc)))
                   (let ((min-sim 1.0d0))
                     (when (> p-sum 1.0d-24)
                       (let ((mo0 (aref mag-o-ch 0))
                             (n0 (sqrt (aref ch-pow 0))))
                         (loop for c from 1 below nch
                               for nc = (sqrt (aref ch-pow c))
                               when (and (> n0 1.0d-12) (> nc 1.0d-12))
                                 do (let ((moc (aref mag-o-ch c))
                                          (dot 0.0d0))
                                      (declare (type (simple-array double-float (*)) mo0 moc)
                                               (type double-float dot))
                                      (dotimes (k nbins) (incf dot (* (aref mo0 k) (aref moc k))))
                                      (let ((sim (/ dot (* n0 nc))))
                                        (when (< sim min-sim) (setf min-sim sim)))))))
                     (let ((lw (%smoothstep (/ (- min-sim 0.35d0) 0.35d0))))
                       (when (> lw 1.0d-6)
                         (if (> p-sum 1.0d-24)
                             (let ((inv-p (/ 1.0d0 p-sum)))
                               (dotimes (k nbins)
                                 (let ((acc 0.0d0))
                                   (dotimes (c nch)
                                     (incf acc (* (aref ch-pow c)
                                                  (aref (the (simple-array double-float (*))
                                                             (aref smooth-de-ch c)) k))))
                                   (setf (aref shared-de k) (* acc inv-p)))))
                             (fill shared-de 0.0d0)))
                       (let ((one-m-lw (- 1.0d0 lw)))
                         (dotimes (c nch)
                           (let ((sm (aref smooth-de-ch c))
                                 (re-s (aref re-s-ch c))
                                 (im-s (aref im-s-ch c)))
                             (declare (type (simple-array double-float (*)) sm re-s im-s))
                             (dotimes (k nbins)
                               (let* ((de (+ (* one-m-lw (aref sm k)) (* lw (aref shared-de k))))
                                      (g (* (exp de) (aref roll-w k))))
                                 (setf (aref re-s k) (* (aref re-s k) g)
                                       (aref im-s k) (* (aref im-s k) g))))
                             (setf (aref im-s 0) 0.0d0 (aref im-s last-bin) 0.0d0))))))))
                (keep-p
                 (dotimes (c nch)
                   (let ((sm (update-gain (aref mag-o-ch c) (aref mag-s-ch c) c))
                         (re-s (aref re-s-ch c)) (im-s (aref im-s-ch c)))
                     (declare (type (simple-array double-float (*)) sm re-s im-s))
                     (dotimes (k nbins)
                       (let ((g (* (exp (aref sm k)) (aref roll-w k))))
                         (setf (aref re-s k) (* (aref re-s k) g)
                               (aref im-s k) (* (aref im-s k) g))))
                     (setf (aref im-s 0) 0.0d0 (aref im-s last-bin) 0.0d0))))
                (down-p
                 (dotimes (c nch)
                   (let ((re-s (aref re-s-ch c)) (im-s (aref im-s-ch c)))
                     (declare (type (simple-array double-float (*)) re-s im-s))
                     (dotimes (k nbins)
                       (let ((w (aref roll-w k)))
                         (setf (aref re-s k) (* (aref re-s k) w)
                               (aref im-s k) (* (aref im-s k) w))))
                     (setf (aref im-s 0) 0.0d0 (aref im-s last-bin) 0.0d0)))))
              ;; 3. Inverse FFT & WOLA accumulation
              (dotimes (c nch)
                (nami-engine/measure:ifft-real (aref re-s-ch c) (aref im-s-ch c) syn)
                (let ((dst (aref out c)))
                  (declare (type (simple-array double-float (*)) dst))
                  (loop for k from lo below hi
                        for idx = (+ start k)
                        do (incf (aref dst idx) (* (aref syn k) (aref win-vec k))))))))))
      ;; Normalize by periodic WOLA denominator
      (dotimes (c nch)
        (%check-cancel cancel-check)
        (let ((dst (aref out c))
              (r init-r))
          (declare (type (simple-array double-float (*)) dst)
                   (type fixnum r))
          (dotimes (i in-frames)
            (setf (aref dst i) (/ (aref dst i) (aref denom-period r)))
            (incf r)
            (when (= r hop) (setf r 0)))))
      (%report-progress 1.0d0)
      out)))

(defun %pv-pitch-shift-sound (sound pitch-scale fft-size hop window phase-locking
                              transient-reset formants channel-link cancel-check)
  "Phase-vocoder pitch shift: PV time-stretch by PITCH-SCALE (with optional
:TRANSIENT-RESET in original sound coordinates), high-quality libsamplerate
:BEST resampling back to exact original frame count (preventing aliasing when
shifting up), and synchronized WOLA formant preservation / smooth top roll-off."
  (let* ((nch (sound-channels sound))
         (in-frames (sound-frames sound))
         (sr (sound-rate sound))
         (scale (float pitch-scale 1.0d0)))
    (when (or (zerop nch) (zerop in-frames))
      (%report-progress 1.0d0)
      (return-from %pv-pitch-shift-sound (allocate-f64-channels nch in-frames)))
    (let* ((unity-p (= scale 1.0d0))
           (need-post-p (and (not unity-p) (or (eq formants :keep) (< scale 1.0d0))))
           (st-frames (if unity-p in-frames (max 1 (round (* in-frames (rational pitch-scale))))))
           (outer-pf *current-progress-fn*)
           (pv-hi (cond (unity-p 1.0d0) (need-post-p 0.60d0) (t 0.80d0)))
           (stretched
             (let ((*current-progress-fn* (%scale-progress-fn outer-pf 0.0d0 pv-hi)))
               (%pv-stretch-sound sound st-frames fft-size hop window
                                  phase-locking transient-reset channel-link cancel-check))))
      (%check-cancel cancel-check)
      (when unity-p
        (%report-progress 1.0d0)
        (return-from %pv-pitch-shift-sound stretched))
      (let* ((rs-hi (if need-post-p 0.78d0 1.0d0))
             (shifted
               (let ((*current-progress-fn* (%scale-progress-fn outer-pf pv-hi rs-hi)))
                 (%src-resample-channels stretched (/ 1.0d0 scale) in-frames
                                         +src-sinc-best-quality+ cancel-check))))
        (%check-cancel cancel-check)
        (unless need-post-p
          (%report-progress 1.0d0)
          (return-from %pv-pitch-shift-sound shifted))
        (let* ((orig (when (eq formants :keep)
                       (pull-frames sound 0 in-frames :cancel-check-fn cancel-check)))
               (*current-progress-fn* (%scale-progress-fn outer-pf rs-hi 1.0d0)))
          (%pv-pitch-post-pass orig shifted in-frames sr scale fft-size hop window
                               formants channel-link cancel-check))))))
