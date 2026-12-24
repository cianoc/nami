(in-package #:nami-sound)

;;;; EBU R128 / ITU-R BS.1770-4 loudness measurement, 4x oversampled true-peak,
;;;; and loudness normalisation.

;;; Modified Bessel function I0 for Kaiser-windowed sinc FIR design

(defun %bessel-i0 (x)
  "Computes the zeroth-order modified Bessel function of the first kind I0(X)."
  (declare (type double-float x))
  (let ((sum 1.0d0)
        (term 1.0d0)
        (half-x (* 0.5d0 x)))
    (loop for k from 1 to 30
          do (setf term (* term (/ (* half-x half-x) (float (* k k) 1.0d0))))
             (incf sum term)
             (when (< term (* 1.0d-16 sum))
               (return sum))
          finally (return sum))))

(defun %build-polyphase-fir (os &key (taps-per-phase 16) (beta 8.0d0))
  "Builds an OS-phase polyphase lowpass FIR filter (OS * TAPS-PER-PHASE taps total)
using a Kaiser-windowed sinc with cutoff at 0.5 * fs. Each phase is normalised to
unit DC gain. Phase 0 is an exact unit impulse at its centre tap so sample peaks
are always preserved."
  (let* ((half (floor taps-per-phase 2))
         (n-total (* os taps-per-phase))
         (half-total (* 0.5d0 (float n-total 1.0d0)))
         (inv-i0 (/ 1.0d0 (%bessel-i0 (float beta 1.0d0))))
         (phases (make-array os)))
    (dotimes (p os phases)
      (let ((coeffs (make-array taps-per-phase :element-type 'double-float :initial-element 0.0d0))
            (sum 0.0d0))
        (if (zerop p)
            (setf (aref coeffs half) 1.0d0)
            (let ((frac (/ (float p 1.0d0) (float os 1.0d0))))
              (dotimes (k taps-per-phase)
                (let* ((t-in (+ (float (- k half) 1.0d0) frac))
                       (u (/ (* t-in (float os 1.0d0)) half-total))
                       (win (if (>= (abs u) 1.0d0)
                                0.0d0
                                (* (%bessel-i0 (* (float beta 1.0d0)
                                                  (sqrt (- 1.0d0 (* u u)))))
                                   inv-i0)))
                       (sinc (if (< (abs t-in) 1.0d-12)
                                 1.0d0
                                 (/ (sin (* pi t-in)) (* pi t-in))))
                       (h (* sinc win)))
                  (setf (aref coeffs k) h)
                  (incf sum h)))
              (dotimes (k taps-per-phase)
                (setf (aref coeffs k) (/ (aref coeffs k) sum)))))
        (setf (aref phases p) coeffs)))))

(defparameter *true-peak-4x-phases* (%build-polyphase-fir 4 :taps-per-phase 16 :beta 8.0d0)
  "4-phase x 16-tap Kaiser-windowed sinc polyphase FIR for 4x true-peak metering.")

(defparameter *true-peak-8x-phases* (%build-polyphase-fir 8 :taps-per-phase 32 :beta 8.0d0)
  "8-phase x 32-tap Kaiser-windowed sinc polyphase FIR for 8x true-peak limiting.")

(defun %true-peak-linear-range (sound r-start r-end target-ch)
  "Computes the 4x oversampled linear true-peak across TARGET-CH in [R-START, R-END)."
  (let ((n (- r-end r-start)))
    (when (or (<= n 0) (null target-ch))
      (return-from %true-peak-linear-range 0.0d0))
    (let* ((phases *true-peak-4x-phases*)
           (p1 (aref phases 1))
           (p2 (aref phases 2))
           (p3 (aref phases 3))
           (taps (length p1))
           (half (floor taps 2))
           (nch (length target-ch))
           (histories (make-array nch))
           (csize (max 1 *chunk-frames*))
           (peak 0.0d0))
      (declare (type (simple-array double-float (*)) p1 p2 p3)
               (type fixnum taps half)
               (type double-float peak))
      (dotimes (ci nch)
        (setf (aref histories ci)
              (make-array taps :element-type 'double-float :initial-element 0.0d0)))
      (flet ((feed-sample (hist x)
               (declare (type (simple-array double-float (*)) hist)
                        (type double-float x))
               ;; Shift history left by 1 and append X at the end.
               (loop for k from 0 below (1- taps)
                     do (setf (aref hist k) (aref hist (1+ k))))
               (setf (aref hist (1- taps)) x)
               ;; Phase 0 (exact sample at centre tap)
               (let ((v0 (abs (aref hist half))))
                 (when (> v0 peak) (setf peak v0)))
               ;; Phases 1, 2, 3 (interpolated inter-sample points)
               (let ((s1 0.0d0) (s2 0.0d0) (s3 0.0d0))
                 (declare (type double-float s1 s2 s3))
                 (dotimes (k taps)
                   (let ((hk (aref hist k)))
                     (incf s1 (* hk (aref p1 k)))
                     (incf s2 (* hk (aref p2 k)))
                     (incf s3 (* hk (aref p3 k)))))
                 (let ((a1 (abs s1)) (a2 (abs s2)) (a3 (abs s3)))
                   (when (> a1 peak) (setf peak a1))
                   (when (> a2 peak) (setf peak a2))
                   (when (> a3 peak) (setf peak a3))))))
        (loop for start from r-start below r-end by csize
              do (let* ((end (min r-end (+ start csize)))
                        (len (- end start))
                        (ch (pull-frames sound start end)))
                   (loop for c in target-ch
                         for ci from 0
                         do (let ((v (aref ch c))
                                  (hist (aref histories ci)))
                              (declare (type (simple-array double-float (*)) v))
                              (dotimes (i len)
                                (feed-sample hist (aref v i)))))))
        ;; Flush tail with HALF zeros so peaks near the end of the buffer are evaluated.
        (dotimes (ci nch)
          (let ((hist (aref histories ci)))
            (dotimes (i half)
              (feed-sample hist 0.0d0)))))
      peak)))

(defun true-peak (sound &key region)
  "Computes the 4x oversampled true peak of SOUND (or REGION) using a 64-tap
Kaiser-windowed sinc polyphase FIR filter. Returns two values: the true peak in
dBTP (or NIL for silent/empty audio) and the linear true peak (0.0d0 for
silent/empty audio).

Examples:
(multiple-value-bind (db lin)
    (true-peak (make-silence (nami:samples 100) :sample-rate 48000 :format :f64))
  (list db lin))
=> (NIL 0.0d0)"
  (check-type sound sound)
  (multiple-value-bind (r-start r-end r-channels) (resolve-region sound region)
    (let* ((nch (sound-channels sound))
           (target-ch (or r-channels (loop for c below nch collect c)))
           (lin (%true-peak-linear-range sound r-start r-end target-ch)))
      (if (<= lin 0.0d0)
          (values nil 0.0d0)
          (values (* 20.0d0 (log lin 10.0d0)) lin)))))

;;; EBU R128 / ITU-R BS.1770-4 K-weighting biquad stages (arbitrary sample rate)

(defun %k-weighting-coefficients (sample-rate)
  "Returns (VALUES B10 B11 B12 A11 A12 B20 B21 B22 A21 A22) for the two-stage
ITU-R BS.1770-4 K-weighting filter at SAMPLE-RATE Hz using bilinear transform
with pre-warping. Matches the BS.1770-4 48 kHz table and generalizes accurately
to 44.1 kHz, 96 kHz, and other rates."
  (let ((fs (float sample-rate 1.0d0)))
    (when (<= fs 3500.0d0)
      (error 'sound-error
             :message (format nil "Sample rate ~D Hz is too low for K-weighting." sample-rate)))
    ;; Stage 1: pre-filter high-shelf (head acoustics)
    (let* ((f0 1681.974450955533d0)
           (g  3.999843853973347d0)
           (q  0.7071752369554196d0)
           (k  (tan (/ (* pi f0) fs)))
           (vh (expt 10.0d0 (/ g 20.0d0)))
           (vb (expt vh 0.4996667741545416d0))
           (a0 (+ 1.0d0 (/ k q) (* k k)))
           (b10 (/ (+ vh (* vb (/ k q)) (* k k)) a0))
           (b11 (/ (* 2.0d0 (- (* k k) vh)) a0))
           (b12 (/ (+ (- vh (* vb (/ k q))) (* k k)) a0))
           (a11 (/ (* 2.0d0 (- (* k k) 1.0d0)) a0))
           (a12 (/ (+ (- 1.0d0 (/ k q)) (* k k)) a0)))
      ;; Stage 2: RLB high-pass weighting filter
      (let* ((f0-2 38.13547087602444d0)
             (q-2  0.5003270373238773d0)
             (k2   (tan (/ (* pi f0-2) fs)))
             (a0-2 (+ 1.0d0 (/ k2 q-2) (* k2 k2)))
             (b20  1.0d0)
             (b21  -2.0d0)
             (b22  1.0d0)
             (a21  (/ (* 2.0d0 (- (* k2 k2) 1.0d0)) a0-2))
             (a22  (/ (+ (- 1.0d0 (/ k2 q-2)) (* k2 k2)) a0-2)))
        (values b10 b11 b12 a11 a12 b20 b21 b22 a21 a22)))))

(defun %r128-channel-weight (channel total-channels)
  "Returns the ITU-R BS.1770-4 channel weight G_i for CHANNEL in a layout with
TOTAL-CHANNELS channels (LFE excluded in 5.1; surround channels +1.5 dB = 1.41)."
  (cond
    ((<= total-channels 3) 1.0d0)
    ((= total-channels 4) (if (>= channel 2) 1.41d0 1.0d0))
    ((= total-channels 5) (if (>= channel 3) 1.41d0 1.0d0))
    (t (case channel
         ((0 1 2) 1.0d0)
         (3 0.0d0)
         ((4 5) 1.41d0)
         (otherwise 1.0d0)))))

(defun %energy->lufs (z)
  (if (<= z 0.0d0)
      nil
      (+ -0.691d0 (* 10.0d0 (log z 10.0d0)))))

(defun %compute-lra (st-energies st-lufs)
  "Computes EBU Tech 3342 loudness range (LU) from short-term 3 s block
energies and LUFS values, or NIL if fewer than 2 blocks pass gating."
  (let ((abs-sum 0.0d0)
        (abs-count 0))
    (dotimes (i (length st-lufs))
      (let ((l (aref st-lufs i)))
        (when (and l (> l -70.0d0))
          (incf abs-sum (aref st-energies i))
          (incf abs-count))))
    (when (< abs-count 2)
      (return-from %compute-lra nil))
    (let* ((rel-thresh (- (%energy->lufs (/ abs-sum (float abs-count 1.0d0))) 20.0d0))
           (gated '()))
      (dotimes (i (length st-lufs))
        (let ((l (aref st-lufs i)))
          (when (and l (> l -70.0d0) (> l rel-thresh))
            (push l gated))))
      (let ((m (length gated)))
        (when (< m 2)
          (return-from %compute-lra nil))
        (let ((sorted (sort (coerce gated 'vector) #'<)))
          (flet ((pct (p)
                   (let* ((idx (* p (float (1- m) 1.0d0)))
                          (lo (floor idx))
                          (hi (ceiling idx))
                          (frac (- idx (float lo 1.0d0))))
                     (+ (* (- 1.0d0 frac) (aref sorted lo))
                        (* frac (aref sorted hi))))))
            (- (pct 0.95d0) (pct 0.10d0))))))))

(defun loudness (sound &key region)
  "Computes EBU R128 / ITU-R BS.1770-4 loudness metrics for SOUND (or REGION).
Returns a property list with keys:
- :INTEGRATED     — gated integrated loudness in LUFS, or NIL if shorter than
                    400 ms or all blocks fall below the -70 LUFS absolute gate;
- :MOMENTARY-MAX  — maximum 400 ms momentary loudness in LUFS, or NIL;
- :SHORT-TERM-MAX — maximum 3 s short-term loudness in LUFS, or NIL if shorter
                    than 3 s or silent;
- :MOMENTARY      — vector of 400 ms momentary loudness values (100 ms hop,
                    NIL for silent blocks);
- :SHORT-TERM     — vector of 3 s short-term loudness values (100 ms hop,
                    NIL for silent blocks);
- :TRUE-PEAK      — 4x oversampled true peak in dBTP, or NIL if silent/empty;
- :LRA            — loudness range in LU (EBU Tech 3342), or NIL.

Examples:
(getf (loudness (make-silence 1.0d0 :sample-rate 48000 :format :f64)) :integrated)
=> NIL"
  (check-type sound sound)
  (multiple-value-bind (r-start r-end r-channels) (resolve-region sound region)
    (let* ((sr (sound-rate sound))
           (nch (sound-channels sound))
           (target-ch (or r-channels (loop for c below nch collect c)))
           (ntarget (length target-ch))
           (n (- r-end r-start))
           (tp-db (multiple-value-bind (db lin)
                      (let ((lin (%true-peak-linear-range sound r-start r-end target-ch)))
                        (if (<= lin 0.0d0) (values nil 0.0d0) (values (* 20.0d0 (log lin 10.0d0)) lin)))
                    (declare (ignore lin))
                    db))
           (hop (max 1 (round (* 0.1d0 (float sr 1.0d0)))))
           (n-sub (floor n hop)))
      (when (< n-sub 4)
        (return-from loudness
          (list :integrated nil
                :momentary-max nil
                :short-term-max nil
                :momentary #()
                :short-term #()
                :true-peak tp-db
                :lra nil)))
      ;; Stream through [r-start, r-start + n-sub * hop), K-weighting each channel
      ;; and accumulating weighted squared energy per 100 ms sub-block.
      (multiple-value-bind (b10 b11 b12 a11 a12 b20 b21 b22 a21 a22)
          (%k-weighting-coefficients sr)
        (declare (type double-float b10 b11 b12 a11 a12 b20 b21 b22 a21 a22))
        (let* ((sub-energy (make-array n-sub :element-type 'double-float :initial-element 0.0d0))
               (weights (make-array ntarget :element-type 'double-float))
               (s1-z1 (make-array ntarget :element-type 'double-float :initial-element 0.0d0))
               (s1-z2 (make-array ntarget :element-type 'double-float :initial-element 0.0d0))
               (s2-z1 (make-array ntarget :element-type 'double-float :initial-element 0.0d0))
               (s2-z2 (make-array ntarget :element-type 'double-float :initial-element 0.0d0))
               (csize (max 1 *chunk-frames*))
               (total-used (* n-sub hop))
               (end-used (+ r-start total-used))
               (sub-idx 0)
               (in-sub 0))
          (loop for c in target-ch
                for ci from 0
                do (setf (aref weights ci) (%r128-channel-weight c nch)))
          (loop for start from r-start below end-used by csize
                do (let* ((end (min end-used (+ start csize)))
                          (len (- end start))
                          (ch (pull-frames sound start end)))
                     (dotimes (i len)
                       (let ((acc 0.0d0))
                         (declare (type double-float acc))
                         (loop for c in target-ch
                               for ci from 0
                               do (let ((w (aref weights ci)))
                                    (when (> w 0.0d0)
                                      (let* ((x (aref (the (simple-array double-float (*)) (aref ch c)) i))
                                             ;; Stage 1 (Direct Form II Transposed)
                                             (y1 (+ (* b10 x) (aref s1-z1 ci)))
                                             (nz1 (+ (* b11 x) (- (* a11 y1)) (aref s1-z2 ci)))
                                             (nz2 (- (* b12 x) (* a12 y1)))
                                             ;; Stage 2 (Direct Form II Transposed)
                                             (y2 (+ (* b20 y1) (aref s2-z1 ci)))
                                             (mz1 (+ (* b21 y1) (- (* a21 y2)) (aref s2-z2 ci)))
                                             (mz2 (- (* b22 y1) (* a22 y2))))
                                        (declare (type double-float x y1 nz1 nz2 y2 mz1 mz2))
                                        (setf (aref s1-z1 ci) nz1
                                              (aref s1-z2 ci) nz2
                                              (aref s2-z1 ci) mz1
                                              (aref s2-z2 ci) mz2)
                                        (incf acc (* w y2 y2))))))
                         (incf (aref sub-energy sub-idx) acc))
                       (incf in-sub)
                       (when (= in-sub hop)
                         (setf in-sub 0)
                         (incf sub-idx)))))
          ;; Momentary (400 ms = 4 sub-blocks)
          (let* ((n-mom (- n-sub 3))
                 (mom-energies (make-array n-mom :element-type 'double-float :initial-element 0.0d0))
                 (mom-lufs (make-array n-mom :initial-element nil))
                 (mom-max nil)
                 (inv-4h (/ 1.0d0 (float (* 4 hop) 1.0d0)))
                 (abs-sum 0.0d0)
                 (abs-count 0))
            (dotimes (j n-mom)
              (let* ((z (* inv-4h (+ (aref sub-energy j)
                                     (aref sub-energy (+ j 1))
                                     (aref sub-energy (+ j 2))
                                     (aref sub-energy (+ j 3)))))
                     (l (%energy->lufs z)))
                (setf (aref mom-energies j) z
                      (aref mom-lufs j) l)
                (when l
                  (when (or (null mom-max) (> l mom-max))
                    (setf mom-max l))
                  (when (> l -70.0d0)
                    (incf abs-sum z)
                    (incf abs-count)))))
            ;; Integrated loudness (two-stage gating: -70 LUFS abs, -10 LU rel)
            (let ((integrated
                    (when (plusp abs-count)
                      (let* ((rel-thresh (- (%energy->lufs (/ abs-sum (float abs-count 1.0d0))) 10.0d0))
                             (rel-sum 0.0d0)
                             (rel-count 0))
                        (dotimes (j n-mom)
                          (let ((l (aref mom-lufs j)))
                            (when (and l (> l -70.0d0) (> l rel-thresh))
                              (incf rel-sum (aref mom-energies j))
                              (incf rel-count))))
                        (when (plusp rel-count)
                          (%energy->lufs (/ rel-sum (float rel-count 1.0d0))))))))
              ;; Short-term (3 s = 30 sub-blocks)
              (let* ((n-st (max 0 (- n-sub 29)))
                     (st-energies (make-array n-st :element-type 'double-float :initial-element 0.0d0))
                     (st-lufs (make-array n-st :initial-element nil))
                     (st-max nil)
                     (inv-30h (/ 1.0d0 (float (* 30 hop) 1.0d0))))
                (when (plusp n-st)
                  (let ((win-sum 0.0d0))
                    (dotimes (k 30) (incf win-sum (aref sub-energy k)))
                    (dotimes (j n-st)
                      (when (plusp j)
                        (setf win-sum (+ (- win-sum (aref sub-energy (1- j)))
                                         (aref sub-energy (+ j 29)))))
                      (let* ((z (* inv-30h (max 0.0d0 win-sum)))
                             (l (%energy->lufs z)))
                        (setf (aref st-energies j) z
                              (aref st-lufs j) l)
                        (when (and l (or (null st-max) (> l st-max)))
                          (setf st-max l))))))
                (list :integrated integrated
                      :momentary-max mom-max
                      :short-term-max st-max
                      :momentary mom-lufs
                      :short-term st-lufs
                      :true-peak tp-db
                      :lra (if (plusp n-st) (%compute-lra st-energies st-lufs) nil))))))))))

(defun normalize-loudness (sound &key (target-lufs -23.0d0) region (crossfade *default-crossfade*))
  "Loudness-normalises SOUND (or REGION) so its EBU R128 integrated loudness
equals TARGET-LUFS (default -23.0 LUFS). Sounds whose integrated loudness is
undefined (silent, shorter than 400 ms, or below the -70 LUFS absolute gate)
are left unchanged. Evaluated as :ANALYSE-LOCAL.

Examples:
(let* ((s (make-silence 1.0d0 :sample-rate 48000 :format :f64))
       (n (normalize-loudness s :target-lufs -14.0d0)))
  (aref (aref (sound-samples n) 0) 0))
=> 0.0d0"
  (check-type sound sound)
  (check-type target-lufs real)
  (if region
      (apply-to-region sound region
                       (lambda (sub) (normalize-loudness sub :target-lufs target-lufs))
                       :crossfade crossfade)
      (let ((target (float target-lufs 1.0d0)))
        (make-analyse-local-sound
         sound (list :normalize-loudness target)
         (identity-map sound)
         (lambda (parent)
           (let ((integrated (getf (loudness parent) :integrated)))
             (if (null integrated)
                 1.0d0
                 (%db->linear (- target integrated)))))
         (lambda (in start end scale)
           (let* ((nch (length in))
                  (n (- end start))
                  (out (make-array nch)))
             (dotimes (c nch out)
               (let ((src (aref in c))
                     (dst (make-array n :element-type 'double-float)))
                 (declare (type (simple-array double-float (*)) src dst))
                 (dotimes (i n)
                   (setf (aref dst i) (* (aref src i) scale)))
                 (setf (aref out c) dst)))))))))

;;; True-peak look-ahead limiter (combined 8x/32-tap + 4x/16-tap linked detection)

(defun %true-peak-envelope (sound)
  "Computes a per-frame linked-channel true-peak envelope vector of length
(SOUND-FRAMES SOUND) taking the maximum of the 8x 32-tap detector
(*TRUE-PEAK-8X-PHASES*) and the standard 4x 16-tap BS.1770 detector
(*TRUE-PEAK-4X-PHASES*)."
  (let ((n (sound-frames sound))
        (nch (sound-channels sound)))
    (when (zerop n)
      (return-from %true-peak-envelope (make-array 0 :element-type 'double-float)))
    (let* ((phases8 *true-peak-8x-phases*)
           (p1 (aref phases8 1))
           (p2 (aref phases8 2))
           (p3 (aref phases8 3))
           (p4 (aref phases8 4))
           (p5 (aref phases8 5))
           (p6 (aref phases8 6))
           (p7 (aref phases8 7))
           (phases4 *true-peak-4x-phases*)
           (q1 (aref phases4 1))
           (q2 (aref phases4 2))
           (q3 (aref phases4 3))
           (taps8 (length p1))
           (taps4 (length q1))
           (half8 (floor taps8 2))
           (half4 (floor taps4 2))
           (off4 (- half8 half4))
           (delay (- taps8 1 half8))
           (env (make-array n :element-type 'double-float :initial-element 0.0d0))
           (histories (make-array nch))
           (csize (max 1 *chunk-frames*)))
      (declare (type (simple-array double-float (*)) p1 p2 p3 p4 p5 p6 p7 q1 q2 q3 env)
               (type fixnum taps8 taps4 half8 half4 off4 delay))
      (dotimes (c nch)
        (setf (aref histories c)
              (make-array taps8 :element-type 'double-float :initial-element 0.0d0)))
      (flet ((feed (hist x step)
               (declare (type (simple-array double-float (*)) hist)
                        (type double-float x)
                        (type fixnum step))
               (loop for k from 0 below (1- taps8)
                     do (setf (aref hist k) (aref hist (1+ k))))
               (setf (aref hist (1- taps8)) x)
               (let ((s1 0.0d0) (s2 0.0d0) (s3 0.0d0) (s4 0.0d0)
                     (s5 0.0d0) (s6 0.0d0) (s7 0.0d0)
                     (r1 0.0d0) (r2 0.0d0) (r3 0.0d0))
                 (declare (type double-float s1 s2 s3 s4 s5 s6 s7 r1 r2 r3))
                 (dotimes (k taps8)
                   (let ((hk (aref hist k)))
                     (incf s1 (* hk (aref p1 k)))
                     (incf s2 (* hk (aref p2 k)))
                     (incf s3 (* hk (aref p3 k)))
                     (incf s4 (* hk (aref p4 k)))
                     (incf s5 (* hk (aref p5 k)))
                     (incf s6 (* hk (aref p6 k)))
                     (incf s7 (* hk (aref p7 k)))))
                 (dotimes (k taps4)
                   (let ((hk (aref hist (+ off4 k))))
                     (incf r1 (* hk (aref q1 k)))
                     (incf r2 (* hk (aref q2 k)))
                     (incf r3 (* hk (aref q3 k)))))
                 (let ((pk (max (abs (aref hist half8))
                                (abs s1) (abs s2) (abs s3) (abs s4)
                                (abs s5) (abs s6) (abs s7)
                                (abs r1) (abs r2) (abs r3)))
                       (idx (min (1- n) (max 0 (- step delay)))))
                   (when (> pk (aref env idx))
                     (setf (aref env idx) pk))))))
        (loop for start from 0 below n by csize
              do (let* ((end (min n (+ start csize)))
                        (len (- end start))
                        ;; Suppress inner chunk-loop progress so pulling a :local or
                        ;; :remap parent doesn't jump the analysis progress bar to 100%.
                        (ch (let ((*current-progress-fn* nil))
                              (pull-frames sound start end))))
                   (dotimes (c nch)
                     (let ((v (aref ch c))
                           (hist (aref histories c)))
                       (declare (type (simple-array double-float (*)) v))
                       (dotimes (i len)
                         (feed hist (aref v i) (+ start i)))))
                   (%report-progress (/ (float end 1.0d0) (float (max 1 n) 1.0d0)))))
        ;; Flush tail zeros so inter-sample peaks near the end are captured.
        (dotimes (c nch)
          (let ((hist (aref histories c)))
            (dotimes (i (+ delay 2))
              (feed hist 0.0d0 (+ n i))))))
      env)))

(defun %sliding-window-min (vec radius)
  "Returns a vector where element I is the minimum of VEC over
[max(0, I - RADIUS), min(N - 1, I + RADIUS)] in O(N) time."
  (let ((n (length vec)))
    (when (or (zerop n) (<= radius 0))
      (return-from %sliding-window-min (copy-seq vec)))
    (let ((out (make-array n :element-type 'double-float))
          (dq (make-array n :element-type 'fixnum))
          (head 0)
          (tail 0))
      (declare (type (simple-array double-float (*)) vec out)
               (type (simple-array fixnum (*)) dq)
               (type fixnum n radius head tail))
      ;; Seed initial window [0, min(n-1, radius)]
      (let ((init-end (min (1- n) radius)))
        (loop for k from 0 to init-end
              do (let ((vk (aref vec k)))
                   (loop while (and (> tail head) (>= (aref vec (aref dq (1- tail))) vk))
                         do (decf tail))
                   (setf (aref dq tail) k)
                   (incf tail))))
      (dotimes (i n out)
        (let ((win-hi (+ i radius))
              (win-lo (- i radius)))
          (when (and (> i 0) (< win-hi n))
            (let ((vk (aref vec win-hi)))
              (loop while (and (> tail head) (>= (aref vec (aref dq (1- tail))) vk))
                    do (decf tail))
              (setf (aref dq tail) win-hi)
              (incf tail)))
          (loop while (and (> tail head) (< (aref dq head) win-lo))
                do (incf head))
          (setf (aref out i) (aref vec (aref dq head))))))))

(defun %compute-limiter-gain-curve (sound ceiling-db lookahead-frames release-frames)
  "Computes the linked-channel look-ahead gain curve for LIMIT-TRUE-PEAK."
  (let ((n (sound-frames sound)))
    (when (zerop n)
      (return-from %compute-limiter-gain-curve (make-array 0 :element-type 'double-float)))
    (let* ((ceil-lin (%db->linear ceiling-db))
           (env (%true-peak-envelope sound))
           (req (make-array n :element-type 'double-float :initial-element 1.0d0))
           (fir-half (floor (length (aref *true-peak-4x-phases* 1)) 2)))
      (declare (type (simple-array double-float (*)) env req)
               (type double-float ceil-lin))
      (dotimes (i n)
        (let ((pk (aref env i)))
          (when (> pk ceil-lin)
            (setf (aref req i) (/ ceil-lin pk)))))
      ;; Hold minimum gain across the 4x FIR support (+/- fir-half) so gain is
      ;; flat over the kernel around every transient and inter-sample peak.
      (let ((g (%sliding-window-min req fir-half)))
        (declare (type (simple-array double-float (*)) g))
        ;; Backward linear look-ahead attack ramp
        (when (plusp lookahead-frames)
          (let ((step (/ 1.0d0 (float lookahead-frames 1.0d0))))
            (loop for i from (- n 2) downto 0
                  do (let ((ramp (+ (aref g (1+ i)) step)))
                       (when (< ramp (aref g i))
                         (setf (aref g i) ramp))))))
        ;; Forward exponential release
        (let ((decay (exp (/ -1.0d0 (float (max 1 release-frames) 1.0d0)))))
          (loop for i from 1 below n
                do (let ((rel (- 1.0d0 (* (- 1.0d0 (aref g (1- i))) decay))))
                     (when (< rel (aref g i))
                       (setf (aref g i) rel)))))
        g))))

(defun limit-true-peak (sound &key (ceiling -1.0d0) (lookahead 0.005d0) (release 0.05d0)
                                   region (crossfade *default-crossfade*))
  "Applies a stereo/multi-channel linked look-ahead brickwall limiter to SOUND
(or REGION) using the maximum of an 8x 32-tap Kaiser-windowed sinc detector and
the standard 4x 16-tap BS.1770 true-peak detector (the same filter used by
TRUE-PEAK). Keeps BS.1770 4x true-peak within CEILING (dBTP, default -1.0); an
ideal reconstruction can still go up to about 0.4 dB over on material with
strong high frequencies (more for full-band noise), so a ceiling such as
-1 dBTP leaves sensible headroom. LOOKAHEAD (default 5 ms) and RELEASE (default
50 ms) may be seconds or NAMI:SAMPLES. Signals below CEILING pass unchanged
(gain 1.0). Evaluated as :ANALYSE-LOCAL; exactness is dropped.

Examples:
(let* ((s (make-silence 0.05d0 :sample-rate 48000 :format :f64))
       (l (limit-true-peak s :ceiling -1.0d0)))
  (aref (aref (sound-samples l) 0) 0))
=> 0.0d0"
  (check-type sound sound)
  (check-type ceiling real)
  (let* ((sr (sound-rate sound))
         (la-frames (time->frames lookahead sr))
         (rel-frames (time->frames release sr)))
    (when (<= rel-frames 0)
      (error 'sound-error
             :message (format nil "limit-true-peak: RELEASE must be positive, got ~S." release)))
    (if region
        (apply-to-region sound region
                         (lambda (sub)
                           (limit-true-peak sub :ceiling ceiling
                                                :lookahead lookahead
                                                :release release))
                         :crossfade crossfade)
        (let ((ceil (float ceiling 1.0d0)))
          (make-analyse-local-sound
           sound (list :limit-true-peak :ceiling ceil :lookahead la-frames :release rel-frames)
           (identity-map sound)
           (lambda (parent)
             (%compute-limiter-gain-curve parent ceil la-frames rel-frames))
           (lambda (in start end gain-curve)
             (declare (type (simple-array double-float (*)) gain-curve))
             (let* ((nch (length in))
                    (n (- end start))
                    (out (make-array nch)))
               (dotimes (c nch out)
                 (let ((src (aref in c))
                       (dst (make-array n :element-type 'double-float)))
                   (declare (type (simple-array double-float (*)) src dst))
                   (dotimes (i n)
                     (setf (aref dst i) (* (aref src i) (aref gain-curve (+ start i)))))
                   (setf (aref out c) dst))))))))))
