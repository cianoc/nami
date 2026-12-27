(in-package #:nami-sound)

;;;; Phase-tracking kernel and streaming phase vocoder time-stretcher (S2a Task 2).
;;;;
;;;; Implemented from scratch from published descriptions:
;;;; - Instantaneous frequency tracking (Flanagan & Golden 1966)
;;;; - Identity phase locking (Laroche & Dolson 1999, IEEE TSAP 7(3))
;;;; - Bin-selective rising-energy attack phase reset (Röbel 2003, DAFx-03)
;;;; - Multi-channel joint-power IPD-preserving stereo linking
;;;;
;;;; Streams input via %AUDIO-WINDOW-READER and uses pre-allocated scratch
;;;; arrays with NAMI-ENGINE/MEASURE:FFT-REAL and IFFT-REAL so working memory
;;;; stays O(fft-size + chunk).

(declaim (inline %princarg))
(defun %princarg (x)
  "Wraps angle X (radians, double-float) into [-pi, pi)."
  (declare (type double-float x))
  (let* ((two-pi #.(* 2.0d0 pi))
         (r (mod (+ x pi) two-pi)))
    (- r pi)))

(defun %instantaneous-freqs (prev-phase cur-phase out-omega fft-size hop-a nbins)
  "Computes unwrapped instantaneous frequency OUT-OMEGA[k] (radians/sample) for
each bin k in [0, NBINS) from consecutive analysis phases separated by HOP-A."
  (declare (type (simple-array double-float (*)) prev-phase cur-phase out-omega)
           (type fixnum fft-size hop-a nbins)
           (optimize (speed 3) (safety 1)))
  (let ((bin-step (/ #.(* 2.0d0 pi) (float fft-size 1.0d0)))
        (ha (float hop-a 1.0d0))
        (inv-ha (/ 1.0d0 (float hop-a 1.0d0))))
    (declare (type double-float bin-step ha inv-ha))
    (setf (aref out-omega 0) 0.0d0
          (aref out-omega (1- nbins)) pi)
    (loop for k from 1 below (1- nbins)
          do (let* ((omega-k (* bin-step (float k 1.0d0)))
                    (expected (* omega-k ha))
                    (dp (%princarg (- (aref cur-phase k) (aref prev-phase k) expected))))
               (setf (aref out-omega k) (+ omega-k (* dp inv-ha))))))
  out-omega)

(defun %find-spectral-peaks (mag peaks-out nbins)
  "Finds local magnitude maxima in bins [1, NBINS-2] (strictly > left, >= right,
above 1e-12 * max-mag) and writes their bin indices into PEAKS-OUT.
Returns the number of peaks found."
  (declare (type (simple-array double-float (*)) mag)
           (type (simple-array fixnum (*)) peaks-out)
           (type fixnum nbins)
           (optimize (speed 3) (safety 1)))
  (let ((last (1- nbins))
        (max-m 0.0d0)
        (count 0))
    (declare (type fixnum last count)
             (type double-float max-m))
    (loop for k from 1 below last
          do (let ((m (aref mag k)))
               (when (> m max-m) (setf max-m m))))
    (let ((floor-m (* 1.0d-12 max-m)))
      (declare (type double-float floor-m))
      (when (> max-m 0.0d0)
        (loop for k from 1 below last
              do (let ((m (aref mag k)))
                   (when (and (> m floor-m)
                              (> m (aref mag (1- k)))
                              (>= m (aref mag (1+ k))))
                     (setf (aref peaks-out count) k)
                     (incf count))))))
    count))

;;; Sliding 3-frame analysis cache (O(fft-size) memory, zero redundant FFTs)

(defstruct (%pv-analysis-cache (:constructor %make-pv-analysis-cache))
  (reader nil :read-only t)
  (win-vec nil :read-only t)
  (fft-size 2048 :type fixnum :read-only t)
  (hop 512 :type fixnum :read-only t)
  (nch 1 :type fixnum :read-only t)
  (nbins 1025 :type fixnum :read-only t)
  (mcount 0 :type fixnum :read-only t)
  ;; 3 reusable slots indexed by (mod frame-idx 3)
  (slot-idx (make-array 3 :element-type 'fixnum :initial-element -1) :read-only t)
  (slot-mags nil :read-only t)
  (slot-phases nil :read-only t)
  ;; Scratch buffers for forward FFT
  (buf nil :read-only t)
  (re nil :read-only t)
  (im nil :read-only t))

(defun %new-pv-analysis-cache (sound win-vec fft-size hop)
  (let* ((nch (sound-channels sound))
         (nbins (1+ (floor fft-size 2)))
         (mcount (%stft-frame-count (sound-frames sound) fft-size hop))
         (sm (make-array 3))
         (sp (make-array 3)))
    (dotimes (s 3)
      (setf (aref sm s) (allocate-f64-channels nch nbins)
            (aref sp s) (allocate-f64-channels nch nbins)))
    (%make-pv-analysis-cache
     :reader (%new-audio-window-reader sound fft-size)
     :win-vec win-vec
     :fft-size fft-size
     :hop hop
     :nch nch
     :nbins nbins
     :mcount mcount
     :slot-mags sm
     :slot-phases sp
     :buf (make-array fft-size :element-type 'double-float :initial-element 0.0d0)
     :re (make-array nbins :element-type 'double-float :initial-element 0.0d0)
     :im (make-array nbins :element-type 'double-float :initial-element 0.0d0))))

(defun %pv-get-analysis-frame (cache frame-idx cancel-check)
  "Returns (VALUES MAGS-VEC PHASES-VEC) for analysis FRAME-IDX (clamped to valid range),
computing the forward FFT only if not already in the 3-frame sliding cache."
  (let* ((mcount (%pv-analysis-cache-mcount cache))
         (f (max 0 (min (1- mcount) frame-idx)))
         (slot (mod f 3))
         (idxs (%pv-analysis-cache-slot-idx cache))
         (mags (aref (%pv-analysis-cache-slot-mags cache) slot))
         (phases (aref (%pv-analysis-cache-slot-phases cache) slot)))
    (unless (= (aref idxs slot) f)
      (let* ((fft-size (%pv-analysis-cache-fft-size cache))
             (hop (%pv-analysis-cache-hop cache))
             (nch (%pv-analysis-cache-nch cache))
             (nbins (%pv-analysis-cache-nbins cache))
             (reader (%pv-analysis-cache-reader cache))
             (win-vec (%pv-analysis-cache-win-vec cache))
             (buf (%pv-analysis-cache-buf cache))
             (re (%pv-analysis-cache-re cache))
             (im (%pv-analysis-cache-im cache))
             (start (%stft-frame-start f fft-size hop)))
        (%reader-ensure-range reader start (+ start fft-size) cancel-check)
        (dotimes (c nch)
          (%reader-fill-windowed-frame reader start fft-size win-vec c buf cancel-check)
          (nami-engine/measure:fft-real buf re im)
          (%cartesian->polar re im (aref mags c) (aref phases c) nbins))
        (setf (aref idxs slot) f)))
    (values mags phases)))

;;; Bin-selective attack detection (Röbel-style rising-energy mask)

(defun %pv-mark-rising-attack-bins (prev-j cur-j rising-mask nbins flux-ema mag-ema)
  "Evaluates positive spectral flux between PREV-J and CUR-J.
Returns (VALUES ATTACK-P NEW-FLUX-EMA NEW-MAG-EMA).
When ATTACK-P is true, sets bit K of RISING-MASK to 1 ONLY for bins K whose
magnitude rises significantly (> 1.5x previous and above noise floor), leaving
steady-state bins at 0 so sustained partials under a transient do not click."
  (declare (type (simple-array double-float (*)) prev-j cur-j)
           (type simple-bit-vector rising-mask)
           (type fixnum nbins)
           (type double-float flux-ema mag-ema)
           (optimize (speed 3) (safety 1)))
  (fill rising-mask 0)
  (let ((flux 0.0d0)
        (cur-sum 0.0d0)
        (cur-max 0.0d0)
        (last (1- nbins)))
    (declare (type double-float flux cur-sum cur-max)
             (type fixnum last))
    (loop for k from 1 below last
          do (let* ((c (aref cur-j k))
                    (p (aref prev-j k))
                    (diff (- c p)))
               (incf cur-sum c)
               (when (> c cur-max) (setf cur-max c))
               (when (> diff 0.0d0) (incf flux diff))))
    (let* ((attack-p (and (> flux 1.0d-4)
                          (> flux (* 2.0d0 flux-ema))
                          (> flux (* 0.04d0 (max mag-ema 1.0d-6)))))
           (new-flux-ema (+ (* 0.8d0 flux-ema) (* 0.2d0 flux)))
           (new-mag-ema  (+ (* 0.8d0 mag-ema)  (* 0.2d0 cur-sum))))
      (when attack-p
        (let ((bin-floor (* 1.0d-4 cur-max)))
          (declare (type double-float bin-floor))
          (loop for k from 1 below last
                do (let ((c (aref cur-j k))
                         (p (aref prev-j k)))
                     (when (and (> c bin-floor)
                                (> c (* 1.5d0 p)))
                       (setf (sbit rising-mask k) 1))))))
      (values attack-p new-flux-ema new-mag-ema))))

;;; Phase update helpers (identity locking + un-locked + linked/unlinked stereo)

(defun %pv-step-phases-linked (nch nbins hop-s phase-locking
                               mags-cur ph-k0 omegas prev-syn-ph out-syn-ph
                               joint-mag dom-ch peaks rising-mask attack-p)
  "Advances synthesis phases across all NCH channels jointly (preserving exact
inter-channel phase differences), with optional Laroche-Dolson identity phase
locking and bin-selective attack phase reset."
  (declare (type fixnum nch nbins hop-s)
           (type (simple-array double-float (*)) joint-mag)
           (type (simple-array fixnum (*)) dom-ch peaks)
           (type simple-bit-vector rising-mask))
  (let ((hs (float hop-s 1.0d0))
        (last (1- nbins)))
    ;; DC & Nyquist: preserve analysis sign
    (dotimes (c nch)
      (let ((src (aref ph-k0 c))
            (dst (aref out-syn-ph c)))
        (declare (type (simple-array double-float (*)) src dst))
        (setf (aref dst 0) (aref src 0)
              (aref dst last) (aref src last))))
    ;; Compute joint magnitude & dominant channel per bin
    (loop for k from 1 below last
          do (let ((sum-sq 0.0d0)
                   (best-c 0)
                   (best-m -1.0d0))
               (dotimes (c nch)
                 (let ((m (aref (the (simple-array double-float (*)) (aref mags-cur c)) k)))
                   (incf sum-sq (* m m))
                   (when (> m best-m)
                     (setf best-m m best-c c))))
               (setf (aref joint-mag k) (sqrt sum-sq)
                     (aref dom-ch k) best-c)))
    ;; Apply either identity phase locking or bin-by-bin linked advance
    (if (eq phase-locking :identity)
        (let ((npeaks (%find-spectral-peaks joint-mag peaks nbins)))
          (if (zerop npeaks)
              ;; Silent / flat frame: advance each bin at dominant channel's frequency
              (loop for k from 1 below last
                    do (let* ((dc (aref dom-ch k))
                              (psi-ref (+ (aref (the (simple-array double-float (*)) (aref prev-syn-ph dc)) k)
                                          (* hs (aref (the (simple-array double-float (*)) (aref omegas dc)) k))))
                              (rot (- psi-ref (aref (the (simple-array double-float (*)) (aref ph-k0 dc)) k))))
                         (dotimes (c nch)
                           (let ((src (aref ph-k0 c))
                                 (dst (aref out-syn-ph c)))
                             (declare (type (simple-array double-float (*)) src dst))
                             (setf (aref dst k)
                                   (if (and attack-p (= 1 (sbit rising-mask k)))
                                       (aref src k)
                                       (%princarg (+ (aref src k) rot))))))))
              ;; Identity phase locking over each peak's region of influence
              (dotimes (pi-idx npeaks)
                (let* ((p (aref peaks pi-idx))
                       (lo (if (zerop pi-idx)
                               1
                               (floor (+ (aref peaks (1- pi-idx)) p) 2)))
                       (hi (if (= pi-idx (1- npeaks))
                               last
                               (floor (+ p (aref peaks (1+ pi-idx))) 2)))
                       (dc (aref dom-ch p))
                       (psi-peak (+ (aref (the (simple-array double-float (*)) (aref prev-syn-ph dc)) p)
                                    (* hs (aref (the (simple-array double-float (*)) (aref omegas dc)) p))))
                       (rot (- psi-peak (aref (the (simple-array double-float (*)) (aref ph-k0 dc)) p))))
                  (loop for k from lo below hi
                        do (dotimes (c nch)
                             (let ((src (aref ph-k0 c))
                                   (dst (aref out-syn-ph c)))
                               (declare (type (simple-array double-float (*)) src dst))
                               (setf (aref dst k)
                                     (if (and attack-p (= 1 (sbit rising-mask k)))
                                         (aref src k)
                                         (%princarg (+ (aref src k) rot)))))))))))
        ;; :phase-locking :none — per-bin linked advance (preserves IPD)
        (loop for k from 1 below last
              do (let* ((dc (aref dom-ch k))
                        (psi-ref (+ (aref (the (simple-array double-float (*)) (aref prev-syn-ph dc)) k)
                                    (* hs (aref (the (simple-array double-float (*)) (aref omegas dc)) k))))
                        (rot (- psi-ref (aref (the (simple-array double-float (*)) (aref ph-k0 dc)) k))))
                   (dotimes (c nch)
                     (let ((src (aref ph-k0 c))
                           (dst (aref out-syn-ph c)))
                       (declare (type (simple-array double-float (*)) src dst))
                       (setf (aref dst k)
                             (if (and attack-p (= 1 (sbit rising-mask k)))
                                 (aref src k)
                                 (%princarg (+ (aref src k) rot)))))))))))

(defun %pv-step-phases-single-channel (nbins hop-s phase-locking
                                       mag-cur ph-k0 omega prev-syn-ph out-syn-ph
                                       peaks rising-mask attack-p)
  "Advances synthesis phases for one independent channel."
  (declare (type fixnum nbins hop-s)
           (type (simple-array double-float (*)) mag-cur ph-k0 omega prev-syn-ph out-syn-ph)
           (type (simple-array fixnum (*)) peaks)
           (type simple-bit-vector rising-mask))
  (let ((hs (float hop-s 1.0d0))
        (last (1- nbins)))
    (setf (aref out-syn-ph 0) (aref ph-k0 0)
          (aref out-syn-ph last) (aref ph-k0 last))
    (if (eq phase-locking :identity)
        (let ((npeaks (%find-spectral-peaks mag-cur peaks nbins)))
          (if (zerop npeaks)
              (loop for k from 1 below last
                    do (setf (aref out-syn-ph k)
                             (if (and attack-p (= 1 (sbit rising-mask k)))
                                 (aref ph-k0 k)
                                 (%princarg (+ (aref prev-syn-ph k) (* hs (aref omega k)))))))
              (dotimes (pi-idx npeaks)
                (let* ((p (aref peaks pi-idx))
                       (lo (if (zerop pi-idx)
                               1
                               (floor (+ (aref peaks (1- pi-idx)) p) 2)))
                       (hi (if (= pi-idx (1- npeaks))
                               last
                               (floor (+ p (aref peaks (1+ pi-idx))) 2)))
                       (psi-peak (+ (aref prev-syn-ph p) (* hs (aref omega p))))
                       (rot (- psi-peak (aref ph-k0 p))))
                  (loop for k from lo below hi
                        do (setf (aref out-syn-ph k)
                                 (if (and attack-p (= 1 (sbit rising-mask k)))
                                     (aref ph-k0 k)
                                     (%princarg (+ (aref ph-k0 k) rot)))))))))
        (loop for k from 1 below last
              do (setf (aref out-syn-ph k)
                       (if (and attack-p (= 1 (sbit rising-mask k)))
                           (aref ph-k0 k)
                           (%princarg (+ (aref prev-syn-ph k) (* hs (aref omega k))))))))))

;;; Streaming Phase Vocoder Time-Stretcher

(defun %pv-stretch-sound (sound out-frames fft-size hop window
                          phase-locking transient-reset channel-link
                          &optional cancel-check)
  "Streams SOUND through the phase-tracking phase vocoder, returning a vector of
NCH f64 channel arrays of length OUT-FRAMES. Working memory is O(fft-size + chunk)."
  (let* ((nch (sound-channels sound))
         (in-frames (sound-frames sound))
         (out (allocate-f64-channels nch out-frames)))
    (when (or (zerop nch) (zerop in-frames) (zerop out-frames))
      (%report-progress 1.0d0)
      (return-from %pv-stretch-sound out))
    (%ensure-harness-loaded :if-missing :error)
    (multiple-value-bind (win-vec denom-period)
        (%validate-wola-window-and-hop window fft-size hop)
      (let* ((nbins (1+ (floor fft-size 2)))
             (m-in (%stft-frame-count in-frames fft-size hop))
             (m-out (%stft-frame-count out-frames fft-size hop))
             (ratio (/ (float out-frames 1.0d0) (float in-frames 1.0d0)))
             (cache (%new-pv-analysis-cache sound win-vec fft-size hop))
             (mags-cur (allocate-f64-channels nch nbins))
             (omegas (allocate-f64-channels nch nbins))
             (prev-syn-ph (allocate-f64-channels nch nbins))
             (cur-syn-ph (allocate-f64-channels nch nbins))
             (re (make-array nbins :element-type 'double-float :initial-element 0.0d0))
             (im (make-array nbins :element-type 'double-float :initial-element 0.0d0))
             (syn (make-array fft-size :element-type 'double-float :initial-element 0.0d0))
             (joint-mag (make-array nbins :element-type 'double-float :initial-element 0.0d0))
             (prev-j-arr (make-array nbins :element-type 'double-float :initial-element 0.0d0))
             (cur-j-arr (make-array nbins :element-type 'double-float :initial-element 0.0d0))
             (dom-ch (make-array nbins :element-type 'fixnum :initial-element 0))
             (peaks (make-array nbins :element-type 'fixnum :initial-element 0))
             (rising-mask (make-array nbins :element-type 'bit :initial-element 0))
             (linked-p (and channel-link (> nch 1)))
             (flux-ema (make-array nch :element-type 'double-float :initial-element 0.0d0))
             (mag-ema  (make-array nch :element-type 'double-float :initial-element 0.0d0))
             (last-flux-k0 -1)
             (m-out-f (float (max 1 m-out) 1.0d0))
             (ha-f (float hop 1.0d0))
             (half-n (* 0.5d0 (float fft-size 1.0d0)))
             (init-r (mod (- fft-size hop) hop)))
        (declare (type (simple-array double-float (*)) win-vec denom-period re im syn
                       joint-mag prev-j-arr cur-j-arr flux-ema mag-ema)
                 (type double-float ratio m-out-f ha-f half-n)
                 (type fixnum nbins m-in m-out init-r))
        (dotimes (m m-out)
          (%check-cancel cancel-check)
          (when (zerop (logand m 3))
            (%report-progress (* 0.95d0 (/ (float m 1.0d0) m-out-f))))
          ;; Map output frame center to continuous input frame index u_m
          (let* ((u-raw (/ (+ (* (float m 1.0d0) ha-f)
                              (* (- ha-f half-n) (- 1.0d0 ratio)))
                           (* ratio ha-f)))
                 (u (max 0.0d0 (min (float (1- m-in) 1.0d0) u-raw)))
                 (k0 (floor u))
                 (k1 (min (1- m-in) (1+ k0)))
                 (frac (- u (float k0 1.0d0))))
            (multiple-value-bind (m0 p0) (%pv-get-analysis-frame cache k0 cancel-check)
              (multiple-value-bind (m1 p1) (%pv-get-analysis-frame cache k1 cancel-check)
                ;; 1. Interpolate magnitudes & compute unwrapped instantaneous frequencies
                (dotimes (c nch)
                  (let ((mc (aref mags-cur c))
                        (a0 (aref m0 c))
                        (a1 (aref m1 c))
                        (om (aref omegas c)))
                    (declare (type (simple-array double-float (*)) mc a0 a1 om))
                    (if (= k0 k1)
                        (progn
                          (replace mc a0)
                          (let ((bin-step (/ #.(* 2.0d0 pi) (float fft-size 1.0d0))))
                            (dotimes (k nbins)
                              (setf (aref om k) (* bin-step (float k 1.0d0))))))
                        (let ((inv-f (- 1.0d0 frac)))
                          (dotimes (k nbins)
                            (setf (aref mc k) (+ (* inv-f (aref a0 k)) (* frac (aref a1 k)))))
                          (%instantaneous-freqs (aref p0 c) (aref p1 c) om fft-size hop nbins)))))
                ;; 2. Advance synthesis phases (with optional identity locking & bin-selective attack reset)
                (if (zerop m)
                    (dotimes (c nch)
                      (replace (aref cur-syn-ph c) (aref p0 c))
                      (%sanitize-dc-nyquist-polar (aref mags-cur c) (aref cur-syn-ph c) nbins))
                    (let ((new-k0-p (and transient-reset (> k0 0) (> k0 last-flux-k0))))
                      (when new-k0-p
                        (setf last-flux-k0 k0))
                      (if linked-p
                          (let ((attack-p nil))
                            (when new-k0-p
                              (multiple-value-bind (m-prev p-prev)
                                  (%pv-get-analysis-frame cache (1- k0) cancel-check)
                                (declare (ignore p-prev))
                                (dotimes (k nbins)
                                  (let ((sp 0.0d0) (sc 0.0d0))
                                    (dotimes (c nch)
                                      (let ((vp (aref (the (simple-array double-float (*)) (aref m-prev c)) k))
                                            (vc (aref (the (simple-array double-float (*)) (aref m0 c)) k)))
                                        (incf sp (* vp vp))
                                        (incf sc (* vc vc))))
                                    (setf (aref prev-j-arr k) (sqrt sp)
                                          (aref cur-j-arr k) (sqrt sc))))
                                (multiple-value-bind (atk nf nm)
                                    (%pv-mark-rising-attack-bins prev-j-arr cur-j-arr rising-mask nbins
                                                                 (aref flux-ema 0) (aref mag-ema 0))
                                  (setf attack-p atk
                                        (aref flux-ema 0) nf
                                        (aref mag-ema 0) nm))))
                            (%pv-step-phases-linked nch nbins hop phase-locking
                                                    mags-cur p0 omegas prev-syn-ph cur-syn-ph
                                                    joint-mag dom-ch peaks rising-mask attack-p))
                          ;; Independent per-channel stepping
                          (let ((m-prev (when new-k0-p
                                          (nth-value 0 (%pv-get-analysis-frame cache (1- k0) cancel-check)))))
                            (dotimes (c nch)
                              (let ((attack-p nil))
                                (when new-k0-p
                                  (multiple-value-bind (atk nf nm)
                                      (%pv-mark-rising-attack-bins (aref m-prev c) (aref m0 c)
                                                                   rising-mask nbins
                                                                   (aref flux-ema c) (aref mag-ema c))
                                    (setf attack-p atk
                                          (aref flux-ema c) nf
                                          (aref mag-ema c) nm)))
                                (%pv-step-phases-single-channel nbins hop phase-locking
                                                                (aref mags-cur c) (aref p0 c) (aref omegas c)
                                                                (aref prev-syn-ph c) (aref cur-syn-ph c)
                                                                peaks rising-mask attack-p)))))))
                ;; Copy cur-syn-ph -> prev-syn-ph for next synthesis frame
                (dotimes (c nch)
                  (replace (aref prev-syn-ph c) (aref cur-syn-ph c)))
                ;; 3. IFFT + symmetric WOLA synthesis into OUT (with DC/Nyquist im=0)
                (let* ((start (%stft-frame-start m fft-size hop))
                       (lo (max 0 (- start)))
                       (hi (min fft-size (- out-frames start))))
                  (when (< lo hi)
                    (dotimes (c nch)
                      (%polar->cartesian (aref mags-cur c) (aref cur-syn-ph c) re im nbins)
                      (nami-engine/measure:ifft-real re im syn)
                      (let ((dst (aref out c)))
                        (declare (type (simple-array double-float (*)) dst))
                        (loop for k from lo below hi
                              for idx = (+ start k)
                              do (incf (aref dst idx) (* (aref syn k) (aref win-vec k))))))))))))
        ;; 4. Exact periodic WOLA denominator normalisation
        (dotimes (c nch)
          (%check-cancel cancel-check)
          (let ((dst (aref out c))
                (r init-r))
            (declare (type (simple-array double-float (*)) dst)
                     (type fixnum r))
            (dotimes (n out-frames)
              (setf (aref dst n) (/ (aref dst n) (aref denom-period r)))
              (incf r)
              (when (= r hop) (setf r 0)))))
        (%report-progress 1.0d0)
        out))))
