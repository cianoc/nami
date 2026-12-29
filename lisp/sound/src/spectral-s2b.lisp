(in-package #:nami-sound)

;;;; Single-sound spectral operations (S2b):
;;;; - FILTER-SPECTRUM (Task 3)
;;;; - GATE-SPECTRUM   (Task 4)
;;;;
;;;; Implemented cleanly from scratch under GPL-3.0-or-later. All operations
;;;; accept either a SOUND (returning a lazy SOUND with :REGION and :CROSSFADE)
;;;; or a SPECTRAL (returning a lazy SPECTRAL for zero-round-trip chains),
;;;; preserve immutability, enforce DC/Nyquist zero-imaginary invariants, and
;;;; stream piece-by-piece (:LOCAL via :FRAME-FN) whenever no earlier frames
;;;; are required.

;;; Shared helpers for stateless S2b spectral ops

(defun %analyse-single-frame (parent channel frame-idx dst-mag dst-phase x-buf re im)
  "Computes one STFT frame (FRAME-IDX, CHANNEL) of an :ANALYSE SPECTRAL parent
directly from its source sound into DST-MAG and DST-PHASE using caller-provided
scratch buffers X-BUF (length FFT-SIZE) and RE/IM (length NBINS)."
  (declare (type (simple-array double-float (*)) dst-mag dst-phase x-buf re im)
           (type fixnum channel frame-idx))
  (multiple-value-bind (win-vec denom-ignored) (%ensure-spectral-window parent)
    (declare (ignore denom-ignored))
    (let* ((src-sound (spectral-source-sound parent))
           (fft-size (spectral-fft-size parent))
           (hop (spectral-hop parent))
           (nbins (spectral-bin-count parent))
           (start (%stft-frame-start frame-idx fft-size hop))
           (total (sound-frames src-sound))
           (a (max 0 start))
           (b (min total (+ start fft-size)))
           (pulled (when (< a b) (pull-frames src-sound a b))))
      (fill x-buf 0.0d0)
      (when pulled
        (let ((src-ch (aref pulled channel))
              (lo (- a start))
              (hi (- b start)))
          (declare (type (simple-array double-float (*)) src-ch win-vec)
                   (type fixnum lo hi))
          (loop for k from lo below hi
                for si from 0
                do (setf (aref x-buf k) (* (aref src-ch si) (aref win-vec k))))))
      (nami-engine/measure:fft-real x-buf re im)
      (%cartesian->polar re im dst-mag dst-phase nbins))))

(defun %finite-real-p (val)
  "Returns T iff VAL is a finite REAL (not NaN or +-Inf)."
  (and (realp val)
       (let ((d (float val 1.0d0)))
         (not (or (sb-ext:float-nan-p d) (sb-ext:float-infinity-p d))))))

(defun %check-finite-real (val who context)
  "Validates that VAL is a finite real number and returns it as DOUBLE-FLOAT;
signals SOUND-ERROR on non-reals, NaN, or +-Inf."
  (unless (realp val)
    (error 'sound-error
           :message (format nil "~A: ~A must be a real number, got ~S." who context val)))
  (let ((d (float val 1.0d0)))
    (when (or (sb-ext:float-nan-p d) (sb-ext:float-infinity-p d))
      (error 'sound-error
             :message (format nil "~A: ~A must be finite, got ~S." who context val)))
    d))

;;; ============================================================================
;;; FILTER-SPECTRUM (S2b Task 3)
;;; ============================================================================

(defun %filter-convert-gain (val unit who)
  "Converts a single raw gain VAL in UNIT (:LINEAR or :DB) to a non-negative
finite linear DOUBLE-FLOAT multiplier. In :DB mode, values <= -120 dB map to
0.0d0. Signals SOUND-ERROR on non-real, NaN, +-Inf, overflow, or negative
linear gain."
  (let ((d (%check-finite-real val who "filter gain")))
    (ecase unit
      (:linear
       (when (< d 0.0d0)
         (error 'sound-error
                :message (format nil "~A: linear gain must be >= 0, got ~S." who val)))
       d)
      (:db
       (cond
         ((<= d -120.0d0) 0.0d0)
         ((> d 3000.0d0)
          (error 'sound-error
                 :message (format nil "~A: dB gain ~S overflows double-float." who val)))
         (t
          (let ((g (expt 10.0d0 (/ d 20.0d0))))
            (when (or (sb-ext:float-nan-p g) (sb-ext:float-infinity-p g))
              (error 'sound-error
                     :message (format nil "~A: dB gain ~S overflows double-float." who val)))
            g)))))))

(defun %filter-parse-breakpoints (shape unit who)
  "Validates breakpoint list SHAPE = '((freq gain) ...) and returns
(VALUES FREQ-VEC GAIN-VEC) of DOUBLE-FLOAT arrays (gains still in raw UNIT so
dB/octave interpolation stays exact before converting to linear)."
  (unless (and (consp shape) (null (cdr (last shape))))
    (error 'sound-error
           :message (format nil "~A: breakpoint SHAPE must be a non-empty proper list of (FREQ GAIN) pairs, got ~S."
                            who shape)))
  (let* ((n (length shape))
         (freqs (make-array n :element-type 'double-float))
         (gains (make-array n :element-type 'double-float))
         (prev-f -1.0d0))
    (loop for pt in shape
          for i from 0
          do (unless (and (consp pt) (consp (cdr pt)) (null (cddr pt)))
               (error 'sound-error
                      :message (format nil "~A: breakpoint ~S must be a 2-element list (FREQ GAIN)."
                                       who pt)))
             (let ((f (%check-finite-real (first pt) who "breakpoint frequency"))
                   (g (%check-finite-real (second pt) who "breakpoint gain")))
               (when (< f 0.0d0)
                 (error 'sound-error
                        :message (format nil "~A: breakpoint frequency must be >= 0 Hz, got ~S." who f)))
               (when (and (> i 0) (< f prev-f))
                 (error 'sound-error
                        :message (format nil "~A: breakpoint frequencies must be non-decreasing (~A followed by ~A)."
                                         who prev-f f)))
               ;; Validate raw gain in unit eagerly (checks negative linear & dB overflow)
               (%filter-convert-gain g unit who)
               (setf (aref freqs i) f
                     (aref gains i) g
                     prev-f f)))
    (values freqs gains)))

(defun %filter-eval-breakpoints (freqs gains f interp)
  "Evaluates piecewise breakpoints (FREQS, GAINS) at frequency F (Hz) using
INTERP (:LOG or :LINEAR), clamping flat outside [FREQS[0], FREQS[n-1]]."
  (declare (type (simple-array double-float (*)) freqs gains)
           (type double-float f))
  (let ((n (length freqs)))
    (cond
      ((or (= n 1) (<= f (aref freqs 0))) (aref gains 0))
      ((>= f (aref freqs (1- n))) (aref gains (1- n)))
      (t
       ;; Binary search for largest i with freqs[i] <= f
       (let ((lo 0) (hi (- n 2)))
         (loop while (< lo hi)
               do (let ((mid (ash (+ lo hi 1) -1)))
                    (if (<= (aref freqs mid) f)
                        (setf lo mid)
                        (setf hi (1- mid)))))
         (let ((f0 (aref freqs lo))
               (f1 (aref freqs (1+ lo)))
               (g0 (aref gains lo))
               (g1 (aref gains (1+ lo))))
           (if (= f0 f1)
               g1
               (let ((u (if (and (eq interp :log) (> f0 0.0d0) (> f1 0.0d0))
                            (/ (log (/ f f0)) (log (/ f1 f0)))
                            (/ (- f f0) (- f1 f0)))))
                 (+ g0 (* u (- g1 g0)))))))))))

(defun %filter-build-static-table (shape nbins sr fft-size unit interp who)
  "Validates static SHAPE (breakpoints, ENVELOPE in Hz, or 1-arg function) and
precomputes the (SIMPLE-ARRAY DOUBLE-FLOAT (NBINS)) linear gain table."
  (let ((table (make-array nbins :element-type 'double-float :initial-element 0.0d0))
        (df (/ (float sr 1.0d0) (float fft-size 1.0d0))))
    (cond
      ((envelope-p shape)
       ;; Validate all breakpoint levels eagerly too
       (let ((lvs (envelope-levels shape)))
         (dotimes (i (length lvs))
           (%filter-convert-gain (aref lvs i) unit who)))
       (dotimes (k nbins table)
         (let* ((fk (* (float k 1.0d0) df))
                (raw (envelope-at shape fk)))
           (setf (aref table k) (%filter-convert-gain raw unit who)))))
      ((functionp shape)
       (dotimes (k nbins table)
         (let* ((fk (* (float k 1.0d0) df))
                (raw (funcall shape fk)))
           (setf (aref table k) (%filter-convert-gain raw unit who)))))
      ((consp shape)
       (multiple-value-bind (freqs gains) (%filter-parse-breakpoints shape unit who)
         (dotimes (k nbins table)
           (let* ((fk (* (float k 1.0d0) df))
                  (raw (%filter-eval-breakpoints freqs gains fk interp)))
             (setf (aref table k) (%filter-convert-gain raw unit who))))))
      (t
       (error 'sound-error
              :message (format nil "~A: SHAPE must be a breakpoint list, an ENVELOPE (in Hz), or a function, got ~S."
                               who shape))))))

(defun %filter-apply-gains (in-mag in-phase dst-mag dst-phase gains nbins)
  "Applies non-negative real linear gains GAINS to (IN-MAG, IN-PHASE) into
(DST-MAG, DST-PHASE), preserving phase (zero-phase) and DC/Nyquist invariants."
  (declare (type (simple-array double-float (*)) in-mag in-phase dst-mag dst-phase gains)
           (type fixnum nbins))
  (dotimes (k nbins)
    (setf (aref dst-mag k) (* (aref in-mag k) (aref gains k))
          (aref dst-phase k) (aref in-phase k)))
  (%sanitize-dc-nyquist-polar dst-mag dst-phase nbins))

(defun %filter-fill-tv-gains (fn frame-idx fft-size hop sr dur nbins unit dst-gains)
  "Evaluates time-varying 2-arg filter function (FN FREQ-HZ TIME-SEC) for
FRAME-IDX across all NBINS into DST-GAINS."
  (declare (type (simple-array double-float (*)) dst-gains)
           (type fixnum frame-idx fft-size hop sr nbins)
           (type double-float dur))
  (let* ((start (%stft-frame-start frame-idx fft-size hop))
         (center-sec (/ (+ (float start 1.0d0) (* 0.5d0 (float fft-size 1.0d0)))
                        (float sr 1.0d0)))
         (t-sec (max 0.0d0 (min dur center-sec)))
         (df (/ (float sr 1.0d0) (float fft-size 1.0d0))))
    (dotimes (k nbins dst-gains)
      (let* ((fk (* (float k 1.0d0) df))
             (raw (funcall fn fk t-sec)))
        (setf (aref dst-gains k)
              (%filter-convert-gain raw unit "filter-spectrum"))))))

(defun %make-filtered-spectral (parent shape unit interp time-varying)
  (let* ((nch (spectral-channels parent))
         (nbins (spectral-bin-count parent))
         (fft-size (spectral-fft-size parent))
         (hop (spectral-hop parent))
         (sr (spectral-rate parent))
         (out-frames (spectral-audio-frames parent))
         (mcount (spectral-frame-count parent))
         (dur (/ (float out-frames 1.0d0) (float sr 1.0d0)))
         (static-gains (unless time-varying
                         (%filter-build-static-table shape nbins sr fft-size unit interp "filter-spectrum")))
         (analyse-p (eq (spectral-stream-kind parent) :analyse))
         (parent-frame-fn (spectral-frame-fn parent))
         (stateless-p (or analyse-p parent-frame-fn))
         (src-sound (spectral-source-sound parent))
         (op-desc (list :filter-spectrum
                        (cond ((envelope-p shape) :envelope)
                              ((functionp shape) (if time-varying :fn-time-varying :fn))
                              (t shape))
                        :unit unit :interp interp)))
    (%make-spectral
     :source-sound src-sound
     :parent parent
     :operation op-desc
     :rate sr
     :channels nch
     :audio-frames out-frames
     :fft-size fft-size
     :hop hop
     :window (spectral-window parent)
     :frame-count mcount
     :bin-count nbins
     :format (spectral-format parent)
     ;; In-place spectral filter preserves upstream map-kind (:identity or :synthetic)
     :map-kind (spectral-map-kind parent)
     :stream-kind :filter
     :stream-maker
     (lambda (cancel-check)
       (let ((up (%make-spectral-stream parent cancel-check))
             (in-m (allocate-f64-channels nch nbins))
             (in-p (allocate-f64-channels nch nbins))
             (tv-gains (when time-varying
                         (make-array nbins :element-type 'double-float :initial-element 0.0d0))))
         (lambda (frame-idx out-mags out-phases)
           (funcall up frame-idx in-m in-p)
           (let ((g (if time-varying
                        (%filter-fill-tv-gains shape frame-idx fft-size hop sr dur nbins unit tv-gains)
                        static-gains)))
             (dotimes (c nch)
               (%filter-apply-gains (aref in-m c) (aref in-p c)
                                    (aref out-mags c) (aref out-phases c)
                                    g nbins))))))
     ;; Stateless piece-by-piece frame-fn whenever upstream needs no earlier frames
     ;; (:analyse, :freeze, :shift, or another :filter), so RESYNTHESISE runs as :LOCAL!
     :frame-fn
     (when stateless-p
       (lambda (channel frame-idx dst-mag dst-phase)
         (let ((tmp-m (make-array nbins :element-type 'double-float :initial-element 0.0d0))
               (tmp-p (make-array nbins :element-type 'double-float :initial-element 0.0d0))
               (g (if time-varying
                      (%filter-fill-tv-gains shape frame-idx fft-size hop sr dur nbins unit
                                             (make-array nbins :element-type 'double-float))
                      static-gains)))
           (if parent-frame-fn
               (funcall parent-frame-fn channel frame-idx tmp-m tmp-p)
               (let ((x-buf (make-array fft-size :element-type 'double-float :initial-element 0.0d0))
                     (re (make-array nbins :element-type 'double-float :initial-element 0.0d0))
                     (im (make-array nbins :element-type 'double-float :initial-element 0.0d0)))
                 (%analyse-single-frame parent channel frame-idx tmp-m tmp-p x-buf re im)))
           (%filter-apply-gains tmp-m tmp-p dst-mag dst-phase g nbins))))
     :window-vec (spectral-window-vec parent)
     :wola-denom-period (spectral-wola-denom-period parent))))

(defun filter-spectrum (input shape &key (unit :linear)
                                         (interp :log)
                                         (time-varying nil)
                                         (fft-size nil fft-size-p)
                                         (hop nil hop-p)
                                         (window :hann window-p)
                                         region (crossfade *default-crossfade*))
  "Shapes the magnitude spectrum of INPUT by a zero-phase frequency response
SHAPE while leaving phases untouched (preserving stereo imaging).

SHAPE may be given in three forms:
- A non-empty breakpoint list '((FREQ GAIN) ...) with non-decreasing
  frequencies in Hz (clamped flat outside the endpoints). :INTERP :LOG
  (default) interpolates along log-frequency (falling back to linear on
  segments starting at 0 Hz, giving exact dB/octave slopes in :UNIT :DB);
  :INTERP :LINEAR interpolates linearly in Hz.
- A NAMI-SOUND:ENVELOPE whose x-axis is frequency in Hz directly (evaluated
  via ENVELOPE-AT at each bin frequency).
- A function of (FREQ-HZ) returning the gain at FREQ-HZ, or with
  :TIME-VARYING T a function of (FREQ-HZ TIME-SEC) evaluated per STFT frame
  at the frame-centre time in seconds (within the sound or :REGION).

:UNIT is :LINEAR (default; gains must be finite and >= 0) or :DB (finite
decibels; <= -120 dB maps to 0.0). Non-finite gains (NaN/Inf) or negative
linear gains signal SOUND-ERROR.

When INPUT is a SOUND, :FFT-SIZE defaults to the power of two nearest 43 ms
(1024 at 22.05 kHz, 2048 at 44.1/48 kHz, 4096 at 96 kHz) with :HOP FFT-SIZE/4,
giving ~23 Hz bin spacing at 48 kHz while keeping circular time spread modest.
Steep edges spread hits symmetrically (pre- and post-ringing) across the STFT
frame and can wrap around the frame boundary. At the default 43 ms size
(2048 at 48 kHz), transitions at least ~200 Hz wide (about 8-10 bins; roughly
<= 48 dB/oct above 2 kHz or <= 24 dB/oct around 500 Hz) keep circular
wrap-around below -60 dB and -40 dB pre-ringing under ~4 ms. Brick-wall steps
spread to +-21 ms at -60 dB (-50 dB wrap-around) and narrow < 100 Hz notches
or bandpasses wrap across the frame (-17 to -29 dB); use a larger :FFT-SIZE or
wider transitions on percussive material.

Polymorphic: accepts a SOUND (returning a lazy piece-by-piece :LOCAL SOUND,
optionally scoped by :REGION with :CROSSFADE) or a SPECTRAL (returning a lazy
SPECTRAL; :REGION, :FFT-SIZE, :HOP, and :WINDOW signal SOUND-ERROR on SPECTRAL
input). Regions, marks, labels, and loops stay in place (or remain dropped if
upstream was synthetic). PCM exactness is dropped.

Examples (engine):
(let* ((s (make-sound-from-arrays #(0.5d0 -0.5d0 0.25d0 -0.25d0) :sample-rate 48000 :format :f64))
       (f (filter-spectrum s '((0 1.0) (24000 1.0)) :fft-size 64 :hop 16)))
  (list (soundp f) (sound-frames f)))
=> (T 4)"
  (unless (member unit '(:linear :db))
    (error 'sound-error
           :message (format nil "filter-spectrum: :UNIT must be :LINEAR or :DB, got ~S." unit)))
  (unless (member interp '(:log :linear))
    (error 'sound-error
           :message (format nil "filter-spectrum: :INTERP must be :LOG or :LINEAR, got ~S." interp)))
  (when (and time-varying (not (functionp shape)))
    (error 'sound-error
           :message (format nil "filter-spectrum: :TIME-VARYING T requires a 2-arg function SHAPE, got ~S." shape)))
  (when (and (soundp input) region)
    (let* ((eff-size (if fft-size-p fft-size (%default-pv-fft-size (sound-rate input) 43.0d0)))
           (eff-hop (or hop (if (and (integerp eff-size) (>= eff-size 4))
                                (floor eff-size 4)
                                (max 1 (if (integerp eff-size) (floor eff-size 2) 1))))))
      (%validate-fft-size-and-hop eff-size eff-hop "filter-spectrum")
      (%validate-window-spec window)
      ;; Validate static shape eagerly before region splicing
      (unless time-varying
        (%filter-build-static-table shape (1+ (floor eff-size 2)) (sound-rate input) eff-size
                                    unit interp "filter-spectrum"))
      (return-from filter-spectrum
        (apply-to-region
         input region
         (lambda (sub)
           (filter-spectrum sub shape
                            :unit unit
                            :interp interp
                            :time-varying time-varying
                            :fft-size eff-size
                            :hop eff-hop
                            :window window))
         :crossfade crossfade))))
  (multiple-value-bind (parent return-sound-p)
      (%resolve-spectral-input input "filter-spectrum"
                               fft-size fft-size-p hop hop-p window window-p region
                               :default-by-time t :default-ms 43.0d0)
    (let ((filtered (%make-filtered-spectral parent shape unit interp time-varying)))
      (if return-sound-p
          (resynthesise filtered)
          filtered))))

;;; ============================================================================
;;; GATE-SPECTRUM (S2b Task 4)
;;; ============================================================================

(defun %validate-gate-options (threshold mode floor knee release freq-smooth)
  "Validates GATE-SPECTRUM parameters eagerly, signalling SOUND-ERROR on invalid input."
  (unless (and (%finite-real-p threshold)
               (<= -1000.0d0 (float threshold 1.0d0) 1000.0d0))
    (error 'sound-error
           :message (format nil "gate-spectrum: THRESHOLD must be a finite real in [-1000, 1000] dB, got ~S."
                            threshold)))
  (unless (member mode '(:db :relative))
    (error 'sound-error
           :message (format nil "gate-spectrum: :MODE must be :DB or :RELATIVE, got ~S." mode)))
  (unless (and (%finite-real-p floor)
               (<= -1000.0d0 (float floor 1.0d0) 0.0d0))
    (error 'sound-error
           :message (format nil "gate-spectrum: :FLOOR must be a finite real in [-1000, 0] dB, got ~S."
                            floor)))
  (unless (and (%finite-real-p knee)
               (<= 0.0d0 (float knee 1.0d0) 1000.0d0))
    (error 'sound-error
           :message (format nil "gate-spectrum: :KNEE must be a finite real in [0, 1000] dB, got ~S."
                            knee)))
  (unless (and (%finite-real-p release) (>= (float release 1.0d0) 0.0d0))
    (error 'sound-error
           :message (format nil "gate-spectrum: :RELEASE must be a finite real >= 0 seconds, got ~S."
                            release)))
  (unless (and (integerp freq-smooth) (>= freq-smooth 0))
    (error 'sound-error
           :message (format nil "gate-spectrum: :FREQ-SMOOTH must be a non-negative integer, got ~S."
                            freq-smooth))))

(declaim (inline %gate-eval-gain-db))
(defun %gate-eval-gain-db (lvl-db thr-db floor-db knee-db)
  "C1-smooth spectral downward-expander/gate gain in dB:
- FLOOR-DB >= 0: unity (0.0 dB).
- KNEE-DB = 0: hard gate (0.0 dB for LVL-DB >= THR-DB, FLOOR-DB below).
- KNEE-DB > 0: C1 quadratic soft knee across [THR - K/2, THR + K/2] joining
  0.0 dB above THR + K/2 to downward expansion slope S = 24 / K dB/dB below
  THR - K/2 (4 dB/dB at default K = 6 dB, exact -3.0 dB at LVL-DB = THR-DB),
  clamped at FLOOR-DB."
  (declare (type double-float lvl-db thr-db floor-db knee-db))
  (cond
    ((>= floor-db 0.0d0) 0.0d0)
    ((<= knee-db 1.0d-9) (if (>= lvl-db thr-db) 0.0d0 floor-db))
    (t
     (let* ((half-k (* 0.5d0 knee-db))
            (lo (- thr-db half-k))
            (hi (+ thr-db half-k))
            (slope (/ 24.0d0 knee-db)))
       (cond
         ((>= lvl-db hi) 0.0d0)
         ((<= lvl-db lo) (max floor-db (* slope (- lvl-db thr-db))))
         (t
          (let ((d (- hi lvl-db)))
            (max floor-db (- (/ (* slope d d) (* 2.0d0 knee-db)))))))))))

(defun %gate-smooth-power-1d (src dst nbins rad)
  "Triangular-weighted 1D power smoothing across +-RAD bins (clamped at [0, NBINS-1])."
  (declare (type (simple-array double-float (*)) src dst)
           (type fixnum nbins rad))
  (if (<= rad 0)
      (replace dst src)
      (let ((eff-rad (min rad (1- nbins))))
        (declare (type fixnum eff-rad))
        (dotimes (k nbins)
          (let ((acc 0.0d0)
                (ws 0.0d0)
                (lo (max 0 (- k eff-rad)))
                (hi (min (1- nbins) (+ k eff-rad))))
            (declare (type double-float acc ws)
                     (type fixnum lo hi))
            (loop for j from lo to hi
                  for w = (float (- (1+ eff-rad) (abs (- j k))) 1.0d0)
                  do (incf acc (* w (aref src j)))
                     (incf ws w))
            (setf (aref dst k) (/ acc ws)))))))

(defun %gate-step-frame! (in-mags in-phases out-mags out-phases
                          g-state p-state det-pow sm-pow
                          nch nbins inv-wsum scale-int
                          thr-db mode floor-db g-floor knee-db a-rel a-det
                          freq-smooth linked-p)
  "Advances spectral gate state (G-STATE, P-STATE) by one STFT frame from IN-MAGS
(coherent window-gain calibrated via INV-WSUM and SCALE-INT = 2*INV-WSUM).
When A-DET > 0, steadies detector power via a 45 ms EMA near/below threshold to
prevent stray noise peaks from ringing while blending smoothly to instantaneous
power over [THR .. THR + 4 dB] so hits and onsets open immediately. Exponential
linear-gain release (A-REL) smooths closing tails. When OUT-MAGS and OUT-PHASES
are non-NIL, writes gated magnitudes with untouched phases and DC/Nyquist real
invariant."
  (declare (type simple-vector in-mags g-state p-state)
           (type (simple-array double-float (*)) det-pow sm-pow)
           (type fixnum nch nbins freq-smooth)
           (type double-float inv-wsum scale-int thr-db floor-db g-floor knee-db a-rel a-det))
  (let ((slots (if linked-p 1 nch))
        (last-bin (1- nbins))
        (one-m-rel (- 1.0d0 a-rel))
        (one-m-det (- 1.0d0 a-det)))
    (declare (type fixnum slots last-bin)
             (type double-float one-m-rel one-m-det))
    (dotimes (s slots)
      ;; 1. Coherent window-gain calibrated detector power (max across channels when linked
      ;;    so hard-panned mono in stereo reads the exact same dBFS level as mono).
      (if linked-p
          (progn
            (let ((p0 0.0d0)
                  (pn 0.0d0))
              (declare (type double-float p0 pn))
              (dotimes (c nch)
                (let* ((mc (the (simple-array double-float (*)) (aref in-mags c)))
                       (a0 (* (aref mc 0) inv-wsum))
                       (an (* (aref mc last-bin) inv-wsum))
                       (q0 (* a0 a0))
                       (qn (* an an)))
                  (when (> q0 p0) (setf p0 q0))
                  (when (> qn pn) (setf pn qn))))
              (setf (aref det-pow 0) p0
                    (aref det-pow last-bin) pn))
            (loop for k from 1 below last-bin
                  do (let ((pk 0.0d0))
                       (declare (type double-float pk))
                       (dotimes (c nch)
                         (let* ((mc (the (simple-array double-float (*)) (aref in-mags c)))
                                (a (* (aref mc k) scale-int))
                                (q (* a a)))
                           (when (> q pk) (setf pk q))))
                       (setf (aref det-pow k) pk))))
          (let ((mc (the (simple-array double-float (*)) (aref in-mags s))))
            (let ((a0 (* (aref mc 0) inv-wsum))
                  (an (* (aref mc last-bin) inv-wsum)))
              (setf (aref det-pow 0) (* a0 a0)
                    (aref det-pow last-bin) (* an an)))
            (loop for k from 1 below last-bin
                  do (let ((a (* (aref mc k) scale-int)))
                       (setf (aref det-pow k) (* a a))))))
      ;; 2. Frequency smoothing on detector power
      (%gate-smooth-power-1d det-pow sm-pow nbins freq-smooth)
      ;; 3. Threshold (absolute dBFS or relative to frame peak), steadied detector near
      ;;    threshold with instant fast-open well above threshold, & exponential release
      (let ((eff-thr thr-db)
            (silent-rel-p nil))
        (declare (type double-float eff-thr))
        (when (eq mode :relative)
          (let ((pk 0.0d0))
            (declare (type double-float pk))
            (dotimes (k nbins)
              (let ((v (aref sm-pow k)))
                (when (> v pk) (setf pk v))))
            (if (<= pk 1.0d-28)
                (setf silent-rel-p t)
                (setf eff-thr (+ (* 10.0d0 (log pk 10.0d0)) thr-db)))))
        (let ((st (the (simple-array double-float (*)) (aref g-state s)))
              (ps (the (simple-array double-float (*)) (aref p-state s))))
          (dotimes (k nbins)
            (let* ((p-inst (aref sm-pow k))
                   (tg (if silent-rel-p
                           (progn
                             (when (> a-det 0.0d0)
                               (setf (aref ps k) (* a-det (aref ps k))))
                             g-floor)
                           (let* ((lvl-inst (if (> p-inst 1.0d-30)
                                                (* 10.0d0 (log p-inst 10.0d0))
                                                -300.0d0))
                                  (p-eff (if (> a-det 0.0d0)
                                             (let* ((wf (%smoothstep (* 0.25d0 (- lvl-inst eff-thr))))
                                                    (np (+ (* a-det (aref ps k)) (* one-m-det p-inst)))
                                                    (pe (+ (* (- 1.0d0 wf) np) (* wf p-inst))))
                                               (setf (aref ps k) (if (> wf 0.5d0) (max np pe) np))
                                               pe)
                                             p-inst))
                                  (lvl (if (> p-eff 1.0d-30)
                                           (* 10.0d0 (log p-eff 10.0d0))
                                           -300.0d0))
                                  (gdb (%gate-eval-gain-db lvl eff-thr floor-db knee-db)))
                             (if (<= gdb -120.0d0) 0.0d0 (expt 10.0d0 (/ gdb 20.0d0))))))
                   (pg (aref st k))
                   (ng (if (>= tg pg) tg (+ (* a-rel pg) (* one-m-rel tg)))))
              (setf (aref st k) ng))))))
    ;; 4. Apply zero-phase gains when writing output frames
    (when (and out-mags out-phases)
      (dotimes (c nch)
        (let ((im (the (simple-array double-float (*)) (aref in-mags c)))
              (ip (the (simple-array double-float (*)) (aref in-phases c)))
              (om (the (simple-array double-float (*)) (aref out-mags c)))
              (op (the (simple-array double-float (*)) (aref out-phases c)))
              (g  (the (simple-array double-float (*)) (aref g-state (if linked-p 0 c)))))
          (dotimes (k nbins)
            (setf (aref om k) (* (aref im k) (aref g k))
                  (aref op k) (aref ip k)))
          (%sanitize-dc-nyquist-polar om op nbins))))))

(defun %gate-copy-state (state)
  (let* ((slots (length state))
         (copy (make-array slots)))
    (dotimes (s slots copy)
      (setf (aref copy s) (copy-seq (the (simple-array double-float (*)) (aref state s)))))))

(defun %gate-make-initial-state (slots nbins g-floor)
  (let ((st (make-array slots)))
    (dotimes (s slots st)
      (setf (aref st s) (make-array nbins :element-type 'double-float :initial-element g-floor)))))

(defun %make-gated-spectral (parent threshold mode floor knee release freq-smooth channel-link)
  (let* ((spec-id (next-spectral-id))
         (nch (spectral-channels parent))
         (nbins (spectral-bin-count parent))
         (fft-size (spectral-fft-size parent))
         (hop (spectral-hop parent))
         (sr (spectral-rate parent))
         (out-frames (spectral-audio-frames parent))
         (mcount (spectral-frame-count parent))
         (fmt (spectral-format parent))
         (thr-db (float threshold 1.0d0))
         (floor-db (float floor 1.0d0))
         (knee-db (float knee 1.0d0))
         (rel-s (float release 1.0d0))
         (g-floor (if (<= floor-db -120.0d0) 0.0d0 (expt 10.0d0 (/ floor-db 20.0d0))))
         (dt (/ (float hop 1.0d0) (float sr 1.0d0)))
         (a-rel (if (> rel-s 1.0d-9) (exp (- (/ dt rel-s))) 0.0d0))
         (a-det (if (> rel-s 1.0d-9) (exp (- (/ dt 0.045d0))) 0.0d0))
         (eff-freq-smooth (min freq-smooth (1- nbins)))
         (linked-p (and channel-link (> nch 1)))
         (slots (if linked-p 1 nch))
         (analyse-p (eq (spectral-stream-kind parent) :analyse))
         (parent-frame-fn (spectral-frame-fn parent))
         (stateless-up-p (or analyse-p parent-frame-fn))
         (src-sound (spectral-source-sound parent))
         (op-desc (list :gate-spectrum thr-db
                        :mode mode :floor floor-db :knee knee-db
                        :release rel-s :freq-smooth eff-freq-smooth
                        :channel-link (if channel-link t nil)))
         (ckpt-bytes (* 2 slots nbins 8))
         (bps (if (eq fmt :f64) 8 4)))
    (labels ((window-cal ()
               (multiple-value-bind (win-vec denom) (%ensure-spectral-window parent)
                 (declare (ignore denom))
                 (let ((wsum 0.0d0))
                   (declare (type double-float wsum))
                   (dotimes (i (length win-vec))
                     (incf wsum (aref win-vec i)))
                   (let ((inv (if (> wsum 1.0d-12) (/ 1.0d0 wsum) 1.0d0)))
                     (values win-vec inv (* 2.0d0 inv))))))
             (fill-parent-frame (frame-idx in-m in-p reader win-vec x-buf re im)
               (if parent-frame-fn
                   (dotimes (c nch)
                     (funcall parent-frame-fn c frame-idx (aref in-m c) (aref in-p c)))
                   (let ((start (%stft-frame-start frame-idx fft-size hop)))
                     (%reader-ensure-range reader start (+ start fft-size) nil)
                     (dotimes (c nch)
                       (%reader-fill-windowed-frame reader start fft-size win-vec c x-buf nil)
                       (nami-engine/measure:fft-real x-buf re im)
                       (%cartesian->polar re im (aref in-m c) (aref in-p c) nbins)))))
             (compute-gate-block (block-idx want-channel)
               ;; Computes all NCH channels for 64-frame BLOCK-IDX using cached 64-frame
               ;; checkpoints so sequential and random-access :LOCAL reads stay O(chunk)
               ;; in memory and bit-identical to a single-pass sequential stream.
               (multiple-value-bind (win-vec inv-wsum scale-int) (window-cal)
                 (let* ((bsz +spectral-cache-block-frames+)
                        (f-start (* block-idx bsz))
                        (f-end (min mcount (+ f-start bsz)))
                        (len (- f-end f-start))
                        (reader (unless parent-frame-fn
                                  (%new-audio-window-reader src-sound fft-size)))
                        (x-buf (unless parent-frame-fn
                                 (make-array fft-size :element-type 'double-float :initial-element 0.0d0)))
                        (re (unless parent-frame-fn
                              (make-array nbins :element-type 'double-float :initial-element 0.0d0)))
                        (im (unless parent-frame-fn
                              (make-array nbins :element-type 'double-float :initial-element 0.0d0)))
                        (in-m (allocate-f64-channels nch nbins))
                        (in-p (allocate-f64-channels nch nbins))
                        (out-m (allocate-f64-channels nch nbins))
                        (out-p (allocate-f64-channels nch nbins))
                        (det-pow (make-array nbins :element-type 'double-float :initial-element 0.0d0))
                        (sm-pow (make-array nbins :element-type 'double-float :initial-element 0.0d0))
                        (g-state nil)
                        (p-state nil))
                   ;; Obtain starting gate state (g-state, p-state) for BLOCK-IDX
                   (if (or (= block-idx 0) (zerop a-rel))
                       (setf g-state (%gate-make-initial-state slots nbins g-floor)
                             p-state (%gate-make-initial-state slots nbins 0.0d0))
                       (let ((b0 block-idx)
                             (found nil))
                         (loop while (and (> b0 0) (not found))
                               do (multiple-value-bind (ck hit)
                                      (cache-get (list :gate-ckpt spec-id b0))
                                    (if hit
                                        (setf found ck)
                                        (decf b0))))
                         (setf g-state (if found
                                           (%gate-copy-state (car found))
                                           (%gate-make-initial-state slots nbins g-floor))
                               p-state (if found
                                           (%gate-copy-state (cdr found))
                                           (%gate-make-initial-state slots nbins 0.0d0)))
                         ;; Catch up checkpoints from b0 to block-idx - 1 (no polar allocation)
                         (loop for b from b0 below block-idx
                               do (let* ((cs (* b bsz))
                                         (ce (min mcount (+ cs bsz))))
                                    (loop for m from cs below ce
                                          do (%check-cancel nil)
                                             (fill-parent-frame m in-m in-p reader win-vec x-buf re im)
                                             (%gate-step-frame! in-m in-p nil nil
                                                                g-state p-state det-pow sm-pow
                                                                nch nbins inv-wsum scale-int
                                                                thr-db mode floor-db g-floor knee-db a-rel a-det
                                                                eff-freq-smooth linked-p))
                                    (cache-put (list :gate-ckpt spec-id (1+ b))
                                               (cons (%gate-copy-state g-state)
                                                     (%gate-copy-state p-state))
                                               ckpt-bytes)))))
                   ;; Compute target block across all channels
                   (let ((mags-by-ch (make-array nch))
                         (phases-by-ch (make-array nch)))
                     (dotimes (c nch)
                       (setf (aref mags-by-ch c) (make-array len)
                             (aref phases-by-ch c) (make-array len)))
                     (dotimes (i len)
                       (%check-cancel nil)
                       (let ((m (+ f-start i)))
                         (fill-parent-frame m in-m in-p reader win-vec x-buf re im)
                         (%gate-step-frame! in-m in-p out-m out-p
                                            g-state p-state det-pow sm-pow
                                            nch nbins inv-wsum scale-int
                                            thr-db mode floor-db g-floor knee-db a-rel a-det
                                            eff-freq-smooth linked-p)
                         (dotimes (c nch)
                           (setf (aref (aref mags-by-ch c) i) (%store-polar-array (aref out-m c) fmt)
                                 (aref (aref phases-by-ch c) i) (%store-polar-array (aref out-p c) fmt)))))
                     ;; Save next checkpoint (if release > 0 and more blocks follow)
                     (when (and (> a-rel 0.0d0) (< f-end mcount))
                       (cache-put (list :gate-ckpt spec-id (1+ block-idx))
                                  (cons (%gate-copy-state g-state)
                                        (%gate-copy-state p-state))
                                  ckpt-bytes))
                     ;; Cache sibling channels so stereo reads never recompute the block
                     (let ((blk-bytes (* len nbins 2 bps)))
                       (dotimes (c nch)
                         (unless (= c want-channel)
                           (cache-put (list :spectral-block spec-id c block-idx)
                                      (cons (aref mags-by-ch c) (aref phases-by-ch c))
                                      blk-bytes))))
                     (cons (aref mags-by-ch want-channel)
                           (aref phases-by-ch want-channel)))))))
      (%make-spectral
       :id spec-id
       :source-sound src-sound
       :parent parent
       :operation op-desc
       :rate sr
       :channels nch
       :audio-frames out-frames
       :fft-size fft-size
       :hop hop
       :window (spectral-window parent)
       :frame-count mcount
       :bin-count nbins
       :format fmt
       :map-kind (spectral-map-kind parent)
       :stream-kind :gate
       :stream-maker
       (lambda (cancel-check)
         (multiple-value-bind (win-vec inv-wsum scale-int) (window-cal)
           (declare (ignore win-vec))
           (let ((up (%make-spectral-stream parent cancel-check))
                 (in-m (allocate-f64-channels nch nbins))
                 (in-p (allocate-f64-channels nch nbins))
                 (g-state (%gate-make-initial-state slots nbins g-floor))
                 (p-state (%gate-make-initial-state slots nbins 0.0d0))
                 (det-pow (make-array nbins :element-type 'double-float :initial-element 0.0d0))
                 (sm-pow (make-array nbins :element-type 'double-float :initial-element 0.0d0)))
             (lambda (frame-idx out-mags out-phases)
               (funcall up frame-idx in-m in-p)
               (%gate-step-frame! in-m in-p out-mags out-phases
                                  g-state p-state det-pow sm-pow
                                  nch nbins inv-wsum scale-int
                                  thr-db mode floor-db g-floor knee-db a-rel a-det
                                  eff-freq-smooth linked-p)))))
       :block-fn
       (when stateless-up-p
         (lambda (spec channel block-idx)
           (declare (ignore spec))
           (compute-gate-block block-idx channel)))
       :frame-fn
       (when stateless-up-p
         (lambda (channel frame-idx dst-mag dst-phase)
           (let* ((bsz +spectral-cache-block-frames+)
                  (block-idx (floor frame-idx bsz))
                  (offset (- frame-idx (* block-idx bsz)))
                  (key (list :spectral-block spec-id channel block-idx))
                  (blk (multiple-value-bind (hit found-p) (cache-get key)
                         (if found-p
                             hit
                             (let* ((computed (compute-gate-block block-idx channel))
                                    (blk-bytes (* (length (car computed)) nbins 2 bps)))
                               (cache-put key computed blk-bytes))))))
             (let ((src-m (aref (car blk) offset))
                   (src-p (aref (cdr blk) offset)))
               (if (typep src-m '(simple-array single-float (*)))
                   (dotimes (k nbins)
                     (setf (aref dst-mag k) (float (aref src-m k) 1.0d0)
                           (aref dst-phase k) (float (aref src-p k) 1.0d0)))
                   (progn
                     (replace dst-mag src-m)
                     (replace dst-phase src-p)))))))
       :window-vec (spectral-window-vec parent)
       :wola-denom-period (spectral-wola-denom-period parent)))))

(defun gate-spectrum (input threshold &key (mode :db)
                                           (floor -18.0d0)
                                           (knee 6.0d0)
                                           (release 0.060d0)
                                           (freq-smooth 2)
                                           (channel-link t)
                                           (fft-size nil fft-size-p)
                                           (hop nil hop-p)
                                           (window :hann window-p)
                                           region (crossfade *default-crossfade*))
  "Attenuates quiet STFT bins below THRESHOLD (in dB) while leaving louder bins
and all phases untouched (zero-phase, preserving stereo imaging).

Bin levels are calibrated by coherent window gain (a 0 dBFS full-scale sinusoid
reads 0 dBFS regardless of :FFT-SIZE or :WINDOW):
- :MODE :DB (default) compares each bin directly against THRESHOLD in dBFS
  (finite real in [-1000, 1000]).
- :MODE :RELATIVE compares each bin against (frame-peak-dBFS + THRESHOLD), so
  negative values (e.g. -24) keep bins within 24 dB of each frame's loudest bin.

Musical-noise (ringing) and tail-breakup protections:
- :FLOOR (default -18 dB, finite real in [-1000, 0]) sets maximum attenuation
  so an even low bed of original noise masks stray peaks instead of exposing
  them against silence (pass -80 or <= -120 for deep gating; <= -120 dB maps to
  exact 0.0; 0 dB leaves the signal unchanged).
- :KNEE (default 6 dB, finite real in [0, 1000]) applies a C1-smooth quadratic
  soft knee over [THRESHOLD - KNEE/2, THRESHOLD + KNEE/2] joining 0 dB above
  the knee to a smooth downward-expansion slope (24 / KNEE dB/dB, i.e. 4 dB/dB
  at default 6 dB, -3 dB at THRESHOLD) down to :FLOOR. :KNEE 0 selects a hard
  binary gate.
- :FREQ-SMOOTH (default 2, non-negative integer, clamped to bin-count - 1)
  applies a triangular-weighted power average over +-FREQ-SMOOTH bins on the
  detector before thresholding to suppress isolated single-bin noise spikes.
- Steadier detector (45 ms power EMA when :RELEASE > 0) averages bin power over
  a few frames when near or below threshold so stray hiss peaks do not ring,
  while blending smoothly to instantaneous power over [THRESHOLD .. THRESHOLD +
  4 dB] so hits and onsets open immediately.
- :RELEASE (default 0.060 s, must be >= 0) applies exponential linear-gain decay
  when bins close so noise does not chatter and reverb tails or word endings
  fade smoothly. Opening is immediate (no attack lag, relying on WOLA window
  overlap) so quiet hits after silence keep their attack.
- :CHANNEL-LINK T (default) uses the maximum detector power across channels and
  applies one shared gain curve so stereo ILD/ITD stay locked and hard-panned
  sources read the same dBFS level as mono.

When INPUT is a SOUND, :FFT-SIZE defaults to the power of two nearest 43 ms
(1024 at 22.05 kHz, 2048 at 44.1/48 kHz, 4096 at 96 kHz) with :HOP FFT-SIZE/4.
Computes piece by piece (:LOCAL) using cached 64-frame checkpoints when upstream
supports random frame access. Polymorphic: accepts a SOUND (optionally scoped by
:REGION with :CROSSFADE) or a SPECTRAL (returning a lazy SPECTRAL; :REGION,
:FFT-SIZE, :HOP, and :WINDOW signal SOUND-ERROR on SPECTRAL input). Regions,
marks, labels, and loops stay in place (or remain dropped if upstream was
synthetic). PCM exactness is dropped.

Examples (engine):
(let* ((s (make-sound-from-arrays #(0.5d0 -0.5d0 0.25d0 -0.25d0) :sample-rate 48000 :format :f64))
       (g (gate-spectrum s -40.0d0 :fft-size 64 :hop 16)))
  (list (soundp g) (sound-frames g)))
=> (T 4)"
  (%validate-gate-options threshold mode floor knee release freq-smooth)
  (when (and (soundp input) region)
    (let* ((eff-size (if fft-size-p fft-size (%default-pv-fft-size (sound-rate input) 43.0d0)))
           (eff-hop (or hop (if (and (integerp eff-size) (>= eff-size 4))
                                (floor eff-size 4)
                                (max 1 (if (integerp eff-size) (floor eff-size 2) 1))))))
      (%validate-fft-size-and-hop eff-size eff-hop "gate-spectrum")
      (%validate-window-spec window)
      (return-from gate-spectrum
        (apply-to-region
         input region
         (lambda (sub)
           (gate-spectrum sub threshold
                          :mode mode
                          :floor floor
                          :knee knee
                          :release release
                          :freq-smooth freq-smooth
                          :channel-link channel-link
                          :fft-size eff-size
                          :hop eff-hop
                          :window window))
         :crossfade crossfade))))
  (multiple-value-bind (parent return-sound-p)
      (%resolve-spectral-input input "gate-spectrum"
                               fft-size fft-size-p hop hop-p window window-p region
                               :default-by-time t :default-ms 43.0d0)
    (let ((gated (%make-gated-spectral parent threshold mode floor knee release
                                       freq-smooth channel-link)))
      (if return-sound-p
          (resynthesise gated)
          gated))))
