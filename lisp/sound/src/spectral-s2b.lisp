(in-package #:nami-sound)

;;;; Single-sound spectral operations (S2b):
;;;; - FILTER-SPECTRUM (Task 3)
;;;; - GATE-SPECTRUM   (Task 4)
;;;; - TRACE-PARTIALS  (Task 5)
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
                          thr-db mode floor-db g-floor knee-db a-rel a-det-open a-det-close
                          freq-smooth linked-p)
  "Advances spectral gate state (G-STATE, P-STATE) by one STFT frame from IN-MAGS
(coherent window-gain calibrated via INV-WSUM and SCALE-INT = 2*INV-WSUM).
When A-DET-OPEN > 0, steadies detector power with an asymmetric power EMA (45 ms
while rising/opening so stray noise peaks do not ring, 15 ms while falling/closing
so beating partials stay smooth while hiss tails after loud words settle cleanly),
blending smoothly to instantaneous power over [THR .. THR + 4 dB] so hits and
onsets open immediately. Exponential linear-gain release (A-REL) smooths closing
tails. When OUT-MAGS and OUT-PHASES are non-NIL, writes gated magnitudes with
untouched phases and DC/Nyquist real invariant."
  (declare (type simple-vector in-mags g-state p-state)
           (type (simple-array double-float (*)) det-pow sm-pow)
           (type fixnum nch nbins freq-smooth)
           (type double-float inv-wsum scale-int thr-db floor-db g-floor knee-db a-rel a-det-open a-det-close))
  (let ((slots (if linked-p 1 nch))
        (last-bin (1- nbins))
        (one-m-rel (- 1.0d0 a-rel))
        (one-m-open (- 1.0d0 a-det-open))
        (one-m-close (- 1.0d0 a-det-close))
        (steady-p (or (> a-det-open 0.0d0) (> a-det-close 0.0d0))))
    (declare (type fixnum slots last-bin)
             (type double-float one-m-rel one-m-open one-m-close))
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
                             (when steady-p
                               (setf (aref ps k) (* a-det-close (aref ps k))))
                             g-floor)
                           (let* ((lvl-inst (if (> p-inst 1.0d-30)
                                                (* 10.0d0 (log p-inst 10.0d0))
                                                -300.0d0))
                                  (p-eff (if steady-p
                                             (let* ((prev-p (aref ps k))
                                                    (rising-p (>= p-inst prev-p))
                                                    (np (if rising-p
                                                            (+ (* a-det-open prev-p) (* one-m-open p-inst))
                                                            (+ (* a-det-close prev-p) (* one-m-close p-inst))))
                                                    (wf (%smoothstep (* 0.25d0 (- lvl-inst eff-thr))))
                                                    (pe (+ (* (- 1.0d0 wf) np) (* wf p-inst))))
                                               (setf (aref ps k)
                                                     (if rising-p
                                                         (if (> wf 0.5d0) (max np pe) np)
                                                         np))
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
         (a-det-open (if (> rel-s 1.0d-9) (exp (- (/ dt 0.045d0))) 0.0d0))
         (a-det-close (if (> rel-s 1.0d-9) (exp (- (/ dt 0.015d0))) 0.0d0))
         (stateful-p (or (> a-rel 0.0d0) (> a-det-open 0.0d0) (> a-det-close 0.0d0)))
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
                   (if (or (= block-idx 0) (not stateful-p))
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
                                                                thr-db mode floor-db g-floor knee-db a-rel a-det-open a-det-close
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
                                            thr-db mode floor-db g-floor knee-db a-rel a-det-open a-det-close
                                            eff-freq-smooth linked-p)
                         (dotimes (c nch)
                           (setf (aref (aref mags-by-ch c) i) (%store-polar-array (aref out-m c) fmt)
                                 (aref (aref phases-by-ch c) i) (%store-polar-array (aref out-p c) fmt)))))
                     ;; Save next checkpoint whenever any temporal smoothing is active and more blocks follow
                     (when (and stateful-p (< f-end mcount))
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
                                  thr-db mode floor-db g-floor knee-db a-rel a-det-open a-det-close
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
- :FLOOR (default -18 dB, finite real in [-1000, 0]) controls how much hiss or
  room noise remains in pauses: an even low bed masks stray noise peaks instead
  of exposing them against silence. Lowering :FLOOR cuts pauses deeper but
  brings back stray-peak ringing (trade-off: -12 dB is gentler, -24 dB is
  quieter, -80 or <= -120 dB gives deep/hard silence; <= -120 dB maps to exact
  0.0; 0 dB leaves the signal unchanged).
- :KNEE (default 6 dB, finite real in [0, 1000]) applies a C1-smooth quadratic
  soft knee over [THRESHOLD - KNEE/2, THRESHOLD + KNEE/2] joining 0 dB above
  the knee to a smooth downward-expansion slope (24 / KNEE dB/dB, i.e. 4 dB/dB
  at default 6 dB, -3 dB at THRESHOLD) down to :FLOOR. :KNEE 0 selects a hard
  binary gate.
- :FREQ-SMOOTH (default 2, non-negative integer, clamped to bin-count - 1)
  applies a triangular-weighted power average over +-FREQ-SMOOTH bins on the
  detector before thresholding to suppress isolated single-bin noise spikes.
- Steadier detector (asymmetric power EMA when :RELEASE > 0: 45 ms while opening
  so stray hiss peaks do not ring, 15 ms while closing so beating partials stay
  smooth while hiss tails after words settle quickly), blending smoothly to
  instantaneous power over [THRESHOLD .. THRESHOLD + 4 dB] so hits and onsets
  open immediately. Very quiet hits only a few dB above THRESHOLD after silence
  can still be softened on their attack while opening steadying blends out.
- :RELEASE (default 0.060 s, must be >= 0) applies exponential linear-gain decay
  when bins close so noise does not chatter and reverb tails or piano fades
  stay smooth. For noisy speech with crisp pauses and consonants, pass
  :RELEASE 0.03. Opening is immediate (no attack lag, relying on WOLA window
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

;;;; ---------------------------------------------------------------------------
;;;; S2b Task 5: TRACE-PARTIALS
;;;; ---------------------------------------------------------------------------

(defstruct (%trace-track (:copier %copy-trace-track))
  "One tracked spectral partial for TRACE-PARTIALS (active, releasing, coasting, or silent waiting)."
  (bin 1.0d0 :type double-float)
  (v-bin 0.0d0 :type double-float)
  (amp 0.0d0 :type double-float)
  (hold 0.0d0 :type double-float)
  (weight 0.0d0 :type double-float)
  (l-bin 1 :type fixnum)
  (r-bin 1 :type fixnum)
  (active-p t :type boolean)
  (miss-frames 0 :type fixnum))

(defstruct %trace-peak
  "One detected STFT magnitude peak with parabolic bin/dBFS estimate and mainlobe span."
  (k 1 :type fixnum)
  (bin 1.0d0 :type double-float)
  (amp 0.0d0 :type double-float)
  (db -300.0d0 :type double-float)
  (l-bin 1 :type fixnum)
  (r-bin 1 :type fixnum))

(defun %validate-trace-options (count lo hi floor hysteresis attack release)
  (unless (and (integerp count) (>= count 1))
    (error 'sound-error
           :message (format nil "trace-partials: COUNT must be a positive integer, got ~S." count)))
  (unless (and (%finite-real-p lo) (>= (float lo 1.0d0) 0.0d0) (<= (float lo 1.0d0) 1.0d9))
    (error 'sound-error
           :message (format nil "trace-partials: :LO must be a finite real in [0, 1e9] Hz, got ~S." lo)))
  (when hi
    (unless (and (%finite-real-p hi)
                 (> (float hi 1.0d0) (float lo 1.0d0))
                 (<= (float hi 1.0d0) 1.0d9))
      (error 'sound-error
             :message (format nil "trace-partials: :HI must be NIL or a finite real > :LO in Hz, got ~S." hi))))
  (when floor
    (unless (and (%finite-real-p floor) (<= -1000.0d0 (float floor 1.0d0) 1000.0d0))
      (error 'sound-error
             :message (format nil "trace-partials: :FLOOR must be NIL or a finite real in [-1000, 1000] dBFS, got ~S." floor))))
  (unless (and (%finite-real-p hysteresis) (<= 0.0d0 (float hysteresis 1.0d0) 1000.0d0))
    (error 'sound-error
           :message (format nil "trace-partials: :HYSTERESIS must be a finite real in [0, 1000] dB, got ~S." hysteresis)))
  (unless (and (%finite-real-p attack) (<= 0.0d0 (float attack 1.0d0) 1.0d6))
    (error 'sound-error
           :message (format nil "trace-partials: :ATTACK must be a finite real in [0, 1e6] seconds, got ~S." attack)))
  (unless (and (%finite-real-p release) (<= 0.0d0 (float release 1.0d0) 1.0d6))
    (error 'sound-error
           :message (format nil "trace-partials: :RELEASE must be a finite real in [0, 1e6] seconds, got ~S." release))))

(defun %trace-window-lobe-params (window)
  "Returns (VALUES MAX-LOBE-RADIUS MAINLOBE-CUTOFF-RATIO) tuned to WINDOW's mainlobe width
so monotonic mainlobe masking captures the full sinusoid mainlobe (zero hop-rate beating)
without bleeding into first sidelobes."
  (let ((wname (if (consp window) (car window) window)))
    (case wname
      (:rect (values 2 0.08d0))
      ((:hann :hamming :tukey) (values 3 0.04d0))
      (otherwise (values 4 0.015d0)))))

(defun %trace-find-peaks (mag nbins lo-bin hi-bin lo-hz hi-hz bin-hz floor-db max-rad lobe-cut parab-corr)
  "Detects all local magnitude maxima in [LO-BIN .. HI-BIN] (excluding DC bin 0 and
Nyquist bin NBINS-1) whose parabolic interpolated frequency lies in [LO-HZ, HI-HZ].
Exact equal-bin plateaus (such as half-bin sinusoids) yield a single peak. Parabolic
log-magnitude interpolation with window-exact half-bin calibration (PARAB-CORR) estimates
sub-bin frequency and scalloping-compensated dBFS level; each peak records its monotonic
mainlobe [L-BIN..R-BIN]."
  (declare (type (simple-array double-float (*)) mag)
           (type fixnum nbins lo-bin hi-bin max-rad)
           (type double-float lo-hz hi-hz bin-hz lobe-cut parab-corr))
  (let ((peaks nil)
        (k (max 1 lo-bin))
        (last-k (min hi-bin (- nbins 2))))
    (declare (type fixnum k last-k))
    (when (<= k last-k)
      (loop while (<= k last-k)
            do (let ((mk (aref mag k))
                     ;; Compare bin 1 / nbins-2 against 2.0*DC / 2.0*Nyquist so zero-padded
                     ;; boundary edges of pure DC / Nyquist signals never leak a fake partial.
                     (left-m (if (= k 1) (* 2.0d0 (aref mag 0)) (aref mag (1- k)))))
                 (declare (type double-float mk left-m))
                 (if (and (> mk 1.0d-12)
                          (> mk left-m))
                     (let ((j k))
                       (declare (type fixnum j))
                       (loop while (and (< j last-k) (= (aref mag (1+ j)) mk))
                             do (incf j))
                       (let ((right-m (if (= j (- nbins 2))
                                          (* 2.0d0 (aref mag (1- nbins)))
                                          (aref mag (1+ j)))))
                         (declare (type double-float right-m))
                         (if (> mk right-m)
                             (let* ((c (ash (+ k j) -1))
                                    (mc (aref mag c))
                                    (fbin (float c 1.0d0))
                                    (pamp mc))
                               (declare (type fixnum c)
                                        (type double-float mc fbin pamp))
                               (when (and (> c 1) (< c (- nbins 2)))
                                 (let* ((m0 (max 1.0d-15 mc))
                                        (m-floor (* 0.05d0 m0))
                                        (ml (max m-floor (aref mag (1- c))))
                                        (mr (max m-floor (aref mag (1+ c))))
                                        (la (log ml))
                                        (lb (log m0))
                                        (lc (log mr))
                                        (den (+ la (* -2.0d0 lb) lc)))
                                   (declare (type double-float m0 m-floor ml mr la lb lc den))
                                   (when (< den -1.0d-12)
                                     (let* ((delta (max -0.5d0
                                                        (min 0.5d0
                                                             (/ (* 0.5d0 (- la lc)) den))))
                                            (raw-amp (exp (- lb (* 0.25d0 (- la lc) delta))))
                                            (corr (+ 1.0d0 (* parab-corr 4.0d0 delta delta))))
                                       (declare (type double-float delta raw-amp corr))
                                       (setf fbin (+ (float c 1.0d0) delta)
                                             pamp (if (> corr 0.2d0) (/ raw-amp corr) raw-amp))))))
                               (let ((freq-hz (* fbin bin-hz))
                                     (pdb (* 20.0d0 (log (max pamp 1.0d-15) 10.0d0))))
                                 (declare (type double-float freq-hz pdb))
                                 (when (and (>= freq-hz lo-hz)
                                            (<= freq-hz hi-hz)
                                            (or (null floor-db) (>= pdb (the double-float floor-db))))
                                   (let ((l k)
                                         (r j)
                                         (cut (* lobe-cut mc)))
                                     (declare (type fixnum l r)
                                              (type double-float cut))
                                     (loop while (and (> l 1)
                                                      (< (- k l) max-rad)
                                                      (< (aref mag (1- l)) (aref mag l))
                                                      (>= (aref mag (1- l)) cut))
                                           do (decf l))
                                     (loop while (and (< r (- nbins 2))
                                                      (< (- r j) max-rad)
                                                      (< (aref mag (1+ r)) (aref mag r))
                                                      (>= (aref mag (1+ r)) cut))
                                           do (incf r))
                                     (push (make-%trace-peak :k c :bin fbin :amp pamp :db pdb
                                                             :l-bin l :r-bin r)
                                           peaks))))
                               (setf k (1+ j)))
                             (setf k (1+ j)))))
                     (incf k)))))
    (nreverse peaks)))

(defun %trace-copy-state (state)
  "Deep-copies partial tracker state (VECTOR of TRACK-LIST per slot)."
  (let* ((slots (length state))
         (copy (make-array slots)))
    (dotimes (s slots copy)
      (setf (aref copy s) (mapcar #'%copy-trace-track (aref state s))))))

(defun %trace-make-initial-state (slots)
  (make-array slots :initial-element nil))

(defun %trace-step-frame! (in-mags in-phases out-mags out-phases
                           state det-mag mask
                           nch nbins inv-wsum scale-int parab-corr
                           eff-count max-wait
                           lo-bin hi-bin lo-hz hi-hz bin-hz floor-db
                           hyst-db db-min build-step drain-step
                           a-atk a-rel a-rise a-fall
                           max-rad lobe-cut linked-p)
  "Advances partial tracking STATE by one STFT frame from IN-MAGS.
Detects parabolic-interpolated peaks with frequency in [LO-HZ, HI-HZ] above FLOOR-DB,
matches them to active, coasting, releasing, and silent waiting tracks, measures every
partial's strength uniformly with a 20 ms rise / 12 ms fall amplitude EMA (when
HYST-DB > 0), builds and drains per-track incumbency HOLD in [0, 1] (zero on birth,
builds over ~60 ms, drains against rivals >= DB-MIN louder so a >= 1.5 dB rival wins
in ~80 ms; coasting tracks retain strength & hold for up to 2 missed frames at
crossings; evicted sounding tracks drop hold immediately), updates attack/release
weights, and when OUT-MAGS/OUT-PHASES are non-NIL applies the full monotonic mainlobe
mask zero-phase."
  (declare (type simple-vector in-mags state)
           (type (simple-array double-float (*)) det-mag mask)
           (type fixnum nch nbins eff-count max-wait lo-bin hi-bin max-rad)
           (type double-float inv-wsum scale-int parab-corr lo-hz hi-hz bin-hz
                 hyst-db db-min build-step drain-step a-atk a-rel a-rise a-fall lobe-cut))
  (let ((slots (if linked-p 1 nch))
        (last-bin (1- nbins))
        (one-m-atk (- 1.0d0 a-atk))
        (one-m-rise (- 1.0d0 a-rise))
        (one-m-fall (- 1.0d0 a-fall))
        (use-hyst-p (> hyst-db 1.0d-9)))
    (declare (type fixnum slots last-bin)
             (type double-float one-m-atk one-m-rise one-m-fall))
    (dotimes (s slots)
      ;; 1. Coherent window-gain calibrated magnitude (max across channels when linked
      ;;    so hard-panned mono in stereo matches mono identically).
      (if linked-p
          (progn
            (let ((m0 0.0d0) (mn 0.0d0))
              (declare (type double-float m0 mn))
              (dotimes (c nch)
                (let* ((mc (the (simple-array double-float (*)) (aref in-mags c)))
                       (a0 (* (aref mc 0) inv-wsum))
                       (an (* (aref mc last-bin) inv-wsum)))
                  (when (> a0 m0) (setf m0 a0))
                  (when (> an mn) (setf mn an))))
              (setf (aref det-mag 0) m0
                    (aref det-mag last-bin) mn))
            (loop for k from 1 below last-bin
                  do (let ((mk 0.0d0))
                       (declare (type double-float mk))
                       (dotimes (c nch)
                         (let* ((mc (the (simple-array double-float (*)) (aref in-mags c)))
                                (a (* (aref mc k) scale-int)))
                           (when (> a mk) (setf mk a))))
                       (setf (aref det-mag k) mk))))
          (let ((mc (the (simple-array double-float (*)) (aref in-mags s))))
            (setf (aref det-mag 0) (* (aref mc 0) inv-wsum)
                  (aref det-mag last-bin) (* (aref mc last-bin) inv-wsum))
            (loop for k from 1 below last-bin
                  do (setf (aref det-mag k) (* (aref mc k) scale-int)))))
      ;; 2. Detect local peaks whose parabolic frequency lies in [LO-HZ, HI-HZ]
      (let* ((tracks (aref state s))
             (peaks (%trace-find-peaks det-mag nbins lo-bin hi-bin lo-hz hi-hz bin-hz
                                       floor-db max-rad lobe-cut parab-corr))
             (pvec (coerce peaks 'vector))
             (np (length pvec))
             (tvec (coerce tracks 'vector))
             (nt (length tvec))
             (peak-used (make-array np :element-type 'bit :initial-element 0))
             (trk-match (make-array nt :initial-element nil))
             (pairs nil))
        ;; 3. Velocity-assisted greedy matching (priority: active -> coasting -> releasing/waiting).
        ;;    Skip tiny peaks (> 20 dB below track amp) on coasting tracks or off-bin matches
        ;;    (dist > 0.5 bins) so a crossing track coasts instead of latching onto a sidelobe,
        ;;    while an active partial dropping steeply in place keeps its track cleanly.
        (dotimes (ti nt)
          (let* ((tr (aref tvec ti))
                 (pred (+ (%trace-track-bin tr) (* 0.7d0 (%trace-track-v-bin tr))))
                 (rad (max 1.8d0 (* 0.06d0 (%trace-track-bin tr))))
                 (coasting-p (and (<= 1 (%trace-track-miss-frames tr) 2)
                                  (> (%trace-track-hold tr) 0.0d0)))
                 (tier (cond ((%trace-track-active-p tr) 0.0d0)
                             (coasting-p 0.10d0)
                             (t 0.25d0)))
                 (min-amp (if (or (%trace-track-active-p tr) coasting-p)
                              (* 0.10d0 (%trace-track-amp tr))
                              0.0d0)))
            (declare (type double-float pred rad tier min-amp))
            (dotimes (pi-idx np)
              (let* ((pk (aref pvec pi-idx))
                     (dist (abs (- (%trace-peak-bin pk) pred))))
                (declare (type double-float dist))
                (when (and (<= dist rad)
                           (or (and (not coasting-p) (<= dist 0.5d0))
                               (>= (%trace-peak-amp pk) min-amp)))
                  (push (list (+ (/ dist rad) tier) ti pi-idx) pairs))))))
        (when pairs
          (setf pairs (sort pairs #'< :key #'first))
          (dolist (pr pairs)
            (let ((ti (second pr))
                  (pi-idx (third pr)))
              (when (and (null (aref trk-match ti)) (zerop (sbit peak-used pi-idx)))
                (setf (aref trk-match ti) pi-idx
                      (sbit peak-used pi-idx) 1)))))
        ;; 4. Compute unified strength (20 ms rise / 12 ms fall amplitude EMA when hysteresis > 0)
        ;;    and competition score = strength-db + hold * hyst-db.
        ;;    Each candidate is (SCORE STRENGTH-DB KIND TI PI-IDX NEW-AMP).
        (let ((cands nil))
          (dotimes (ti nt)
            (let ((pi-idx (aref trk-match ti)))
              (when pi-idx
                (let* ((tr (aref tvec ti))
                       (pk (aref pvec pi-idx))
                       (pa (%trace-peak-amp pk))
                       (oa (%trace-track-amp tr))
                       (new-amp (if use-hyst-p
                                    (if (>= pa oa)
                                        (+ (* a-rise oa) (* one-m-rise pa))
                                        (+ (* a-fall oa) (* one-m-fall pa)))
                                    pa))
                       (sdb (* 20.0d0 (log (max new-amp 1.0d-15) 10.0d0)))
                       (bonus (if use-hyst-p (* (%trace-track-hold tr) hyst-db) 0.0d0)))
                  (push (list (+ sdb bonus) sdb :track ti pi-idx new-amp) cands)))))
          (dotimes (pi-idx np)
            (when (zerop (sbit peak-used pi-idx))
              (let* ((pk (aref pvec pi-idx))
                     (pa (%trace-peak-amp pk))
                     (new-amp (if use-hyst-p (* one-m-rise pa) pa))
                     (sdb (* 20.0d0 (log (max new-amp 1.0d-15) 10.0d0))))
                (push (list sdb sdb :new nil pi-idx new-amp) cands))))
          (when cands
            (setf cands (sort cands #'> :key #'first)))
          ;; 5. Split into top EFF-COUNT winners and remaining losers; compute best unselected strength
          (let ((win-trks (make-array nt :element-type 'bit :initial-element 0))
                (winners nil)
                (losers nil)
                (n-active 0)
                (best-unsel-db -300.0d0))
            (declare (type fixnum n-active)
                     (type double-float best-unsel-db))
            (dolist (c cands)
              (if (< n-active eff-count)
                  (progn
                    (incf n-active)
                    (push c winners))
                  (let ((sdb (second c)))
                    (declare (type double-float sdb))
                    (when (> sdb best-unsel-db)
                      (setf best-unsel-db sdb))
                    (push c losers))))
            (let ((next-active nil)
                  (next-releasing nil)
                  (next-waiting nil))
              ;; 5a. Update winners (active tracks build/drain hold; new tracks start at hold = 0.0)
              (dolist (c (nreverse winners))
                (let* ((sdb (second c))
                       (kind (third c))
                       (ti (fourth c))
                       (pi-idx (fifth c))
                       (namp (sixth c))
                       (pk (aref pvec pi-idx)))
                  (declare (type double-float sdb namp))
                  (if (eq kind :track)
                      (let* ((tr (aref tvec ti))
                             (dv (- (%trace-peak-bin pk) (%trace-track-bin tr)))
                             (nw (+ (* a-atk (%trace-track-weight tr)) one-m-atk))
                             (old-hold (%trace-track-hold tr))
                             (established-p (or (%trace-track-active-p tr) (> old-hold 0.0d0)))
                             (new-hold (if (and use-hyst-p established-p)
                                           (let ((deficit (- best-unsel-db sdb)))
                                             (declare (type double-float deficit))
                                             (cond
                                               ((<= deficit 0.0d0)
                                                (min 1.0d0 (+ old-hold build-step)))
                                               ((>= deficit db-min)
                                                (max 0.0d0 (- old-hold (* drain-step (/ deficit (max db-min 1.0d-9))))))
                                               (t old-hold)))
                                           0.0d0)))
                        (setf (sbit win-trks ti) 1
                              (%trace-track-v-bin tr) (+ (* 0.5d0 (%trace-track-v-bin tr)) (* 0.5d0 dv))
                              (%trace-track-bin tr) (%trace-peak-bin pk)
                              (%trace-track-amp tr) namp
                              (%trace-track-hold tr) new-hold
                              (%trace-track-weight tr) nw
                              (%trace-track-l-bin tr) (%trace-peak-l-bin pk)
                              (%trace-track-r-bin tr) (%trace-peak-r-bin pk)
                              (%trace-track-active-p tr) t
                              (%trace-track-miss-frames tr) 0)
                        (push tr next-active))
                      (push (make-%trace-track :bin (%trace-peak-bin pk)
                                               :v-bin 0.0d0
                                               :amp namp
                                               :hold 0.0d0
                                               :weight one-m-atk
                                               :l-bin (%trace-peak-l-bin pk)
                                               :r-bin (%trace-peak-r-bin pk)
                                               :active-p t
                                               :miss-frames 0)
                            next-active))))
              ;; 5b. Losers (sounding partials that did not win an active slot):
              ;;     Lose hold immediately; keep as releasing if weight > 1e-4, else as silent waiting track.
              (dolist (c (nreverse losers))
                (let* ((kind (third c))
                       (ti (fourth c))
                       (pi-idx (fifth c))
                       (namp (sixth c))
                       (pk (aref pvec pi-idx)))
                  (declare (type double-float namp))
                  (if (eq kind :track)
                      (let* ((tr (aref tvec ti))
                             (dv (- (%trace-peak-bin pk) (%trace-track-bin tr)))
                             (nw (* a-rel (%trace-track-weight tr)))
                             (eff-w (if (> nw 1.0d-4) nw 0.0d0)))
                        (setf (sbit win-trks ti) 1
                              (%trace-track-v-bin tr) (+ (* 0.5d0 (%trace-track-v-bin tr)) (* 0.5d0 dv))
                              (%trace-track-bin tr) (%trace-peak-bin pk)
                              (%trace-track-amp tr) namp
                              (%trace-track-hold tr) 0.0d0
                              (%trace-track-weight tr) eff-w
                              (%trace-track-l-bin tr) (%trace-peak-l-bin pk)
                              (%trace-track-r-bin tr) (%trace-peak-r-bin pk)
                              (%trace-track-active-p tr) nil
                              (%trace-track-miss-frames tr) 0)
                        (cond
                          ((> eff-w 0.0d0) (push tr next-releasing))
                          (use-hyst-p (push tr next-waiting))))
                      (when use-hyst-p
                        (push (make-%trace-track :bin (%trace-peak-bin pk)
                                                 :v-bin 0.0d0
                                                 :amp namp
                                                 :hold 0.0d0
                                                 :weight 0.0d0
                                                 :l-bin (%trace-peak-l-bin pk)
                                                 :r-bin (%trace-peak-r-bin pk)
                                                 :active-p nil
                                                 :miss-frames 0)
                              next-waiting)))))
              ;; 5c. Unmatched existing tracks:
              ;;     - Active/coasting tracks missing for <= 2 frames coast & keep BOTH amp and hold!
              ;;     - Tracks missing > 2 frames (or already evicted) drop hold = 0 and decay amp at 12 ms.
              ;;     - Silent waiting tracks that go unmatched are dropped immediately.
              (dotimes (ti nt)
                (when (zerop (sbit win-trks ti))
                  (let* ((tr (aref tvec ti))
                         (was-active (%trace-track-active-p tr))
                         (was-coasting (and (not was-active)
                                            (<= 1 (%trace-track-miss-frames tr) 2)
                                            (> (%trace-track-hold tr) 0.0d0))))
                    (when (or was-active was-coasting (> (%trace-track-weight tr) 0.0d0))
                      (let* ((misses (1+ (%trace-track-miss-frames tr)))
                             (nw (* a-rel (%trace-track-weight tr)))
                             (eff-w (if (> nw 1.0d-4) nw 0.0d0))
                             (coasting-now (and (<= misses 2)
                                                (or was-active was-coasting))))
                        (cond
                          (coasting-now
                           ;; Keep amp & hold intact during the 2-frame crossing coast!
                           (setf (%trace-track-active-p tr) nil
                                 (%trace-track-miss-frames tr) misses
                                 (%trace-track-weight tr) eff-w
                                 (%trace-track-bin tr)
                                 (max 1.0d0
                                      (min (float (- nbins 2) 1.0d0)
                                           (+ (%trace-track-bin tr) (* 0.8d0 (%trace-track-v-bin tr))))))
                           (push tr next-releasing))
                          ((> eff-w 0.0d0)
                           ;; Truly gone: clear hold and decay strength at fast 12 ms fall rate
                           (setf (%trace-track-active-p tr) nil
                                 (%trace-track-miss-frames tr) misses
                                 (%trace-track-hold tr) 0.0d0
                                 (%trace-track-amp tr) (* a-fall (%trace-track-amp tr))
                                 (%trace-track-weight tr) eff-w)
                           (push tr next-releasing))))))))
              ;; Cap silent waiting tracks to MAX-WAIT strongest by amp
              (when (> (length next-waiting) max-wait)
                (setf next-waiting
                      (subseq (sort next-waiting #'> :key #'%trace-track-amp) 0 max-wait)))
              (setf (aref state s)
                    (nconc (nreverse next-active)
                           (nreverse next-releasing)
                           next-waiting))))))
      ;; 6. When writing output, build full monotonic mainlobe mask from tracks with weight > 0
      (when (and out-mags out-phases)
        (fill mask 0.0d0)
        (dolist (tr (aref state s))
          (let ((w (%trace-track-weight tr)))
            (declare (type double-float w))
            (when (> w 0.0d0)
              (let ((lb (%trace-track-l-bin tr))
                    (rb (%trace-track-r-bin tr)))
                (declare (type fixnum lb rb))
                (loop for b from lb to rb
                      do (when (> w (aref mask b))
                           (setf (aref mask b) w)))))))
        (if linked-p
            (dotimes (c nch)
              (let ((im (the (simple-array double-float (*)) (aref in-mags c)))
                    (ip (the (simple-array double-float (*)) (aref in-phases c)))
                    (om (the (simple-array double-float (*)) (aref out-mags c)))
                    (op (the (simple-array double-float (*)) (aref out-phases c))))
                (dotimes (k nbins)
                  (setf (aref om k) (* (aref im k) (aref mask k))
                        (aref op k) (aref ip k)))
                (%sanitize-dc-nyquist-polar om op nbins)))
            (let ((im (the (simple-array double-float (*)) (aref in-mags s)))
                  (ip (the (simple-array double-float (*)) (aref in-phases s)))
                  (om (the (simple-array double-float (*)) (aref out-mags s)))
                  (op (the (simple-array double-float (*)) (aref out-phases s))))
              (dotimes (k nbins)
                (setf (aref om k) (* (aref im k) (aref mask k))
                      (aref op k) (aref ip k)))
              (%sanitize-dc-nyquist-polar om op nbins)))))))

(defun %make-traced-spectral (parent count lo hi floor hysteresis attack release channel-link)
  (let* ((spec-id (next-spectral-id))
         (nch (spectral-channels parent))
         (nbins (spectral-bin-count parent))
         (fft-size (spectral-fft-size parent))
         (hop (spectral-hop parent))
         (sr (spectral-rate parent))
         (out-frames (spectral-audio-frames parent))
         (mcount (spectral-frame-count parent))
         (fmt (spectral-format parent))
         (win-spec (spectral-window parent))
         (eff-count (min count (max 1 (floor nbins 2))))
         (max-wait (max 8 (min 32 (* 2 eff-count))))
         (bin-hz (/ (float sr 1.0d0) (float fft-size 1.0d0)))
         (lo-hz (float lo 1.0d0))
         (hi-hz (if hi (float hi 1.0d0) (* 0.5d0 (float sr 1.0d0))))
         ;; Search +-1 bin around [lo-hz, hi-hz] and filter by measured parabolic frequency
         (lo-bin (max 1 (floor (/ lo-hz bin-hz))))
         (hi-bin (min (- nbins 2) (ceiling (/ hi-hz bin-hz))))
         (floor-db (when floor (float floor 1.0d0)))
         (hyst-db (float hysteresis 1.0d0))
         (db-min (min 1.5d0 (* 0.5d0 hyst-db)))
         (atk-s (float attack 1.0d0))
         (rel-s (float release 1.0d0))
         (dt (/ (float hop 1.0d0) (float sr 1.0d0)))
         (build-step (/ dt 0.060d0))
         (drain-step (/ dt 0.080d0))
         (a-atk (if (> atk-s 1.0d-9) (exp (- (/ dt atk-s))) 0.0d0))
         (a-rel (if (> rel-s 1.0d-9) (exp (- (/ dt rel-s))) 0.0d0))
         (a-rise (if (> hyst-db 1.0d-9) (exp (- (/ dt 0.020d0))) 0.0d0))
         (a-fall (if (> hyst-db 1.0d-9) (exp (- (/ dt 0.012d0))) 0.0d0))
         (stateful-p (or (> atk-s 1.0d-9) (> rel-s 1.0d-9) (> hyst-db 1.0d-9)))
         (linked-p (and channel-link (> nch 1)))
         (slots (if linked-p 1 nch))
         (analyse-p (eq (spectral-stream-kind parent) :analyse))
         (parent-frame-fn (spectral-frame-fn parent))
         (stateless-up-p (or analyse-p parent-frame-fn))
         (src-sound (spectral-source-sound parent))
         (op-desc (list :trace-partials eff-count
                        :lo lo-hz :hi (when hi hi-hz) :floor floor-db
                        :hysteresis hyst-db :attack atk-s :release rel-s
                        :channel-link (if channel-link t nil)))
         (ckpt-bytes (* slots (+ (min eff-count 64) max-wait) 80))
         (bps (if (eq fmt :f64) 8 4)))
    (multiple-value-bind (max-rad lobe-cut) (%trace-window-lobe-params win-spec)
      (labels ((window-cal ()
                 (multiple-value-bind (win-vec denom) (%ensure-spectral-window parent)
                   (declare (ignore denom))
                   (let ((n (length win-vec))
                         (wsum 0.0d0)
                         (r05 0.0d0) (i05 0.0d0)
                         (r15 0.0d0) (i15 0.0d0))
                     (declare (type fixnum n)
                              (type double-float wsum r05 i05 r15 i15))
                     (let ((step05 (/ (* pi 1.0d0) (float (max 1 n) 1.0d0)))
                           (step15 (/ (* pi 3.0d0) (float (max 1 n) 1.0d0))))
                       (dotimes (i n)
                         (let ((w (aref win-vec i))
                               (a05 (* step05 (float i 1.0d0)))
                               (a15 (* step15 (float i 1.0d0))))
                           (incf wsum w)
                           (incf r05 (* w (cos a05)))
                           (incf i05 (* w (sin a05)))
                           (incf r15 (* w (cos a15)))
                           (incf i15 (* w (sin a15))))))
                     (let* ((inv (if (> wsum 1.0d-12) (/ 1.0d0 wsum) 1.0d0))
                            (w05 (* (sqrt (+ (* r05 r05) (* i05 i05))) inv))
                            (w15 (* (sqrt (+ (* r15 r15) (* i15 i15))) inv))
                            (parab-corr (if (and (>= n 8) (> w05 1.0d-6) (> w15 1.0d-9) (> w05 w15))
                                            (- (* w05 (expt (/ w05 w15) 0.125d0)) 1.0d0)
                                            0.0d0)))
                       (values win-vec inv (* 2.0d0 inv) parab-corr)))))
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
               (compute-trace-block (block-idx want-channel)
                 (multiple-value-bind (win-vec inv-wsum scale-int parab-corr) (window-cal)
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
                          (det-mag (make-array nbins :element-type 'double-float :initial-element 0.0d0))
                          (mask (make-array nbins :element-type 'double-float :initial-element 0.0d0))
                          (st nil))
                     (if (or (= block-idx 0) (not stateful-p))
                         (setf st (%trace-make-initial-state slots))
                         (let ((b0 block-idx)
                               (found nil))
                           (loop while (and (> b0 0) (not found))
                                 do (multiple-value-bind (ck hit)
                                        (cache-get (list :trace-ckpt spec-id b0))
                                      (if hit
                                          (setf found ck)
                                          (decf b0))))
                           (setf st (if found
                                        (%trace-copy-state found)
                                        (%trace-make-initial-state slots)))
                           (loop for b from b0 below block-idx
                                 do (let* ((cs (* b bsz))
                                           (ce (min mcount (+ cs bsz))))
                                      (loop for m from cs below ce
                                            do (%check-cancel nil)
                                               (fill-parent-frame m in-m in-p reader win-vec x-buf re im)
                                               (%trace-step-frame! in-m in-p nil nil
                                                                   st det-mag mask
                                                                   nch nbins inv-wsum scale-int parab-corr
                                                                   eff-count max-wait
                                                                   lo-bin hi-bin lo-hz hi-hz bin-hz floor-db
                                                                   hyst-db db-min build-step drain-step
                                                                   a-atk a-rel a-rise a-fall
                                                                   max-rad lobe-cut linked-p))
                                      (cache-put (list :trace-ckpt spec-id (1+ b))
                                                 (%trace-copy-state st)
                                                 ckpt-bytes)))))
                     (let ((mags-by-ch (make-array nch))
                           (phases-by-ch (make-array nch)))
                       (dotimes (c nch)
                         (setf (aref mags-by-ch c) (make-array len)
                               (aref phases-by-ch c) (make-array len)))
                       (dotimes (i len)
                         (%check-cancel nil)
                         (let ((m (+ f-start i)))
                           (fill-parent-frame m in-m in-p reader win-vec x-buf re im)
                           (%trace-step-frame! in-m in-p out-m out-p
                                               st det-mag mask
                                               nch nbins inv-wsum scale-int parab-corr
                                               eff-count max-wait
                                               lo-bin hi-bin lo-hz hi-hz bin-hz floor-db
                                               hyst-db db-min build-step drain-step
                                               a-atk a-rel a-rise a-fall
                                               max-rad lobe-cut linked-p)
                           (dotimes (c nch)
                             (setf (aref (aref mags-by-ch c) i) (%store-polar-array (aref out-m c) fmt)
                                   (aref (aref phases-by-ch c) i) (%store-polar-array (aref out-p c) fmt)))))
                       (when (and stateful-p (< f-end mcount))
                         (cache-put (list :trace-ckpt spec-id (1+ block-idx))
                                    (%trace-copy-state st)
                                    ckpt-bytes))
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
         :window win-spec
         :frame-count mcount
         :bin-count nbins
         :format fmt
         :map-kind (spectral-map-kind parent)
         :stream-kind :trace-partials
         :stream-maker
         (lambda (cancel-check)
           (multiple-value-bind (win-vec inv-wsum scale-int parab-corr) (window-cal)
             (declare (ignore win-vec))
             (let ((up (%make-spectral-stream parent cancel-check))
                   (in-m (allocate-f64-channels nch nbins))
                   (in-p (allocate-f64-channels nch nbins))
                   (st (%trace-make-initial-state slots))
                   (det-mag (make-array nbins :element-type 'double-float :initial-element 0.0d0))
                   (mask (make-array nbins :element-type 'double-float :initial-element 0.0d0)))
               (lambda (frame-idx out-mags out-phases)
                 (funcall up frame-idx in-m in-p)
                 (%trace-step-frame! in-m in-p out-mags out-phases
                                     st det-mag mask
                                     nch nbins inv-wsum scale-int parab-corr
                                     eff-count max-wait
                                     lo-bin hi-bin lo-hz hi-hz bin-hz floor-db
                                     hyst-db db-min build-step drain-step
                                     a-atk a-rel a-rise a-fall
                                     max-rad lobe-cut linked-p)))))
         :block-fn
         (when stateless-up-p
           (lambda (spec channel block-idx)
             (declare (ignore spec))
             (compute-trace-block block-idx channel)))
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
                               (let* ((computed (compute-trace-block block-idx channel))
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
         :wola-denom-period (spectral-wola-denom-period parent))))))

(defun trace-partials (input count &key (lo 0.0d0)
                                        (hi nil)
                                        (floor nil)
                                        (hysteresis 3.0d0)
                                        (attack 0.020d0)
                                        (release 0.040d0)
                                        (channel-link t)
                                        (fft-size nil fft-size-p)
                                        (hop nil hop-p)
                                        (window :hann window-p)
                                        region (crossfade *default-crossfade*))
  "Retains only the COUNT strongest tracked spectral partials in each STFT frame
while zeroing all other bins and keeping phases untouched (zero-phase, preserving
stereo imaging). COUNT must be a positive integer (clamped internally to at most
half the bin count).

In most musical signals the strongest partials are the lowest ones (fundamentals
and lower harmonics); use :LO and :HI (in Hz) to restrict tracking to a higher
register or narrower band. Tracing many partials on noisy speech consonants or
broadband cymbals can sound watery because narrow peaks are picked out of noise.

Peak detection, tracking, and anti-flicker protections:
- Parabolic log-magnitude peak detection (excluding DC and Nyquist) with full
  monotonic mainlobe masking captures each partial's complete window mainlobe,
  eliminating hop-rate amplitude beating on off-bin sinusoids. To guarantee
  clean rejection of DC and Nyquist boundary edges, bin 1 and the bin below
  Nyquist (~12 Hz from DC/Nyquist at the default frame size) can flicker on
  cosine-phased frames. Partials closer than about 4 bins (~47 Hz at the default
  4096/48 kHz size) overlap in the mainlobe and cannot be followed separately; a
  higher COUNT helps keep close or colliding partials from fighting over one slot.
- :LO (default 0 Hz, finite real in [0, 1e9] Hz) and :HI (default NIL = Nyquist,
  finite real in (:LO, 1e9] Hz) filter partials by their parabolic measured
  frequency in [LO, HI] Hz.
- :FLOOR (default NIL = no floor, or finite real in [-1000, 1000] dBFS) ignores
  peaks weaker than :FLOOR using coherent window-gain calibration (a 0 dBFS
  sinusoid reads 0 dBFS regardless of :FFT-SIZE or :WINDOW; note that :RECT and
  :TUKEY read off-bin :FLOOR levels less accurately than smooth bell windows).
- :HYSTERESIS (default 3.0 dB, finite real in [0, 1000]) gives established
  tracked partials a bounded incumbency bonus with unified amplitude-EMA
  strength (20 ms rise / 12 ms fall) across active, releasing, and silent
  waiting tracks. Incumbency builds over ~60 ms from 0 on new partials, coasts
  for up to 2 missed frames across partial crossings, drops immediately when a
  sounding partial loses its slot, and drains against any rival staying at least
  1.5 dB louder (min(1.5, 0.5 * :HYSTERESIS) dB) so a clearly louder rival wins
  within ~80 ms. A rival less than 1.5 dB louder may be kept waiting.
- :ATTACK (default 0.020 s, finite real in [0, 1e6]) and :RELEASE (default
  0.040 s, finite real in [0, 1e6]) apply smooth exponential birth and death
  ramps when partials enter or leave.
- :CHANNEL-LINK T (default) tracks partials from the maximum calibrated magnitude
  across channels and applies one shared mask so stereo ILD/ITD stay locked and
  hard-panned sources match mono identically.

When INPUT is a SOUND, :FFT-SIZE defaults to the power of two nearest 85 ms
(2048 at 22.05 kHz, 4096 at 44.1/48 kHz, 8192 at 96 kHz) with :HOP FFT-SIZE/4
for high frequency resolution on low notes and close chords. Computes piece by
piece (:LOCAL) using cached 64-frame checkpoints when upstream supports random
frame access. Polymorphic: accepts a SOUND (optionally scoped by :REGION with
:CROSSFADE) or a SPECTRAL (returning a lazy SPECTRAL; :REGION, :FFT-SIZE, :HOP,
and :WINDOW signal SOUND-ERROR on SPECTRAL input). Regions, marks, labels, and
loops stay in place (or remain dropped if upstream was synthetic). PCM exactness
is dropped.

Examples (engine):
(let* ((s (make-sound-from-arrays #(0.5d0 -0.5d0 0.25d0 -0.25d0) :sample-rate 48000 :format :f64))
       (tr (trace-partials s 4 :fft-size 64 :hop 16)))
  (list (soundp tr) (sound-frames tr)))
=> (T 4)"
  (%validate-trace-options count lo hi floor hysteresis attack release)
  (when (and (soundp input) region)
    (let* ((eff-size (if fft-size-p fft-size (%default-pv-fft-size (sound-rate input) 85.0d0)))
           (eff-hop (or hop (if (and (integerp eff-size) (>= eff-size 4))
                                (floor eff-size 4)
                                (max 1 (if (integerp eff-size) (floor eff-size 2) 1))))))
      (%validate-fft-size-and-hop eff-size eff-hop "trace-partials")
      (%validate-window-spec window)
      (return-from trace-partials
        (apply-to-region
         input region
         (lambda (sub)
           (trace-partials sub count
                           :lo lo
                           :hi hi
                           :floor floor
                           :hysteresis hysteresis
                           :attack attack
                           :release release
                           :channel-link channel-link
                           :fft-size eff-size
                           :hop eff-hop
                           :window window))
         :crossfade crossfade))))
  (multiple-value-bind (parent return-sound-p)
      (%resolve-spectral-input input "trace-partials"
                               fft-size fft-size-p hop hop-p window window-p region
                               :default-by-time t :default-ms 85.0d0)
    (let ((traced (%make-traced-spectral parent count lo hi floor
                                         hysteresis attack release channel-link)))
      (if return-sound-p
          (resynthesise traced)
          traced))))
