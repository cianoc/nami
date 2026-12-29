(in-package #:nami-sound)

;;;; Single-sound spectral operations (S2b):
;;;; - FILTER-SPECTRUM (Task 3)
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
