(in-package #:nami)

;;;; The built-in ugens, written with DEFUGEN (defugen.lisp). Each comment
;;;; states the equations in the operation order that both the body and the
;;;; reference follow; the two must match bit for bit
;;;; (lisp/tests/measure-tests.lisp). Literals are written as doubles (0.49d0):
;;;; this file is read with single floats as the default. Coefficients are
;;;; ordinary nodes, computed where their rate class puts them (in LOAD, in
;;;; UPDATE or every sample).

;;; Oscillators. The phase p starts at 0 and, after each sample's output, is
;;; updated as p += freq / sr, then p -= floor(p). The band-limited SAW and PULSE
;;; are in ugen-library-blep.lisp.

(defugen lf-saw ((freq :range (0 (:nyquist 1)) :default 440d0 :units "Hz"))
  ;; Phase starts at 0. Each sample: y = 2*phase - 1, then phase += freq / sr,
  ;; then phase -= floor(phase).
  :reference (lambda (sr)
               (let ((sr (coerce sr 'double-float))
                     (phase 0d0))
                 (declare (type double-float sr phase))
                 (lambda (inputs)
                   (let ((freq (coerce (first inputs) 'double-float))
                         (y (- (* 2d0 phase) 1d0)))
                     (declare (type double-float freq y))
                     (incf phase (/ freq sr))
                     (decf phase (ffloor phase))
                     y))))
  :characteristic (:fundamental freq)
  :description "Naive (aliasing) sawtooth from -1 to 1, rising, for modulation; SAW is the band-limited one."
  :output-range (-1 1)
  (state (phase 0d0))
  (let ((y (- (* 2d0 phase) 1d0)))
    (setf phase (+ phase (/ freq (sample-rate))))
    (setf phase (- phase (floor phase)))
    y))

(defugen sin-osc ((freq :range (0 (:nyquist 1)) :default 440d0 :units "Hz"))
  ;; Each sample: y = sin((2*pi) * phase), then the phase update.
  :reference (lambda (sr)
               (let ((sr (coerce sr 'double-float))
                     (phase 0d0))
                 (declare (type double-float sr phase))
                 (lambda (inputs)
                   (let ((freq (coerce (first inputs) 'double-float))
                         (y (sin (* (* 2d0 pi) phase))))
                     (declare (type double-float freq y))
                     (incf phase (/ freq sr))
                     (decf phase (ffloor phase))
                     y))))
  :characteristic (:fundamental freq)
  :description "Sine oscillator from -1 to 1, starting at phase 0."
  :output-range (-1 1)
  (state (phase 0d0))
  (let ((y (sin (* (* 2d0 pi) phase))))
    (setf phase (+ phase (/ freq (sample-rate))))
    (setf phase (- phase (floor phase)))
    y))

(defugen lf-pulse ((freq :range (0 (:nyquist 1)) :default 440d0 :units "Hz")
                   (width :range (0d0 1d0) :default 0.5d0))
  ;; Each sample: y = 1 if phase < width else -1, then the phase update.
  :reference (lambda (sr)
               (let ((sr (coerce sr 'double-float))
                     (phase 0d0))
                 (declare (type double-float sr phase))
                 (lambda (inputs)
                   (destructuring-bind (freq width) inputs
                     (let ((freq (coerce freq 'double-float))
                           (width (coerce width 'double-float)))
                       (declare (type double-float freq width))
                       (let ((y (if (< phase width) 1d0 -1d0)))
                         (incf phase (/ freq sr))
                         (decf phase (ffloor phase))
                         y))))))
  :characteristic (:fundamental freq)
  :description "Naive (aliasing) pulse wave, 1 for the first WIDTH of each period, else -1, for modulation; PULSE is the band-limited one."
  :output-range (-1 1)
  (state (phase 0d0))
  (let ((y (select (< phase width) 1d0 -1d0)))
    (setf phase (+ phase (/ freq (sample-rate))))
    (setf phase (- phase (floor phase)))
    y))

;;; The Cytomic/TPT state-variable filter. Coefficients: g = tan(pi *
;;; min(freq, 0.49*sr) / sr), k = 1 / q, a1 = 1 / (1 + g*(g + k)), a2 = g*a1,
;;; a3 = g*a2. Each sample: v3 = x - ic2, v1 = a1*ic1 + a2*v3, v2 = ic2 +
;;; a2*ic1 + a3*v3, ic1 = 2*v1 - ic1, ic2 = 2*v2 - ic2; then the output:
;;; lowpass v2, highpass (x - k*v1) - v2, bandpass v1. The three filters
;;; have one body but its last form, written by DEFINE-SVF-UGEN.

(defun svf-reference-coefficients (freq q sr)
  "(values a1 a2 a3 k) of the Cytomic SVF, in the emitted order."
  (declare (type double-float freq q sr))
  (let* ((g (tan (/ (* pi (min freq (* 0.49d0 sr))) sr)))
         (k (/ 1d0 q))
         (a1 (/ 1d0 (+ 1d0 (* g (+ g k)))))
         (a2 (* g a1))
         (a3 (* g a2)))
    (values a1 a2 a3 k)))

(defun make-svf-reference (sr output)
  "A reference closure (see DEFUGEN) of the SVF with inputs (x freq q);
OUTPUT is (lambda (x k v1 v2) -> y)."
  (let ((sr (coerce sr 'double-float))
        (ic1 0d0) (ic2 0d0) (a1 0d0) (a2 0d0) (a3 0d0) (k 0d0)
        (last-freq nil) (last-q nil))
    (declare (type double-float sr ic1 ic2 a1 a2 a3 k)
             (type function output))
    (lambda (inputs)
      (destructuring-bind (x freq q) inputs
        (let ((x (coerce x 'double-float))
              (freq (coerce freq 'double-float))
              (q (coerce q 'double-float)))
          (declare (type double-float x freq q))
          ;; Recompute at start and whenever freq or q changes.
          (unless (and (eql freq last-freq) (eql q last-q))
            (multiple-value-setq (a1 a2 a3 k) (svf-reference-coefficients freq q sr))
            (setf last-freq freq last-q q))
          (let* ((v3 (- x ic2))
                 (v1 (+ (* a1 ic1) (* a2 v3)))
                 (v2 (+ (+ ic2 (* a2 ic1)) (* a3 v3))))
            (declare (type double-float v3 v1 v2))
            (setf ic1 (- (* 2d0 v1) ic1)
                  ic2 (- (* 2d0 v2) ic2))
            (funcall output x k v1 v2)))))))

(defmacro define-svf-ugen (name output reference-output &rest options)
  "Defines the SVF ugen NAME, (NAME in freq q), whose value is OUTPUT (a form
of in, k, v1 and v2) and whose reference's output is REFERENCE-OUTPUT, a
(lambda (x k v1 v2) -> y) form. OPTIONS are more DEFUGEN options."
  `(defugen ,name ((in)
                   (freq :range (10 (:nyquist 1)) :default 1000d0 :units "Hz")
                   (q :range (0.1d0 40d0) :default 0.707d0))
     :reference (lambda (sr) (make-svf-reference sr ,reference-output))
     ,@options
     (state (ic1 0d0) (ic2 0d0))
     (let* ((g (tan (/ (* pi (min freq (* 0.49d0 (sample-rate)))) (sample-rate))))
            (k (/ 1d0 q))
            (a1 (/ 1d0 (+ 1d0 (* g (+ g k)))))
            (a2 (* g a1))
            (a3 (* g a2))
            (v3 (- in ic2))
            (v1 (+ (* a1 ic1) (* a2 v3)))
            (v2 (+ (+ ic2 (* a2 ic1)) (* a3 v3))))
       (setf ic1 (- (* 2d0 v1) ic1))
       (setf ic2 (- (* 2d0 v2) ic2))
       ,output)))

;; The SVF; y = v2.
(define-svf-ugen lpf v2
  (lambda (x k v1 v2)
    (declare (ignore x k v1))
    v2)
  :characteristic (:cutoff freq)
  :description "Cytomic state-variable lowpass, 12 dB/octave.")

;; The SVF; y = (x - k*v1) - v2.
(define-svf-ugen hpf (- (- in (* k v1)) v2)
  (lambda (x k v1 v2)
    (declare (type double-float x k v1 v2))
    (- (- x (* k v1)) v2))
  :characteristic (:cutoff freq)
  :description "Cytomic state-variable highpass, 12 dB/octave.")

;; The SVF; y = v1 (constant skirt gain: the peak gain is q).
(define-svf-ugen bpf v1
  (lambda (x k v1 v2)
    (declare (ignore x k v2))
    v1)
  :characteristic (:center freq)
  :description "Cytomic state-variable bandpass, constant skirt gain.")

;;; One-pole lowpass.

(defugen onepole ((in)
                  (freq :range (1 (:nyquist 1)) :default 1000d0 :units "Hz"))
  ;; Coefficient: b = exp(((-2*pi) * min(freq, 0.49*sr)) / sr). Each sample:
  ;; y = (1 - b)*x + b*z, then z = y.
  :reference (lambda (sr)
               (let ((sr (coerce sr 'double-float))
                     (z 0d0) (b 0d0) (last-freq nil))
                 (declare (type double-float sr z b))
                 (lambda (inputs)
                   (destructuring-bind (x freq) inputs
                     (let ((x (coerce x 'double-float))
                           (freq (coerce freq 'double-float)))
                       (declare (type double-float x freq))
                       ;; Recompute at start and whenever freq changes.
                       (unless (eql freq last-freq)
                         (setf b (exp (/ (* (* -2d0 pi) (min freq (* 0.49d0 sr))) sr))
                               last-freq freq))
                       (let ((y (+ (* (- 1d0 b) x) (* b z))))
                         (declare (type double-float y))
                         (setf z y)
                         y))))))
  :characteristic (:cutoff freq)
  :description "One-pole lowpass, 6 dB/octave."
  (state (z 0d0))
  (let* ((b (exp (/ (* (* -2d0 pi) (min freq (* 0.49d0 (sample-rate)))) (sample-rate))))
         (y (+ (* (- 1d0 b) in) (* b z))))
    (setf z y)
    y))

;;; Decibels and amplitude. With c = log(10) / 20 (computed in LOAD):
;;; db->amp is 0 when db <= -90, else exp(db * c); amp->db is -90 when amp
;;; <= exp(-90 * c), the value db->amp's formula gives at -90 dB (before its
;;; floor to 0), else (20 / log(10)) * log(amp).
;;; Both values of a SELECT are computed (the unused one may be -inf or NaN);
;;; the references compute only the one chosen. Stateless: on a parameter
;;; (the db type's :convert) they run in UPDATE, when the parameter changes.

(defugen db->amp ((db :range (-120d0 24d0) :default 0d0 :units "dB"))
  :reference (lambda (sr)
               (declare (ignore sr))
               (lambda (inputs)
                 (let ((db (coerce (first inputs) 'double-float)))
                   (declare (type double-float db))
                   (if (<= db -90d0)
                       0d0
                       (exp (* db (/ (log 10d0) 20d0)))))))
  :description "Decibels to amplitude, 10^(db/20); exactly 0 at -90 dB and below."
  (select (<= db -90d0)
          0d0
          (exp (* db (/ (log 10d0) 20d0)))))

(defugen amp->db ((amp :range (0d0 16d0) :default 1d0))
  :reference (lambda (sr)
               (declare (ignore sr))
               (lambda (inputs)
                 (let ((amp (coerce (first inputs) 'double-float)))
                   (declare (type double-float amp))
                   (if (<= amp (exp (* -90d0 (/ (log 10d0) 20d0))))
                       -90d0
                       (* (/ 20d0 (log 10d0)) (log amp))))))
  :description "Amplitude to decibels, 20 log10(amp); -90 at and below exp(-90 log(10)/20), the
value db->amp's formula gives at -90 dB before its floor to 0 (0 and negative amplitudes
included)."
  (select (<= amp (exp (* -90d0 (/ (log 10d0) 20d0))))
          -90d0
          (* (/ 20d0 (log 10d0)) (log amp))))

;;; Delay lines (delays.lisp): (delay-n in time &key max), delay-l and
;;; delay-c. TIME is in seconds, clamped at run time to [0, max] (NaN 0); the
;;; line is sized from :MAX or TIME's range. TIME's declared range, (0 1),
;;; is the test wrapper's (its line, and the reference's, holds 1 s); a
;;; call's line is sized from its own argument. Their output's range is
;;; IN's with 0 (ranges.lisp).

(defmacro define-delay-ugen (name kind description)
  `(defugen ,name ((in) (time :range (0d0 1d0) :default 0d0 :units "s"))
     :reference (lambda (sr) (make-delay-reference ,kind 1d0 sr))
     :description ,(concatenate 'string description "
TIME's declared range, 0 to 1 s, is for the contract tests' wrapper, not a limit: a call's
line is sized from its own TIME or :MAX, up to 2^22 samples at 192 kHz.")
     (%delay-line ,kind in time)))

(define-delay-ugen delay-n :n
  "IN delayed by TIME seconds, rounded down to whole samples (no interpolation); a time of 0
passes IN through. (delay-n in time :max seconds) sizes the line; without :MAX, TIME's range does.")

(define-delay-ugen delay-l :l
  "IN delayed by TIME seconds, linearly interpolated between samples; a time of 0 passes IN
through. (delay-l in time :max seconds) sizes the line; without :MAX, TIME's range does.")

(define-delay-ugen delay-c :c
  "IN delayed by TIME seconds, with SuperCollider's 4-point Hermite (cubic) interpolation; a
time of 0 passes IN through. Below one sample of delay the newest sample stands in for the
not-yet-written one after it (SuperCollider's DelayC reads the line's oldest sample there),
so the output follows the input exactly at 0. (delay-c in time :max seconds) sizes the line;
without :MAX, TIME's range does.")
