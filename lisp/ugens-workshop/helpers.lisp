;;;; Starter helpers for writing ugens.
;;;;
;;;; The first five are ugens: a call inlines their body at the call site,
;;;; like any ugen's, so they cost what the same arithmetic written out would.
;;;; DEFUGEN takes no docstring, so each gets one with (SETF DOCUMENTATION)
;;;; as a function, where DOCUMENTATION and the doc tooling find it.
;;;;
;;;; Each helper ugen's body and the Lisp it would take to compute the same
;;;; value in a :REFERENCE are written the same way, operation for operation,
;;;; so a ugen built on them can match its reference bit for bit:
;;;;
;;;;   (clamp x lo hi)      (min (max x lo) hi)
;;;;   (freq-clamp f)       (min (max f 0d0) (* 0.49d0 sr))
;;;;   (hz->pole f)         (exp (/ (* (* -2d0 pi) f) sr))
;;;;   (tau->coeff tau)     (exp (/ -1d0 (* tau sr)))
;;;;   (t60->coeff t60)     (exp (/ (* -3d0 (log 10d0)) (* t60 sr)))

(in-package #:nami-ugens-workshop)

(defugen clamp (x (lo :range (-1000000 1000000) :default -1)
                  (hi :range (-1000000 1000000) :default 1))
  :description "X limited to [LO, HI]."
  (min (max x lo) hi))

(setf (documentation 'clamp 'function)
      "Ugen: X limited to [LO, HI] (default −1 and 1), as (min (max x lo)
hi). LO should not exceed HI (if it does, the result is HI). Range analysis
sees the bound, so a value clamped to a literal range has that range. LO's
and HI's ranges only tell the contract tests to treat them as parameters;
any value works.

Examples:
(measure:ugen-output '(clamp :lo -1 :hi 1) 3 :inputs (list (map '(vector double-float) (lambda (x) (float x 1d0)) '(-2 1/2 3))))
=> #(-1.0d0 0.5d0 1.0d0)
(defsynth clamp-example ((x :range (-10 10))) (out 0 (clamp x -1 1)))
=> CLAMP-EXAMPLE
(multiple-value-list (synthdef-value-range 'clamp-example '(clamp x -1 1)))
=> (-1.0d0 1.0d0 NIL)")

(defugen freq-clamp (freq)
  :description "FREQ limited to [0, 0.49 × the sample rate]."
  (clamp freq 0 (* 49/100 (sample-rate))))

(setf (documentation 'freq-clamp 'function)
      "Ugen: FREQ (Hz) limited to [0, 0.49 × the sample rate], so a
coefficient computed from it stays below Nyquist and never goes negative,
whatever the caller sends. In a reference, (min (max freq 0d0) (* 0.49d0
sr)).

Examples:
(measure:ugen-output '(freq-clamp) 3 :inputs (list (map '(vector double-float) (lambda (x) (float x 1d0)) '(-5 1000 30000))))
=> #(0.0d0 1000.0d0 23520.0d0)")

(defugen hz->pole ((freq :range (0 24000) :default 1000 :units "Hz"))
  :description "The pole exp(-2π FREQ / sr) of a one-pole lowpass at FREQ."
  (exp (/ (* -2 pi freq) (sample-rate))))

(setf (documentation 'hz->pole 'function)
      "Ugen: the pole b = exp(-2π FREQ / sr) of a one-pole lowpass y = (1 −
b) x + b y[n−1] whose cutoff is FREQ (Hz). It does not clamp FREQ: pass it
through FREQ-CLAMP first when the caller may send anything. In a
reference, (exp (/ (* (* -2d0 pi) freq) sr)).

Examples:
(format nil \"~,6F\" (aref (measure:ugen-output '(hz->pole :freq 1000) 1) 0))
=> \"0.877306\"
(format nil \"~,6F\" (exp (/ (* -2 pi 1000) 48000)))
=> \"0.877306\"")

(defugen tau->coeff ((tau :range (1/100000 100) :default 1/100 :units "s"))
  :description "The one-pole coefficient exp(-1 / (TAU sr)) for time constant TAU."
  (exp (/ -1 (* tau (sample-rate)))))

(setf (documentation 'tau->coeff 'function)
      "Ugen: the coefficient b = exp(−1 / (TAU × sr)) with which y = (1 − b)
x + b y[n−1] follows a step in its input to within 1/e (about 63%) after TAU
seconds: the usual smoother, envelope follower or lag. In a reference, (exp
(/ -1d0 (* tau sr))).

Examples:
(format nil \"~,6F\" (aref (measure:ugen-output '(tau->coeff :tau 1/100) 1) 0))
=> \"0.997919\"
(defugen tau-example (in) (state (z 0)) (setf z (let ((b (tau->coeff 1/100))) (+ (* (- 1 b) in) (* b z)))) z)
=> TAU-EXAMPLE
(format nil \"~,3F\" (aref (measure:ugen-output '(tau-example) 480 :inputs (list (measure:dc 480 1))) 479))
=> \"0.632\"")

(defugen t60->coeff ((t60 :range (1/100000 100) :default 1 :units "s"))
  :description "The per-sample gain 10^(-3 / (T60 sr)) that decays 60 dB in T60."
  (exp (/ (* -3 (log 10)) (* t60 (sample-rate)))))

(setf (documentation 't60->coeff 'function)
      "Ugen: the per-sample gain g = 10^(−3 / (T60 × sr)), computed as exp(−3
ln 10 / (T60 × sr)), under which a signal multiplied by g every sample falls
by 60 dB in T60 seconds. For a feedback loop of D samples, the loop gain is
g^D, or T60->COEFF of T60 / D. In a reference, (exp (/ (* -3d0 (log 10d0))
(* t60 sr))).

Examples:
(format nil \"~,6F\" (aref (measure:ugen-output '(t60->coeff :t60 1) 1) 0))
=> \"0.999856\"
(defugen t60-example () (state (y 1)) (let ((out y)) (setf y (* y (t60->coeff 1/10))) out))
=> T60-EXAMPLE
(format nil \"~,1F dB\" (* 20 (log (aref (measure:ugen-output '(t60-example) 4801) 4800) 10)))
=> \"-60.0 dB\"")

;;; Measurement helpers

(defun measure-null-test (a b)
  "Subtracts signal B from signal A, two vectors of reals of the same
length, sample by sample, and measures what is left. Returns a plist:
:PEAK-DB, the largest |a − b| in dB relative to 1 (full scale); :RMS-DB,
the RMS of a − b in dB relative to 1; :MAX-DIFFERENCE, the largest |a −
b|, a double; and :AT, the index of its first occurrence (NIL when A and B
are equal everywhere). Equal signals null completely: both dB values are
then negative infinity, and :MAX-DIFFERENCE is 0. Signals a NaN anywhere
gives a NaN difference, which counts as larger than any number. Signals
an error if the lengths differ.

Examples:
(measure-null-test #(0.5d0 0.25d0) #(0.5d0 0.25d0))
=> (:PEAK-DB #.SB-EXT:DOUBLE-FLOAT-NEGATIVE-INFINITY :RMS-DB #.SB-EXT:DOUBLE-FLOAT-NEGATIVE-INFINITY :MAX-DIFFERENCE 0.0d0 :AT NIL)
(let ((r (measure-null-test #(0.5d0 0.25d0 0d0 0d0) #(0.5d0 0.25d0 0.001d0 0d0))))
  (list (format nil \"~,1F\" (getf r :peak-db)) (format nil \"~,1F\" (getf r :rms-db)) (getf r :at)))
=> (\"-60.0\" \"-66.0\" 2)
(getf (measure-null-test (measure:ugen-output '(onepole :freq 1000) 256 :inputs (list (measure:white-noise 256 :seed 1)))
                         (measure:ugen-output '(onepole :freq 1000) 256 :inputs (list (measure:white-noise 256 :seed 1))))
      :max-difference)
=> 0.0d0"
  (unless (= (length a) (length b))
    (error "measure-null-test: the signals' lengths differ (~D and ~D)."
           (length a) (length b)))
  (let ((n (length a)) (peak 0d0) (at nil) (sum 0d0))
    (dotimes (i n)
      (let ((d (abs (- (float (elt a i) 1d0) (float (elt b i) 1d0)))))
        (when (or (and (sb-ext:float-nan-p d)
                       (not (and at (sb-ext:float-nan-p peak))))
                  (and (not (sb-ext:float-nan-p peak)) (> d peak)))
          (setf peak d at i))
        (incf sum (* d d))))
    (flet ((db (x)
             (cond ((sb-ext:float-nan-p x) x)
                   ((zerop x) sb-ext:double-float-negative-infinity)
                   (t (* 20 (log x 10d0))))))
      (list :peak-db (db peak)
            :rms-db (db (if (zerop n) 0d0 (sqrt (/ sum n))))
            :max-difference peak
            :at at))))

(defun reference-mismatch (ugen params &key (frames 4096) (sample-rate 48000)
                                            (block-size measure:*block-size*))
  "The first sample where UGEN's compiled output and its :REFERENCE
differ, or NIL when they agree bit for bit on all FRAMES samples. UGEN's
first input is its audio input, fed white noise (seed 1); PARAMS lists the
values of its other inputs, in order. The compiled ugen runs in its test
wrapper at SAMPLE-RATE (default 48000) and BLOCK-SIZE (default
MEASURE:*BLOCK-SIZE*, 64), the reference at SAMPLE-RATE.

The function from docs/guides/writing-ugens.md, with SAMPLE-RATE and
BLOCK-SIZE added. Remove it once the contract tests check :REFERENCE (plan
3b2).

Examples:
(reference-mismatch 'onepole '(1234.5d0))
=> NIL
(reference-mismatch 'onepole '(1234.5d0) :sample-rate 96000 :block-size 1)
=> NIL"
  (let* ((noise (measure:white-noise frames :seed 1))
         (keys (mapcar (lambda (input) (intern (symbol-name (first input)) :keyword))
                       (rest (getf (ugen-metadata ugen) :inputs))))
         (got (let ((measure:*block-size* block-size))
                (measure:ugen-output (cons ugen (mapcan #'list keys params)) frames
                                     :inputs (list noise) :sample-rate sample-rate)))
         (ref (funcall (getf (ugen-metadata ugen) :reference) sample-rate))
         (want (map '(vector double-float) (lambda (x) (funcall ref (cons x params))) noise)))
    (mismatch got want)))
