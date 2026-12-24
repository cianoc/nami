;;;; Building-block ugens: band-limiting residuals, interpolators, a fast
;;;; tanh, lossless mixing matrices, a phase ramp, filters, envelope
;;;; followers and antiderivative anti-aliasing.
;;;;
;;;; Every one has a :REFERENCE that computes the same operations in the
;;;; same order as its body. A reference for a ugen with an :EXPAND NIL
;;;; multichannel input takes that input as a list of its channels' values,
;;;; and a multichannel ugen's reference returns a list, one value per
;;;; output channel.

(in-package #:nami-ugens-workshop)

(defmacro stateless-reference (lambda-list &body body)
  "A :REFERENCE for a ugen without state: (lambda (sample-rate)) returning
a closure that destructures the inputs by LAMBDA-LIST and evaluates BODY,
with SR bound to the sample rate as a double."
  `(lambda (sample-rate)
     (let ((sr (float sample-rate 1d0)))
       (declare (ignorable sr))
       (lambda (inputs) (destructuring-bind ,lambda-list inputs ,@body)))))

;;; Band-limiting residuals

(defugen polyblep ((phase :range (0 1) :default 0) (dt :range (1/100000 1/2) :default 1/100))
  :description "2-sample polynomial band-limited step residual."
  :reference (stateless-reference (phase dt)
               (let ((a (/ phase dt)) (b (/ (- phase 1d0) dt)))
                 (cond ((< phase dt) (- (- (+ a a) (* a a)) 1d0))
                       ((> phase (- 1d0 dt)) (+ (+ (+ (* b b) b) b) 1d0))
                       (t 0d0))))
  (let ((a (/ phase dt)) (b (/ (- phase 1) dt)))
    (select (< phase dt)
            (- (+ a a) (* a a) 1)
            (select (> phase (- 1 dt)) (+ (* b b) b b 1) 0))))

(setf (documentation 'polyblep 'function)
      "Ugen: the PolyBLEP residual for a ramp PHASE in [0, 1) advancing DT
(frequency / sample rate) per sample. Added to a naive saw (2 PHASE − 1)
with a minus sign, it rounds off the jump at the wrap over the two samples
around it: 2t − t² − 1 with t = PHASE/DT on the first sample after the wrap,
t² + 2t + 1 with t = (PHASE − 1)/DT on the last before it, and 0 elsewhere.

Examples:
(measure:ugen-output '(polyblep :phase 0 :dt 1/100) 1)
=> #(-1.0d0)
(measure:ugen-output '(polyblep :phase 1/2 :dt 1/100) 1)
=> #(0.0d0)
(defsynth polyblep-saw ((freq :range (20 2000) :default 440))
  (out 0 (let* ((phase (phase-advance freq)) (dt (/ freq (sample-rate))))
           (* 1/4 (- (- (* 2 phase) 1) (polyblep phase dt))))))
=> POLYBLEP-SAW")

(defugen polyblamp ((phase :range (0 1) :default 0) (dt :range (1/100000 1/2) :default 1/100))
  :description "2-sample polynomial band-limited ramp residual."
  :reference (stateless-reference (phase dt)
               (let ((a (- (/ phase dt) 1d0)) (b (+ (/ (- phase 1d0) dt) 1d0)))
                 (cond ((< phase dt) (* (* (* (float -1/3 1d0) a) a) a))
                       ((> phase (- 1d0 dt)) (* (* (* (float 1/3 1d0) b) b) b))
                       (t 0d0))))
  (let ((a (- (/ phase dt) 1)) (b (+ (/ (- phase 1) dt) 1)))
    (select (< phase dt)
            (* -1/3 a a a)
            (select (> phase (- 1 dt)) (* 1/3 b b b) 0))))

(setf (documentation 'polyblamp 'function)
      "Ugen: the PolyBLAMP residual, for a corner (a jump in slope) where a
ramp PHASE in [0, 1), advancing DT per sample, wraps: −(t − 1)³/3 with t =
PHASE/DT on the first sample after the wrap, (t + 1)³/3 with t = (PHASE −
1)/DT on the last before it, and 0 elsewhere. Scale it by the size of the
slope change times DT, as for a triangle or a variable-slope saw.

Examples:
(measure:ugen-output '(polyblamp :phase 0 :dt 1/100) 1)
=> #(0.3333333333333333d0)
(measure:ugen-output '(polyblamp :phase 1/2 :dt 1/100) 1)
=> #(0.0d0)")

;;; Interpolation. Y0 .. Y3 are samples at positions −1, 0, 1 and 2; FRAC,
;;; in [0, 1], is the position between Y1 and Y2.

(defugen hermite4 ((frac :range (0 1) :default 1/2) y0 y1 y2 y3)
  :description "4-point cubic Hermite (Catmull-Rom) interpolation."
  :reference (stateless-reference (frac y0 y1 y2 y3)
               (let* ((c1 (* 0.5d0 (- y2 y0)))
                      (c2 (- (+ (- y0 (* 2.5d0 y1)) (* 2d0 y2)) (* 0.5d0 y3)))
                      (c3 (+ (* 0.5d0 (- y3 y0)) (* 1.5d0 (- y1 y2)))))
                 (+ (* (+ (* (+ (* c3 frac) c2) frac) c1) frac) y1)))
  (let* ((c1 (* 1/2 (- y2 y0)))
         (c2 (- (+ (- y0 (* 5/2 y1)) (* 2 y2)) (* 1/2 y3)))
         (c3 (+ (* 1/2 (- y3 y0)) (* 3/2 (- y1 y2)))))
    (+ (* (+ (* (+ (* c3 frac) c2) frac) c1) frac) y1)))

(setf (documentation 'hermite4 'function)
      "Ugen: the value at FRAC (in [0, 1], between Y1 and Y2) of the cubic
Hermite (Catmull-Rom) spline through Y0 .. Y3, samples at positions −1, 0,
1 and 2. It passes through Y1 and Y2, with slopes (Y2 − Y0)/2 and (Y3 −
Y1)/2 there, so it is exact on quadratics.

Examples:
(measure:ugen-output '(hermite4 :frac 1/2) 1 :inputs (list (measure:dc 1 1) (measure:dc 1 0) (measure:dc 1 1) (measure:dc 1 4)))
=> #(0.25d0)
(measure:ugen-output '(hermite4 :frac 0) 1 :inputs (list (measure:dc 1 1) (measure:dc 1 0) (measure:dc 1 1) (measure:dc 1 4)))
=> #(0.0d0)")

(defugen lagrange-interp ((frac :range (0 1) :default 1/2) y0 y1 y2 y3)
  :description "4-point Lagrange interpolation."
  :reference (stateless-reference (frac y0 y1 y2 y3)
               (let* ((xm1 (- frac 1d0)) (xm2 (- frac 2d0)) (xp1 (+ frac 1d0))
                      (h0 (/ (* (* frac xm1) xm2) -6d0))
                      (h1 (/ (* (* xp1 xm1) xm2) 2d0))
                      (h2 (/ (* (* xp1 frac) xm2) -2d0))
                      (h3 (/ (* (* xp1 frac) xm1) 6d0)))
                 (+ (+ (+ (* h0 y0) (* h1 y1)) (* h2 y2)) (* h3 y3))))
  (let* ((xm1 (- frac 1)) (xm2 (- frac 2)) (xp1 (+ frac 1))
         (h0 (/ (* frac xm1 xm2) -6))
         (h1 (/ (* xp1 xm1 xm2) 2))
         (h2 (/ (* xp1 frac xm2) -2))
         (h3 (/ (* xp1 frac xm1) 6)))
    (+ (* h0 y0) (* h1 y1) (* h2 y2) (* h3 y3))))

(setf (documentation 'lagrange-interp 'function)
      "Ugen: the value at FRAC (in [0, 1], between Y1 and Y2) of the cubic
through Y0 .. Y3, samples at positions −1, 0, 1 and 2 (4-point Lagrange
interpolation), so it is exact on cubics. Each weight is its product of
(FRAC − position) terms divided by its denominator (−6, 2, −2, 6).

Examples:
(measure:ugen-output '(lagrange-interp :frac 1/2) 1 :inputs (list (measure:dc 1 -1) (measure:dc 1 0) (measure:dc 1 1) (measure:dc 1 8)))
=> #(0.125d0)")

;;; A fast tanh

(defugen tanh-fast (x)
  :description "Rational tanh approximation, monotonic and within [-1, 1]."
  :output-range (-1 1)
  :reference (stateless-reference (x)
               (let* ((c (min (max x -3d0) 3d0)) (c2 (* c c)))
                 (/ (* c (+ 27d0 c2)) (+ 27d0 (* 9d0 c2)))))
  (let* ((c (clamp x -3 3)) (c2 (* c c)))
    (/ (* c (+ 27 c2)) (+ 27 (* 9 c2)))))

(setf (documentation 'tanh-fast 'function)
      "Ugen: an approximation of tanh X, c (27 + c²) / (27 + 9 c²) with c =
X clamped to [−3, 3]. It is odd, monotonic (its slope, 9 (c² − 9)² / (27 +
9 c²)², is never negative), exactly ±1 from |X| = 3 on, with zero slope
there, so it has no corner, and costs no transcendental function. It is
an approximation: it differs from tanh by up to about 0.024 (near |X| =
1.57), so use it where shape matters more than exact values.

Examples:
(measure:ugen-output '(tanh-fast) 3 :inputs (list (map '(vector double-float) (lambda (x) (float x 1d0)) '(0 3 -10))))
=> #(0.0d0 1.0d0 -1.0d0)
(list (format nil \"~,3F\" (aref (measure:ugen-output '(tanh-fast) 1 :inputs (list (measure:dc 1 1/2))) 0))
      (format nil \"~,3F\" (tanh 0.5d0)))
=> (\"0.466\" \"0.462\")")

;;; Lossless mixing matrices, on an :EXPAND NIL input of a fixed width, or, for
;;; HOUSEHOLDER-MIX, of any.

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun hadamard-stages (values plus minus)
    "The fast Walsh-Hadamard transform of VALUES (a list, its length a power
of two), in natural (Sylvester) order, with (FUNCALL PLUS a b) and
(FUNCALL MINUS a b) for each butterfly."
    (let ((v (coerce values 'vector)) (n (length values)))
      (loop for h = 1 then (* h 2) while (< h n)
            do (setf v (let ((w (copy-seq v)))
                         (dotimes (j n w)
                           (when (zerop (logand j h))
                             (setf (aref w j) (funcall plus (aref v j) (aref v (+ j h)))
                                   (aref w (+ j h)) (funcall minus (aref v j) (aref v (+ j h)))))))))
      (coerce v 'list))))

(defun hadamard-reference (scale)
  (lambda (sample-rate)
    (declare (ignore sample-rate))
    (lambda (inputs)
      (mapcar (lambda (v) (* scale v))
              (hadamard-stages (first inputs) #'+ #'-)))))

(defmacro define-hadamard (name width scale reference-scale)
  `(defugen ,name ((x :expand nil :width ,width))
     :description ,(format nil "Normalised ~D-channel Hadamard matrix." width)
     :reference (hadamard-reference ,reference-scale)
     (let ((k ,scale))
       (list ,@(mapcar (lambda (form) `(* k ,form))
                       (hadamard-stages (loop for i below width collect `(chan x ,i))
                                        (lambda (a b) `(+ ,a ,b))
                                        (lambda (a b) `(- ,a ,b))))))))

(define-hadamard hadamard-4 4 1/2 0.5d0)
(define-hadamard hadamard-8 8 (/ 1 (sqrt 8)) (/ 1d0 (sqrt 8d0)))

(setf (documentation 'hadamard-4 'function)
      "Ugen: X, 4 channels (an :EXPAND NIL input; any other number is a
compile error), times the Hadamard matrix
of order 4 scaled by 1/2, which makes it orthogonal (energy preserving)
and its own inverse. Computed as a fast Walsh-Hadamard transform, in
natural (Sylvester) order: output i is (1/2) Σ (−1)^popcount(i AND j) x_j.
Returns 4 channels. For feedback delay networks and diffusers.

Examples:
(defsynth hadamard-4-example ((a 1) (b 2) (c 3) (d 4)) (out 0 (hadamard-4 (list a b c d))))
=> HADAMARD-4-EXAMPLE
(mapcar (lambda (channel) (aref channel 0)) (measure:run-synthdef 'hadamard-4-example :frames 1))
=> (5.0d0 -1.0d0 -2.0d0 0.0d0)")

(setf (documentation 'hadamard-8 'function)
      "Ugen: X, 8 channels (an :EXPAND NIL input; any other number is a
compile error), times the Hadamard matrix
of order 8 scaled by 1/√8, which makes it orthogonal and its own inverse.
Computed as a fast Walsh-Hadamard transform, then scaled; natural
(Sylvester) order, as HADAMARD-4. Returns 8 channels.

Examples:
(defsynth hadamard-8-example () (out 0 (hadamard-8 (list 1 0 0 0 0 0 0 0))))
=> HADAMARD-8-EXAMPLE
(remove-duplicates (mapcar (lambda (channel) (format nil \"~,6F\" (aref channel 0))) (measure:run-synthdef 'hadamard-8-example :frames 1)) :test #'string=)
=> (\"0.353553\")")

(defun householder-reference (k)
  (lambda (sample-rate)
    (declare (ignore sample-rate))
    (lambda (inputs)
      (let* ((xs (first inputs)) (s (reduce #'+ xs)))
        (mapcar (lambda (x) (- x (* k s))) xs)))))

(defmacro define-householder (name width)
  (let ((k (/ 2 width)))
    `(defugen ,name ((x :expand nil :width ,width))
       :description ,(format nil "~D-channel Householder reflection, x − (2/~D) Σx." width width)
       :reference (householder-reference ,(float k 1d0))
       (let ((s (+ ,@(loop for i below width collect `(chan x ,i)))))
         (list ,@(loop for i below width collect `(- (chan x ,i) (* ,k s))))))))

(define-householder householder-4 4)
(define-householder householder-8 8)

(setf (documentation 'householder-4 'function)
      "Ugen: X, 4 channels (an :EXPAND NIL input; any other number is a
compile error), reflected: x_i − (1/2) Σ
x_j, the Householder matrix I − (2/4) 1 1ᵀ, orthogonal and its own
inverse, at one multiply per channel. Returns 4 channels.

Examples:
(defsynth householder-4-example ((a 1) (b 2) (c 3) (d 4)) (out 0 (householder-4 (list a b c d))))
=> HOUSEHOLDER-4-EXAMPLE
(mapcar (lambda (channel) (aref channel 0)) (measure:run-synthdef 'householder-4-example :frames 1))
=> (-4.0d0 -3.0d0 -2.0d0 -1.0d0)")

(setf (documentation 'householder-8 'function)
      "Ugen: X, 8 channels (an :EXPAND NIL input; any other number is a
compile error), reflected: x_i − (1/4) Σ
x_j, the Householder matrix I − (2/8) 1 1ᵀ. Returns 8 channels.

Examples:
(defsynth householder-8-example () (out 0 (householder-8 (list 1 0 0 0 0 0 0 0))))
=> HOUSEHOLDER-8-EXAMPLE
(mapcar (lambda (channel) (aref channel 0)) (measure:run-synthdef 'householder-8-example :frames 1))
=> (0.75d0 -0.25d0 -0.25d0 -0.25d0 -0.25d0 -0.25d0 -0.25d0 -0.25d0)")

(defugen householder-mix ((x :expand nil))
  :description "Householder reflection of any number N of channels, x − (2/N) Σx."
  :reference (lambda (sample-rate)
               (declare (ignore sample-rate))
               (lambda (inputs)
                 ;; One channel comes as a number, several as a list.
                 (let* ((xs (if (listp (first inputs)) (first inputs) inputs))
                        (k (/ 2d0 (length xs)))
                        (s (reduce #'+ xs)))
                   (mapcar (lambda (x) (- x (* k s))) xs))))
  (- x (* (/ 2 (f64 (length x))) (mix x))))

(setf (documentation 'householder-mix 'function)
      "Ugen: X, N channels for any N (an :EXPAND NIL input), reflected: x_i −
(2/N) Σ x_j, the Householder matrix I − (2/N) 1 1ᵀ, orthogonal and its own
inverse, at one multiply for all N channels. Returns N channels. At N = 4 and 8
its output is HOUSEHOLDER-4's and HOUSEHOLDER-8's, bit for bit. Every channel
reaches every other with a gain of −2/N, so a large N mixes little: at N = 4 all
16 gains are ±1/2.

Contract tests need its width: (measure:define-contract-tests :ugens
(householder-mix) :input-widths ((householder-mix :x 8))).

Examples:
(defsynth householder-mix-example ((a 1) (b 2) (c 3)) (out 0 (householder-mix (list a b c))))
=> HOUSEHOLDER-MIX-EXAMPLE
(mapcar (lambda (channel) (aref channel 0)) (measure:run-synthdef 'householder-mix-example :frames 1))
=> (-3.0d0 -2.0d0 -1.0d0)")

;;; A phase ramp

(defugen phase-advance ((freq :range (0 24000) :default 440)
                        (reset :range (0 1) :default 0))
  :description "A [0, 1) phase ramp at FREQ, reset on a rising edge of RESET."
  :characteristic (:fundamental freq)
  :output-range (0 1)
  :reference (lambda (sample-rate)
               (let ((sr (float sample-rate 1d0)) (phase 0d0) (prev 0d0))
                 (lambda (inputs)
                   (destructuring-bind (freq reset) inputs
                     (let* ((p (if (and (> reset 0d0) (<= prev 0d0)) 0d0 phase))
                            (q (+ p (/ freq sr))))
                       (setf phase (- q (ffloor q)) prev reset)
                       p)))))
  (state (phase 0) (prev 0))
  (let* ((p (select (* (> reset 0) (<= prev 0)) 0 phase))
         (q (+ p (/ freq (sample-rate)))))
    (setf phase (- q (floor q)))
    (setf prev reset)
    p))

(setf (documentation 'phase-advance 'function)
      "Ugen: a phase ramp in [0, 1) that advances FREQ / sample rate each
sample and wraps, starting at 0. A sample where RESET is above 0 and was
not on the sample before (a rising edge) outputs 0 and the ramp continues
from there. FREQ may be negative (the ramp runs down). Its output is the
phase before the sample's advance.

Examples:
(measure:ugen-output '(phase-advance :freq 12000) 6)
=> #(0.0d0 0.25d0 0.5d0 0.75d0 0.0d0 0.25d0)
(defsynth phase-advance-example ((freq :range (1 1000) :default 220))
  (out 0 (* 1/4 (sin (* 2 pi (phase-advance freq))))))
=> PHASE-ADVANCE-EXAMPLE")

;;; Filters

(defugen tpt-1pole (in (freq :range (1 20000) :default 1000 :units "Hz"))
  :description "Zero-delay-feedback (TPT) one-pole lowpass."
  :characteristic (:cutoff freq)
  :reference (lambda (sample-rate)
               (let ((sr (float sample-rate 1d0)) (s 0d0))
                 (lambda (inputs)
                   (destructuring-bind (x freq) inputs
                     (let* ((f (min (max freq 0d0) (* 0.49d0 sr)))
                            (g (tan (/ (* pi f) sr)))
                            (gg (/ g (+ 1d0 g)))
                            (v (* (- x s) gg))
                            (y (+ v s)))
                       (setf s (+ y v))
                       y)))))
  (state (s 0))
  (let* ((g (tan (/ (* pi (freq-clamp freq)) (sample-rate))))
         (gg (/ g (+ 1 g)))
         (v (* (- in s) gg))
         (y (+ v s)))
    (setf s (+ y v))
    y))

(setf (documentation 'tpt-1pole 'function)
      "Ugen: a one-pole lowpass by the topology-preserving transform
(trapezoidal integration, zero-delay feedback): g = tan(π f / sr), G = g /
(1 + g), v = G (x − s), y = v + s, then s = y + v, with f = (freq-clamp
FREQ). The bilinear transform with prewarping puts its −3 dB point exactly
at FREQ, and it stays stable and well behaved under fast modulation of
FREQ. The highpass output is IN − y. The building block of ladder and SVF
filters.

Examples:
(format nil \"~,2F dB\" (measure:magnitude-at (measure:measure-response '(tpt-1pole :freq 1000)) 1000))
=> \"-3.01 dB\"")

(defugen allpass-1 (in (coeff :range (-99/100 99/100) :default 1/2))
  :description "First-order allpass, H(z) = (c + z⁻¹) / (1 + c z⁻¹)."
  :reference (lambda (sample-rate)
               (declare (ignore sample-rate))
               (let ((x1 0d0) (y1 0d0))
                 (lambda (inputs)
                   (destructuring-bind (x c) inputs
                     (let ((y (- (+ (* c x) x1) (* c y1))))
                       (setf x1 x y1 y)
                       y)))))
  (state (x1 0) (y1 0))
  (let ((y (- (+ (* coeff in) x1) (* coeff y1))))
    (setf x1 in)
    (setf y1 y)
    y))

(setf (documentation 'allpass-1 'function)
      "Ugen: the first-order allpass y = c x + x[n−1] − c y[n−1], H(z) = (c
+ z⁻¹) / (1 + c z⁻¹) with c = COEFF: unity gain at every frequency, a phase
falling from 0 at DC to −π at Nyquist. Stable for |COEFF| < 1. For phasers,
dispersion and fractional delays (see THIRAN-1).

Examples:
(measure:ugen-output '(allpass-1 :coeff 1/2) 3 :inputs (list (measure:impulse 3)))
=> #(0.5d0 0.75d0 -0.375d0)")

(defugen thiran-1 (in (delay :range (1/2 3/2) :default 1))
  :description "First-order Thiran allpass: a fractional delay of DELAY samples."
  :reference (lambda (sample-rate)
               (declare (ignore sample-rate))
               (let ((x1 0d0) (y1 0d0))
                 (lambda (inputs)
                   (destructuring-bind (x delay) inputs
                     (let* ((d (min (max delay 0.5d0) 1.5d0))
                            (a (/ (- 1d0 d) (+ 1d0 d)))
                            (y (- (+ (* a x) x1) (* a y1))))
                       (setf x1 x y1 y)
                       y)))))
  (let* ((d (clamp delay 1/2 3/2))
         (a (/ (- 1 d) (+ 1 d))))
    (allpass-1 in a)))

(setf (documentation 'thiran-1 'function)
      "Ugen: a fractional delay of DELAY samples (clamped to [1/2, 3/2],
where it is most accurate), as ALLPASS-1 with coefficient (1 − d) / (1 +
d), the first-order Thiran allpass. Its group delay is DELAY at DC and
stays close to it up to a few kHz; its gain is 1 everywhere. For tuning
waveguides and the fractional part of delay lines. The delay is deliberate
and set by DELAY, like DELAY-N's, so it declares no latency.

Examples:
(measure:ugen-output '(thiran-1 :delay 1) 3 :inputs (list (measure:impulse 3)))
=> #(0.0d0 1.0d0 0.0d0)")

;;; Envelope followers

(defugen ar-smoother (d (attack :range (1/100000 100) :default 1/100 :units "s")
                        (release :range (1/100000 100) :default 1/10 :units "s"))
  :description "One-pole smoother of D with separate rise and fall time constants."
  (state (env 0))
  (let* ((c (select (> d env) (tau->coeff attack) (tau->coeff release)))
         (e (+ (* (- 1 c) d) (* c env))))
    (setf env e)
    e))

(defun ar-reference (detector output)
  "The reference of an ENV-FOLLOW-AR mode: DETECTOR maps the input to what
is smoothed, OUTPUT maps the smoothed value to the output."
  (lambda (sample-rate)
    (let ((sr (float sample-rate 1d0)) (env 0d0))
      (lambda (inputs)
        (destructuring-bind (x attack release) inputs
          (let* ((d (funcall detector x))
                 (c (if (> d env)
                        (exp (/ -1d0 (* attack sr)))
                        (exp (/ -1d0 (* release sr)))))
                 (e (+ (* (- 1d0 c) d) (* c env))))
            (setf env e)
            (funcall output e)))))))

(define-ugen-family env-follow-ar
    (in (attack :range (1/100000 100) :default 1/100 :units "s")
        (release :range (1/100000 100) :default 1/10 :units "s"))
    ()
  (peak :description "Peak follower with attack and release times."
        :reference (ar-reference #'abs #'identity)
        :documentation "Ugen: the level of IN, |IN| smoothed by a one-pole
whose time constant is ATTACK (seconds) while |IN| is above the output and
RELEASE while it is below (TAU->COEFF of each). A DC step from 0 to 1 reaches
1 − 1/e, about 63%, after ATTACK. The detector of compressors, gates and
limiters. ENV-FOLLOW-AR-RMS follows the RMS level instead.

Examples:
(format nil \"~,3F\" (aref (measure:ugen-output '(env-follow-ar-peak :attack 1/100) 480 :inputs (list (measure:dc 480 -1))) 479))
=> \"0.632\""
        (ar-smoother (abs in) attack release))
  (rms :description "RMS follower with attack and release times."
       :reference (ar-reference (lambda (x) (* x x)) #'sqrt)
       :documentation "Ugen: the RMS level of IN: IN² smoothed as in
ENV-FOLLOW-AR-PEAK (time constant ATTACK while rising, RELEASE while
falling), then its square root. For a steady sine of amplitude A it settles
at A/√2, with a ripple at twice the sine's frequency that a longer RELEASE
reduces.

Examples:
(format nil \"~,3F\" (aref (measure:ugen-output '(env-follow-ar-rms :attack 1/1000) 4800 :inputs (list (measure:dc 4800 -1/2))) 4799))
=> \"0.500\""
       (sqrt (ar-smoother (* in in) attack release))))

;;; Antiderivative anti-aliasing for tanh

(defugen tanh-exp (u)
  :description "tanh U, from one exp."
  (let ((e (exp (* -2 (abs u)))))
    (* (select (< u 0) -1 1) (/ (- 1 e) (+ 1 e)))))

(defugen log-cosh (x)
  :description "log cosh X, without overflow."
  (- (+ (abs x) (log (+ 1 (exp (* -2 (abs x)))))) (log 2)))

(defun tanh-exp-reference (u)
  (let ((e (exp (* -2d0 (abs u)))))
    (* (if (< u 0d0) -1d0 1d0) (/ (- 1d0 e) (+ 1d0 e)))))

(defun log-cosh-reference (x)
  (- (+ (abs x) (log (+ 1d0 (exp (* -2d0 (abs x)))))) (log 2d0)))

(defugen adaa-1 (in)
  :description "tanh with first-order antiderivative anti-aliasing."
  :reference (lambda (sample-rate)
               (declare (ignore sample-rate))
               (let ((x1 0d0) (f1 0d0))
                 (lambda (inputs)
                   (let* ((x (first inputs))
                          (f (log-cosh-reference x))
                          (dx (- x x1))
                          (y (if (< (abs dx) 1d-5)
                                 (tanh-exp-reference (* 0.5d0 (+ x x1)))
                                 (/ (- f f1) dx))))
                     (setf x1 x f1 f)
                     y))))
  (state (x1 0) (f1 0))
  (let* ((f (log-cosh in))
         (dx (- in x1))
         (y (select (< (abs dx) 1/100000)
                    (tanh-exp (* 1/2 (+ in x1)))
                    (/ (- f f1) dx))))
    (setf x1 in)
    (setf f1 f)
    y))

(setf (documentation 'adaa-1 'function)
      "Ugen: tanh IN with first-order antiderivative anti-aliasing: (F(x) −
F(x[n−1])) / (x − x[n−1]) with F = log cosh, the antiderivative of tanh,
which is the mean of tanh over the segment between the two samples. Where
the two are within 1e-5 of each other the quotient is ill-conditioned, and
it gives tanh of their midpoint instead. It delays by half a sample and
rolls off the top octave slightly, in exchange for much less aliasing than
tanh at the same rate.

Examples:
(format nil \"~,6F\" (aref (measure:ugen-output '(adaa-1) 2 :inputs (list (measure:dc 2 1))) 1))
=> \"0.761594\"")
