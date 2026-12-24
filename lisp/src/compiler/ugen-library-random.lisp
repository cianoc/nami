(in-package #:nami)

;;;; The random ugens (spec, "Random numbers"). Each is built on
;;;; (%random-bits) (COMPILE-RANDOM-BITS, graph.lisp), a u64 a sample from a
;;;; xoshiro256** generator that START seeds from the node's seed plus the
;;;; call's number, so a node's output repeats exactly for the same seed. A
;;;; multichannel call is one call per channel, each with its own stream.
;;;;
;;;; None declares a :REFERENCE: a reference closure is given no seed. The
;;;; known answers of tools/xoshiro-ref.c and nami-engine/measure's
;;;; WHITE-NOISE take its place (lisp/tests/random-tests.lisp).
;;;;
;;;; 1.1102230246251565d-16 is 2^-53: the top 53 bits of a u64 times it are
;;;; uniform in [0, 1). Literals are doubles, as in ugen-library.lisp.

;;; White: u = (bits >> 11) * 2^-53; y = u * 2 - 1, as measure's WHITE-NOISE.

(defugen white-noise ()
  :description "White noise: every sample uniform in [-1, 1)."
  :output-range (-1 1)
  (- (* (* (f64 (ash (%random-bits) -11)) 1.1102230246251565d-16) 2d0) 1d0))

(defugen rand-bipolar ()
  :description "A new random number every sample, uniform in [-1, 1)."
  :output-range (-1 1)
  (- (* (* (f64 (ash (%random-bits) -11)) 1.1102230246251565d-16) 2d0) 1d0))

(defugen rand-uniform ((lo :range (-1d6 1d6) :default 0d0) (hi :range (-1d6 1d6) :default 1d0))
  :description "A new random number every sample, uniform from LO to HI."
  (+ lo (* (- hi lo) (* (f64 (ash (%random-bits) -11)) 1.1102230246251565d-16))))

;;; floor(lo + u * (hi - lo + 1)), at most hi (the product can round up).

(defugen irand ((lo :range (-1d6 1d6) :default 0d0) (hi :range (-1d6 1d6) :default 1d0))
  :description "A new random integer (i64) every sample, from LO to HI, both included, each equally likely (LO and HI whole numbers, LO <= HI)."
  (i64 (min (floor (+ lo (* (* (f64 (ash (%random-bits) -11)) 1.1102230246251565d-16)
                            (+ (- hi lo) 1d0))))
            hi)))

;;; One draw u a sample, p = density / sr: an impulse when u < p, of
;;; amplitude u / p, which is then uniform in [0, 1).

(defugen dust ((density :range (0d0 24000d0) :default 10d0 :units "Hz"))
  :description "Random impulses, DENSITY a second on average, each of a random amplitude from 0 to 1; 0 between them."
  :output-range (0 1)
  (let ((u (* (f64 (ash (%random-bits) -11)) 1.1102230246251565d-16))
        (p (/ density (sample-rate))))
    (select (< u p) (/ u p) 0d0)))

;;; Low-frequency noise: a new target x in [-1, 1) whenever the phase, which
;;; starts at 1 and advances by freq / sr, has reached 1 (so at sample 0).
;;; A number is drawn every sample; the others are not used.

(defugen lf-noise0 ((freq :range (0 (:nyquist 1)) :default 500d0 :units "Hz"))
  :description "Steps: FREQ times a second, a new random level in [-1, 1), held until the next."
  :output-range (-1 1)
  (state (phase 1d0) (level 0d0))
  (let* ((x (- (* (* (f64 (ash (%random-bits) -11)) 1.1102230246251565d-16) 2d0) 1d0))
         (y (select (>= phase 1d0) x level)))
    (setf level y)
    (setf phase (+ (- phase (floor phase)) (/ freq (sample-rate))))
    y))

(defugen lf-noise1 ((freq :range (0 (:nyquist 1)) :default 500d0 :units "Hz"))
  :description "Ramps: straight lines between random levels in [-1, 1), FREQ of them a second, starting from 0."
  :output-range (-1 1)
  (state (phase 1d0) (from 0d0) (to 0d0))
  (let* ((x (- (* (* (f64 (ash (%random-bits) -11)) 1.1102230246251565d-16) 2d0) 1d0))
         (new (>= phase 1d0))
         (a (select new to from))
         (b (select new x to))
         (p (- phase (floor phase))))
    (setf from a)
    (setf to b)
    (setf phase (+ p (/ freq (sample-rate))))
    (+ a (* (- b a) p))))
