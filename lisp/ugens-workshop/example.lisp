;;;; The example ugen: the one-pole lowpass of docs/guides/writing-ugens.md,
;;;; built on the helpers, with a :REFERENCE it matches bit for bit. Its
;;;; contract tests, reference comparison and measurements are in tests.lisp.

(in-package #:nami-ugens-workshop)

(defugen workshop-lowpass (in (freq :range (1 20000) :default 1000 :units "Hz"))
  :description "One-pole lowpass, 6 dB/octave, built on the workshop's helpers."
  :characteristic (:cutoff freq)
  :reference (lambda (sample-rate)
               (let ((sr (float sample-rate 1d0))
                     (z 0d0))
                 (lambda (inputs)
                   (destructuring-bind (x freq) inputs
                     ;; (hz->pole (freq-clamp freq)), as helpers.lisp spells
                     ;; out each one, then the body's y.
                     (let* ((f (min (max freq 0d0) (* 0.49d0 sr)))
                            (b (exp (/ (* (* -2d0 pi) f) sr)))
                            (y (+ (* (- 1d0 b) x) (* b z))))
                       (setf z y))))))
  (state (z 0))
  (let* ((b (hz->pole (freq-clamp freq)))
         (y (+ (* (- 1 b) in) (* b z))))
    (setf z y)
    y))

(setf (documentation 'workshop-lowpass 'function)
      "Ugen: a one-pole lowpass, y = (1 − b) x + b y[n−1] with b =
(hz->pole (freq-clamp FREQ)): 6 dB/octave above FREQ (Hz), which is kept
within [0, 0.49 × the sample rate]. IN is the audio input. It computes
exactly what the built-in ONEPOLE does, so the two null.

Examples:
(defsynth workshop-voice ((cutoff :type freq)) (out 0 (* 1/4 (workshop-lowpass (saw 110) cutoff))))
=> WORKSHOP-VOICE
(format nil \"~,1F dB\" (measure:magnitude-at (measure:measure-response '(workshop-lowpass :freq 1000)) 1234.5))
=> \"-4.0 dB\"")
