;;;; The workshop's tests (lisp/ugens-workshop/test.sh runs them): the
;;;; docstring examples, the documentation rule, contract tests for every
;;;; workshop ugen, and for the example ugen its reference comparison across
;;;; sample rates and block sizes, a null test against the built-in ONEPOLE
;;;; and the measurements of docs/guides/writing-ugens.md, with the bounds
;;;; the guide asserts.

(defpackage #:nami-ugens-workshop/tests
  (:use #:cl #:parachute)
  (:local-nicknames (#:measure #:nami-engine/measure)
                    (#:w #:nami-ugens-workshop)))

(in-package #:nami-ugens-workshop/tests)

;;; Documentation

(defun has-examples-p (doc)
  (with-input-from-string (s doc)
    (loop for line = (read-line s nil nil)
          while line
          thereis (string= (string-trim " " line) "Examples:"))))

(define-test every-export-documented
  (do-external-symbols (sym :nami-ugens-workshop)
    (let ((doc (documentation sym 'function)))
      (true (and doc (has-examples-p doc))
            "~S has no docstring with an Examples: section." sym))))

(define-test docstring-examples
  (let ((failures (nami-doc-tools:run-doc-examples :nami-ugens-workshop)))
    (dolist (f failures)
      (destructuring-bind (sym form expected actual) f
        (format t "~&~S: ~A~%  expected ~A~%  got ~A~%" sym form expected actual)))
    (is = 0 (length failures))))

;;; Contract tests, from each ugen's metadata.

(measure:define-contract-tests
 :ugens (w:clamp w:freq-clamp w:hz->pole w:tau->coeff w:t60->coeff w:workshop-lowpass))

;;; The example ugen against its reference, and against ONEPOLE.

(define-test workshop-lowpass-matches-reference
  (dolist (sample-rate '(44100 48000 96000))
    (dolist (block-size '(1 64 256))
      (dolist (freq '(1d0 1234.5d0 20000d0))
        (false (w:reference-mismatch 'w:workshop-lowpass (list freq)
                                     :sample-rate sample-rate :block-size block-size)
               "Mismatch at ~D Hz, block size ~D, freq ~A."
               sample-rate block-size freq)))))

(define-test workshop-lowpass-nulls-against-onepole
  (let* ((noise (measure:white-noise 4096 :seed 2))
         (ours (measure:ugen-output '(w:workshop-lowpass :freq 1234.5) 4096 :inputs (list noise)))
         (theirs (measure:ugen-output '(onepole :freq 1234.5) 4096 :inputs (list noise))))
    (is = 0 (getf (w:measure-null-test ours theirs) :max-difference))))

;;; Measurements, as in the guide.

(defun one-pole (hz cutoff &key (sample-rate 48000))
  "The one-pole lowpass's response at HZ, a complex number."
  (let ((b (exp (/ (* -2 pi cutoff) sample-rate)))
        (z (cis (/ (* -2 pi hz) sample-rate))))
    (/ (- 1 b) (- 1 (* b z)))))

(defun sine (frames hz &key (sample-rate 48000))
  (let ((x (make-array frames :element-type 'double-float)))
    (dotimes (i frames x)
      (setf (aref x i) (sin (/ (* 2 pi hz i) sample-rate))))))

(define-test workshop-lowpass-response
  (let ((response (measure:measure-response '(w:workshop-lowpass :freq 1000))))
    (is string= (format nil "~,1F" (* 20 (log (abs (one-pole 1234.5 1000)) 10)))
        (format nil "~,1F" (measure:magnitude-at response 1234.5)))
    (is string= (format nil "~,3F" (phase (one-pole 1234.5 1000)))
        (format nil "~,3F" (measure:phase-at response 1234.5)))))

(define-test workshop-lowpass-distortion
  (let ((out (subseq (measure:ugen-output '(w:workshop-lowpass :freq 1000) 16384
                                          :inputs (list (sine 16384 5432.1d0)))
                     8192)))
    (true (< (measure:thd out 48000 5432.1d0) -100))
    (true (< (measure:alias-energy out 48000 5432.1d0) -200))))

(define-test workshop-lowpass-cost
  (let ((ns (measure:cost-ns-per-sample '(w:workshop-lowpass :freq 1000))))
    (format t "~&workshop-lowpass: ~,1F ns/sample~%" ns)
    (true (< ns 1000))))
