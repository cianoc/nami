;;;; The workshop's package. Ugens are matched by name, so these names must
;;;; not collide with built-in ugens or expression operators.

(defpackage #:nami-ugens-workshop
  (:use #:cl #:nami)
  (:local-nicknames (#:measure #:nami-engine/measure))
  (:export
   ;; Helper ugens (helpers.lisp).
   #:clamp #:freq-clamp #:tau->coeff #:hz->pole #:t60->coeff
   ;; Helper functions (helpers.lisp).
   #:measure-null-test #:reference-mismatch
   ;; The example ugen (example.lisp).
   #:workshop-lowpass
   ;; Authoring macros (family.lisp).
   #:define-ugen-family
   ;; Building-block ugens (building-blocks.lisp).
   #:polyblep #:polyblamp #:hermite4 #:lagrange-interp #:tanh-fast
   #:hadamard-4 #:hadamard-8 #:householder-4 #:householder-8
   #:phase-advance #:tpt-1pole #:allpass-1 #:thiran-1
   #:env-follow-ar-peak #:env-follow-ar-rms #:adaa-1
   ;; Measurement helpers (measurements.lisp).
   #:measure-filter-sweep #:measure-gain-reduction #:measure-attack-release
   #:measure-rt60))
