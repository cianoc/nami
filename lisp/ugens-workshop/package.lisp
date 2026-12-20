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
   #:workshop-lowpass))
