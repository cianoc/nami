(defpackage #:nami-engine/measure
  (:use #:cl)
  (:export
   ;; The harness (harness.lisp)
   #:*harness-library-path*
   #:load-harness-library
   #:harness-error
   #:harness-error-message
   #:harness-library
   #:open-synthdef-library
   #:close-synthdef-library
   #:library-block-size
   #:library-sample-rate
   #:library-defs
   #:library-load-block-size
   #:synthdef-info
   #:synthdef-info-name
   #:synthdef-info-params
   #:synthdef-info-num-in
   #:synthdef-info-num-out
   #:synthdef-info-latency
   #:run-synthdef #:ftz-enabled-p
   #:synthdef-instance #:new-synthdef-instance #:free-synthdef-instance #:with-synthdef-instance
   #:start-synthdef-instance #:render-synthdef-instance
   #:reset-synthdef-instance #:state-equals-image-p
   #:fft-real #:ifft-real
   #:window
   #:now-ns
   ;; Test signals (signals.lisp)
   #:impulse #:step-signal #:dc #:silence
   #:bin-sine #:multitone
   #:linear-sweep #:exp-sweep #:exp-sweep-inverse
   #:white-noise #:pink-noise
   #:burst #:click #:denormal-tail #:special-values
   #:param-ramp #:param-step
   ;; Export (export.lisp)
   #:write-npy #:write-wav
   ;; Measurements (measurements.lisp)
   #:*sample-rate* #:*block-size* #:ugen-spec
   #:measurement-error #:measurement-error-message
   #:ugen-output #:impulse-response
   #:measure-response #:response #:response-impulse-response #:response-sample-rate
   #:response-fft-size #:response-magnitude-db #:response-phase #:response-info
   #:magnitude-at #:phase-at #:group-delay-at
   #:thd #:thd+n #:snr #:dc-offset #:alias-energy #:sweep-alias-energy
   #:intermodulation #:zipper-noise
   #:measured-latency #:onset-sample #:stable-p
   #:cost-ns-per-sample #:characteristic-frequency
   #:measure-cost #:simd-gain #:denormal-cost
   #:assert-db
   ;; Ugen tests and contracts (contracts.lisp)
   #:deftest-ugen #:define-contract-tests))
