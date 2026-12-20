(defpackage #:nami-sound
  (:use #:cl)
  (:local-nicknames (#:engine #:nami))
  (:export
   ;; Conditions and restarts (conditions.lisp)
   #:sound-error
   #:sound-error-message
   #:native-library-not-found
   #:native-library-name
   #:native-library-searched
   #:native-library-install-hint
   #:unsupported-format
   #:unsupported-format-name
   #:invalid-region
   #:invalid-region-spec
   #:sound-io-error
   #:sound-io-path
   #:sound-cancelled
   #:clipping-warning
   #:clipping-warning-count
   #:clipping-warning-peak
   #:use-library-path
   #:write-wav-file
   ;; libsndfile loader (ffi-sndfile.lisp)
   #:*libsndfile-path*
   #:load-sndfile-library
   #:unload-sndfile-library
   #:sndfile-version
   #:sndfile-supported-formats
   ;; Time conversion (time.lisp)
   #:time->frames
   #:frames->seconds
   ;; Sound versions, history, metadata & hooks (version.lisp)
   #:sound
   #:soundp
   #:sound-frames
   #:sound-rate
   #:sound-channels
   #:sound-duration
   #:sound-format
   #:sound-parent
   #:sound-operation
   #:sound-metadata
   #:sound-regions
   #:sound-marks
   #:sound-labels
   #:sound-snapshot-name
   #:make-sound-from-arrays
   #:undo
   #:history
   #:snapshot
   #:find-snapshot
   #:compare-sounds
   #:*change-hooks*
   #:add-change-hook
   #:remove-change-hook
   ;; Named sounds registry (registry.lisp)
   #:defsound
   #:register-sound
   #:find-sound
   #:list-sounds
   #:remove-sound
   ;; Cache, futures & lazy evaluator (cache.lisp, futures.lisp, eval.lisp)
   #:*cache-budget-mb*
   #:*chunk-frames*
   #:cache-stats
   #:clear-cache
   #:sound-future
   #:sound-future-p
   #:sound-future-done-p
   #:sound-future-cancelled-p
   #:future-progress
   #:cancel-future
   #:await-sound
   #:sound-samples
   #:eval-async
   ;; Dither & file I/O (dither.lisp, io.lisp)
   #:dither
   #:dither-tpdf
   #:sound-file-info
   #:read-sound
   #:write-sound))
