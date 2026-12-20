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
   #:sndfile-supported-formats))
