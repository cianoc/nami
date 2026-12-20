(defpackage #:nami-play
  (:use #:cl #:nami-patterns)
  (:local-nicknames (#:engine #:nami)) ; engine client name
  (:export #:make-rate-limited-log #:log-error #:log-counts #:*log*
           #:backend-now #:backend-build #:backend-note #:backend-lead
           #:recording-backend #:make-recording-backend #:recording-notes
           #:engine-backend #:make-engine-backend #:backend-server
           #:make-transport #:beats->seconds #:seconds->beats
           #:set-transport-bpm #:+cycle+ #:next-boundary #:skip-event
           #:event-notes #:play-error #:bad-event #:bad-event-event
           #:bad-event-player #:bad-event-reason #:bad-event-field
           #:unknown-parameter #:unknown-parameter-field
           #:unknown-parameter-instrument #:unknown-parameter-cause
           #:engine-late-note #:engine-late-note-node-id #:engine-late-note-late-by
           #:engine-notification-error #:engine-notification-error-kind
           #:engine-notification-error-node-id #:engine-notification-error-message
           #:play-pattern #:stop-pattern #:stop-all-patterns #:pattern-tempo
           #:session-seed #:new-session-seed
           #:*lookahead* #:*tick* #:late-count #:reset-late-count
           #:pattern-players #:shutdown-scheduler #:render-pattern
           #:register-cue-handler #:unregister-cue-handler #:cue-handler))
