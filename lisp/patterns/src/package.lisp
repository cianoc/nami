(defpackage #:nami-patterns
  (:use #:cl)
  (:export
   ;; conditions
   #:pattern-error #:pattern-error-detail #:pattern-error-pattern #:pattern-error-start
   #:pattern-error-end #:pattern-error-context
   #:time-not-rational #:offending-value
   #:bad-span #:no-cycle #:fields-error
   #:pattern-function-error #:pattern-error-cause
   #:step-string-error #:rhythm-tree-error #:error-position
   #:timeline-error #:timeline-error-timeline #:timeline-error-lane
   #:timeline-error-bar #:timeline-error-beat
   ;; time and context
   #:check-time
   #:make-context #:context-cycle #:context-seed #:context-pass #:context-loop
   #:context-salt #:context-timeline #:context-swing #:context-part
   #:context-swap-beats #:context-with
   #:cycle-of #:cycle-start #:cycle-end #:map-cycles
   ;; meters, talas and nadai
   #:make-meter #:meter #:meter-p #:meter-numerator #:meter-denominator
   #:meter-grouping #:meter-angas #:meter-name #:meter-beat-unit
   #:meter-bar-length #:tala #:meter-anga-at #:meter-metric-weight
   #:nadai-subdivision
   ;; timelines, bar positions, meter and tempo maps
   #:bar #:bar-pos-p #:bar-pos-bar #:bar-pos-beat #:beats
   #:make-timeline #:timeline-p #:timeline-name #:timeline-parent
   #:timeline-ratio #:timeline-version #:timeline-beat-unit
   #:timeline-snapshot #:timeline-snapshot-p #:timeline-snapshot-version
   #:bar->beats #:bar-at #:beat-in-bar #:bar-fraction
   #:meter-at #:tempo-at #:anga-at
   #:beats->seconds #:seconds->beats
   ;; generalized lanes and derived timelines
   #:timeline-set #:timeline-remove #:timeline-clear #:lane-at
   #:derive-timeline #:convert-position
   #:harmony-at #:scale-at #:nadai-at
   ;; loops and 4-level swing resolution
   #:set-loop #:timeline-loop #:elapsed->position #:position->next-elapsed
   #:swing-at #:resolve-swing #:with-swing
   ;; standard lanes and timeline pitch resolution
   #:section-at #:intensity-at #:metric-weight-at #:density-at
   #:transpose-at #:register-at #:key-signature-at
   #:make-groove #:groove-p #:groove-subdivision #:groove-offsets
   #:groove-velocities #:groove-at #:apply-groove
   #:make-cue #:cue-p #:cue-name #:cue-action #:cue-data #:cue-at #:cues-in
   #:pitch-env-at #:resolve-pitch-at
   #:with-timeline #:lane
   ;; values
   #:fields #:field #:fields-keys #:merge-fields #:fields-p #:map-fields
   #:tuple #:tuple-p #:tuple-length #:tuple-ref #:tuple-values
   #:value=
   ;; events
   #:make-event #:event-whole-start #:event-whole-end
   #:event-part-start #:event-part-end #:event-value #:event-onset-p
   ;; patterns
   #:make-pattern #:pattern-p #:pattern-meta #:query #:do-events
   #:to-pattern #:per-cycle #:silence #:pmap #:pfilter #:pfilter-onsets
   #:pflatmap #:join #:fast #:slow #:shift #:with-cycle #:cycle-number #:pass-number
   #:repeat-each-pass
   ;; sequencing and phrases
   #:seq #:cat #:timecat #:stack
   #:phrase #:phrase-length #:then #:par #:fit #:loop-phrase
   ;; alignment operators
   #:land-on #:eduppu #:tihai #:korvai
   ;; combining values
   #:combine #:merge-patterns #:value-op #:pmin #:pmax
   #:!> #:>! #:!>! #:!< #:<! #:!<! #:!+ #:+! #:!+! #:!- #:-! #:!-! #:!* #:*! #:!*! #:!/ #:/! #:!/! #:!% #:%! #:!%!
   #:expand-tuples #:as-field #:structure-only
   ;; signals and randomness
   #:saw #:isaw #:sine #:cosine #:tri #:square
   #:rand-at #:rand #:irand #:choose #:perlin #:segment #:range
   #:degrade-by #:undegrade-by #:sometimes-by #:sometimes #:often #:rarely
   #:almost-never #:almost-always #:some-cycles-by
   ;; transformations
   #:rev #:every-n #:when-cycle #:whenmod #:rotate #:rotate-each #:palindrome
   #:superimpose #:off #:ratchet #:linger #:zoom #:chunk #:within #:swing-warp #:swing-unwarp #:swing-by #:nudge
   ;; rhythm inputs
   #:steps #:rhythm-tree #:rhythm-tree-of #:euclid
   ;; stateful generators
   #:unfold #:counter #:walk #:markov))
