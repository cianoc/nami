(defpackage #:nami-scales
  (:use #:cl)
  (:export
   ;; conditions
   #:scale-error #:scale-error-detail #:scale-error-value
   #:pitch-error #:pitch-error-pitch #:pitch-error-missing
   #:scala-error #:scala-error-file #:scala-error-line
   ;; tunings
   #:ratio->cents #:cents->ratio
   #:tuning #:tuning-p #:make-tuning #:tuning-name #:tuning-description
   #:tuning-steps #:tuning-period #:tuning-edo #:tuning-size
   #:tuning-step-cents #:tuning-step-ratio #:find-tuning #:register-tuning
   ;; Scala files
   #:read-scl #:write-scl #:read-kbm
   #:kbm #:kbm-p #:kbm-size #:kbm-first-key #:kbm-last-key #:kbm-middle-key
   #:kbm-reference-key #:kbm-reference-freq #:kbm-period-degree #:kbm-mapping
   ;; scales and note names
   #:parse-note
   #:scale #:scale-p #:make-scale #:scale-name #:scale-tuning
   #:scale-reference-step #:scale-reference-freq
   #:step-freq #:note-step #:step-names #:kbm-key-step #:scale-from-kbm
   #:find-scale #:register-scale
   ;; modes
   #:mode #:mode-p #:make-mode #:mode-name #:mode-scale #:mode-root-step #:mode-root-note
   #:mode-degrees #:mode-size #:degree-step #:mode-subset #:mode-rotate
   #:nearest-note #:nearest-degree
   ;; pitch types and resolution
   #:pitch-p #:note #:degree #:chord-tone #:ratio-pitch #:cents #:midi #:hz #:pitch+ #:pitch=
   #:pitch-env #:pitch-env-p #:make-pitch-env #:resolve-step #:resolve-pitch
   ;; chords
   #:chord #:chord-p #:chord-symbol #:chord-root #:chord-octave #:chord-bass
   #:chord-members
   ;; engine tuning tables
   #:key-table))
