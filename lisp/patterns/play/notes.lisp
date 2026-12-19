(in-package #:nami-play)

(define-condition play-error (pattern-error) ()
  (:documentation "The root of the errors the player signals. It is a
PATTERN-ERROR, so its detail and offending value read as for the pattern
library.

Examples:
  (subtypep 'play-error 'pattern-error)
  => T
  (handler-case (error 'bad-event :event nil :reason \"no\") (play-error () :signalled))
  => :SIGNALLED"))

(define-condition bad-event (play-error)
  ((event :initarg :event :initform nil :reader bad-event-event)
   (player :initarg :player :initform nil :reader bad-event-player)
   (reason :initarg :reason :initform "bad event" :reader bad-event-reason)
   (field :initarg :field :initform nil :reader bad-event-field))
  (:report (lambda (c stream)
             (format stream "bad event: ~A" (bad-event-reason c))
             (when (bad-event-field c)
               (format stream "~%  field: ~S" (bad-event-field c)))
             (when (offending-value c)
               (format stream "~%  value: ~S" (offending-value c)))
             (when (bad-event-player c)
               (format stream "~%  player: ~S" (bad-event-player c)))
             (when (bad-event-event c)
               (format stream "~%  event: ~S" (bad-event-event c)))))
  (:documentation "An event could not be turned into notes: its value is not
a fields map, it has no :instrument (or the instrument has no synthdef), a
field is not a number, or :legato is not positive. The readers BAD-EVENT-EVENT,
BAD-EVENT-PLAYER, BAD-EVENT-REASON and BAD-EVENT-FIELD give the event, the
player (nil when not known), the reason text and the offending field (nil when
the value is not a fields map). OFFENDING-VALUE gives the bad value itself,
which the report prints; the reason text does not hold it, so the live log
keeps one rate-limited key for every bad value of the same kind.

Examples:
  (handler-case (event-notes (make-event :whole-start 0 :whole-end 1
                                         :part-start 0 :part-end 1
                                         :value (fields :freq 440))
                             (make-transport))
    (bad-event (c) (bad-event-field c)))
  => :INSTRUMENT"))

(define-condition unknown-parameter (play-error)
  ((field :initarg :field :reader unknown-parameter-field)
   (instrument :initarg :instrument :reader unknown-parameter-instrument)
   (cause :initarg :cause :initform nil :reader unknown-parameter-cause))
  (:report (lambda (c stream)
             (format stream "unknown parameter ~S for instrument ~S"
                     (unknown-parameter-field c) (unknown-parameter-instrument c))
             (when (unknown-parameter-cause c)
               (format stream "~%  ~A" (unknown-parameter-cause c)))))
  (:documentation "An event has a field that its instrument does not have as a
parameter. UNKNOWN-PARAMETER-FIELD and UNKNOWN-PARAMETER-INSTRUMENT name them;
UNKNOWN-PARAMETER-CAUSE is the engine client's own condition, which lists the
parameters the instrument has.

Examples:
  (progn
    (engine:defsynth unknown-parameter-doc-tone ((freq 440)) (out 0 freq))
    (handler-case (event-notes (make-event :whole-start 0 :whole-end 1
                                           :part-start 0 :part-end 1
                                           :value (fields :instrument 'unknown-parameter-doc-tone
                                                          :cutoff 1000))
                               (make-transport))
      (unknown-parameter (c) (unknown-parameter-field c))))
  => :CUTOFF"))

(setf (documentation 'bad-event-event 'function)
      "Returns the event that a BAD-EVENT is about (NIL when not known).

Examples:
  (bad-event-event (make-condition 'bad-event :event :an-event))
  => :AN-EVENT"
      (documentation 'bad-event-player 'function)
      "Returns the name of the player whose event a BAD-EVENT is about, or NIL
when it is not known (EVENT-NOTES does not know it).

Examples:
  (bad-event-player (make-condition 'bad-event :player 'lead))
  => LEAD
  (bad-event-player (make-condition 'bad-event))
  => NIL"
      (documentation 'bad-event-reason 'function)
      "Returns the reason text of a BAD-EVENT, a string. It is \"bad event\"
when none was given.

Examples:
  (bad-event-reason (make-condition 'bad-event :reason \"no instrument\"))
  => \"no instrument\"
  (bad-event-reason (make-condition 'bad-event))
  => \"bad event\""
      (documentation 'bad-event-field 'function)
      "Returns the field of the event that a BAD-EVENT is about, a keyword, or
NIL when the problem is not in a field (the value is not a fields map).

Examples:
  (bad-event-field (make-condition 'bad-event :field :legato))
  => :LEGATO
  (bad-event-field (make-condition 'bad-event))
  => NIL"
      (documentation 'unknown-parameter-field 'function)
      "Returns the field (a keyword) that an UNKNOWN-PARAMETER names: the one
the instrument lacks.

Examples:
  (unknown-parameter-field (make-condition 'unknown-parameter :field :cutoff))
  => :CUTOFF"
      (documentation 'unknown-parameter-instrument 'function)
      "Returns the instrument (a synthdef symbol) that an UNKNOWN-PARAMETER
is about.

Examples:
  (unknown-parameter-instrument
   (make-condition 'unknown-parameter :instrument 'sine))
  => SINE"
      (documentation 'unknown-parameter-cause 'function)
      "Returns the engine client's own condition behind an UNKNOWN-PARAMETER,
which lists the parameters the instrument has, or NIL when there is none.

Examples:
  (unknown-parameter-cause (make-condition 'unknown-parameter))
  => NIL")

;;; The engine's notifications, as the scheduler logs them. They are warnings,
;;; made and passed to LOG-ERROR, never signalled.

(define-condition engine-late-note (warning)
  ((node-id :initarg :node-id :initform nil :reader engine-late-note-node-id)
   (late-by :initarg :late-by :initform nil :reader engine-late-note-late-by))
  (:report (lambda (c stream)
             (format stream "the engine applied node ~A ~A samples late"
                     (engine-late-note-node-id c) (engine-late-note-late-by c))))
  (:documentation "An engine :LATE notification, as the scheduler logs it:
the engine applied node ENGINE-LATE-NOTE-NODE-ID ENGINE-LATE-NOTE-LATE-BY
samples late. While the scheduler runs, every :LATE goes to its rate-limited
log under the one key (NIL ENGINE-LATE-NOTE), so all of them share one rate
limit; LATE-COUNT counts them exactly. It is a WARNING, and is never
signalled.

Examples:
  (princ-to-string (make-condition 'engine-late-note :node-id 12 :late-by 480))
  => \"the engine applied node 12 480 samples late\"
  (subtypep 'engine-late-note 'error)
  => NIL"))

(define-condition engine-notification-error (warning)
  ((kind :initarg :kind :initform nil :reader engine-notification-error-kind)
   (node-id :initarg :node-id :initform nil :reader engine-notification-error-node-id)
   (message :initarg :message :initform nil :reader engine-notification-error-message))
  (:report (lambda (c stream)
             (format stream "the engine reported an error of kind ~S for node ~A: ~A"
                     (engine-notification-error-kind c)
                     (engine-notification-error-node-id c)
                     (engine-notification-error-message c))))
  (:documentation "An engine :ERROR notification (an error that answers no
request), as the scheduler logs it: its kind, node id and message. While the
scheduler runs, each goes to its rate-limited log under the key (NIL
ENGINE-NOTIFICATION-ERROR kind), so each kind has its own rate limit. It is a
WARNING, and is never signalled.

Examples:
  (princ-to-string (make-condition 'engine-notification-error
                                   :kind :bad-node :node-id 7 :message \"m\"))
  => \"the engine reported an error of kind :BAD-NODE for node 7: m\"
  (subtypep 'engine-notification-error 'error)
  => NIL"))

(setf (documentation 'engine-late-note-node-id 'function)
      "Returns the engine node id of an ENGINE-LATE-NOTE.

Examples:
  (engine-late-note-node-id (make-condition 'engine-late-note :node-id 12))
  => 12"
      (documentation 'engine-late-note-late-by 'function)
      "Returns how late the engine applied the node of an ENGINE-LATE-NOTE, in
samples.

Examples:
  (engine-late-note-late-by (make-condition 'engine-late-note :late-by 480))
  => 480"
      (documentation 'engine-notification-error-kind 'function)
      "Returns the kind of an ENGINE-NOTIFICATION-ERROR, as the engine sent it.

Examples:
  (engine-notification-error-kind
   (make-condition 'engine-notification-error :kind :bad-node))
  => :BAD-NODE"
      (documentation 'engine-notification-error-node-id 'function)
      "Returns the engine node id an ENGINE-NOTIFICATION-ERROR is about.

Examples:
  (engine-notification-error-node-id
   (make-condition 'engine-notification-error :node-id 7))
  => 7"
      (documentation 'engine-notification-error-message 'function)
      "Returns the engine's message text of an ENGINE-NOTIFICATION-ERROR.

Examples:
  (engine-notification-error-message
   (make-condition 'engine-notification-error :message \"m\"))
  => \"m\"")

(defparameter *reserved-fields*
  '(:instrument :part :voice :rest :legato :nudge)
  "Event fields the player uses itself and does not send to the instrument.")

(defun signal-bad-event (event reason &optional field (value nil value-p))
  "Signals a BAD-EVENT for EVENT. REASON must not hold the offending VALUE:
the live log keys on it, so a value in it would give every distinct bad value
its own key. VALUE goes in the condition's offending value instead, and so in
its report."
  (apply #'error 'bad-event :event event :reason reason :field field
                            :detail (format nil "bad event: ~A" reason)
                            (and value-p (list :value value))))

(defun synthdef-param-names (instrument event)
  "The parameter names (lowercase strings) of INSTRUMENT, or a BAD-EVENT when
the engine client cannot look it up (the reason carries the client's own text).
The client signals a plain error for an undefined synthdef, so there is no
narrower type to catch."
  (handler-case (mapcar #'first (engine:synthdef-params instrument))
    (error (c)
      (signal-bad-event event (format nil "cannot find synthdef ~S: ~A" instrument c)
                        :instrument))))

(defun time-field (event fields key default)
  "The exact-rational value of reserved field KEY of FIELDS, or DEFAULT."
  (let ((v (field fields key default)))
    (unless (realp v)
      (signal-bad-event event (format nil "~S must be a number" key) key v))
    (check-time v)))

(defvar *empty-pitch-env* (nami-scales:make-pitch-env)
  "The pitch environment of a player given none: note names and MIDI numbers
resolve in 12-EDO at A = 440 Hz; degrees and chord tones cannot resolve.")

(defun unresolved-reason (condition)
  "The reason text of a pitch that cannot resolve, from the kind of
CONDITION only: what was missing, never the pitch, the spelling or the
detail text (see LOG-ERROR for the rule)."
  (cond
    ((typep condition 'nami-scales:pitch-error)
     (case (nami-scales:pitch-error-missing condition)
       (:mode "the pitch cannot be resolved: it needs a mode")
       (:harmony "the pitch cannot be resolved: it needs a harmony")
       (:octave "the pitch cannot be resolved: the chord root needs an octave")
       (:function "the pitch cannot be resolved: the harmony has no such chord tone")
       (:spelling "the pitch cannot be resolved: the scale cannot spell it")
       (t "the pitch cannot be resolved")))
    ((typep condition 'timeline-error)
     (case (timeline-error-lane condition)
       (:mode "the pitch cannot be resolved: it needs a mode")
       (:harmony "the pitch cannot be resolved: it needs a harmony")
       (:scale "the pitch cannot be resolved: it needs a scale")
       (:transpose "the pitch cannot be resolved: timeline :transpose error")
       (t "the pitch cannot be resolved: timeline error")))
    (t "the pitch cannot be resolved")))

(defun resolve-field-pitch (event key pitch pitch-source &optional (pass 0) cached-env)
  "PITCH, the value of field KEY of EVENT, resolved to Hz in PITCH-SOURCE
(a NAMI-SCALES:PITCH-ENV, TIMELINE, TIMELINE-SNAPSHOT, or NIL). A pitch that
cannot resolve signals BAD-EVENT, with a USE-VALUE restart that supplies the
field's value instead; the pitch is its offending value. Returns
(values resolved-value resolved-env)."
  (let ((resolved-env cached-env))
    (values
     (restart-case
         (handler-case
             (let ((env (or resolved-env
                            (cond
                              ((null pitch-source) *empty-pitch-env*)
                              ((nami-scales:pitch-env-p pitch-source) pitch-source)
                              (t (pitch-env-at pitch-source (event-whole-start event) :pass pass))))))
               (setf resolved-env env)
               (nami-scales:resolve-pitch pitch env))
           ((or nami-scales:scale-error timeline-error) (c)
             (signal-bad-event event (unresolved-reason c) key pitch)))
       (use-value (value)
         :report "Use a value for this field."
         :interactive (lambda () (format *query-io* "Value: ") (list (read *query-io*)))
         value))
     resolved-env)))

(defun value-notes (event v transport pitch-source pass beat-offset &optional cached-env)
  "The note for the fields map V of EVENT, as (values notes-list cached-env)."
  (unless (fields-p v)
    (signal-bad-event event "the value must be a fields map" nil v))
  (when (field v :rest)
    (return-from value-notes (values '() cached-env)))
  (let ((instrument (field v :instrument)))
    (unless instrument
      (signal-bad-event event "the event has no :instrument" :instrument))
    (unless (symbolp instrument)
      (signal-bad-event event ":instrument must be a synthdef symbol" :instrument instrument))
    (let ((known (synthdef-param-names instrument event))
          (legato (time-field event v :legato 1))
          (nudge (time-field event v :nudge 0))
          (args '())
          (env cached-env))
      (unless (plusp legato)
        (signal-bad-event event ":legato must be positive" :legato legato))
      (dolist (key (fields-keys v))
        (unless (member key *reserved-fields*)
          (let ((x (field v key)))
            (when (nami-scales:pitch-p x)
              (multiple-value-setq (x env)
                (resolve-field-pitch event key x pitch-source pass env)))
            (when (and (vectorp x) (not (stringp x)))
              (signal-bad-event
               event
               (format nil "~S is a vector, which is one array value, and synth parameters can't take arrays yet: array parameters arrive with engine plan 3b (write a list for a chord)"
                       key)
               key x))
            (unless (realp x)
              (signal-bad-event event (format nil "~S must be a number" key) key x))
            (unless (member (string-downcase (symbol-name key)) known :test #'string=)
              (error 'unknown-parameter
                     :field key :instrument instrument :value key
                     :detail (format nil "unknown parameter ~S for instrument ~S"
                                     key instrument)
                     :cause (make-condition 'engine:unknown-param
                                            :synthdef instrument :param key
                                            :known known)))
            (push key args)
            (push x args))))
      (let* ((start (+ beat-offset (event-whole-start event) nudge))
             (end (+ start (* (- (event-whole-end event) (event-whole-start event))
                              legato))))
        (values (list (list instrument (nreverse args)
                            (beats->seconds transport start)
                            (beats->seconds transport end)))
                env)))))

(defun %event-notes (event transport pitch-source pass beat-offset)
  "Internal implementation of EVENT-NOTES with BEAT-OFFSET for loop passes."
  (unless (and (integerp pass) (>= pass 0))
    (error 'pattern-error :value pass :detail "pass must be an integer >= 0"))
  (let ((source (cond
                  ((null pitch-source) *empty-pitch-env*)
                  ((nami-scales:pitch-env-p pitch-source) pitch-source)
                  ((timeline-snapshot-p pitch-source) pitch-source)
                  ((timeline-p pitch-source) (timeline-snapshot pitch-source))
                  (t (error 'play-error :value pitch-source
                                        :detail "pitch-env must be a NAMI-SCALES:PITCH-ENV, TIMELINE, TIMELINE-SNAPSHOT, or NIL"))))
        (cached-env nil)
        (out '()))
    (dolist (e (query (expand-tuples (per-cycle (event-value event))) 0 1))
      (multiple-value-bind (notes env)
          (value-notes event (event-value e) transport source pass beat-offset cached-env)
        (setf cached-env env)
        (dolist (n notes)
          (push n out))))
    (nreverse out)))

(locally (declare (sb-ext:muffle-conditions style-warning))
  (defun event-notes (event transport &optional pitch-env &key (pass 0))
    "Turns the onset EVENT into notes for the engine, a list of
(instrument args onset end) with the times in seconds on TRANSPORT. A field
whose value is a symbolic pitch (NAMI-SCALES:PITCH-P) is resolved to Hz in
PITCH-ENV, which may be NIL (an empty pitch environment, where note names and
MIDI numbers resolve in 12-EDO at A = 440 Hz), a NAMI-SCALES:PITCH-ENV, or a
TIMELINE / TIMELINE-SNAPSHOT (resolved at EVENT's whole-start and PASS via
PITCH-ENV-AT). A pitch that cannot be resolved signals BAD-EVENT, with a
USE-VALUE restart for the field's value.
The event's value must be a fields map; tuples in it expand, one note per
element. Its :instrument is the synthdef's symbol. The fields :instrument,
:part, :voice, :rest, :legato and :nudge are not sent; every other field must
be a number and a parameter of the instrument, and ARGS is a fresh plist of
them in key order. The note starts at the whole's start plus :nudge (beats)
and lasts the whole's length times :legato (default 1). :rest true gives no
notes. Signals BAD-EVENT for a value that is not a fields map, a missing or
undefined :instrument, a non-numeric field, a non-positive or non-numeric
:legato, a non-numeric :nudge, an :instrument that is not a symbol, and
UNKNOWN-PARAMETER for a field the instrument lacks.

Examples:
  (progn
    (engine:defsynth event-notes-doc-tone ((freq 440) (amp 1/4)) (out 0 (* freq amp)))
    (event-notes (make-event :whole-start 1 :whole-end 3/2
                             :part-start 1 :part-end 3/2
                             :value (fields :instrument 'event-notes-doc-tone
                                            :freq 440 :amp 1/4))
                 (make-transport :bpm 120 :origin 10)))
  => ((EVENT-NOTES-DOC-TONE (:FREQ 440 :AMP 1/4) 21/2 43/4))
  (event-notes (make-event :whole-start 1 :whole-end 3/2
                           :part-start 1 :part-end 3/2
                           :value (fields :instrument 'sine :rest t))
               (make-transport))
  => NIL
  (event-notes (make-event :whole-start 0 :whole-end 1
                           :part-start 0 :part-end 1
                           :value (fields :instrument 'event-notes-doc-tone
                                          :freq (nami-scales:degree 0)))
               (make-transport)
               (nami-scales:make-pitch-env :mode (nami-scales:mode :minor :a3)))
  => ((EVENT-NOTES-DOC-TONE (:FREQ 220.0d0) 0 1/2))
  (let ((tl (make-timeline)))
    (timeline-set tl :mode (bar 1) (nami-scales:mode :minor :a3))
    (event-notes (make-event :whole-start 0 :whole-end 1
                             :part-start 0 :part-end 1
                             :value (fields :instrument 'event-notes-doc-tone
                                            :freq (nami-scales:degree 0)))
                 (make-transport) (timeline-snapshot tl)))
  => ((EVENT-NOTES-DOC-TONE (:FREQ 220.0d0) 0 1/2))"
    (%event-notes event transport pitch-env pass 0)))

(defmacro define-test-synth (name params)
  "Defines a trivial synthdef NAME with PARAMS (a list of parameter names, each
defaulting to 0), for tests, which cannot name the engine client themselves.
Lisp side only: it never builds the synthdef."
  `(engine:defsynth ,name ,(mapcar (lambda (p) (list p 0)) params)
     (out 0 0)))
