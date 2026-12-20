;;;; Conditions. Every report names the pattern (if known), the span and the
;;;; offending value.

(in-package #:nami-patterns)

(define-condition pattern-error (error)
  ((detail :initarg :detail :initform "pattern error" :reader pattern-error-detail)
   (pattern :initarg :pattern :initform nil :reader pattern-error-pattern)
   (start :initarg :start :initform nil :reader pattern-error-start)
   (end :initarg :end :initform nil :reader pattern-error-end)
   (context :initarg :context :initform nil :reader pattern-error-context)
   (value :initarg :value :initform nil :reader offending-value))
  (:report (lambda (c stream)
             (format stream "~A" (pattern-error-detail c))
             (when (pattern-error-pattern c)
               (format stream "~%  pattern: ~S" (pattern-error-pattern c)))
             (when (or (pattern-error-start c) (pattern-error-end c))
               (format stream "~%  span: [~A, ~A)"
                       (pattern-error-start c) (pattern-error-end c)))
             (when (offending-value c)
               (format stream "~%  value: ~S" (offending-value c)))))
  (:documentation "The root of every error this library signals. Its readers
give the detail text, the pattern, the span, the context and the offending
value, each nil when not known. The report prints the detail, then the
pattern, span and value when known.

Examples:
(handler-case (error 'pattern-error :detail \"boom\")
  (pattern-error (c) (princ-to-string c)))
=> \"boom\"
(handler-case (query (per-cycle 1) 2 1) (pattern-error () :signalled))
=> :SIGNALLED"))

(define-condition time-not-rational (pattern-error) ()
  (:documentation "A time value was not an exact rational (a float, infinity,
NaN or a non-number). CHECK-TIME signals it; the detail suggests the rational
to use in place of a float.

Examples:
(handler-case (check-time 0.5) (time-not-rational (c) (offending-value c)))
=> 0.5"))

(define-condition bad-span (pattern-error) ()
  (:documentation "A span or time parameter was out of range: an empty or
reversed query span, a negative fast/slow factor, a bad cycle length or loop.
PATTERN-ERROR-START and PATTERN-ERROR-END hold the span when there is one.

Examples:
(handler-case (query (per-cycle 1) 2 1) (bad-span (c) (pattern-error-start c)))
=> 2
(handler-case (fast -1 (per-cycle 1)) (bad-span (c) (offending-value c)))
=> -1"))

(define-condition no-cycle (pattern-error) ()
  (:documentation "A cycle was asked of a context whose cycle is :free.
PATTERN-ERROR-CONTEXT holds that context.

Examples:
(handler-case (cycle-of (make-context :cycle :free) 1)
  (no-cycle (c) (context-cycle (pattern-error-context c))))
=> :FREE"))

(define-condition fields-error (pattern-error) ()
  (:documentation "A fields map or an event value was malformed, for example a
function inside an event, an odd key-value list or a non-keyword key.

Examples:
(handler-case (fields :a) (fields-error (c) (offending-value c)))
=> (:A)
(handler-case (per-cycle #'car) (fields-error () :signalled))
=> :SIGNALLED"))

(define-condition pattern-function-error (pattern-error)
  ((cause :initarg :cause :initform nil :reader pattern-error-cause))
  (:documentation "An error that is not a pattern-error was signalled by a
user function during a query. PATTERN-ERROR-CAUSE is the original condition;
the pattern, span and context are those of the query.

Examples:
(handler-case (query (pmap (lambda (x) (/ x 0)) (per-cycle 1)) 0 1)
  (pattern-function-error (c) (type-of (pattern-error-cause c))))
=> DIVISION-BY-ZERO"))

(define-condition step-string-error (pattern-error)
  ((position :initarg :position :initform nil :reader error-position))
  (:documentation "A step string could not be parsed. ERROR-POSITION is the
0-based character index of the problem, or nil.

Examples:
(handler-case (steps \"(a b\") (step-string-error (c) (error-position c)))
=> 0"))

(define-condition rhythm-tree-error (pattern-error)
  ((position :initarg :position :initform nil :reader error-position))
  (:documentation "A rhythm tree could not be parsed or was malformed.
ERROR-POSITION is the path of the bad element, as a list of indices, or nil.

Examples:
(handler-case (rhythm-tree '(1 2 0)) (rhythm-tree-error (c) (error-position c)))
=> (2)"))

(define-condition timeline-error (pattern-error)
  ((timeline :initarg :timeline :initform nil :reader timeline-error-timeline)
   (lane :initarg :lane :initform nil :reader timeline-error-lane)
   (bar :initarg :bar :initform nil :reader timeline-error-bar)
   (beat :initarg :beat :initform nil :reader timeline-error-beat))
  (:report (lambda (c stream)
             (format stream "~A" (pattern-error-detail c))
             (when (timeline-error-timeline c)
               (format stream "~%  timeline: ~S" (timeline-error-timeline c)))
             (when (timeline-error-lane c)
               (format stream "~%  lane: ~S" (timeline-error-lane c)))
             (when (or (timeline-error-bar c) (timeline-error-beat c))
               (format stream "~%  position: bar ~A, beat ~A"
                       (timeline-error-bar c) (timeline-error-beat c)))))
  (:documentation "A timeline query failed, for example a missing :harmony or
:scale entry or an unset user lane without a :default. Readers give the
timeline, lane, 1-based bar and 1-based beat-in-bar.

Examples:
(handler-case (error 'timeline-error :detail \"missing harmony\" :lane :harmony :bar 1 :beat 1)
  (timeline-error (c) (timeline-error-lane c)))
=> :HARMONY"))

(setf (documentation 'pattern-error-detail 'function)
      "The detail text of a pattern-error: what went wrong, without the
pattern, span or value, which the other readers give.

Examples:
(handler-case (error 'pattern-error :detail \"boom\" :value 3)
  (pattern-error (c) (pattern-error-detail c)))
=> \"boom\""
      (documentation 'pattern-error-pattern 'function)
      "The pattern a pattern-error was signalled for, or nil.

Examples:
(handler-case (query (pmap (lambda (x) (/ x 0)) (per-cycle 1)) 0 1)
  (pattern-error (c) (pattern-p (pattern-error-pattern c))))
=> T
(handler-case (check-time 0.5) (pattern-error (c) (pattern-error-pattern c)))
=> NIL"
      (documentation 'pattern-error-start 'function)
      "The start of the query span of a pattern-error, or nil.

Examples:
(handler-case (query (per-cycle 1) 2 1) (pattern-error (c) (pattern-error-start c)))
=> 2
(handler-case (check-time 0.5) (pattern-error (c) (pattern-error-start c)))
=> NIL"
      (documentation 'pattern-error-end 'function)
      "The end of the query span of a pattern-error, or nil.

Examples:
(handler-case (query (per-cycle 1) 2 1) (pattern-error (c) (pattern-error-end c)))
=> 1"
      (documentation 'pattern-error-context 'function)
      "The query context of a pattern-error, or nil.

Examples:
(handler-case (cycle-of (make-context :cycle :free) 1)
  (pattern-error (c) (context-cycle (pattern-error-context c))))
=> :FREE"
      (documentation 'offending-value 'function)
      "The value that caused a pattern-error, or nil.

Examples:
(handler-case (check-time 0.5) (pattern-error (c) (offending-value c)))
=> 0.5"
      (documentation 'pattern-error-cause 'function)
      "The original condition wrapped by a pattern-function-error.

Examples:
(handler-case (query (pmap (lambda (x) (/ x 0)) (per-cycle 1)) 0 1)
  (pattern-function-error (c) (type-of (pattern-error-cause c))))
=> DIVISION-BY-ZERO"
      (documentation 'error-position 'function)
      "Where the problem is, or nil. For a step-string-error, the 0-based
character index; for a rhythm-tree-error, the path of the bad element, as a
list of indices.

Examples:
(handler-case (steps \"(a b\") (step-string-error (c) (error-position c)))
=> 0
(handler-case (rhythm-tree '(1 2 0)) (rhythm-tree-error (c) (error-position c)))
=> (2)"
      (documentation 'timeline-error-timeline 'function)
      "The timeline (or its name) associated with a TIMELINE-ERROR, or nil.

Examples:
(handler-case (error 'timeline-error :detail \"missing\" :timeline :main)
  (timeline-error (c) (timeline-error-timeline c)))
=> :MAIN"
      (documentation 'timeline-error-lane 'function)
      "The lane keyword associated with a TIMELINE-ERROR, or nil.

Examples:
(handler-case (error 'timeline-error :detail \"missing\" :lane :harmony)
  (timeline-error (c) (timeline-error-lane c)))
=> :HARMONY"
      (documentation 'timeline-error-bar 'function)
      "The 1-based bar number associated with a TIMELINE-ERROR, or nil.

Examples:
(handler-case (error 'timeline-error :detail \"missing\" :bar 3)
  (timeline-error (c) (timeline-error-bar c)))
=> 3"
      (documentation 'timeline-error-beat 'function)
      "The 1-based beat-in-bar associated with a TIMELINE-ERROR, or nil.

Examples:
(handler-case (error 'timeline-error :detail \"missing\" :beat 3/2)
  (timeline-error (c) (timeline-error-beat c)))
=> 3/2")
