;;;; Events: a value with a whole (nil when continuous) and a part.

(in-package #:nami-patterns)

(defstruct (event (:constructor make-event
                      (&key whole-start whole-end part-start part-end value swung))
                  (:copier nil))
  whole-start whole-end part-start part-end value
  (swung nil :read-only t))

(setf (documentation 'make-event 'function)
      "Return an event made from the keywords :WHOLE-START, :WHOLE-END,
:PART-START, :PART-END and :VALUE. The whole bounds are nil for a continuous
event. The arguments are not checked. QUERY returns events of this type.

Examples:
(make-event :whole-start 0 :whole-end 1 :part-start 0 :part-end 1/2 :value :a)
=> #<EVENT :A whole [0, 1) part [0, 1/2)>
(make-event :part-start 0 :part-end 1 :value 0.5)
=> #<EVENT 0.5 continuous part [0, 1)>"
      (documentation 'event-whole-start 'function)
      "Return the start of the event's whole, or nil when it is continuous.

Examples:
(event-whole-start (first (query (seq :a :b) 0 4)))
=> 0
(event-whole-start (make-event :part-start 0 :part-end 1 :value 1))
=> NIL"
      (documentation 'event-whole-end 'function)
      "Return the end of the event's whole, or nil when it is continuous.

Examples:
(event-whole-end (first (query (seq :a :b) 0 4)))
=> 2"
      (documentation 'event-part-start 'function)
      "Return the start of the event's part, a rational.

Examples:
(event-part-start (second (query (seq :a :b) 0 4)))
=> 2"
      (documentation 'event-part-end 'function)
      "Return the end of the event's part, a rational. The part lies inside the
span that was queried.

Examples:
(event-part-end (first (query (seq :a :b) 0 1)))
=> 1"
      (documentation 'event-value 'function)
      "Return the value of the event.

Examples:
(event-value (first (query (seq :a :b) 0 4)))
=> :A")

(defmethod print-object ((e event) stream)
  (print-unreadable-object (e stream)
    (format stream "EVENT ~S" (event-value e))
    (if (event-whole-start e)
        (format stream " whole [~A, ~A)" (event-whole-start e) (event-whole-end e))
        (format stream " continuous"))
    (format stream " part [~A, ~A)" (event-part-start e) (event-part-end e))))

(defun event-onset-p (e)
  "Return true when the event E has a whole and the whole starts where the
part does. A fragment cut from the middle of a whole, and a continuous event,
are not onsets.

Examples:
(mapcar #'event-onset-p (query (per-cycle :a) 0 2))
=> (T)
(mapcar #'event-onset-p (query (per-cycle :a) 2 6))
=> (NIL T)"
  (and (event-whole-start e)
       (= (event-whole-start e) (event-part-start e))))
