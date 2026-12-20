;;;; The pattern core: the pattern struct, the query protocol, query,
;;;; do-events, and the first constructors and combinators.
;;;;
;;;; The internal protocol: a pattern holds a query function
;;;; (lambda (start end ctx emit)). It calls EMIT once per event with
;;;; (ws we ps pe value): the whole (nil nil for a continuous event), the part,
;;;; which lies inside [start, end), and the value. Combinators call %query on
;;;; their inputs and pass a wrapped EMIT through, so no lists or event structs
;;;; are built between patterns. Only query and do-events check their
;;;; arguments, sort and wrap errors.
;;;;
;;;; A pattern is ORDERED when it is known to emit in query order (part start,
;;;; then whole start, continuous first). do-events streams an ordered
;;;; pattern's events straight to its body; anything else is collected and
;;;; sorted first. make-pattern makes unordered patterns, the safe default.

(in-package #:nami-patterns)

;;; %MAKE-PATTERN (fn meta ordered): ORDERED obligation. Pass ordered = true
;;; only when the query function ALWAYS emits in query order (part start, then
;;; whole start, continuous first), for every span and context. do-events
;;; streams such a pattern without sorting, so a false claim gives wrongly
;;; ordered events. A combinator that merges several inputs or reorders time
;;; must pass nil unless it can prove the order.
(defstruct (pattern (:constructor %make-pattern (fn meta ordered &optional has-land-on-sam may-contain-swing))
                    (:copier nil)
                    (:predicate pattern-p))
  "A pattern: query function FN, META plist, ORDERED flag, HAS-LAND-ON-SAM
flag (true when the pattern tree contains (land-on :sam ...)), and
MAY-CONTAIN-SWING flag (true when the pattern tree may contain WITH-SWING,
WITH-TIMELINE, PFLATMAP, or JOIN).
Construct with %make-pattern (fn meta ordered &optional has-land-on-sam may-contain-swing):
ordered must be true only if FN always emits in query order (part start, then
whole start); combinators that merge inputs or reorder time pass nil unless they
can prove the order."
  (fn nil :type function :read-only t)
  (meta nil :type list :read-only t)
  (ordered nil :read-only t)
  (has-land-on-sam nil :read-only t)
  (may-contain-swing nil :read-only t))

(defvar *emit-swung* nil
  "Bound to T while emitting an event that has already been swung (or explicitly
kept straight by WITH-SWING).")

(defvar *in-context-swing* nil
  "Bound to T while APPLY-CONTEXT-SWING is running so nested queries do not
apply a second top-level context swing.")

(declaim (notinline apply-context-swing))

(defun pattern-has-land-on-sam-p (p)
  "Return true when P is a pattern containing (land-on :sam ...) anywhere in its tree."
  (and (pattern-p p) (not (null (pattern-has-land-on-sam p)))))

(defun any-land-on-sam-p (patterns)
  "Return true when any pattern in PATTERNS (a sequence) has HAS-LAND-ON-SAM."
  (and (some #'pattern-has-land-on-sam patterns) t))

(defun pattern-may-contain-swing-p (p)
  "Return true when P is a pattern whose tree may contain WITH-SWING,
WITH-TIMELINE, PFLATMAP, or JOIN."
  (and (pattern-p p) (not (null (pattern-may-contain-swing p)))))

(defun any-may-contain-swing-p (patterns)
  "Return true when any pattern in PATTERNS (a sequence) has MAY-CONTAIN-SWING."
  (and (some #'pattern-may-contain-swing patterns) t))

(setf (documentation 'pattern-p 'function)
      "Return true when the argument is a pattern.

Examples:
(pattern-p (per-cycle 1))
=> T
(pattern-p 1)
=> NIL"
      (documentation 'pattern-meta 'function)
      "Return the META plist the pattern was made with. A phrase keeps its
length there, under :LENGTH.

Examples:
(pattern-meta (make-pattern (lambda (start end ctx emit)
                              (declare (ignore start end ctx emit)))
                            '(:name \"x\")))
=> (:NAME \"x\")
(pattern-meta (phrase (per-cycle 1) 4))
=> (:LENGTH 4)")

(defmethod print-object ((p pattern) stream)
  (print-unreadable-object (p stream :identity t)
    (format stream "PATTERN")
    (when (pattern-meta p)
      (format stream " ~S" (pattern-meta p)))))

(defun make-pattern (fn &optional meta)
  "Return a pattern from the query function FN, (lambda (start end ctx emit)).
FN calls EMIT, (lambda (ws we ps pe value)), once per event, with the whole
(WS, WE; nil and nil for a continuous event), the part (PS, PE), which lies
inside [START, END), and the value. A function as a value signals
FIELDS-ERROR. META is a plist, readable with PATTERN-META. The pattern is
unordered, so DO-EVENTS buffers and sorts its events. Events emitted from a
custom query function lose the WITH-SWING mark, so wrap the result in
WITH-SWING rather than emitting swung events by hand.

Examples:
(query (make-pattern
        (lambda (start end ctx emit)
          (declare (ignore ctx))
          (funcall emit 0 1 start (min end 1) :hit)))
       0 1/2)
=> (#<EVENT :HIT whole [0, 1) part [0, 1/2)>)"
  (let ((fn (coerce fn 'function)))
    (%make-pattern
     (lambda (start end ctx emit)
       (funcall fn start end ctx
                (lambda (ws we ps pe v)
                  (funcall emit ws we ps pe (check-value v)))))
     meta nil)))

(declaim (inline %query))
(defun %query (pattern start end ctx emit)
  "Run PATTERN's query function over [START, END) with CTX and EMIT. No
checks, no sorting, no error wrapping. Internal callers may pass a zero-width
span (START = END) to sample continuous patterns: the continuous events (nil
whole) it emits carry the value at START. A discrete pattern may emit nothing,
or zero-width fragments, for such a span, so callers keep only the continuous
events. Signals honour this; query and do-events still reject START >= END."
  (funcall (pattern-fn pattern) start end ctx emit))

;;; Phrase length. A phrase keeps its length in beats in its meta plist,
;;; under :length, and its events lie inside [0, length). A transformation
;;; that keeps its input's events where they are (a value change, a filter)
;;; passes the length on in its own meta (LENGTH-META); one that may move
;;; events, or add some, is clipped to the length (KEEP-LENGTH), so that
;;; PHRASE-LENGTH stays truthful. Both cost nothing for an endless pattern.

(declaim (inline pattern-length))
(defun pattern-length (p)
  "The length in beats of the phrase P, or nil when P is endless or not a
pattern."
  (and (pattern-p p) (getf (pattern-meta p) :length)))

(defun length-meta (length)
  "The meta plist of a pattern of LENGTH beats: nil when LENGTH is nil."
  (and length (list :length length)))

(defun preserve-meta (p &optional (length (pattern-length p)))
  "Build a meta plist preserving LENGTH and any :LAND-ON-TARGET :SAM marker from P."
  (let ((meta (length-meta length))
        (target (and (pattern-p p) (getf (pattern-meta p) :land-on-target))))
    (if (eq target :sam)
        (let ((resolver (getf (pattern-meta p) :land-on-sam-resolver)))
          (if resolver
              (list* :land-on-target :sam :land-on-sam-resolver resolver meta)
              (list* :land-on-target :sam meta)))
        meta)))

(defun clip-to-length (p length)
  "P with every whole and part clipped to [0, LENGTH), as a phrase."
  (%make-pattern
   (lambda (start end ctx emit)
     (let ((qs (max start 0))
           (qe (min end length)))
       (when (< qs qe)
         (%query p qs qe ctx
                 (lambda (ws we ps pe v)
                   (funcall emit
                            (and ws (max ws 0)) (and we (min we length))
                            ps pe v))))))
   (list :length length)
   (pattern-ordered p)
   (pattern-has-land-on-sam p)
   (pattern-may-contain-swing p)))

(defun drop-length (p)
  "P without a phrase length: P itself when it has none."
  (if (pattern-length p)
      (%make-pattern (pattern-fn p) nil (pattern-ordered p)
                     (pattern-has-land-on-sam p)
                     (pattern-may-contain-swing p))
      p))

(defun keep-length (result source)
  "RESULT clipped to the length of the phrase SOURCE, as a phrase of that
length; RESULT itself when SOURCE is endless."
  (let ((length (pattern-length source)))
    (if length (clip-to-length result length) result)))

;;; Constructors

(defun per-cycle (value)
  "Return a pattern with one event per cycle, with VALUE as its value and the
cycle as its whole. A function as VALUE signals FIELDS-ERROR. A non-empty
list VALUE becomes a tuple, as for CHECK-VALUE.

Examples:
(query (per-cycle :x) 0 8)
=> (#<EVENT :X whole [0, 4) part [0, 4)> #<EVENT :X whole [4, 8) part [4, 8)>)"
  (setf value (check-value value))
  (%make-pattern
   (lambda (start end ctx emit)
     (flet ((on-cycle (n s e)
              (funcall emit (cycle-start ctx n) (cycle-end ctx n) s e value)))
       (declare (dynamic-extent #'on-cycle))
       (map-cycles #'on-cycle ctx start end)))
   nil t (pattern-has-land-on-sam-p value)))

(sb-ext:define-load-time-global +silence+
    (%make-pattern (lambda (start end ctx emit)
                     (declare (ignore start end ctx emit)))
                   nil t))

(define-symbol-macro silence +silence+)
(setf (documentation 'silence 'variable)
      "The pattern with no events. Querying it gives nil.

Examples:
(query silence 0 4)
=> NIL
(mapcar #'event-value (query (seq :a silence :b) 0 4))
=> (:A :B)")

(defun to-pattern (x)
  "Return X when it is a pattern, else (per-cycle X). A function signals
FIELDS-ERROR. A non-empty list becomes a tuple, so it plays as a chord; nil
stays nil, the empty fields map; a vector stays one array value. A list with
a pattern among its elements is instead the STACK of its elements made
patterns, so [60 (seq 62 64)] holds 60 for the cycle while the sequence plays
over it. Patterns are recognised only at the top level of a list, so a
pattern nested in an inner list is not stacked.

Examples:
(mapcar #'event-value (query (to-pattern 5) 0 8))
=> (5 5)
(let ((p (per-cycle 1))) (eq p (to-pattern p)))
=> T
(event-value (first (query (to-pattern '(60 64 67)) 0 4)))
=> #<TUPLE 60 64 67>
(mapcar #'event-value (query (expand-tuples (to-pattern '(60 64 67))) 0 4))
=> (60 64 67)
(length (query (to-pattern (list (seq 1 2) 3)) 0 4))
=> 3
(event-value (first (query (to-pattern #(400 800)) 0 4)))
=> #(400 800)"
  (cond ((pattern-p x) x)
        ((and (consp x) (null (cdr (last x))) (some #'pattern-p x))
         ;; STACK is defined in sequence.lisp, which loads after this file.
         (apply (symbol-function 'stack) (mapcar #'to-pattern x)))
        (t (per-cycle x))))

(defun cycle-number ()
  "Return a pattern with one event per cycle whose value is the cycle's
integer number (numbered from 0), and whose whole is the cycle.

Examples:
(mapcar #'event-value (query (cycle-number) 0 12))
=> (0 1 2)"
  (%make-pattern
   (lambda (start end ctx emit)
     (map-cycles (lambda (n s e)
                   (funcall emit (cycle-start ctx n) (cycle-end ctx n) s e n))
                 ctx start end))
   nil t))

(defun pass-number ()
  "Return a pattern with one event per cycle whose value is the pass of the
query context, and whose whole is the cycle.

Examples:
(mapcar #'event-value (query (pass-number) 0 8 (make-context :pass 3)))
=> (3 3)"
  (%make-pattern
   (lambda (start end ctx emit)
     (let ((pass (context-pass ctx)))
       (map-cycles (lambda (n s e)
                     (funcall emit (cycle-start ctx n) (cycle-end ctx n) s e pass))
                   ctx start end)))
   nil t))

;;; Value combinators

(defun pmap (fn p)
  "Return P with each value replaced by (FN value). P is made a pattern by
TO-PATTERN. A function result signals FIELDS-ERROR. A phrase keeps its
length.

Examples:
(mapcar #'event-value (query (pmap #'1+ (seq 1 2)) 0 4))
=> (2 3)
(phrase-length (pmap #'1+ (phrase (seq 1 2) 4)))
=> 4"
  (let ((p (to-pattern p)))
    (%make-pattern
     (lambda (start end ctx emit)
       (flet ((on-ev (ws we ps pe v)
                (funcall emit ws we ps pe (check-value (funcall fn v)))))
         (declare (dynamic-extent #'on-ev))
         (%query p start end ctx #'on-ev)))
     (preserve-meta p) (pattern-ordered p)
     (pattern-has-land-on-sam p)
     (pattern-may-contain-swing p))))

(defun pfilter (pred p)
  "Return the events of P whose value satisfies the predicate PRED. P is made
a pattern by TO-PATTERN. A phrase keeps its length.

Examples:
(mapcar #'event-value (query (pfilter #'evenp (seq 1 2 3 4)) 0 4))
=> (2 4)"
  (let ((p (to-pattern p)))
    (%make-pattern
     (lambda (start end ctx emit)
       (%query p start end ctx
               (lambda (ws we ps pe v)
                 (when (funcall pred v)
                   (funcall emit ws we ps pe v)))))
     (preserve-meta p) (pattern-ordered p)
     (pattern-has-land-on-sam p)
     (pattern-may-contain-swing p))))

(defun pfilter-onsets (p)
  "Return the events of P that are onsets: they have a whole that starts where
the part does. P is made a pattern by TO-PATTERN. Fragments cut off by the
query span, and continuous events, are dropped. A phrase keeps its length.

Examples:
(length (query (shift 1/4 (seq :a :b)) 0 4))
=> 3
(length (query (pfilter-onsets (shift 1/4 (seq :a :b))) 0 4))
=> 2"
  (let ((p (to-pattern p)))
    (%make-pattern
     (lambda (start end ctx emit)
       (%query p start end ctx
               (lambda (ws we ps pe v)
                 (when (and ws (= ws ps))
                   (funcall emit ws we ps pe v)))))
     (preserve-meta p) (pattern-ordered p)
     (pattern-has-land-on-sam p)
     (pattern-may-contain-swing p))))

;;; Time combinators. These are the rational-only versions; join.lisp
;;; defines the public fast, slow and shift, which also take patterns.

(defun %fast (factor p)
  "P sped up by FACTOR about 0 beats. FACTOR is a rational >= 0; 0 gives
silence. A phrase's length is divided by FACTOR."
  (check-time factor)
  (when (minusp factor)
    (error 'bad-span :value factor :detail "fast/slow factor must not be negative"))
  (let ((p (to-pattern p)))
    (cond ((zerop factor) silence)
          ((= factor 1) p)
          (t (%make-pattern
              (lambda (start end ctx emit)
                (flet ((on-ev (ws we ps pe v)
                         (funcall emit
                                  (and ws (/ ws factor)) (and we (/ we factor))
                                  (/ ps factor) (/ pe factor) v)))
                  (declare (dynamic-extent #'on-ev))
                  (%query p (* start factor) (* end factor) ctx #'on-ev)))
              (let ((length (pattern-length p)))
                (length-meta (and length (/ length factor))))
              (pattern-ordered p)
              (pattern-has-land-on-sam p)
              (pattern-may-contain-swing p))))))

(defun %slow (factor p)
  "P slowed down by FACTOR about 0 beats. FACTOR is a rational >= 0; 0 gives
silence. A phrase's length is multiplied by FACTOR."
  (check-time factor)
  (when (minusp factor)
    (error 'bad-span :value factor :detail "fast/slow factor must not be negative"))
  (if (zerop factor)
      (progn (to-pattern p) silence)
      (%fast (/ factor) p)))

(defun %shift (amount p)
  "P moved later by AMOUNT beats (earlier when AMOUNT is negative). A
phrase's length changes by AMOUNT: a negative AMOUNT cuts its start, and
when no length remains the result is silence."
  (check-time amount)
  (let* ((p (to-pattern p))
         (length (pattern-length p))
         (new-length (and length (+ length amount))))
    (cond ((zerop amount) p)
          ((and new-length (<= new-length 0)) silence)
          (t (let ((shifted
                     (%make-pattern
                      (lambda (start end ctx emit)
                        (%query p (- start amount) (- end amount) ctx
                                (lambda (ws we ps pe v)
                                  (funcall emit
                                           (and ws (+ ws amount)) (and we (+ we amount))
                                           (+ ps amount) (+ pe amount) v))))
                      ;; Moved later, the events stay inside the new length.
                      (and (plusp amount) (length-meta new-length))
                      (pattern-ordered p)
                      (pattern-has-land-on-sam p)
                      (pattern-may-contain-swing p))))
               (if (and new-length (minusp amount))
                   (clip-to-length shifted new-length)
                   shifted))))))

;;; Context combinators

(defun with-cycle (cycle p)
  "Return P queried with the context's cycle replaced by CYCLE, a positive
rational number of beats, :bar (following the context's timeline), or :free.
P is made a pattern by TO-PATTERN. A bad CYCLE signals BAD-SPAN. A phrase
keeps its length.

Examples:
(mapcar #'event-value (query (cycle-number) 0 8))
=> (0 1)
(mapcar #'event-value (query (with-cycle 2 (cycle-number)) 0 8))
=> (0 1 2 3)"
  (let ((p (to-pattern p)))
    (unless (or (eq cycle :free) (eq cycle :bar))
      (check-time cycle)
      (unless (plusp cycle)
        (error 'bad-span :value cycle
                         :detail "cycle length must be a positive rational, :bar, or :free")))
    (%make-pattern
     (lambda (start end ctx emit)
       (%query p start end (context-with ctx :cycle cycle) emit))
     (preserve-meta p) (pattern-ordered p)
     (pattern-has-land-on-sam p)
     (pattern-may-contain-swing p))))

(defun repeat-each-pass (p)
  "Return P queried with pass 0, so every pass repeats the first. P is made a
pattern by TO-PATTERN. A phrase keeps its length.

Examples:
(mapcar #'event-value (query (pass-number) 0 8 (make-context :pass 3)))
=> (3 3)
(mapcar #'event-value
        (query (repeat-each-pass (pass-number)) 0 8 (make-context :pass 3)))
=> (0 0)"
  (let ((p (to-pattern p)))
    (%make-pattern
     (lambda (start end ctx emit)
       (%query p start end
               (if (zerop (context-pass ctx)) ctx (context-with ctx :pass 0))
               emit))
     (preserve-meta p) (pattern-ordered p)
     (pattern-has-land-on-sam p)
     (pattern-may-contain-swing p))))

;;; Querying

(declaim (inline event-key<))
(defun event-key< (ps-a ws-a ps-b ws-b)
  "Query order: part start, then whole start, continuous (nil whole) first."
  (or (< ps-a ps-b)
      (and (= ps-a ps-b)
           ws-b
           (or (null ws-a) (< ws-a ws-b)))))

(defun event< (a b)
  (event-key< (event-part-start a) (event-whole-start a)
              (event-part-start b) (event-whole-start b)))

(defun check-span (start end)
  (check-time start)
  (check-time end)
  (unless (< start end)
    (error 'bad-span :start start :end end
                     :detail "a query span needs start < end")))

(defmacro with-wrapped-errors ((pattern start end ctx &optional (suspended nil))
                               &body body)
  "Run BODY. An error that is not a pattern-error is resignalled, while its
stack is intact, as pattern-function-error with the pattern, span, context and
cause. SUSPENDED names a variable that is true while the wrapping is off (a
do-events body runs, whose errors are the caller's)."
  `(handler-bind
       ((error (lambda (c)
                 (unless (or (typep c 'pattern-error)
                             ,@(when suspended (list suspended)))
                   (error 'pattern-function-error
                          :pattern ,pattern :start ,start :end ,end
                          :context ,ctx :cause c
                          :detail (format nil "error in a pattern function: ~A" c))))))
     ,@body))

(defun query (pattern start end &optional (ctx (make-context)))
  "Return the events of PATTERN over [START, END) as a list of events, sorted
stably by part start, then whole start (continuous events first). PATTERN is
made a pattern by TO-PATTERN. START and END are rationals with START < END,
else BAD-SPAN or TIME-NOT-RATIONAL is signalled. CTX defaults to
(make-context). An error that a pattern's function signals is wrapped as a
PATTERN-FUNCTION-ERROR; a PATTERN-ERROR passes through.

Examples:
(query (seq :a :b) 0 4)
=> (#<EVENT :A whole [0, 2) part [0, 2)> #<EVENT :B whole [2, 4) part [2, 4)>)
(query (per-cycle :a) 1 2)
=> (#<EVENT :A whole [0, 4) part [1, 2)>)"
  (let ((pattern (to-pattern pattern)))
    (check-span start end)
    (let ((events '())
          (sorted t)
          (last-ps nil)
          (last-ws nil)
          (*query-snapshots* (or *query-snapshots* (list nil))))
      (with-wrapped-errors (pattern start end ctx)
        (flet ((on-ev (ws we ps pe v)
                 (when (and last-ps (event-key< ps ws last-ps last-ws))
                   (setf sorted nil))
                 (setf last-ps ps last-ws ws)
                 (push (make-event :whole-start ws :whole-end we
                                   :part-start ps :part-end pe :value v
                                   :swung *emit-swung*)
                       events)))
          (declare (dynamic-extent #'on-ev))
          (if (and (not *in-context-swing*) (context-has-swing-p ctx))
              (apply-context-swing pattern start end ctx #'on-ev)
              (%query pattern start end ctx #'on-ev))))
      (setf events (nreverse events))
      (if sorted events (stable-sort events #'event<)))))

;;; do-events

;;; A free buffer of event structs for out-of-order patterns. A call takes it
;;; (leaving nil, so a nested or concurrent call makes its own) and puts it
;;; back when done.
(sb-ext:define-load-time-global **event-buffer** nil)

(defun take-event-buffer ()
  (loop
    (let ((buf **event-buffer**))
      (when (null buf)
        (return (make-array 16 :adjustable t :fill-pointer 0 :initial-element nil)))
      (when (eq buf (sb-ext:compare-and-swap (symbol-value '**event-buffer**) buf nil))
        (setf (fill-pointer buf) 0)
        (return buf)))))

;;; Buffers that grew past this many entries are dropped, not kept.
(defconstant +max-kept-buffer+ 4096)

(defun give-event-buffer (buf)
  "Put BUF back for the next call. A buffer that grew past +max-kept-buffer+
entries is dropped. Otherwise the values of the event structs used by this
call are cleared so old events are not kept alive, and a write barrier makes the buffer's contents
visible before another thread can take it (arm64 reorders stores)."
  (when (<= (array-dimension buf 0) +max-kept-buffer+)
    ;; Slots at or past the fill pointer were cleared by the previous give, and
    ;; take resets the fill pointer to 0, so only this call's slots are stale.
    (dotimes (i (fill-pointer buf))
      (setf (event-value (aref buf i)) nil))
    (sb-thread:barrier (:write))
    (setf **event-buffer** buf)))

(defun set-event (ev ws we ps pe v)
  (setf (event-whole-start ev) ws (event-whole-end ev) we
        (event-part-start ev) ps (event-part-end ev) pe
        (event-value ev) v)
  ev)

(defun call-with-events (fn pattern start end ctx)
  "Call FN on each event of PATTERN over [START, END), in query order. The
event struct passed to FN is reused."
  (let ((pattern (to-pattern pattern))
        (ctx (or ctx (make-context)))
        (in-body nil)
        (*query-snapshots* (or *query-snapshots* (list nil))))
    (check-span start end)
    (let ((has-swing (and (not *in-context-swing*) (context-has-swing-p ctx))))
      (if (and (pattern-ordered pattern) (not has-swing))
          (let ((ev (make-event)))
            (with-wrapped-errors (pattern start end ctx in-body)
              (%query pattern start end ctx
                      (lambda (ws we ps pe v)
                        (set-event ev ws we ps pe v)
                        (setf in-body t)
                        (funcall fn ev)
                        (setf in-body nil)))))
          (let ((buf (take-event-buffer))
                (sorted t)
                (last-ps nil)
                (last-ws nil))
            (with-wrapped-errors (pattern start end ctx)
              (flet ((on-ev (ws we ps pe v)
                       (when (and last-ps (event-key< ps ws last-ps last-ws))
                         (setf sorted nil))
                       (setf last-ps ps last-ws ws)
                       (let ((i (fill-pointer buf)))
                         (if (< i (array-dimension buf 0))
                             (progn (incf (fill-pointer buf))
                                    (unless (typep (aref buf i) 'event)
                                      (setf (aref buf i) (make-event))))
                             (vector-push-extend (make-event) buf))
                         (set-event (aref buf i) ws we ps pe v))))
                (declare (dynamic-extent #'on-ev))
                (if has-swing
                    (apply-context-swing pattern start end ctx #'on-ev)
                    (%query pattern start end ctx #'on-ev))))
            (unless sorted
              (setf buf (stable-sort buf #'event<)))
            (loop for ev across buf do (funcall fn ev))
            (give-event-buffer buf))))
    nil))

(defmacro do-events (((var) pattern start end &optional ctx) &body body)
  "Run BODY with VAR bound to each event of PATTERN over [START, END), in
query order, and return nil. The syntax is
(do-events ((var) pattern start end [ctx]) body...); CTX defaults to
(make-context). The event is reused: it is valid only during BODY, so copy
what is needed out of it. Errors the pattern's functions signal are wrapped as
in QUERY; errors BODY signals are not.

Examples:
(let ((seen '()))
  (do-events ((e) (seq :a :b) 0 4)
    (push (list (event-value e) (event-part-start e)) seen))
  (nreverse seen))
=> ((:A 0) (:B 2))"
  `(call-with-events (lambda (,var) ,@body) ,pattern ,start ,end ,ctx))
