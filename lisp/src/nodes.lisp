(in-package #:nami)

;;;; Times, and playing nodes: PLAY, SET-PARAM, FREE and NOW.
;;;;
;;;; Times (spec: Time, scheduling and clocks):
;;;; - a real number is seconds of speaker time on the session timeline
;;;;   (sample time / sample rate). It is sent as the integer sample
;;;;   floor(t * sr) with the remainder, in [0, 1), as the event's frac
;;;;   (computed exactly, from the rational value of T);
;;;; - (SAMPLES n) is an exact sample time with frac 0. It addresses the
;;;;   engine's render position directly, so it is sent as n plus the output
;;;;   latency, which the engine subtracts again (offline the latency is 0, so
;;;;   seconds, speaker samples and render samples all agree);
;;;; - NIL means as soon as possible (time -1 on the wire).
;;;;
;;;; Parameter values are converted to double-float like DEFSYNTH literals:
;;;; single floats through their printed form, whatever their size, so
;;;; 0.707 is sent as 0.707d0 and 3.0e10 as 3.0d10 (see PARAM-DOUBLE).
;;;; Typed parameters (params.lisp) are checked by kind first: an :int takes
;;;; a whole number (an integer, or a float with no fractional part that
;;;; fits in an i64), a :bool T or NIL (sent as 1 or 0), an :enum a member (sent as
;;;; its index); see PARAM-VALUE.

(define-condition unknown-param (error)
  ((synthdef :initarg :synthdef :reader unknown-param-synthdef)
   (param :initarg :param :reader unknown-param-param)
   (known :initarg :known :initform '() :reader unknown-param-known))
  (:documentation "Signalled by PLAY and SET-PARAM, before anything is sent, for a
parameter name the synthdef does not have. UNKNOWN-PARAM-SYNTHDEF is the
synthdef's name, UNKNOWN-PARAM-PARAM the name given and UNKNOWN-PARAM-KNOWN
the synthdef's parameters.

Examples (engine):
(defsynth doc-tone ((freq 440) (amp 1/4)) (out 0 (* amp (sin-osc freq))))
(boot :driver :null)
(handler-case (play 'doc-tone :args '(:pitch 1))
  (unknown-param (c) (princ-to-string c)))
=> \"Synthdef DOC-TONE has no parameter :PITCH; its parameters are freq, amp.\"
(quit)")
  (:report (lambda (c s)
             (format s "Synthdef ~S has no parameter ~S~:[ (it has none)~;; its parameters are ~:*~{~(~A~)~^, ~}~]."
                     (unknown-param-synthdef c) (unknown-param-param c)
                     (unknown-param-known c)))))

(define-condition unknown-node (error)
  ((node :initarg :node :reader unknown-node-node
         :documentation "The node id given (any object).")
   (server :initarg :server :reader unknown-node-server
           :documentation "The server it was given for."))
  (:documentation "Signalled by SET-PARAM and FREE, before anything is sent,
for a node PLAY never started on that server, and by SET-PARAM for a node
past its free time: the free time is the time the node's earliest FREE is
scheduled for (a FREE with no time is scheduled for now). SET-PARAM is
refused when it is scheduled at or after the free time, or sent once that
time has passed, however it is scheduled. (FREE on a node past its free time
is not an error: it does nothing and returns NIL.)

Examples (engine):
(defsynth doc-tone ((freq 440) (amp 1/4)) (out 0 (* amp (sin-osc freq))))
(boot :driver :null)
(let ((n (play 'doc-tone :at 1)))
  (free n :at 2)
  (handler-case (set-param n :freq 330 :at 2)
    (unknown-node () :refused)))
=> :REFUSED
(handler-case (set-param 12345 :freq 330)
  (unknown-node (c) (unknown-node-node c)))
=> 12345
(quit)")
  (:report (lambda (c s)
             (format s "~S is not a node that ~S started on ~A and that is running at the time ~
given: ~S never started it there, or the command is scheduled at or after the node's free ~
time (the time of its earliest ~S), or that time has passed."
                     (unknown-node-node c) 'play (unknown-node-server c) 'play 'free))))

(setf (documentation 'unknown-node-node 'function)
      "Returns the node ID of the UNKNOWN-NODE condition C, as given to SET-PARAM
or FREE (any object).

Examples (engine):
(boot :driver :null)
(handler-case (free :nope) (unknown-node (c) (unknown-node-node c)))
=> :NOPE
(quit)")

(setf (documentation 'unknown-node-server 'function)
      "Returns the server of the UNKNOWN-NODE condition C: the one SET-PARAM or
FREE was called for.

Examples (engine):
(boot :driver :null)
(handler-case (free :nope)
  (unknown-node (c) (eq (unknown-node-server c) *server*)))
=> T
(quit)")

(setf (documentation 'unknown-param-synthdef 'function)
      "Returns the name of the synthdef, a symbol, from the UNKNOWN-PARAM
condition C.

Examples:
(unknown-param-synthdef (make-condition 'unknown-param :synthdef 'tone :param :pitch))
=> TONE"
      (documentation 'unknown-param-param 'function)
      "Returns the parameter name that was given, from the UNKNOWN-PARAM
condition C.

Examples:
(unknown-param-param (make-condition 'unknown-param :synthdef 'tone :param :pitch))
=> :PITCH"
      (documentation 'unknown-param-known 'function)
      "Returns the synthdef's parameter names, a list of symbols in order,
from the UNKNOWN-PARAM condition C.

Examples (engine):
(defsynth doc-tone ((freq 440) (amp 1/4)) (out 0 (* amp (sin-osc freq))))
(boot :driver :null)
(handler-case (play 'doc-tone :args '(:pitch 1))
  (unknown-param (c) (unknown-param-known c)))
=> (FREQ AMP)
(quit)")

;;; Typed parameter values

(define-condition param-type-error (error)
  ((param :initarg :param :reader param-type-error-param)
   (synthdef :initarg :synthdef :reader param-type-error-synthdef)
   (value :initarg :value :reader param-type-error-value)
   (expected :initarg :expected :reader param-type-error-expected))
  (:documentation "Signalled by PLAY and SET-PARAM, before anything is sent,
for a value its parameter's kind does not take (see SYNTHDEF-PARAM-INFO).
An :int takes a whole number as the synth receives it: an integer, or a
float whose double as sent has no fractional part (60d0 counts as 60; a
single float counts as the number it prints as), that fits in an i64 and
that a double holds exactly, since values travel as doubles (10^300, -10^300
and 2^53 + 1 are refused; saturation applies only to arithmetic inside a
synth). Outside the parameter's range, 200d0 for a 0 to 127 midinote, it is
sent as the integer 200 is, unchanged, and clamped in the synth (see DEFSYNTH).
An :enum takes a member keyword, a :bool T or NIL, and an f64 a real that fits
in a double-float (10^400 is refused); an f64 outside its range is sent as it
is, and clamped in the synth. An array parameter takes a vector of at most its
:max reals (#(400 800), whole numbers for an integer element type, each fitting
in a double-float); a number, a list or a longer vector is refused, as is a
vector given to any other parameter. PARAM-TYPE-ERROR-PARAM is the parameter
name given, -SYNTHDEF the synthdef's name, -VALUE the value and -EXPECTED the
kind: :f64, :int, :bool, (:enum key ...), or for an array (:array :max n), with
:element e after it for an integer element type E.

Examples (engine):
(defsynth doc-voice ((note :type midinote) (wave :type (:enum :sine :saw)) (gate :type bool))
  (out 0 (* gate (select (= wave 0) (sin-osc note) (saw note)))))
(boot :driver :null)
(handler-case (play 'doc-voice :args '(:wave :tri))
  (param-type-error (c) (princ-to-string c)))
=> \"Parameter :WAVE of synthdef DOC-VOICE takes one of :SINE, :SAW, not :TRI.\"
(handler-case (play 'doc-voice :args '(:note 60.5))
  (param-type-error (c) (princ-to-string c)))
=> \"Parameter :NOTE of synthdef DOC-VOICE takes an integer (a whole number that fits in an i64 and that a double holds exactly), not 60.5.\"
(typep (play 'doc-voice :args '(:note 62 :wave :saw :gate t)) 'integer)
=> T
(defsynth doc-chord ((freqs :type (array :max 4) :default #(220 330))) (out 0 (mix (channels freqs))))
(handler-case (play 'doc-chord :args '(:freqs (220 330 440)))
  (param-type-error (c) (princ-to-string c)))
=> \"Parameter :FREQS of synthdef DOC-CHORD takes a vector of at most 4 reals, written #(...) as in #(220 330), not (220 330 440).\"
(quit)")
  (:report (lambda (c s)
             (let ((expected (param-type-error-expected c))
                   (*print-pretty* nil))     ; a list value prints on one line
               (format s "Parameter ~S of synthdef ~S takes ~?, not ~S.~@[ A vector is sent only ~
                          to an array parameter.~]"
                       (param-type-error-param c) (param-type-error-synthdef c)
                       (cond ((and (consp expected) (eq (first expected) :array))
                              "a vector of at most ~D ~:[reals~;whole numbers~], written #(...) as in #(220 330)")
                             ((consp expected) "one of ~{~S~^, ~}")
                             ((eq expected :int) "an integer (a whole number that fits in an i64 and that a double holds exactly)")
                             ((eq expected :bool) "T or NIL")
                             (t "a real number that fits in a double-float"))
                       (cond ((and (consp expected) (eq (first expected) :array))
                              (list (getf (rest expected) :max) (getf (rest expected) :element)))
                             ((consp expected) (list (rest expected))))
                       (param-type-error-value c)
                       (and (vectorp (param-type-error-value c))
                            (not (stringp (param-type-error-value c)))
                            (not (and (consp expected) (eq (first expected) :array)))))))))

(setf (documentation 'param-type-error-param 'function)
      "Returns the parameter name given (a keyword, as passed to PLAY or
SET-PARAM), from the PARAM-TYPE-ERROR condition C.

Examples:
(param-type-error-param (make-condition 'param-type-error :param :gate :synthdef 'voice
                                                          :value 1 :expected :bool))
=> :GATE"
      (documentation 'param-type-error-synthdef 'function)
      "Returns the name of the synthdef, a symbol, from the PARAM-TYPE-ERROR
condition C.

Examples:
(param-type-error-synthdef (make-condition 'param-type-error :param :gate :synthdef 'voice
                                                             :value 1 :expected :bool))
=> VOICE"
      (documentation 'param-type-error-value 'function)
      "Returns the value that was refused, from the PARAM-TYPE-ERROR condition C.

Examples:
(param-type-error-value (make-condition 'param-type-error :param :gate :synthdef 'voice
                                                          :value 1 :expected :bool))
=> 1"
      (documentation 'param-type-error-expected 'function)
      "Returns what the parameter takes, from the PARAM-TYPE-ERROR condition C:
its kind, :f64, :int or :bool, or (:enum key ...) listing its members.

Examples (engine):
(defsynth doc-osc ((wave :type (:enum :sine :saw))) (out 0 wave))
(boot :driver :null)
(handler-case (play 'doc-osc :args '(:wave :tri))
  (param-type-error (c) (param-type-error-expected c)))
=> (:ENUM :SINE :SAW)
(quit)")

;;; Times

(defstruct (sample-time (:constructor samples (n)))
  "The type of an exact sample time, as made by SAMPLES; SAMPLE-TIME-N reads its
sample number. Immutable. PLAY, SET-PARAM, FREE and RENDER-OFFLINE's duration
take one wherever they take a time in seconds.

Examples:
(typep (samples 96) 'sample-time)
=> T
(typep 96 'sample-time)
=> NIL"
  (n 0 :type integer :read-only t))

(setf (documentation 'sample-time-n 'function)
      "Returns the sample number (an integer) of INSTANCE, an exact sample time (a
SAMPLE-TIME) made by SAMPLES. Signals a TYPE-ERROR for anything else.

Examples:
(sample-time-n (samples 96))
=> 96
(flet ((frames (time sample-rate)
         (if (typep time 'sample-time)
             (sample-time-n time)
             (round (* time sample-rate)))))
  (list (frames (samples 96) 48000) (frames 1/2 48000)))
=> (96 24000)")

(setf (documentation 'samples 'function)
      "Returns the exact sample time N (an integer): the engine's render
position N, with no sub-sample fraction. PLAY, SET-PARAM and FREE take it as
a time; it prints as #<SAMPLES n>.

Examples:
(samples 96)
=> #<SAMPLES 96>
Examples (engine):
(defsynth doc-tone ((freq 440) (amp 1/4)) (out 0 (* amp (sin-osc freq))))
(boot :driver :null)
(integerp (play 'doc-tone :at (samples 96)))
=> T
(quit)")

(defmethod print-object ((s sample-time) stream)
  (if *print-readably*
      (call-next-method)
      (format stream "#<SAMPLES ~D>" (sample-time-n s))))

(defun seconds-to-samples (seconds sample-rate)
  "(values integer-sample frac) for SECONDS at SAMPLE-RATE: floor(seconds * sr)
and the remainder as a double in [0, 1), computed exactly."
  (check-type seconds real)
  (when (and (floatp seconds)
             (or (sb-ext:float-infinity-p seconds) (sb-ext:float-nan-p seconds)))
    (error "The time ~S is not finite." seconds))
  (multiple-value-bind (n remainder) (floor (* (rational seconds) (rational sample-rate)))
    (values n (coerce remainder 'double-float))))

(defun wire-time (server time)
  "(values time frac) for the wire: TIME is NIL, (SAMPLES n) or seconds."
  (etypecase time
    (null (values -1 0d0))
    (sample-time (values (+ (sample-time-n time) (server-output-latency server)) 0d0))
    (real (seconds-to-samples time (server-sample-rate server)))))

(defun schedule-seconds (server time current)
  "TIME (as for WIRE-TIME) in seconds on the session timeline, for comparing
scheduled times exactly: a real as given, (SAMPLES n) as (n + L) / sr, a
rational, where L is the output latency the engine subtracts again (so it
is the speaker time WIRE-TIME sends), and NIL as CURRENT (see CLIENT-TIME)."
  (etypecase time
    (null current)
    (sample-time (/ (+ (sample-time-n time) (server-output-latency server))
                    (rational (server-sample-rate server))))
    (real time)))

(defun current-server (server)
  (unless server
    (error "No Nami server is running (call ~S first)." 'boot))
  (unless (server-alive-p server)
    (error 'engine-gone :pid (server-pid server)))
  server)

(defun timing-now-seconds (timing host-now sample-rate)
  "NOW's value for the engine timing record TIMING (a plist from %AC-TIMING)
read at HOST-NOW (monotonic ns), in seconds of speaker time. The record says
render sample S reaches the speakers at host time H, and L is the output
latency the engine subtracts from scheduled times. With H nonzero:
(S + L + (HOST-NOW - H) * sr / 1e9) / sr, the render sample being heard now
plus L, which is the speaker time it was scheduled for. With H = 0 (the null
driver, no wall clock): (S + L) / sr, the render position, not extrapolated."
  (let ((s (getf timing :sample-time))
        (h (getf timing :host-ns))
        (l (getf timing :output-latency)))
    (/ (+ s l (if (zerop h)
                  0
                  (/ (* (- host-now h) sample-rate) 1d9)))
       sample-rate)))

(defun now-at (server timing host-now)
  "NOW's value for TIMING read at HOST-NOW on SERVER (see TIMING-NOW-SECONDS),
never less than the last value returned for SERVER (SERVER-LAST-NOW). The value
is computed first; reading and updating SERVER-LAST-NOW happen under
SERVER-TIMING-LOCK. The engine stamps each block's host time
from the device callback, so successive timing records can put a block's
speaker time slightly earlier than the last one did; the clamp keeps NOW from
stepping back. (A DLL filter over the timing records replaces it later.)"
  (let ((value (timing-now-seconds timing host-now (server-sample-rate server))))
    (bt2:with-lock-held ((server-timing-lock server))
      (let ((last (server-last-now server)))
        (when (and last (< value last))
          (setf value last)))
      (setf (server-last-now server) value))))

(defun now (&optional (server *server*))
  "The current speaker time in seconds on the session timeline, from the
engine's timing record (see TIMING-NOW-SECONDS): the render sample being
heard now plus the output latency. An event scheduled at (+ (NOW) d) is heard
d seconds later. With the offline :NULL driver there is no wall clock: NOW is
the render position, and it advances only by rendering. On a real device
the record follows the jitter of the callback time the engine stamps from, so
NOW is held at the last value it returned (see NOW-AT): it never steps back,
though it may pause for a moment when the record does. L is nominal: the true
render-to-speaker delay of a block is count + D (count, the frames ahead of
it in its callback, is up to the callback size - 1). Reads the record under
SERVER-TIMING-LOCK, so it never waits for a sender (a full command ring holds
SERVER-SEND-LOCK). Returns a double-float; signals an error when no server
is running.

Examples (engine):
(boot :driver :null)
(now)
=> 0.0d0
(quit)"
  (let* ((server (current-server server))
         (timing (bt2:with-lock-held ((server-timing-lock server))
                   (let ((handle (server-handle server)))
                     (unless handle (error 'engine-gone :pid (server-pid server)))
                     (%ac-timing handle)))))
    (unless timing
      (error "Cannot read the Nami engine's timing record."))
    (now-at server timing (%ac-host-now-ns))))

(defun client-time-at (server timing host-now)
  "The client's current time on SERVER for TIMING read at HOST-NOW (see
CLIENT-TIME). The exact value is computed first (TIMING-NOW-SECONDS with a
rational sample rate); then, under SERVER-TIMING-LOCK, it is raised to the
last value returned (SERVER-LAST-CLIENT-TIME) and, when the record has a
wall clock (host time nonzero), to the last value NOW returned
(SERVER-LAST-NOW), and stored. So untimed times never go back, relative to
each other or to NOW. With the null driver (host time 0) the exact value
never steps back, and NOW is its double approximation, which may round up:
clamping to it would put the client time a rounding error past the render
position, so it is skipped there and the value stays exact."
  (let ((value (timing-now-seconds timing host-now (rational (server-sample-rate server))))
        (wall-clock (not (zerop (getf timing :host-ns)))))
    (bt2:with-lock-held ((server-timing-lock server))
      (let ((last (server-last-client-time server))
            (last-now (server-last-now server)))
        (when (and last (< value last))
          (setf value last))
        (when (and wall-clock last-now (< value last-now))
          (setf value last-now)))
      (setf (server-last-client-time server) value))))

(defun client-time (server)
  "The client's current time on SERVER, for the node table and for a NIL
time in SET-PARAM and FREE: NOW's value (TIMING-NOW-SECONDS), computed
exactly and never going back (CLIENT-TIME-AT). With the null driver it is
the render position plus L over the sample rate, a rational, so it equals
the SCHEDULE-SECONDS of (SAMPLES position); on a device it is a double."
  (let ((timing (bt2:with-lock-held ((server-timing-lock server))
                  (let ((handle (server-handle server)))
                    (unless handle (error 'engine-gone :pid (server-pid server)))
                    (%ac-timing handle)))))
    (unless timing
      (error "Cannot read the Nami engine's timing record."))
    (client-time-at server timing (%ac-host-now-ns))))

;;; Parameters

(defun param-index (synthdef param)
  "The index of PARAM (a symbol, matched by name) in SYNTHDEF, or signals
UNKNOWN-PARAM."
  (let ((params (%synthdef-params synthdef)))
    (or (and (symbolp param)
             (position (symbol-name param) params
                       :key (lambda (p) (symbol-name (first p))) :test #'string=))
        (error 'unknown-param :synthdef (%synthdef-name synthdef) :param param
                              :known (mapcar #'first params)))))

(defun whole-number-p (value)
  "True when VALUE is a whole number as the synth receives it: an integer, or
a float whose double as sent (PARAM-DOUBLE: a single float through its
printed form) has no fractional part, that fits in an i64 and that a double
holds exactly (values travel as doubles). The check is on the double that
is sent, so it and the value received agree: 1.2345679e8, which holds
123456792, counts as 123456790, the number it prints as. NaN, the
infinities, 1d300, 10^300, -10^300 and 2^53 + 1 are not."
  (or (and (integerp value)
           (<= (- (expt 2 63)) value (1- (expt 2 63)))
           (= value (rational (coerce value 'double-float))))
      (and (floatp value)
           (let ((d (param-double value)))
             (and d
                  (not (sb-ext:float-infinity-p d))
                  (not (sb-ext:float-nan-p d))
                  (let ((r (rational d)))
                    (and (integerp r) (<= (- (expt 2 63)) r (1- (expt 2 63))))))))))

(defun param-double (x)
  "The real X as the double sent for a parameter, or NIL when it is beyond
the double range. Reals convert as REAL-TO-DOUBLE converts them: a single
float through its printed form, whatever its size, so 440.1 is 440.1d0 and
3.0e10 is 3.0d10 (not 30000001024d0, the number the single float holds).
This is the rule for DEFSYNTH and DEFPARAM-TYPE literals too (spec, \"Float
literals\"): every single float means the number it prints as. There is no
warning at run time.

Examples:
(param-double 440.1)
=> 440.1d0
(param-double 3.0e10)
=> 3.0d10"
  (let ((d (handler-case (real-to-double x)
             (arithmetic-error () nil))))
    ;; A rational beyond the double range is refused, whether converting
    ;; it signals or (with traps masked) gives an infinity. A float infinity
    ;; or NaN, single or double, is kept as the same double (REAL-TO-DOUBLE
    ;; coerces a single one), so both are treated alike.
    (and d (or (floatp x) (not (sb-ext:float-infinity-p d))) d)))

(defun param-value (synthdef index param value)
  "VALUE for parameter INDEX of SYNTHDEF (given as PARAM) as the double sent:
a real for an f64 (outside its range too), a whole number for an :int (see
WHOLE-NUMBER-P: checked on the double sent, in the i64 range), T or NIL
for a :bool (1 or 0), a member for an :enum (its index). For an :array, a
vector of at most its :max reals (whole numbers for an integer element
type), sent as a simple-vector of doubles. Signals PARAM-TYPE-ERROR
otherwise."
  (let* ((info (third (nth index (%synthdef-params synthdef))))
         (kind (getf info :kind :f64))
         (members (getf info :members)))
    (flet ((refuse ()
             (error 'param-type-error :param param :synthdef (%synthdef-name synthdef) :value value
                                      :expected (case kind
                                                  (:enum (cons :enum members))
                                                  (:array (list* :array :max (getf info :max)
                                                                 (unless (eq (getf info :element) :f64)
                                                                   (list :element (getf info :element)))))
                                                  (t kind)))))
      (when (eq kind :array)
        (unless (and (vectorp value) (not (stringp value))
                     (<= (length value) (getf info :max))
                     ;; An f64 element beyond the double range is refused,
                     ;; as an f64 parameter's value is.
                     (every (if (eq (getf info :element) :f64)
                                (lambda (x) (and (realp x) (param-double x)))
                                #'whole-number-p)
                            value))
          (refuse))
        (return-from param-value (map 'simple-vector #'param-double value)))
      (when (and (vectorp value) (not (stringp value)))
        (refuse))
      (ecase kind
        (:f64 (unless (and (realp value) (param-double value)) (refuse)))
        (:int (unless (whole-number-p value) (refuse)))
        (:bool (unless (member value '(t nil)) (refuse)))
        (:enum (unless (and value (member value members)) (refuse))))
      (case kind
        (:bool (if value 1d0 0d0))
        (:enum (coerce (position value members) 'double-float))
        ;; A whole number in the i64 range (:int) always fits.
        (t (param-double value))))))

(defun encode-args (synthdef args)
  "ARGS (a plist of parameter names and values) as the flat (index value ...)
list of NEW_NODE (see PARAM-VALUE): each value a double, or for an array
parameter a vector of doubles."
  (unless (and (listp args) (evenp (length args)))
    (error "ARGS must be a plist of parameter names and values, not ~S." args))
  (loop for (param value) on args by #'cddr
        for index = (param-index synthdef param)
        collect index
        collect (param-value synthdef index param value)))

;;; Synthdef libraries

(define-condition synthdef-load-refused (engine-error)
  ((server :initarg :server :reader synthdef-load-refused-server)
   (synthdef :initarg :synthdef :reader synthdef-load-refused-synthdef
             :documentation "The synthdef's name (a symbol).")
   (cause :initarg :cause :reader synthdef-load-refused-cause
          :documentation "The ENGINE-ERROR of the failed LOAD."))
  (:documentation "Signalled by PLAY when the LOAD of the synthdef's current
version fails (the engine rejected it). Nothing else was sent: no node was
started. The engine binds a LOAD all or nothing, so it still holds the
version it held before under that name (if any), and the synthdef cannot
play on that server until a LOAD succeeds; the next PLAY tries again. Its
kind, node id and message are the cause's. SYNTHDEF-LOAD-REFUSED-SERVER,
-SYNTHDEF and -CAUSE read the server, the synthdef's name and the
ENGINE-ERROR of the failed LOAD.

Examples:
(let ((c (make-condition 'synthdef-load-refused :synthdef 'tone :kind :load-failed
                                                :message \"bad library\")))
  (list (typep c 'engine-error) (engine-error-kind c)))
=> (T :LOAD-FAILED)")
  (:report (lambda (c s)
             (format s "~A rejected the LOAD of synthdef ~S, so no node was started. The engine ~
still holds the version it had before under that name (if any); ~S cannot play there until a ~
LOAD succeeds (the next PLAY tries again). The engine's error:~%~A"
                     (synthdef-load-refused-server c) (synthdef-load-refused-synthdef c)
                     (synthdef-load-refused-synthdef c) (synthdef-load-refused-cause c)))))

(setf (documentation 'synthdef-load-refused-server 'function)
      "Returns the server whose engine rejected the LOAD, from the
SYNTHDEF-LOAD-REFUSED condition C.

Examples:
(synthdef-load-refused-server (make-condition 'synthdef-load-refused :server nil
                                              :synthdef 'tone :kind :load-failed))
=> NIL"
      (documentation 'synthdef-load-refused-synthdef 'function)
      "Returns the name of the synthdef PLAY tried to load, a symbol, from the
SYNTHDEF-LOAD-REFUSED condition C.

Examples:
(synthdef-load-refused-synthdef (make-condition 'synthdef-load-refused
                                                :synthdef 'tone :kind :load-failed))
=> TONE"
      (documentation 'synthdef-load-refused-cause 'function)
      "Returns the ENGINE-ERROR of the failed LOAD, from the
SYNTHDEF-LOAD-REFUSED condition C.

Examples:
(let ((cause (make-condition 'engine-error :kind :load-failed :message \"bad library\")))
  (eq cause (synthdef-load-refused-cause
             (make-condition 'synthdef-load-refused :synthdef 'tone :cause cause
                                                    :kind :load-failed))))
=> T")

(define-condition stability-check-failed (synthdef-load-refused)
  ((check-message :initarg :check-message :reader stability-check-failed-message)
   (sample-rate :initarg :sample-rate :reader stability-check-failed-sample-rate))
  (:documentation "Signalled by PLAY when a stability check of the synthdef, a
LOAD-CHECK in its body or in a ugen it uses (see DEFSYNTH), fails at the engine's
sample rate. It is a SYNTHDEF-LOAD-REFUSED: no node was started, the engine still
holds the version it held before under that name (if any), whose nodes keep
playing, and the next PLAY tries again. STABILITY-CHECK-FAILED-MESSAGE and
-SAMPLE-RATE read the check's message and the rate, SYNTHDEF-LOAD-REFUSED-SYNTHDEF
the synthdef's name. A ugen or parameter type whose redefinition makes a check fail
gives it as a failure of the warning PROPAGATION-LOAD-FAILED. When one LOAD holds
several synthdefs, the condition names the first whose check failed, and its
ENGINE-ERROR-MESSAGE lists the others.

Examples (engine):
(defsynth doc-strict ()
  (load-check (< (sample-rate) 40000) \"~A Hz is too high\" (sample-rate))
  (out 0 0))
(boot :driver :null)
(handler-case (play 'doc-strict)
  (stability-check-failed (c)
    (list (synthdef-load-refused-synthdef c) (stability-check-failed-message c))))
=> (DOC-STRICT \"48000 Hz is too high\")
(quit)")
  (:report (lambda (c s)
             (format s "A stability check of synthdef ~S failed at ~A Hz, so ~A did not load it and no ~
node was started. The engine still holds the version it had before under that name (if any); the next ~
PLAY tries again. The check's message:~%~A"
                     (synthdef-load-refused-synthdef c)
                     (sample-rate-text (stability-check-failed-sample-rate c))
                     (synthdef-load-refused-server c)
                     ;; With the other entries of the LOAD that failed.
                     (engine-error-message c)))))

(setf (documentation 'stability-check-failed-message 'function)
      "Returns the message of the stability check that failed, a string, from the
STABILITY-CHECK-FAILED condition C: the check's control string with its arguments,
a whole number below 1e15 as an integer and any other with 6 significant digits.

Examples:
(stability-check-failed-message
 (make-condition 'stability-check-failed :synthdef 'tone :kind :load-check-failed
                                         :check-message \"dx 0.01 is too small\"
                                         :sample-rate 22050d0))
=> \"dx 0.01 is too small\""
      (documentation 'stability-check-failed-sample-rate 'function)
      "Returns the sample rate in Hz at which the stability check failed, the
server's, a double-float, from the STABILITY-CHECK-FAILED condition C.

Examples:
(stability-check-failed-sample-rate
 (make-condition 'stability-check-failed :synthdef 'tone :kind :load-check-failed
                                         :check-message \"dx 0.01 is too small\"
                                         :sample-rate 22050d0))
=> 22050.0d0")

(defvar *load-failure-hook* nil
  "Test only: NIL, or a function of a display name (a string). A LOAD with an
entry for which it returns true fails in the client, after the bindings are
forgotten and before anything is sent: :TIMEOUT signals FUTURE-TIMEOUT, as if
no reply came in time; :UNREACHABLE signals ENGINE-GONE, as if the server
could not be reached; any other true value signals an ENGINE-ERROR (kind
:INVALID-ARGUMENT), as if the engine had rejected it.")

(defun load-synthdef-entries (entries &key (server *server*))
  "Sends one LOAD_SYNTHDEF (protocol v3) for ENTRIES, a non-empty list of
(path descriptor display-name) strings (path may be a pathname), and returns
its future. The engine opens each library once, checks every entry (the
library opens, it holds a descriptor of that name, the display name is not
empty) and, only if all pass, binds every display name to its descriptor in
one step: a NEW-NODE sent after the reply (or even right after the LOAD, the
engine handles commands in order) sees all of them. If any entry fails
nothing is bound and the future signals one ENGINE-ERROR naming each failing
entry. For a compiled synthdef the descriptor is its hash.

The low-level protocol layer: it bypasses PLAY's rule (a node never starts
on a version the client has not successfully loaded on that server) and
does not update the client's record of loaded versions, which PLAY and
propagation rely on.

Examples (engine):
(boot :driver :null)
(handler-case (await (load-synthdef-entries '((\"/nonexistent/lib.so\" \"0123\" \"doc-missing\"))))
  (engine-error (c) (engine-error-kind c)))
=> :INVALID-ARGUMENT
(quit)"
  (send-command (current-server server) :load-synthdef entries))

(defun failed-check-message (message index count)
  "The message of the stability check that failed for entry INDEX of a LOAD of
COUNT entries, from MESSAGE, the engine's: what comes before its list of the other
entries that failed, a line for each (control_load_entries,
engine/core/control.odin)."
  (subseq message 0 (loop for i below count
                          for start = (and (/= i index)
                                           (search (format nil "~%  entry ~D (path " i) message))
                          when start minimize start into end
                          finally (return (and end (plusp end) end)))))

(defun signal-load-error (server error synthdefs)
  "Signals ERROR, the ENGINE-ERROR of a LOAD on SERVER with an entry for each of
SYNTHDEFS, in order: as a STABILITY-CHECK-FAILED naming the synthdef when it is
that a check failed."
  (let ((index (engine-error-node-id error)))
    (if (and (eq (engine-error-kind error) :load-check-failed) (< -1 index (length synthdefs)))
        (error 'stability-check-failed
               :server server :synthdef (%synthdef-name (nth index synthdefs)) :cause error
               :kind :load-check-failed :node-id index :message (engine-error-message error)
               :check-message (failed-check-message (engine-error-message error) index (length synthdefs))
               :sample-rate (server-sample-rate server))
        (error error))))

(defun load-built-synthdefs (server built synthdefs)
  "Makes SERVER's engine bind the display name of each of SYNTHDEFS to the hash of
the matching (library hash) of BUILT, sending one LOAD_SYNTHDEF (and awaiting
the reply) with an entry for each name whose hash last sent on SERVER
differs; a name given twice ends on its last entry, as in the engine. Then
records the hashes sent, and warns of the defaults that the engine's sample rate
clamps in the synthdefs loaded (DEFAULT-CLAMPED). Synthdefs built in one batch
share a path. When a stability check of one of them fails, nothing is loaded and
it signals STABILITY-CHECK-FAILED."
  (let ((entries '())
        (loaded '()))
    (loop for (library hash) in built
          for synthdef in (mapcar #'find-synthdef synthdefs)
          for name = (synthdef-library-name synthdef)
          do (setf entries (remove name entries :key #'third :test #'string=)
                   loaded (remove name loaded :key #'synthdef-library-name :test #'string=))
             (unless (equal hash (gethash name (server-def-hashes server)))
               (push (list (uiop:native-namestring library) hash name) entries)
               (push synthdef loaded)))
    (when entries
      (setf entries (nreverse entries)
            loaded (nreverse loaded))   ; the synthdef of each entry
      ;; Forget the old bindings first, so that after a failed load the next
      ;; PLAY loads again. A refused LOAD binds nothing, but after a timeout or a
      ;; lost connection the engine's bindings are unknown.
      (dolist (e entries) (remhash (third e) (server-def-hashes server)))
      (let ((failure (and *load-failure-hook* (some *load-failure-hook* (mapcar #'third entries)))))
        (case failure
          ((nil))
          (:timeout (error 'future-timeout :future (make-future 0) :timeout 60))
          (:unreachable (error 'engine-gone :pid (server-pid server)))
          (t (error 'engine-error :kind :invalid-argument
                                  :message "LOAD failed by *LOAD-FAILURE-HOOK* (test only)"))))
      (handler-case (await (load-synthdef-entries entries :server server) :timeout 60)
        (engine-error (e) (signal-load-error server e loaded)))
      (dolist (e entries) (setf (gethash (third e) (server-def-hashes server)) (second e)))
      (dolist (synthdef loaded)
        (let ((checks (%synthdef-default-checks synthdef)))
          (when checks
            (warn-clamped-defaults (%synthdef-name synthdef) checks (server-sample-rate server))))))))

(defun ensure-synthdef-loaded (server synthdef)
  "Makes sure the engine binds SYNTHDEF's display name (SYNTHDEF-LIBRARY-NAME)
to its hash for SERVER's block size (MEMOIZED-SYNTHDEF-HASH), sending one
LOAD_SYNTHDEF entry (and awaiting the reply) unless the hash last sent for
that name on SERVER is this one; only then is it built (or found in the
cache). So when nothing
changed this does no file-system, hashing or ASDF work. The engine keys
libraries by hash: a hash it has loaded already is only rebound to the
name, so a redefinition, a revert, a same-named synthdef from another
package or another name with an identical body costs one cheap LOAD. The
caller holds SERVER's load lock until it has sent the NEW_NODE that relies
on the binding. When a LOAD is needed, the build environment is read
first (see REFRESH-BUILD-ENVIRONMENT). Returns the hash."
  (let* ((block-size (server-block-size server))
         (hash (memoized-synthdef-hash synthdef block-size))
         (name (synthdef-library-name synthdef))
         (loaded (gethash name (server-def-hashes server))))
    (unless (and loaded (string= hash loaded))
      ;; A LOAD, and so maybe a build: read the build environment first, as
      ;; every build does (spec, compiler step 8), and hash under it.
      (read-build-environment)
      (multiple-value-bind (new-hash env) (memoized-synthdef-hash synthdef block-size)
        (setf hash new-hash)
        (unless (and loaded (string= hash loaded))
          (let ((library (build-synthdef-1 synthdef block-size
                                           (resolve-compile-jobs (profile-setting :compile-jobs))
                                           :env env :hash hash)))
            (load-built-synthdefs server (list (list library hash)) (list synthdef))))))
    hash))

(defun ensure-synthdefs-loaded (server synthdefs)
  "ENSURE-SYNTHDEF-LOADED for several SYNTHDEFS at once: builds them with
BUILD-SYNTHDEFS (the uncached ones in one batched library) and sends one
LOAD_SYNTHDEF with an entry for each that needs one. Records each hash sent,
so a later PLAY of any of them sends no LOAD until its hash changes. The
caller holds SERVER's load lock. Returns the libraries, in order."
  (let ((built (build-synthdefs synthdefs :block-size (server-block-size server))))
    (load-built-synthdefs server built synthdefs)
    (mapcar #'first built)))

;;; Propagation (compiler/propagate.lisp)

(defun servers-with-loaded (synthdefs)
  "Each live server with the SYNTHDEFS whose display name it has loaded, as
(server . synthdefs); servers with none are left out."
  (loop for server in (live-servers)
        for loaded = (bt2:with-lock-held ((server-load-lock server))
                       (remove-if-not (lambda (d)
                                        (nth-value 1 (gethash (synthdef-library-name d)
                                                              (server-def-hashes server))))
                                      synthdefs))
        when loaded collect (cons server loaded)))

(defun propagation-block-sizes (synthdefs)
  "The block sizes to build SYNTHDEFS for before they replace the old ones:
those of the live servers where any of them is loaded, else the default
block size."
  (or (remove-duplicates (mapcar (lambda (entry) (server-block-size (car entry)))
                                 (servers-with-loaded synthdefs)))
      (list (default-block-size))))

(defun reload-propagated-synthdefs (synthdefs)
  "Once SYNTHDEFS (built) have replaced the old ones in the registry: sends
each live server where any of them is loaded one LOAD_SYNTHDEF with an entry
for each of those whose hash changed (ENSURE-SYNTHDEFS-LOADED). Running
nodes keep their libraries, which the engine keeps by hash. Every server is
tried; returns (server . error) for each whose LOAD failed, in order."
  (let ((failures '()))
    (dolist (entry (servers-with-loaded synthdefs))
      (let ((server (car entry)))
        (handler-case
            (bt2:with-lock-held ((server-load-lock server))
              (ensure-synthdefs-loaded server (cdr entry)))
          (error (e) (push (cons server e) failures)))))
    (nreverse failures)))

;;; Nodes
;;;
;;; The node table (spec, Nodes, Lifecycle): SERVER-NODE-SYNTHDEFS maps each
;;; node PLAY started to its synthdef, and SERVER-NODE-FREE-TIMES maps those
;;; a FREE was sent for to their free time, the earliest time a FREE of the
;;; node is scheduled for, in seconds (SCHEDULE-SECONDS). A heap of (free
;;; time, node) pairs, ordered by free time, finds the entries whose free
;;; time has passed: PLAY, SET-PARAM and FREE drop them first, under
;;; SERVER-NODES-LOCK, in amortised O(log n) per call.
;;;
;;; Each node in SERVER-NODE-FREE-TIMES has a live pair in the heap, one
;;; whose time is EQL to its free time: one pair, or two after a failed FREE
;;; was restored (the restore pushes the previous time again, in case its
;;; old pair was compacted away). Two are harmless: they have the same time,
;;; so they pop in the same pass, the first dropping the node and the second
;;; then skipped. A FREE earlier than a node's free time pushes a new pair
;;; and leaves the old one stale (as does a failed FREE); a stale pair is
;;; skipped when popped. So the stale pairs number about (heap size -
;;; free-time count), and when that is more than half the heap, FREE
;;; rebuilds it from the live pairs in O(n) (COMPACT-FREE-HEAP), amortised
;;; O(1): the heap holds about twice the nodes not yet past their free time
;;; at most (plus one, and any restored duplicates).
;;;
;;; The checks and the sends are separate steps: SET-PARAM decides under the
;;; lock, with a clock read just before, and sends after releasing it, so it
;;; may be sent just after the free time passes, or just after another
;;; thread's earlier FREE. That is benign: any check-then-send has this
;;; window, the engine orders the commands by their times and answers a
;;; command for a node it no longer has with an error on the future.

(defun free-heap-sift-down (times nodes size i time node)
  "Places the pair (TIME, NODE) at index I of the heap of SIZE pairs in
TIMES and NODES, moving it down past smaller children."
  (loop (let* ((left (1+ (* 2 i)))
               (right (1+ left))
               (child (cond ((>= left size) (return))
                            ((and (< right size)
                                  (< (svref times right) (svref times left)))
                             right)
                            (t left))))
          (unless (< (svref times child) time)
            (return))
          (setf (svref times i) (svref times child)
                (svref nodes i) (svref nodes child)
                i child)))
  (setf (svref times i) time
        (svref nodes i) node))

(defun free-heap-push (server time node)
  "Adds the pair (TIME, NODE) to SERVER's free-time heap. Under NODES-LOCK.
The vectors grow by doubling and never shrink: after a burst their capacity
stays at the peak (two words per pair)."
  (let ((size (server-free-heap-size server))
        (times (server-free-heap-times server))
        (nodes (server-free-heap-nodes server)))
    (when (= size (length times))
      (let ((new-times (make-array (* 2 size)))
            (new-nodes (make-array (* 2 size))))
        (replace new-times times)
        (replace new-nodes nodes)
        (setf times new-times nodes new-nodes
              (server-free-heap-times server) new-times
              (server-free-heap-nodes server) new-nodes)))
    (let ((i size))
      (loop while (plusp i)
            do (let ((parent (floor (1- i) 2)))
                 (unless (< time (svref times parent))
                   (return))
                 (setf (svref times i) (svref times parent)
                       (svref nodes i) (svref nodes parent)
                       i parent)))
      (setf (svref times i) time
            (svref nodes i) node))
    (setf (server-free-heap-size server) (1+ size))))

(defun free-heap-pop (server)
  "Removes the earliest pair from SERVER's non-empty free-time heap. Under
NODES-LOCK."
  (let* ((last (1- (server-free-heap-size server)))
         (times (server-free-heap-times server))
         (nodes (server-free-heap-nodes server))
         (time (svref times last))
         (node (svref nodes last)))
    (setf (svref times last) nil
          (svref nodes last) nil
          (server-free-heap-size server) last)
    (when (plusp last)
      (free-heap-sift-down times nodes last 0 time node))))

(defun free-heap-live-p (server time node)
  "True when the pair (TIME, NODE) is NODE's live pair. Under NODES-LOCK."
  (eql time (gethash node (server-node-free-times server))))

(defun compact-free-heap (server)
  "When more than half the pairs of SERVER's free-time heap are stale,
rebuilds it from the live pairs in O(n). Under NODES-LOCK."
  (let ((size (server-free-heap-size server)))
    (when (> (* 2 (- size (hash-table-count (server-node-free-times server)))) size)
      (let ((times (server-free-heap-times server))
            (nodes (server-free-heap-nodes server))
            (live 0))
        (dotimes (i size)
          (let ((time (svref times i)) (node (svref nodes i)))
            (when (free-heap-live-p server time node)
              (setf (svref times live) time
                    (svref nodes live) node)
              (incf live))))
        (fill times nil :start live :end size)
        (fill nodes nil :start live :end size)
        (setf (server-free-heap-size server) live)
        (loop for i from (1- (floor live 2)) downto 0
              do (free-heap-sift-down times nodes live i (svref times i) (svref nodes i)))))))

(defun drop-passed-nodes (server current)
  "Drops from SERVER's node table each node whose free time is at or before
CURRENT, the client's current time. Under NODES-LOCK."
  (loop while (and (plusp (server-free-heap-size server))
                   (<= (svref (server-free-heap-times server) 0) current))
        do (let ((time (svref (server-free-heap-times server) 0))
                 (node (svref (server-free-heap-nodes server) 0)))
             (free-heap-pop server)
             ;; A stale pair is not the node's free time.
             (when (free-heap-live-p server time node)
               (remhash node (server-node-free-times server))
               (remhash node (server-node-synthdefs server))))))

(defun started-by-play-p (server node)
  "True when NODE is an id PLAY allocated on SERVER: its client id part is
SERVER's and its counter is between 1 and SERVER-NODE-COUNTER. Under
NODES-LOCK."
  (and (integerp node)
       (eql (ash node -48) (server-client-id server))
       (<= 1 (ldb (byte 48 0) node) (server-node-counter server))))

(defun allocate-node-id (server synthdef)
  "A fresh node id, (client-id << 48) | counter (the counter starts at 1),
recorded as a node of SYNTHDEF, after dropping the nodes past their free
time."
  ;; FREE-HEAP-SIZE is read without the lock, to skip the clock read when
  ;; nothing waits to be dropped. That is benign: a fixnum slot read is
  ;; atomic, and a stale 0 only defers the drop to the next call.
  (let ((current (and (plusp (server-free-heap-size server)) (client-time server))))
    (bt2:with-lock-held ((server-nodes-lock server))
      (when current
        (drop-passed-nodes server current))
      (let ((id (logior (ash (server-client-id server) 48)
                        (incf (server-node-counter server)))))
        (setf (gethash id (server-node-synthdefs server)) synthdef)
        id))))

(defun forget-node (server node)
  "Removes NODE from SERVER's node table (its pair, if any, goes stale)."
  (bt2:with-lock-held ((server-nodes-lock server))
    (remhash node (server-node-synthdefs server))
    (remhash node (server-node-free-times server))))

(defun play (name &key at args seed (server *server*))
  "Starts a node of synthdef NAME at time AT (seconds, (SAMPLES n), or NIL
for as soon as possible) and returns its node id. ARGS is a plist of
parameter names and numbers, e.g. (:freq 440 :amp 0.1), or vectors for
array parameters, e.g. (:freqs #(400 800 1200)); the others keep their
defaults. The synthdef is built for the server's block size and
loaded first if needed (awaiting the load), after reading the build
environment. A play that needs neither (this version of the synthdef is
loaded on SERVER, and the build environment has not been read differently
since) does no file-system, hashing or ASDF work: its hash is remembered
per synthdef version and block size (see REFRESH-BUILD-ENVIRONMENT for when
a change to the environment takes effect). Signals UNKNOWN-PARAM, before
anything is sent, for a name the synthdef does not have, and
PARAM-TYPE-ERROR for a value its parameter's kind does not take: an :int
takes an integer or a float with no fractional part that fits in an i64
(60d0 is sent as 60), a :bool T or NIL (sent as 1 or 0), an :enum one of its
members (sent as its index), an array a vector of at most its :max reals
(its current length becomes the vector's) and an f64 any real. A number outside
its parameter's range is sent unchanged, and the synth clamps it unless the
parameter is :CLAMP NIL (see DEFSYNTH). If the LOAD fails, no node is started
and nothing more is sent: it signals SYNTHDEF-LOAD-REFUSED if the engine
rejected the LOAD (STABILITY-CHECK-FAILED, a kind of it, if one of the
synthdef's stability checks failed at the server's sample rate), else the
timeout (FUTURE-TIMEOUT) or connection error (ENGINE-GONE, ...). Either way no
loaded version is recorded for the synthdef on SERVER, so the next PLAY sends
the LOAD again: a node started by PLAY never runs a version the client has not
successfully loaded on that server. Signals an error when no server is running.

SEED, an (unsigned-byte 64), is the node's random seed, used as it is;
with NIL (the default) the engine derives it from the global seed (see
SET-RANDOM-SEED) and the node ID. Anything else is a TYPE-ERROR naming
SEED, before anything is sent.

The client remembers the node's synthdef, for SET-PARAM, until the node's
free time (see FREE) has passed; PLAY first drops the nodes whose free time
has, so the table holds only nodes not yet past it. If the NEW_NODE send
fails, the node is forgotten and the error is signalled.

Examples (engine):
(defsynth doc-tone ((freq 440) (amp 1/4)) (out 0 (* amp (sin-osc freq))))
(boot :driver :null)
(let ((n (play 'doc-tone :at (+ (now) 1/10) :args '(:freq 220))))
  (typep (free n :at (+ (now) 6/10)) 'future))
=> T
(quit)"
  (check-type seed (or null (unsigned-byte 64)))
  (let* ((server (current-server server))
         (synthdef (find-synthdef name))
         (params (encode-args synthdef args)))
    (multiple-value-bind (time frac) (wire-time server at)
      ;; Held until NEW_NODE is sent, so no other load can remap the name
      ;; in between.
      (bt2:with-lock-held ((server-load-lock server))
        ;; A rejected LOAD (the engine still holds what it held before)
        ;; starts no node.
        (handler-case (ensure-synthdef-loaded server synthdef)
          (stability-check-failed (e) (error e))
          (engine-error (e)
            (error 'synthdef-load-refused
                   :server server :synthdef (%synthdef-name synthdef) :cause e
                   :kind (engine-error-kind e) :node-id (engine-error-node-id e)
                   :message (engine-error-message e))))
        (let ((id (allocate-node-id server synthdef))
              (sent nil))
          ;; A failed send (ring full, engine gone) started no node: forget it.
          (unwind-protect
               (progn
                 (send-command server :new-node id (synthdef-library-name synthdef) time frac params seed)
                 (setf sent t))
            (unless sent
              (forget-node server id)))
          id)))))

(defun set-param (node param value &key at (server *server*))
  "Sets parameter PARAM (a keyword, matched by name) of NODE to VALUE at time
AT (as for PLAY; NIL is the client's current time). Returns the command's
future. Signals UNKNOWN-PARAM, before anything is sent, for a name NODE's
synthdef does not have, and PARAM-TYPE-ERROR for a value of the wrong kind
(see PLAY). Signals UNKNOWN-NODE, before anything is sent, if
PLAY never started NODE on SERVER, if AT is at or after NODE's free time
(the time its earliest FREE is scheduled for), or if that free time has
passed, however AT is scheduled. Drops the nodes past their free time first.

Examples (engine):
(defsynth doc-tone ((freq 440) (amp 1/4)) (out 0 (* amp (sin-osc freq))))
(boot :driver :null)
(let ((n (play 'doc-tone :at 1)))
  (free n :at 2)
  (list (typep (set-param n :freq 330 :at 3/2) 'future)
        (handler-case (set-param n :freq 330 :at 2)
          (unknown-node () :refused))))
=> (T :REFUSED)
(quit)"
  (let ((server (current-server server)))
    (multiple-value-bind (time frac) (wire-time server at)
      (let* ((current (client-time server))
             (seconds (schedule-seconds server at current))
             (synthdef (bt2:with-lock-held ((server-nodes-lock server))
                         (drop-passed-nodes server current)
                         (let ((synthdef (gethash node (server-node-synthdefs server)))
                               (free-time (gethash node (server-node-free-times server))))
                           (and synthdef
                                (not (and free-time (>= seconds free-time)))
                                synthdef)))))
        (unless synthdef
          (error 'unknown-node :node node :server server))
        (let* ((index (param-index synthdef param))
               (value (param-value synthdef index param value)))
          (send-command server :set-param node time frac index value))))))

(defun free (node &key at (server *server*))
  "Frees NODE at time AT (as for PLAY; NIL is the client's current time): it
outputs nothing from that sample on. Returns the command's future when it
sends the FREE. NODE's free time is the time of its earliest FREE. A FREE
scheduled at or after it, or called once it has passed (or once NODE was
dropped), does nothing and returns NIL: its goal is already met. An earlier
FREE is sent and becomes the free time. Signals UNKNOWN-NODE, before
anything is sent, if PLAY never started NODE on SERVER. Drops the nodes past
their free time first. If the send fails (COMMAND-RING-FULL, ENGINE-GONE),
NODE's free time is put back as it was and the error is signalled.

Examples (engine):
(defsynth doc-tone ((freq 440) (amp 1/4)) (out 0 (* amp (sin-osc freq))))
(boot :driver :null)
(let ((n (play 'doc-tone :at 1)))
  (list (typep (free n :at 3) 'future)
        (typep (free n :at 2) 'future)
        (free n :at 5/2)))
=> (T T NIL)
(quit)"
  (let ((server (current-server server)))
    (multiple-value-bind (time frac) (wire-time server at)
      (let* ((current (client-time server))
             (seconds (schedule-seconds server at current))
             (previous nil)
             (action
               (bt2:with-lock-held ((server-nodes-lock server))
                 (drop-passed-nodes server current)
                 (cond ((not (gethash node (server-node-synthdefs server)))
                        (if (started-by-play-p server node) :done :unknown))
                       (t
                        (setf previous (gethash node (server-node-free-times server)))
                        (cond ((and previous (>= seconds previous)) :done)
                              (t (setf (gethash node (server-node-free-times server)) seconds)
                                 (free-heap-push server seconds node)
                                 (compact-free-heap server)
                                 :send)))))))
        (ecase action
          (:unknown (error 'unknown-node :node node :server server))
          (:done nil)
          (:send
           ;; The free time is recorded before sending, so two concurrent
           ;; FREEs never both send. If the send fails (ring full, engine
           ;; gone), the engine never got it: restore the previous free time
           ;; (or none), if ours is still the node's, and re-signal. Our pair
           ;; goes stale. The previous free time gets a pair again: its old
           ;; one may have been compacted away while stale (if not, the two
           ;; are EQL; the first popped drops the node, the second is then
           ;; skipped). Two narrow windows remain, both needing the send to block
           ;; (a ring full for up to 2 s) while another thread frees the same
           ;; node: (a) a concurrent FREE at or after our time returns NIL,
           ;; counting on ours, and if ours then fails nothing frees the node;
           ;; (b) if our free time passes while the send blocks, another
           ;; call drops the node, and the restore, unable to tell that from
           ;; a later successful FREE, leaves the table alone.
           (let ((sent nil))
             (unwind-protect
                  (prog1 (send-command server :free-node node time frac)
                    (setf sent t))
               (unless sent
                 (bt2:with-lock-held ((server-nodes-lock server))
                   (when (eql seconds (gethash node (server-node-free-times server)))
                     (cond (previous
                            (setf (gethash node (server-node-free-times server)) previous)
                            (free-heap-push server previous node))
                           (t
                            (remhash node (server-node-free-times server)))))))))))))))
