(in-package #:nami-engine/measure)

;;;; DEFTEST-UGEN, and contract tests generated from ugen metadata
;;;; (docs/spec.md, "Contract tests for every ugen"). Both expand into
;;;; Parachute tests. Wrappers are built on demand by UGEN-WRAPPER-PATH, into
;;;; the current synthdef cache (NAMI:*SYNTHDEF-CACHE-DIRECTORY*).

;;; deftest-ugen

(defun ugen-operators (body)
  "The symbols in operator position anywhere in BODY that name a registered
ugen and can be bound by MACROLET (not in a locked package)."
  (let ((found '()))
    (labels ((walk (form)
               (when (consp form)
                 (let ((head (car form)))
                   (when (and (symbolp head) head (not (keywordp head))
                              (nami::find-ugen head)
                              (not (special-operator-p head))
                              (not (and (symbol-package head)
                                        (sb-ext:package-locked-p (symbol-package head)))))
                     (pushnew head found)))
                 ;; Walk a proper or dotted list.
                 (loop for tail = form then (cdr tail)
                       while (consp tail)
                       do (walk (car tail))))))
      (walk body))
    (nreverse found)))

(defmacro deftest-ugen (name &body body)
  "Defines the Parachute test NAME in the current package, running BODY with
*SAMPLE-RATE* bound to 48000 and *BLOCK-SIZE* to 64. In BODY, a form whose
operator names a ugen, such as (lpf :freq 1000 :q 0.707), evaluates its
arguments and returns the ugen spec (lpf :freq 1000 :q 0.707), which the
measurement functions accept (see UGEN-SPEC); this shadows any function of
that name within BODY. Wrappers are built on demand. Returns the test's name.

Examples:
(deftest-ugen doc-lpf-attenuates
  (parachute:true (< (magnitude-at (measure-response (lpf :freq 1000) :n 8192) 4000) -20)))
=> DOC-LPF-ATTENUATES
(parachute:status (parachute:test 'doc-lpf-attenuates :report 'parachute:quiet))
=> :PASSED"
  `(parachute:define-test ,name
     (let ((*sample-rate* 48000)
           (*block-size* 64))
       (macrolet ,(loop for op in (ugen-operators body)
                        collect `(,op (&rest args) (list* 'list '',op args)))
         ,@body))))

;;; Contract runs

;;; The checks run a ugen's test wrapper (NAMI:UGEN-TEST-SYNTHDEF), whose
;;; :expand nil inputs are as wide as INPUT-WIDTHS (a plist, input name to
;;; width) or their :width says. Every check covers every output channel, and
;;; its results name the channel when there are several.
;;;
;;; A ugen is multichannel here when it has several output channels or an
;;; input several channels wide (MULTICHANNEL-P). Every audio channel, whether
;;; of one input or of several, carries noise of its own (NOISE-SEEDS), so that
;;; one read in place of another shows, and two that are subtracted do not
;;; cancel.

(defvar *literals* '()
  "The values of the literal inputs (:one-of) of the ugen under test in the runs
in its scope, a plist from input name to value.")

(defun literal-variants (ugen)
  "The values of *LITERALS* for UGEN's contract tests: every literal input at
its default (its first value when it has none), then each other value of each
one, the others at their defaults. (NIL), one run, when it has none."
  (let* ((object (nami::find-ugen ugen))
         (inputs (nami::ugen-literal-inputs object))
         (base (nami::ugen-base-literals object)))
    (cons (nami::literals-plist object base)
          (loop for input in inputs
                for i from 0
                append (loop for value in (nami::input-one-of input)
                             unless (eql value (nth i base))
                               collect (let ((literals (copy-list base)))
                                         (setf (nth i literals) value)
                                         (nami::literals-plist object literals)))))))

(defun input-channels (ugen input-widths)
  "The channels of each input of UGEN's width-1 wrapper, in declaration order;
NIL for an array input or a literal one."
  (nami::ugen-input-channels (nami::find-ugen ugen) input-widths))

(defun output-channels (ugen input-widths)
  "The number of output channels of UGEN's width-1 wrapper, under *LITERALS*."
  (nami::ugen-output-channels (nami::find-ugen ugen) input-widths *literals*))

(defun random-p (ugen)
  "True when UGEN draws random numbers under *LITERALS*."
  (let ((object (nami::find-ugen ugen)))
    (nami::ugen-random-p object (nami::ugen-literal-values object *literals*))))

(defun multichannel-p (ugen input-widths)
  (or (> (output-channels ugen input-widths) 1)
      (some (lambda (channels) (and channels (> channels 1))) (input-channels ugen input-widths))))

(defstruct (wrapper-param (:constructor make-wrapper-param (key input channel channels)))
  "A parameter of a width-1 test wrapper: its name (a keyword), the ranged
input it belongs to, and which of the input's CHANNELS it is."
  key input channel channels)

(defun wrapper-params (ugen input-widths)
  "The parameters of UGEN's width-1 wrapper that belong to ranged inputs (see
NAMI:UGEN-TEST-SYNTHDEF), in declaration order, channel by channel."
  (loop for input in (nami::ugen-inputs (nami::find-ugen ugen))
        for channels in (input-channels ugen input-widths)
        when (nami::input-range input)
          append (loop for c below channels
                       collect (make-wrapper-param (param-keyword input 0 1 c channels) input c channels))))

(defun param-keyword (input lane width channel channels)
  (intern (symbol-name (nami::ugen-test-param-name input lane width channel channels)) :keyword))

(defun audio-channel-inputs (ugen input-widths)
  "The input each audio channel of UGEN's width-1 wrapper belongs to, in order.
(An array input is a parameter of the wrapper, not an audio input, and a literal
one is neither.)"
  (loop for input in (nami::ugen-inputs (nami::find-ugen ugen))
        for channels in (input-channels ugen input-widths)
        unless (or (nami::input-range input) (null channels))
          append (make-list channels :initial-element input)))

(defun ugen-audio-input-count (ugen input-widths)
  "The number of audio channels UGEN's width-1 wrapper reads."
  (length (audio-channel-inputs ugen input-widths)))

(defun noise-seeds (ugen input-widths seed)
  "The seed of the white noise on each audio channel of UGEN's width-1
wrapper: SEED + the channel."
  (loop for c below (ugen-audio-input-count ugen input-widths)
        collect (+ seed c)))

(defun noise-inputs (ugen input-widths frames seed)
  "White noise for each audio channel of UGEN's width-1 wrapper (NOISE-SEEDS)."
  (loop for s in (noise-seeds ugen input-widths seed) collect (white-noise frames :seed s)))

(defun seeds-text (seeds)
  "SEEDS, those of the audio channels in order, for a message: \"(seed 1)\" when
all are the same, else \"(seeds 1 2 3 by input channel)\"."
  (if (rest (remove-duplicates seeds))
      (format nil "(seeds ~{~D~^ ~} by input channel)" seeds)
      (format nil "(seed ~D)" (first seeds))))

(defun input-range-now (input &optional (sample-rate *sample-rate*))
  "INPUT's range at SAMPLE-RATE, (lo hi), or NIL."
  (let ((range (nami::input-range-form input)))
    (and range (multiple-value-list (nami:range-at range sample-rate)))))

(defun input-test-default (input &optional (sample-rate *sample-rate*))
  "The value of the ranged INPUT in a run at SAMPLE-RATE that gives it none, what a
call that omits INPUT plays: its default, held in the range at SAMPLE-RATE if a
call holds it (NAMI::DEFAULT-NODE); without one, 0 held in the range."
  (let ((default (nami::input-default input)))
    (if (and default (not (nami::default-held-p default (nami::input-range-form input))))
        default
        (destructuring-bind (lo hi) (input-range-now input sample-rate)
          (max lo (min hi (or default 0d0)))))))

(defun chosen-defaults (ugen input-widths &key (width 1) (sample-rate *sample-rate*))
  "The parameters of UGEN's wrapper of WIDTH lanes that have another value at
SAMPLE-RATE (INPUT-TEST-DEFAULT) than the wrapper's own default, a plist from
name to value: only ones whose range follows the rate."
  (loop for param in (wrapper-params ugen input-widths)
        for input = (wrapper-param-input param)
        for value = (input-test-default input sample-rate)
        unless (= value (nami::ugen-input-default input))
          append (loop for lane below (if (nami::input-expands-p input) width 1)
                       append (list (param-keyword input lane width (wrapper-param-channel param)
                                                   (wrapper-param-channels param))
                                    value))))

(defun default-params-text (ugen input-widths)
  "What a message calls UGEN's parameters at their defaults, at *SAMPLE-RATE*."
  (let ((chosen (chosen-defaults ugen input-widths)))
    (format nil "default params~@[ with ~A~]" (and chosen (format-params chosen)))))

(defun log-uniform-p (input)
  "Frequency-like inputs (units Hz, range above 0) are drawn log-uniformly."
  (let ((range (input-range-now input)))
    (and range (equal (getf (rest input) :units) "Hz")
         (plusp (first range)) (< (first range) (second range)))))

(defun draw-params (ugen input-widths count seed)
  "COUNT parameter plists for UGEN's wrapper, each value drawn from its
input's range at *SAMPLE-RATE* by the xoshiro256** of WHITE-NOISE seeded with
SEED: log-uniform for frequency-like inputs (LOG-UNIFORM-P), else uniform."
  (let* ((params (wrapper-params ugen input-widths))
         (u (white-noise (* count (max 1 (length params))) :seed seed))
         (k 0))
    (loop repeat count
          collect (loop for param in params
                        for input = (wrapper-param-input param)
                        for x = (/ (+ (aref u k) 1d0) 2d0) ; [0, 1)
                        for range = (input-range-now input)
                        do (incf k)
                        append (list (wrapper-param-key param)
                                     (cond ((log-uniform-p input)
                                            (* (first range)
                                               (expt (/ (second range) (first range)) x)))
                                           (t (+ (first range) (* x (- (second range) (first range)))))))))))

(defun event-params (ugen input-widths)
  "The values the parameters move to during a run, a list of (name value): a
quarter of the way through the input's range (three quarters if that is its
default); channel c of an input n channels wide, c/2n of the range further."
  (loop for param in (wrapper-params ugen input-widths)
        for input = (wrapper-param-input param)
        for range = (input-range-now input)
        collect (let* ((lo (first range)) (hi (second range))
                       (part (+ 0.25d0 (* 0.5d0 (/ (wrapper-param-channel param)
                                                   (wrapper-param-channels param)))))
                       (v (+ lo (* part (- hi lo)))))
                  (list (wrapper-param-key param)
                        (if (= v (nami::ugen-input-default input))
                            (+ lo (* 0.75d0 (- hi lo)))
                            v)))))

(defun distinct-event-params (ugen input-widths)
  "EVENT-PARAMS, but with no two parameters moving to one value, so that one
read in place of another shows: a value an earlier parameter moves to is
replaced by the first of the points 1/2, 1/4, 3/4, 1/8, 5/8, ... of the way
through the input's range that is free and not the input's default. (A range
too narrow to hold enough values keeps the one it had.)"
  (let* ((params (wrapper-params ugen input-widths))
         (attempts (* 4 (+ 4 (length params))))
         (taken '()))
    (flet ((free-point (input)
             (destructuring-bind (lo hi) (input-range-now input)
               (loop for k from 1 to attempts
                     ;; K's bits mirrored about the binary point.
                     for part = (loop for bits = k then (ash bits -1)
                                      for weight = 1/2 then (/ weight 2)
                                      until (zerop bits)
                                      sum (* weight (logand bits 1)))
                     for v = (+ lo (* (float part 1d0) (- hi lo)))
                     unless (or (member v taken :test #'=) (= v (nami::ugen-input-default input)))
                       return v))))
      (loop for param in params
            for (key target) in (event-params ugen input-widths)
            for v = (or (and (member target taken :test #'=)
                             (free-point (wrapper-param-input param)))
                        target)
            do (push v taken)
            collect (list key v)))))

(defvar *chosen-defaults* '()
  "CHOSEN-DEFAULTS of the wrapper WITH-WRAPPER opened, which RUN-OUTPUTS gives
it as arguments.")

(defmacro with-wrapper ((lib ugen &key (block-size '*block-size*) (sample-rate '*sample-rate*)
                                      (width 1) (simd t) input-widths)
                        &body body)
  "Runs BODY with LIB bound to the library of UGEN's test wrapper, its literal
inputs' values those of *LITERALS*; RUN-OUTPUTS runs it with CHOSEN-DEFAULTS at
SAMPLE-RATE. Signals an error when the wrapper of one
lane does not have as many outputs as the ugen has output channels, so that no
check covers fewer."
  `(let ((*chosen-defaults* (chosen-defaults ,ugen ,input-widths :width ,width
                                                                 :sample-rate ,sample-rate))
         ;; Last, so that no error comes between opening it and the UNWIND-PROTECT.
         (,lib (open-ugen-wrapper ,ugen ,block-size ,sample-rate :width ,width :simd ,simd
                                                                 :input-widths ,input-widths
                                                                 :literals *literals*)))
     (unwind-protect (progn
                       (when (= ,width 1)
                         (check-wrapper-outputs ,lib ,ugen ,input-widths))
                       ,@body)
       (close-synthdef-library ,lib))))

(defun check-wrapper-outputs (lib ugen input-widths)
  (let ((outputs (synthdef-info-num-out (library-default-info lib)))
        (channels (output-channels ugen input-widths)))
    (unless (= outputs channels)
      (error "The test wrapper of ~A has ~D outputs, not the ugen's ~D." ugen outputs channels))))

(defun contract-array (count &optional (position 0))
  "The COUNT elements (a vector of doubles) the checks give the array input
that is the ugen's POSITION-th, from 0: fixed numbers between 0 and 1, in no
order and all different, from one array input to another too."
  (let ((x (make-signal count)))
    (dotimes (i count x)
      ;; Fractional parts of multiples of the golden ratio.
      (setf (aref x i) (mod (* (+ 1 i (* nami::+max-array-length+ position)) 0.6180339887498949d0) 1d0)))))

(defvar *array-lengths* '()
  "How many elements the array inputs have in the runs in its scope, and what
the results recorded there say of them: NIL, all of them; or (LENGTHS [SAMPLE
NEXT-LENGTHS]), lists of a length per array input in declaration order, the
second set by events at SAMPLE.")

(defun array-maxima (ugen)
  "The :max of each array input of UGEN, in declaration order."
  (remove nil (mapcar #'nami::input-array-max (nami::ugen-inputs (nami::find-ugen ugen)))))

(defun edge-lengths (max)
  "The lengths checks 2, 7 and 8 always give an array input of at most MAX
elements: MAX, MAX - 1, 1 and 0, each once."
  (remove-duplicates (list max (1- max) 1 0) :from-end t))

(defun lengths-together (maxima)
  "Lists of a length per array input, whose maxima are MAXIMA, that take every
input through its EDGE-LENGTHS in step: all full first, and all empty last."
  (let ((edges (mapcar #'edge-lengths maxima)))
    (loop for k below (reduce #'max (mapcar #'length edges) :initial-value 0)
          collect (loop for lengths in edges
                        collect (nth (min k (1- (length lengths))) lengths)))))

(defun draw-lengths (ugen input-widths count seed)
  "COUNT lists of a length per array input of UGEN, for the draws of checks 2
and 8: LENGTHS-TOGETHER, then lengths drawn one by one from 0 to the input's
:max by the generator of DRAW-PARAMS, after the numbers it takes. A list of
NILs when UGEN has no array input."
  (let* ((maxima (array-maxima ugen))
         (k (* count (length (wrapper-params ugen input-widths))))
         (u (white-noise (+ k (* count (length maxima))) :seed seed))
         (together (lengths-together maxima)))
    (loop repeat count
          collect (or (pop together)
                      (loop for max in maxima
                            collect (floor (* (1+ max) (/ (+ (aref u k) 1d0) 2d0)))
                            do (incf k))))))

(defun array-arguments (lib lengths)
  "A list of (name elements) for each array parameter of the wrapper LIB, one
per array input of its ugen, in declaration order: CONTRACT-ARRAY's elements,
as many as LENGTHS says, or all when it is NIL."
  (loop with position = -1
        for (name nil nil nil kind max) in (synthdef-info-params (library-default-info lib))
        when (eq kind :array)
          do (incf position)
          and collect (list name (contract-array (if lengths (nth position lengths) max) position))))

(defun run-outputs (lib frames &key args events inputs (ftz t))
  "The output channels of a run of the wrapper LIB, that of the WITH-WRAPPER
around it, its array inputs as *ARRAY-LENGTHS* says; a ranged parameter not in
ARGS is at its default, or as *CHOSEN-DEFAULTS* says. FTZ is RUN-SYNTHDEF's."
  (destructuring-bind (&optional lengths sample next-lengths) *array-lengths*
    (run-synthdef lib :frames frames
                      :args (append (reduce #'append (array-arguments lib lengths)) args
                                    (loop for (key value) on *chosen-defaults* by #'cddr
                                          unless (loop for given in args by #'cddr thereis (eq given key))
                                            append (list key value)))
                      :events (append (when sample
                                        (loop for argument in (array-arguments lib next-lengths)
                                              collect (cons sample argument)))
                                      events)
                      :inputs inputs :ftz ftz)))

(defun first-difference (a b)
  "The first index where A and B differ bit for bit, or NIL."
  (or (mismatch a b :test (lambda (x y) (= (double-bits x) (double-bits y))))
      nil))

(defun peak (x)
  "The largest |x| in X, or :NAN if X has a NaN."
  (if (some #'sb-ext:float-nan-p x)
      :nan
      (loop for v across x maximize (abs v))))

;;; Recording results in the current Parachute test

(defparameter +contract-checks+
  '((1 . "latency") (2 . "bounded") (3 . "block size") (4 . "sample rate")
    (5 . "simd vs scalar") (6 . "determinism") (7 . "reference") (8 . "output range")))

(defun format-params (plist)
  "PLIST as (:name value ...), with no package prefixes or line breaks."
  (format nil "(~{~(~S~) ~F~^ ~})" plist))

(defun check-label (check ugen)
  "\"contract 1 (latency) lpf\", with the values of the literal inputs, as in
\"contract 1 (latency) shaper (:mode :x4)\", when UGEN has any."
  (format nil "contract ~D (~A) ~(~A~)~@[ (~{~(~S~)~^ ~})~]" check
          (cdr (assoc check +contract-checks+)) ugen *literals*))

(defun arrays-text (ugen)
  "\"; array input a: (nami-engine/measure::contract-array 4 0), length 4\"
for each array input of UGEN, with a form that returns the elements it has
under *ARRAY-LENGTHS*, and those it moves to."
  (destructuring-bind (&optional (lengths (array-maxima ugen)) sample next-lengths) *array-lengths*
    (flet ((elements-text (length position)
             (format nil "(nami-engine/measure::contract-array ~D ~D), length ~D" length position length)))
      (format nil "~{~A~}"
              (loop for input in (remove-if-not #'nami::input-array-max (nami::ugen-inputs (nami::find-ugen ugen)))
                    for position from 0
                    collect (format nil "; array input ~(~A~): ~A~@[, moved at sample ~D to ~A~]"
                                    (nami::input-name input) (elements-text (nth position lengths) position)
                                    sample (and sample (elements-text (nth position next-lengths) position))))))))

(defun record (ok check ugen control &rest args)
  "Records a result: passed if OK, else failed, described by CHECK's label
and the formatted message; a failure also gives the elements of UGEN's array
inputs, and so does any result of runs that *ARRAY-LENGTHS* gives lengths."
  (let ((description (let ((*print-pretty* nil))
                       (format nil "~A: ~?~A" (check-label check ugen) control args
                               (if (and ok (null *array-lengths*)) "" (arrays-text ugen))))))
    (parachute:true ok "~A" description)))

(defun record-skip (check ugen reason)
  (parachute:skip ("~A: skipped: ~A" (check-label check ugen) reason)
    (parachute:true t)))

(defun note-result (description)
  "Records a passing result that reports something, and prints it."
  (format t "~&~A~%" description)
  (parachute:true t "~A" description))

(defun note (check ugen control &rest args)
  "Records a passing result of CHECK that reports something (and prints it)."
  (note-result (let ((*print-pretty* nil))
                 (format nil "~A: ~?" (check-label check ugen) control args))))

(defun channel-text (channel count)
  "\"output channel <CHANNEL>: \" when there are COUNT > 1, else \"\"."
  (if (> count 1) (format nil "output channel ~D: " channel) ""))

(defun note-fallback-widths (ugen input-widths)
  "Notes each :expand nil input of UGEN that is one channel wide only because
neither :width nor INPUT-WIDTHS gives a width: a ugen meant for several
channels must not pass at one unnoticed."
  (dolist (input (nami::ugen-inputs (nami::find-ugen ugen)))
    (unless (or (nami::input-expands-p input)
                (nami::input-array-max input)
                (nami::input-one-of input)
                (nami::input-width input)
                (loop for (key) on input-widths by #'cddr
                        thereis (string= (symbol-name key) (symbol-name (nami::input-name input)))))
      (note-result (format nil "contract ~(~A~): input ~(~A~): run at the fallback width 1; ~
                                declare :width or give :input-widths"
                           ugen (nami::input-name input))))))

;;; The checks

(defparameter +bounded-draws+ 32)
(defparameter +bounded-frames+ 48000)
(defparameter +sample-rate-tolerance+ 0.005d0 "0.5%.")
(defparameter +characteristic-test-frequency+ 1000d0
  "Not on an FFT bin at any of the tested rates (the standing rule for spectral checks).")

(defun impulse-into (channel count frames)
  "COUNT input signals: a unit impulse at sample 0 of CHANNEL, the rest silent."
  (loop for c below count collect (if (= c channel) (impulse frames) (silence frames))))

(defun first-non-finite (signal)
  "The index of the first NaN or infinity in SIGNAL, or NIL."
  (position-if (lambda (v) (or (sb-ext:float-nan-p v) (sb-ext:float-infinity-p v)))
               (signal-vector signal 'first-non-finite)))

(defun non-finite-name (v)
  (cond ((sb-ext:float-nan-p v) "NaN")
        ((plusp v) "+inf")
        (t "-inf")))

(defparameter +latency-frames+ 50000
  "How long check 1 waits for an onset, from the impulse: over a second, so
that an input delayed by a second is late, not silent.")

(defparameter +latency-settling+ 48000
  "How long before check 1's impulse, beyond the declared latency, the other
audio inputs start, at 1 or as noise: a second at the check's 48 kHz, the
longest time the library's delays take. A path that needs an input delayed by
more than that does not show.")

(defun latency-settings (ugen input-widths)
  "The parameter settings check 1 runs, in order, as (name . args)."
  (let ((params (wrapper-params ugen input-widths)))
    (flet ((at (bound)
             (loop for param in params
                   append (list (wrapper-param-key param)
                                (funcall bound (input-range-now (wrapper-param-input param)))))))
      (cons (list (default-params-text ugen input-widths))
            (when params
              (list (cons "ranged params at minimum" (at #'first))
                    (cons "ranged params at maximum" (at #'second))))))))

(defstruct (latency-onset (:constructor make-latency-onset (at others bad sounds own)))
  "What check 1 measured of an audio channel at an output channel: AT, the
onset, in samples from the impulse, NIL for none or :NON-FINITE; OTHERS, what
the other audio inputs were, NIL for silent, :ONES or :NOISE; BAD, the (index
value) of the first non-finite sample, or NIL; SOUNDS, whether the output is
ever over 1e-12 without the impulse; and OWN, the onset with the others
silent, or NIL."
  at others bad sounds own)

(defun first-change (with without start)
  "The index, from START on, of the first sample where the signals WITH and
WITHOUT differ by more than 1e-12, or NIL. An infinity or a NaN differs from
anything but itself."
  (declare (type dvec with without) (type fixnum start))
  (sb-int:with-float-traps-masked (:invalid :overflow)
    (loop for i of-type fixnum from start below (length with)
          for a = (aref with i)
          for b = (aref without i)
          when (if (or (non-finite-p a) (non-finite-p b))
                   (not (or (and (sb-ext:float-nan-p a) (sb-ext:float-nan-p b)) (= a b)))
                   (> (abs (- a b)) 1d-12))
            return i)))

(defun impulse-onset (with without impulse-at others)
  "The LATENCY-ONSET of an impulse at sample IMPULSE-AT at an output channel,
the first change it makes: WITH and WITHOUT are the channel in the runs with
the impulse and without it, and OTHERS what the other audio inputs were."
  (let ((change (first-change with without impulse-at)))
    (make-latency-onset (and change (- change impulse-at)) others
                        (loop for signal in (list with without)
                              for i = (first-non-finite signal)
                              when i return (list i (aref signal i)))
                        (and (first-change without (silence (length without)) 0) t)
                        nil)))

(defun earliest-pair (pairs)
  "The earliest of PAIRS, the LATENCY-ONSETs of one channel with the other
audio inputs silent, at 1 and noise, in that order (the first alone when there
are no others); of equals the first. It is :NON-FINITE when the output of a
pair is not finite and no pair before it has an onset. It SOUNDS when any
does, and its OWN onset is that of the first, unless that isn't finite."
  (let* ((sounds (some #'latency-onset-sounds pairs))
         (bad (loop for pair in pairs
                    when (latency-onset-bad pair) return pair
                    until (latency-onset-at pair)))
         (found (remove nil pairs :key #'latency-onset-at))
         (pair (cond (bad)
                     (found (reduce (lambda (a b) (if (< (latency-onset-at b) (latency-onset-at a)) b a))
                                    found))
                     (t (first pairs)))))
    (make-latency-onset (if bad :non-finite (latency-onset-at pair))
                        (latency-onset-others pair) (latency-onset-bad pair) sounds
                        (and (not (latency-onset-bad (first pairs))) (latency-onset-at (first pairs))))))

(defun latency-onsets (lib seeds channels args impulse-at)
  "For each of CHANNELS, audio channels of the wrapper LIB, a list with the
LATENCY-ONSET at each output channel of an impulse at sample IMPULSE-AT, with
the parameters ARGS. Each is the first change that the impulse makes, whatever
the output is without it, and the earliest of three: with the other audio
inputs silent; with them at 1 from the start, where a factor of a product
shows; and with them white noise from the start, where a gain shows that a
steady input doesn't open. SEEDS are the noise's seeds, one for each audio
channel of LIB. What the ugen delays by less than IMPULSE-AT has arrived by
then. A path that is open in none of the three does not show."
  (let* ((frames (+ impulse-at +latency-frames+))
         (count (length seeds))
         (silent (make-list count :initial-element (silence frames)))
         (ones (make-list count :initial-element (dc frames 1)))
         (noise (and (> count 1) (loop for seed in seeds collect (white-noise frames :seed seed))))
         (impulse (impulse frames :at impulse-at)))
    (labels ((outputs (channel signal others)
               (run-outputs lib frames :args args
                                       :inputs (loop for other in others
                                                     for c from 0
                                                     collect (if (= c channel) signal other))))
             (onsets (with without others)
               (mapcar (lambda (a b) (impulse-onset a b impulse-at others)) with without)))
      (loop with nothing = (and channels (outputs 0 (first silent) silent))
            for c in channels
            for pairs = (cons (onsets (outputs c impulse silent) nothing nil)
                              (when (> count 1)
                                (loop for (name others) in `((:ones ,ones) (:noise ,noise))
                                      collect (onsets (outputs c impulse others)
                                                      (outputs c (first silent) others)
                                                      name))))
            collect (apply #'mapcar (lambda (&rest pairs) (earliest-pair pairs)) pairs)))))

(defun latency-others-text (onset)
  "What the other audio inputs were for a LATENCY-ONSET, for a message, or NIL
when they were silent."
  (ecase (latency-onset-others onset)
    ((nil) nil)
    (:ones "the other audio inputs at 1")
    (:noise "white noise in the other audio inputs")))

(defun latency-input-text (ugen channel input-widths)
  "Audio channel CHANNEL of UGEN's wrapper, for a message of check 1: \"input
in\", or, when UGEN is multichannel, \"input channel 2\", with the input's name
if it has several audio inputs."
  (let* ((inputs (audio-channel-inputs ugen input-widths))
         (name (nami::input-name (nth channel inputs))))
    (if (multichannel-p ugen input-widths)
        (format nil "input channel ~D~@[ (~(~A~))~]" channel (and (rest (remove-duplicates inputs)) name))
        (format nil "input ~(~A~)" name))))

(defun earliest-onset (onsets)
  "The earliest of the LATENCY-ONSETs ONSETS; one that is :NON-FINITE, or has
none, when no other is there. NIL when ONSETS is empty."
  (let ((found (remove-if-not #'integerp onsets :key #'latency-onset-at)))
    (cond (found (reduce (lambda (a b) (if (< (latency-onset-at b) (latency-onset-at a)) b a)) found))
          ((find :non-finite onsets :key #'latency-onset-at))
          (t (first onsets)))))

(defun onsets-text (onsets names)
  "LATENCY-ONSETs or NILs, one for each of the settings NAMES, for a message:
\"sample 480 (default params), no sample (ranged params at minimum)\"."
  (format nil "~{~A~^, ~}"
          (loop for onset in onsets
                for name in names
                for at = (and onset (latency-onset-at onset))
                collect (format nil "~A (~A~@[, ~A~])"
                                (case at
                                  ((nil) "no sample")
                                  (:non-finite "non-finite output")
                                  (t (format nil "sample ~D" at)))
                                name (and at (latency-others-text onset))))))

(defstruct verdict
  "Check 1's judgement of an input, or of an output channel: ONSETS, for each
setting the LATENCY-ONSET that it shows, or NIL; PASSED, the position of the
first setting that gives the latency, or NIL when none does or when any is
early; EARLY, the names of the settings that are; THROUGH, for a pass, where
it acts early through the other inputs, as text, or NIL; and UNKNOWN, the
names of the settings past the defaults with output that is not finite."
  onsets passed early through unknown)

(defun judge-latency (onsets-by-setting names latency &optional channel-p)
  "The VERDICT on ONSETS-BY-SETTING, for each of the settings NAMES the
LATENCY-ONSETs of an input at the output channels, or, with CHANNEL-P, of the
inputs at an output channel. The own onset at a setting is the earliest with
the other audio inputs silent. When one is before LATENCY, or none is and one
is LATENCY, the own onsets decide; else the earliest of all three pairs do, at
each setting. With CHANNEL-P a setting where any onset is :NON-FINITE does not
give the latency."
  (let* ((earliest (loop for onsets in onsets-by-setting
                         collect (or (and channel-p (find :non-finite onsets :key #'latency-onset-at))
                                     (earliest-onset onsets))))
         (own (loop for onsets in onsets-by-setting
                    for first in earliest
                    for own = (loop for onset in onsets
                                    when (latency-onset-own onset) collect it)
                    for at = (and own (reduce #'min own))
                    ;; Not finite: only an early onset counts.
                    collect (and at (or (< at latency) (integerp (latency-onset-at first))) at)))
         (own-p (some (lambda (at) (and at (<= at latency))) own))
         (deciding (if own-p own (loop for onset in earliest collect (and onset (latency-onset-at onset)))))
         (early (loop for at in deciding
                      for name in names
                      when (and (integerp at) (< at latency)) collect name))
         (passed (and (null early) (position latency deciding))))
    (flet ((through ()
             (loop for onset in earliest
                   for at = (and onset (latency-onset-at onset))
                   for name in names
                   when (and (integerp at) (< at latency))
                     return (format nil "at ~A, before the declared latency ~D (reported, not a failure)"
                                    (onsets-text (list onset) (list name)) latency))))
      (make-verdict :onsets (loop for at in own
                                  for onset in earliest
                                  collect (if (and own-p at) (make-latency-onset at nil nil nil at) onset))
                    :passed passed
                    :early early
                    :through (and passed (through))
                    :unknown (loop for onsets in (rest onsets-by-setting)
                                   for name in (rest names)
                                   when (find :non-finite onsets :key #'latency-onset-at) collect name)))))

(defun check-latency (ugen &optional input-widths)
  "Check 1: an impulse goes into each audio channel of UGEN in turn, once the
other inputs have settled (LATENCY-ONSETS). The earliest onset that each
channel causes, and the earliest in each output channel, counted from the
impulse, must never be before the declared latency, with the default
parameters, with every ranged one at its minimum or with every one at its
maximum, and must be the latency in one of the three: a delay or a filter
that its parameters can make immediate is no latency. The onset with the
other audio inputs silent, the input's own response, decides when it is early
at any of the three or is the latency at one; an earlier one with something
in the others is then a note, as when both inputs of a limiter share its
gain, even where a parameter mutes the input itself. Otherwise the earliest
of all decides (JUDGE-LATENCY). An input declared :ALIGN NIL is not checked,
which is noted; its impulse only shows which output channels it reaches. An
output channel that no input reaches fails if it is silent, and is a note if
it has a signal without the impulse (noise, say). Non-finite output with the
default parameters fails; at another setting it is a note, when the rest
pass. An audio channel that reaches no output is a note, and so
is an onset later than the latency on one path of several (crossfeed through
a delay, say)."
  (let* ((latency (nami::ugen-latency (nami::find-ugen ugen)))
         (impulse-at (+ latency +latency-settling+))
         (inputs (audio-channel-inputs ugen input-widths))
         (n (length inputs))
         (seeds (noise-seeds ugen input-widths 1))
         (k (output-channels ugen input-widths))
         (settings (latency-settings ugen input-widths))
         (names (mapcar #'first settings))
         (aligned (loop for input in inputs
                        for c from 0
                        when (nami::input-aligned-p input) collect c))
         (unaligned (loop for c below n unless (member c aligned) collect c))
         ;; Per setting, LATENCY-ONSETS of ALIGNED, and of UNALIGNED.
         (runs '())
         (reached '()))
    (labels ((onset-at (onset) (and onset (latency-onset-at onset)))
             (input-verdict (i)
               (judge-latency (loop for rows in runs collect (nth i rows)) names latency))
             (output-verdict (o &optional (runs runs))
               (judge-latency (loop for rows in runs
                                    collect (loop for row in rows collect (nth o row)))
                              names latency t))
             (non-finite-by-default-p (onsets) (eq (onset-at (first onsets)) :non-finite))
             (silent-p (onsets) (notany #'onset-at onsets))
             (sounds-p (o)
               (loop for rows in (append runs reached)
                       thereis (loop for row in rows thereis (latency-onset-sounds (nth o row)))))
             (verdict-text (verdict)
               ;; Up to the setting that passed, or all of them.
               (let ((onsets (verdict-onsets verdict)) (passed (verdict-passed verdict)))
                 (onsets-text (if passed (subseq onsets 0 (1+ passed)) onsets) names)))
             (note-unknown (verdict subject)
               (when (and (verdict-passed verdict) (verdict-unknown verdict))
                 (note 1 ugen "~Athe output is not finite with ~{~A~^, ~}: its latency is not checked there"
                       subject (verdict-unknown verdict)))))
      (when (null inputs)
        (record-skip 1 ugen "no audio input")
        (return-from check-latency))
      (with-wrapper (lib ugen :input-widths input-widths)
        (when aligned
          (setf runs (loop for (nil . args) in settings
                           collect (latency-onsets lib seeds aligned args impulse-at))))
        (when (and unaligned (loop for o below k thereis (silent-p (verdict-onsets (output-verdict o)))))
          (setf reached (loop for (nil . args) in settings
                              collect (latency-onsets lib seeds unaligned args impulse-at)))))
      (dolist (input (remove-duplicates inputs :from-end t))
        (unless (nami::input-aligned-p input)
          (note 1 ugen "input ~(~A~) is declared :align nil: its latency is not checked"
                (nami::input-name input))))
      ;; Non-finite output with the default parameters.
      (loop for row in (first runs)
            for c in aligned
            do (loop for onset in row
                     for o from 0
                     when (eq (latency-onset-at onset) :non-finite)
                       do (destructuring-bind (index value) (latency-onset-bad onset)
                            (record nil 1 ugen "~A~A: impulse at sample ~D, ~A~@[, ~A~]: ~
                                                non-finite output at sample ~D (~A) ~
                                                ~:[after the impulse~;of the run, before the impulse~]"
                                    (channel-text o k) (latency-input-text ugen c input-widths) impulse-at
                                    (first names)
                                    (latency-others-text onset)
                                    (if (< index impulse-at) index (- index impulse-at))
                                    (non-finite-name value) (< index impulse-at)))))
      (let ((dead 0))                   ; output channels that no input reaches
        (dotimes (o k)
          (let* ((verdict (output-verdict o))
                 (onsets (verdict-onsets verdict))
                 (others (and reached (silent-p onsets) (output-verdict o reached))))
            (cond ((non-finite-by-default-p onsets))
                  ((and others (some #'integerp (mapcar #'onset-at (verdict-onsets others))))
                   (note 1 ugen "~Aonly inputs declared :align nil reach the output: its latency is not checked"
                         (channel-text o k)))
                  ((and (silent-p onsets) (or (null others) (silent-p (verdict-onsets others))) (sounds-p o))
                   (note 1 ugen "~Ano audio input changes the output in ~D samples, and it is not silent: ~
                                 its latency is not checked"
                         (channel-text o k) +latency-frames+))
                  (t
                   (when (silent-p onsets) (incf dead))
                   (when (verdict-through verdict)
                     (note 1 ugen "~Aan input acts earlier through the others, ~A"
                           (channel-text o k) (verdict-through verdict)))
                   (note-unknown verdict (channel-text o k))
                   (record (verdict-passed verdict) 1 ugen
                           "~Aimpulse at sample ~D of each audio input in turn, onsets counted from it: ~
                            earliest output onset at ~A, declared latency ~D"
                           (channel-text o k) impulse-at (verdict-text (or others verdict)) latency)))))
        (loop for c in aligned
              for i from 0
              for input = (latency-input-text ugen c input-widths)
              for verdict = (input-verdict i)
              for onsets = (verdict-onsets verdict)
              for passed = (verdict-passed verdict)
              do (cond ((non-finite-by-default-p onsets))
                       ((silent-p onsets)
                        ;; When no output responds at all, that has failed.
                        (when (< dead k)
                          (note 1 ugen "~A reaches no output in ~D samples (~{~A~^, ~}~:[~;; the other audio ~
                                        inputs silent, at 1 and white noise~]): its latency is not checked"
                                input +latency-frames+ names (> n 1))))
                       (t
                        (record passed 1 ugen
                                "~A: impulse at sample ~D, onsets counted from it: output onset at ~A, ~
                                 declared latency ~D~A"
                                input impulse-at (verdict-text verdict) latency
                                (cond (passed "")
                                      ((verdict-early verdict)
                                       (format nil "; too early with ~{~A~^, ~}: this input is not delayed to ~
                                                    match the latency, or the declared :latency is too high ~
                                                    (only if it is read ahead of the others on purpose, ~
                                                    declare it :align nil)"
                                               (verdict-early verdict)))
                                      ((verdict-unknown verdict)
                                       (format nil "; the output is not finite with ~{~A~^, ~}, so its latency ~
                                                    there is not known"
                                               (verdict-unknown verdict)))
                                      (t "; if it is meant to be delayed, declare the input :align nil")))))
                 (when passed
                   (when (verdict-through verdict)
                     (note 1 ugen "~A acts earlier through the other inputs, ~A" input (verdict-through verdict)))
                   (note-unknown verdict (format nil "~A: " input))
                   (loop for onset in (nth i (nth passed runs))
                         for late = (latency-onset-at onset)
                         for o from 0
                         when (and (integerp late) (> late latency))
                           do (note 1 ugen "~A reaches output channel ~D at sample ~D, later than the ~
                                            declared latency ~D (reported, not a failure)"
                                    input o late latency))))))))

(defun check-bounded (ugen seed &optional input-widths)
  (let* ((max-output (nami::ugen-max-output (nami::find-ugen ugen)))
         (n (ugen-audio-input-count ugen input-widths))
         (k (output-channels ugen input-widths))
         (frames +bounded-frames+)
         (noise (noise-inputs ugen input-widths frames seed))
         (seeds (and (plusp n) (or (> n 1) (multichannel-p ugen input-widths))
                     (seeds-text (noise-seeds ugen input-widths seed))))
         (specials (loop for (name . values) in (special-values)
                         collect (let ((x (silence frames)))
                                   (replace x values)
                                   (cons name x))))
         (draws (draw-params ugen input-widths +bounded-draws+ seed))
         (array-draws (draw-lengths ugen input-widths +bounded-draws+ seed))
         ;; (special-name output-channel) -> (count-non-finite text), the text
         ;; the parameters and arrays of the first run counted.
         (non-finite (loop for (name) in specials
                           append (loop for c below k collect (list (list name c) 0 nil)))))
    (with-wrapper (lib ugen :input-widths input-widths)
      (loop
        for params in draws
        for lengths in array-draws
        do (let ((*array-lengths* (and lengths (list lengths))))
             (loop for out in (run-outputs lib frames :args params :inputs noise)
                   for c from 0
                   do (record (stable-p out :bound max-output) 2 ugen
                              "~Ainput white-noise~@[ ~A~], params ~A, seed ~D: output must be finite with |y| <= ~F; peak |y| = ~F"
                              (channel-text c k) seeds (format-params params) seed max-output (peak out)))
             (when (plusp n)
               (loop for (name . x) in specials
                     do (loop for out in (handler-case (run-outputs lib frames :args params
                                                                               :inputs (loop repeat n collect x))
                                           (harness-error (e)
                                             (record nil 2 ugen
                                                     "input ~(~S~) (64 samples, then zeros), params ~A, seed ~D: the run did not finish: ~A"
                                                     name (format-params params) seed e)
                                             nil))
                              for c from 0
                              for entry = (assoc (list name c) non-finite :test #'equal)
                              unless (stable-p out :bound most-positive-double-float)
                                do (incf (second entry))
                                   (unless (third entry)
                                     (setf (third entry)
                                           (concatenate 'string (format-params params) (arrays-text ugen))))))))))
    (if (zerop n)
        (record-skip 2 ugen "special values: no audio input")
        (loop for ((name c) count text) in non-finite
              do (if (plusp count)
                     (note 2 ugen "~Ainput ~(~S~) (64 samples, then zeros), seed ~D: non-finite output in ~D of ~D runs, first with params ~A (reported, not a failure)"
                           (channel-text c k) name seed count +bounded-draws+ text)
                     (record t 2 ugen "~Ainput ~(~S~) (64 samples, then zeros), seed ~D: finite output in all ~D runs"
                             (channel-text c k) name seed +bounded-draws+))))))

(defparameter +special-param-frames+ 8192)
(defparameter +special-param-event-at+ 1000)

(defun special-param-values ()
  "An alist of name -> value fed through each parameter by check 2."
  (list (cons "nan" (sb-kernel:make-double-float #x7ff80000 0))
        (cons "+inf" sb-ext:double-float-positive-infinity)
        (cons "-inf" sb-ext:double-float-negative-infinity)
        (cons "1d300" 1d300)
        (cons "-1d300" -1d300)
        ;; The largest finite value (parameters are f64 end to end): 1d300
        ;; leaves headroom, this overflows in x*2.
        (cons "max" most-positive-double-float)
        (cons "-max" most-negative-double-float)))

(defun check-special-params (ugen seed &optional input-widths)
  "Check 2, special values through parameters: each parameter of UGEN's
wrapper is set to NaN, +inf, -inf, 1d300, -1d300 and +-most-positive-double-float, once as a start argument
and once as an event at +SPECIAL-PARAM-EVENT-AT+, the others at their
defaults, with white noise (SEED) on the audio inputs. Non-finite output is
a note naming the first non-finite sample (as for special audio inputs, a
plan 2 ruling); a run that errors or does not finish fails."
  (let* ((k (output-channels ugen input-widths))
         (seeds (noise-seeds ugen input-widths seed))
         ;; One seed is SEED; several are given.
         (noise-text (if (rest seeds) (format nil ", white-noise ~A" (seeds-text seeds)) ""))
         (frames +special-param-frames+)
         (noise (noise-inputs ugen input-widths frames seed)))
    (with-wrapper (lib ugen :input-widths input-widths)
      (dolist (key (mapcar #'wrapper-param-key (wrapper-params ugen input-widths)))
        (loop for (name . value) in (special-param-values)
              do (dolist (mode '("start" "event"))
                   (loop for out in (handler-case
                                        (run-outputs lib frames
                                                     :args (when (string= mode "start") (list key value))
                                                     :events (when (string= mode "event")
                                                               (list (list +special-param-event-at+ key value)))
                                                     :inputs noise)
                                      (harness-error (e)
                                        (record nil 2 ugen
                                                "parameter ~(~S~) = ~A at ~A~A: the run did not finish: ~A"
                                                key name mode noise-text e)
                                        nil))
                         for c from 0
                         for i = (first-non-finite out)
                         do (if i
                                (note 2 ugen "parameter ~(~S~) = ~A at ~A~A: ~Anon-finite output at sample ~D (~A) (reported, not a failure)"
                                      key name mode noise-text (channel-text c k) i (non-finite-name (aref out i)))
                                (record t 2 ugen "parameter ~(~S~) = ~A at ~A~A: ~Afinite output"
                                        key name mode noise-text (channel-text c k))))))))))

(defun reference-run (ugen seed block-size input-widths
                      &key (frames 8192) (event-at 1000) (moves (event-params ugen input-widths)) (ftz t))
  "UGEN's output channels at BLOCK-SIZE: white noise (NOISE-INPUTS, from SEED)
on every audio input, default params, and every ranged parameter moved at
sample EVENT-AT, to its value in MOVES, a list of (name value). FTZ is
RUN-SYNTHDEF's."
  (with-wrapper (lib ugen :block-size block-size :input-widths input-widths)
    (run-outputs lib frames
                 :inputs (noise-inputs ugen input-widths frames seed)
                 :events (loop for (param value) in moves
                               collect (list event-at param value))
                 :ftz ftz)))

(defun block-size-check-skip-reason (ugen &optional input-widths)
  "Why the block-size check skips UGEN, or NIL: a ugen whose output depends
on the block size by design, through (local-feedback (y :block) ...)
(spec, \"Contract tests for every ugen\")."
  (and (nami::synthdef-block-size-dependent-p (nami:ugen-test-synthdef ugen :input-widths input-widths
                                                                                     :literals *literals*))
       "it uses (LOCAL-FEEDBACK (y :BLOCK) ...), whose delay is the block size by design"))

(defun check-block-size (ugen seed &optional input-widths)
  (let ((reason (block-size-check-skip-reason ugen input-widths)))
    (if reason
        (record-skip 3 ugen reason)
        (let ((min (nami::ugen-min-block-size (nami::find-ugen ugen)))
              (k (output-channels ugen input-widths)))
          (loop for a in (reference-run ugen seed 64 input-widths)
                for b in (reference-run ugen seed min input-widths)
                for c from 0
                for i = (first-difference a b)
                do (record (null i) 3 ugen
                           "~Awhite-noise ~A, params moved at sample 1000 to ~A: block 64 and block ~D ~:[are bit-identical~;~:*first differ at sample ~D (~F vs ~F)~]"
                           (channel-text c k)
                           (seeds-text (or (noise-seeds ugen input-widths seed) (list seed)))
                           (format-params (reduce #'append (event-params ugen input-widths)))
                           min i (and i (aref a i)) (and i (aref b i))))))))

(defparameter +path-floor+ 1d-12
  "Check 4 takes a response whose peak is at most this part of the largest peak
of any path of the ugen for rounding residue, not a path. Channels that cancel
leave a few units of 1.1e-16 (2^-53) of what cancelled; this is about 4500
times that, and 240 dB below the strongest path. A response under it that is
not zero throughout is noted, never dropped silently.")

(defun characteristic-signals (ugen kind args sample-rate input-widths)
  "The signals check 4 measures UGEN's characteristic frequency on, with the
parameters ARGS: a list of (input-channel output-channel signal). For
:FUNDAMENTAL (and a ugen with no audio input), every output channel with
silent inputs, input channel NIL. Else the impulse response of every audio
channel at every output channel."
  (with-wrapper (lib ugen :sample-rate sample-rate :input-widths input-widths)
    (let* ((n (ugen-audio-input-count ugen input-widths))
           (channels (if (or (eq kind :fundamental) (zerop n))
                         '(nil)
                         (loop for c below n collect c))))
      (loop for c in channels
            append (loop for out in (run-outputs lib +fundamental-frames+ ; and MEASURE-RESPONSE's default
                                                 :args args :inputs (impulse-into c n +fundamental-frames+))
                         for o from 0
                         collect (list c o out))))))

(defun check-sample-rate (ugen &optional input-widths)
  "Check 4: at each sample rate, the characteristic frequency of each of
CHARACTERISTIC-SIGNALS is the one the parameter asks for. Every path from an
audio channel to an output channel is measured, with the other parameters at
their defaults: a path that is zero there (behind a wet level of 0, say) is
not measured. A response that is zero
throughout is no path; one under +PATH-FLOOR+ is noted. An output channel that
no audio channel reaches fails, and so does non-finite output."
  (let ((characteristic (nami::ugen-characteristic (nami::find-ugen ugen))))
    (if (null characteristic)
        (record-skip 4 ugen "no :characteristic")
        (destructuring-bind (kind input) characteristic
          (let* ((want +characteristic-test-frequency+)
                 (k (output-channels ugen input-widths))
                 (n (ugen-audio-input-count ugen input-widths))
                 (multichannel (multichannel-p ugen input-widths))
                 (args (loop for param in (wrapper-params ugen input-widths)
                             when (string= (symbol-name (nami::input-name (wrapper-param-input param)))
                                           (symbol-name input))
                               append (list (wrapper-param-key param) want))))
            (dolist (sr '(44100 48000 96000))
              (let* ((signals (characteristic-signals ugen kind args sr input-widths))
                     (peaks (loop for (nil nil signal) in signals
                                  collect (if (first-non-finite signal) :non-finite (peak signal))))
                     ;; Failures of a ugen with several paths say what that asks.
                     (rule (if (> (count-if #'first signals) 1)
                               "; every path from an input to an output must have the :characteristic, so a ugen with one that does not must omit it"
                               ""))
                     (floor (* +path-floor+ (reduce #'max (remove :non-finite peaks) :initial-value 0d0)))
                     (reached '()))
                (loop for (c o signal) in signals
                      for peak in peaks
                      for channels = (format nil "~@[input channel ~D, ~]~A"
                                             (and (or multichannel (> n 1)) c)
                                             (if multichannel (channel-text o (max k 2)) ""))
                      do (cond ((eq peak :non-finite)
                                (push o reached)
                                (let ((i (first-non-finite signal)))
                                  (record nil 4 ugen "~Aat ~D Hz, ~(~A~) = ~F Hz: non-finite output at sample ~D (~A)"
                                          channels sr input want i (non-finite-name (aref signal i)))))
                               ((and c (zerop peak)))
                               ((and c (<= peak floor))
                                (note 4 ugen "~Aat ~D Hz: not measured: its peak, ~,2E, is rounding residue beside the largest, ~,2E"
                                      channels sr peak (/ floor +path-floor+)))
                               (t
                                (push o reached)
                                (record-characteristic ugen kind input want channels signal sr rule))))
                (dotimes (o k)
                  (unless (member o reached)
                    (record nil 4 ugen "~Aat ~D Hz, ~(~A~) = ~F Hz: no input channel reaches the output~:[~; above the floor~]~A"
                            (if multichannel (channel-text o (max k 2)) "") sr input want
                            ;; Nonzero, but none of it above FLOOR.
                            (loop for (nil out) in signals
                                  for peak in peaks
                                    thereis (and (= out o) (not (eql peak 0d0))))
                            rule))))))))))

(defun record-characteristic (ugen kind input want channels signal sr rule)
  "Records whether SIGNAL's characteristic frequency of KIND, at sample rate
SR, is WANT, which INPUT asks for; CHANNELS names the path in the message, and
RULE ends that of a failure."
  (let ((f (handler-case (if (eq kind :fundamental)
                             (fundamental-frequency signal sr)
                             (response-frequency (response-of signal sr) kind))
             ((or measurement-error arithmetic-error) (e)
               (record nil 4 ugen "~Aat ~D Hz, ~(~A~) = ~F Hz: ~A~A" channels sr input want e rule)
               nil))))
    (when f
      (let* ((err (/ (abs (- f want)) want))
             (ok (<= err +sample-rate-tolerance+)))
        (record ok 4 ugen
                "~Aat ~D Hz, ~(~A~) = ~F Hz: ~(~A~) frequency ~,3F Hz (error ~,3F%, at most ~,1F%)~A"
                channels sr input want kind f (* 100 err) (* 100 +sample-rate-tolerance+) (if ok "" rule))))))

(defparameter +simd-widths+ '(2 3 4))
(defparameter +simd-frames+ 8192)
(defparameter +simd-event-at+ 1000)

(defun simd-lane-run (ugen input-widths width lane draws seed frames)
  "The run of lane LANE of UGEN's wrapper of WIDTH lanes, as a plist: :PARAMS,
the lane's parameters (DRAWS's LANE-th, but an :expand nil input takes lane
0's, as it is shared); :ARGS, :EVENTS and :INPUTS, the lane's part of the wide
run (wrapper parameter names for WIDTH; an :expand nil input's only in lane
0), :INPUTS a list per audio channel of the width-1 wrapper; and :NARROW-ARGS,
:NARROW-EVENTS and :NARROW-INPUTS, the run of the width-1 wrapper with the
lane's parameters and inputs. At +SIMD-EVENT-AT+ the lane's expanding
parameters move to the next lane's drawn values (at width 1, to those of
DRAWS's second), and in a multichannel ugen the shared ones to those of
DRAWS's last, one more than the lanes. :MOVED is the plist of the values moved
to, and :SEEDS the seeds of the noise on the lane's audio channels. The lane's
audio inputs are white noise seeded SEED + LANE (an :expand nil input's,
SEED), with 4 more per audio channel, so that all differ."
  (let* ((multichannel (multichannel-p ugen input-widths))
         (params (nth lane draws))
         (next (nth (if (= width 1) 1 (mod (1+ lane) width)) draws))
         (args '()) (events '()) (inputs '())
         (narrow-args '()) (narrow-events '()) (narrow-inputs '())
         (lane-params '()) (moves '()) (seeds '()))
    (dolist (param (wrapper-params ugen input-widths))
      (let* ((input (wrapper-param-input param))
             (key (wrapper-param-key param))
             (expands (nami::input-expands-p input))
             (wide-key (param-keyword input lane width (wrapper-param-channel param)
                                      (wrapper-param-channels param)))
             (value (getf (if expands params (first draws)) key))
             (moved (cond (expands (getf next key))
                          (multichannel (getf (nth width draws) key))))
             (in-wide-run (or expands (zerop lane))))
        (setf lane-params (append lane-params (list key value))
              narrow-args (append narrow-args (list key value)))
        (when in-wide-run
          (setf args (append args (list wide-key value))))
        (when moved
          (setf moves (append moves (list key moved))
                narrow-events (append narrow-events (list (list +simd-event-at+ key moved))))
          (when in-wide-run
            (setf events (append events (list (list +simd-event-at+ wide-key moved))))))))
    (loop for input in (audio-channel-inputs ugen input-widths)
          for c from 0
          for expands = (nami::input-expands-p input)
          for noise-seed = (+ seed (if expands lane 0) (* 4 c))
          for noise = (white-noise frames :seed noise-seed)
          do (setf seeds (append seeds (list noise-seed))
                   narrow-inputs (append narrow-inputs (list noise))
                   inputs (append inputs (list (when (or expands (zerop lane)) (list noise))))))
    (list :params lane-params :moved moves :seeds seeds :args args :events events :inputs inputs
          :narrow-args narrow-args :narrow-events narrow-events :narrow-inputs narrow-inputs)))

(defun wide-inputs (lanes)
  "The audio inputs of the wrapper of (LENGTH LANES) lanes, from LANES
(SIMD-LANE-RUN plists): input by input, lane by lane."
  (loop for c below (length (getf (first lanes) :inputs))
        append (loop for lane in lanes append (nth c (getf lane :inputs)))))

(defun check-simd (ugen seed &optional input-widths)
  "Contract 5: per width and lane, SIMD against scalar, and the lane against
a width-1 run, on every output channel. A ugen that draws random numbers
skips the second half: lane L is random call K + L, a stream of its own
(spec, \"Random numbers\"). A multichannel ugen with no input that expands
has one lane at any width, whose channels are SIMD code: it runs at width 1,
SIMD against scalar. So does a multichannel ugen that draws random numbers, as
no lane is compared with its width-1 build."
  (let* ((expands (some #'nami::input-expands-p (nami::ugen-inputs (nami::find-ugen ugen))))
         (multichannel (multichannel-p ugen input-widths)) ; compiles UGEN for them
         (random (random-p ugen))
         (k (output-channels ugen input-widths))
         ;; Whether the messages give the values the parameters move to. "The
         ;; next lane's" is enough only when every parameter expands.
         (explicit (or multichannel
                       (notevery (lambda (param) (nami::input-expands-p (wrapper-param-input param)))
                                 (wrapper-params ugen input-widths))))
         (frames +simd-frames+))
    (cond ((and (not expands) (not multichannel))
           (record-skip 5 ugen "no input expands, so the wrapper is one channel at any width"))
          (t
           (when (and expands random)
             (record-skip 5 ugen (format nil "the lane-vs-width-1 comparison: the ugen draws random ~
                                              numbers, and each lane has random streams of its own, ~
                                              so only SIMD vs scalar is compared")))
           (dolist (width (cond ((not expands) '(1))
                                ((and random multichannel) (cons 1 +simd-widths+))
                                (t +simd-widths+)))
             (let* ((draws (draw-params ugen input-widths (1+ width) seed))
                    (lanes (loop for lane below width
                                 collect (simd-lane-run ugen input-widths width lane draws seed frames)))
                    (args (loop for lane in lanes append (getf lane :args)))
                    (events (loop for lane in lanes append (getf lane :events)))
                    (inputs (wide-inputs lanes)))
               (flet ((outputs (simd)
                        (with-wrapper (lib ugen :width width :simd simd :input-widths input-widths)
                          (run-outputs lib frames :args args :events events :inputs inputs))))
                 (let ((simd (outputs t))
                       (scalar (outputs nil)))
                   (if (not (= (length simd) (length scalar) (* width k)))
                       (record nil 5 ugen "width ~D, seed ~D: the wrapper has ~D outputs (SIMD) and ~D (scalar), not ~D"
                               width seed (length simd) (length scalar) (* width k))
                       (with-wrapper (narrow ugen :input-widths input-widths)
                         (loop for lane in lanes
                               for l from 0
                               for alone = (unless (or random (not expands))
                                             (run-outputs narrow frames :args (getf lane :narrow-args)
                                                                        :events (getf lane :narrow-events)
                                                                        :inputs (getf lane :narrow-inputs)))
                               do (dotimes (c k)
                                    (record-simd-result ugen seed width l c k lane explicit
                                                        (nth (+ (* l k) c) simd)
                                                        (nth (+ (* l k) c) scalar)
                                                        (nth c alone))))))))))))))

(defun record-simd-result (ugen seed width lane channel channels run explicit simd scalar alone)
  "Records check 5's result for output CHANNEL (of CHANNELS) of LANE, whose
SIMD-LANE-RUN is RUN: SIMD and SCALAR, its signal in the two builds of the
wrapper of WIDTH lanes, and ALONE, that of a width-1 run, or NIL. EXPLICIT:
the message gives the values the parameters move to."
  (let ((i (first-difference simd scalar))
        (j (and alone (first-difference simd alone))))
    (record (and (null i) (null j)) 5 ugen
            "width ~D, lane ~D, ~Awhite-noise ~A, params ~A, moved at sample ~D to ~A, seed ~D: ~
~:[SIMD and scalar are bit-identical~2*~;~:*SIMD and scalar first differ at sample ~D (~S vs ~S)~]; ~
~:[the lane is not compared with a width-1 run~3*~;~
~:[the lane is bit-identical to a width-1 run~2*~;~:*the lane first differs from a width-1 run at sample ~D (~S vs ~S)~]~]"
            width lane (channel-text channel channels)
            (seeds-text (or (getf run :seeds) (list (+ seed lane))))
            (format-params (getf run :params)) +simd-event-at+
            (if explicit (format-params (getf run :moved)) "the next lane's") seed
            i (and i (aref simd i)) (and i (aref scalar i))
            alone j (and j (aref simd j)) (and j (aref alone j)))))

(defun check-determinism (ugen seed &optional input-widths)
  (let ((k (output-channels ugen input-widths)))
    (loop for a in (reference-run ugen seed 64 input-widths)
          for b in (reference-run ugen seed 64 input-widths)
          for c from 0
          for i = (first-difference a b)
          do (record (null i) 6 ugen
                     "~Awhite-noise ~A, params moved at sample 1000~@[ to ~A~]: two runs ~:[are bit-identical~;~:*first differ at sample ~D~]"
                     (channel-text c k)
                     (seeds-text (or (noise-seeds ugen input-widths seed) (list seed)))
                     (and (multichannel-p ugen input-widths)
                          (format-params (reduce #'append (event-params ugen input-widths))))
                     i))))

(defparameter +reference-frames+ 8192)
(defparameter +reference-event-at+ 1000 "Offset 40 of a 64-sample block.")

(defun reference-input-readers (ugen input-widths noise event-at)
  "A function per input of UGEN, in declaration order, from a sample's index
to the input's value there, as a :REFERENCE takes it, in the run of the
wrapper REFERENCE-RUN makes with the audio channels NOISE: a number, a list of
one per channel for an input several channels wide, a vector of an array input's
current elements, as *ARRAY-LENGTHS* says, or a literal input's value, that of
*LITERALS*."
  (let ((params (wrapper-params ugen input-widths))
        (moved (distinct-event-params ugen input-widths))
        (array-position -1))
    (flet ((array-reader (input position)
             (destructuring-bind (&optional lengths sample next-lengths) *array-lengths*
               (let ((elements (contract-array (if lengths (nth position lengths) (nami::input-array-max input))
                                               position)))
                 (if sample
                     (let ((next (contract-array (nth position next-lengths) position)))
                       (lambda (i) (if (< i sample) elements next)))
                     (constantly elements)))))
           (channel-readers (input channels)
             (if (nami::input-range input)
                 (loop with default = (input-test-default input)
                       for param in params
                       when (eq (wrapper-param-input param) input)
                         collect (let ((to (second (assoc (wrapper-param-key param) moved))))
                                   (lambda (i) (if (< i event-at) default to))))
                 (loop repeat channels
                       collect (let ((signal (pop noise)))
                                 (lambda (i) (aref signal i)))))))
      (loop for input in (nami::ugen-inputs (nami::find-ugen ugen))
            for channels in (input-channels ugen input-widths)
            collect (cond ((nami::input-one-of input)
                           (constantly (getf *literals* (nami::input-keyword input))))
                          ((null channels) (array-reader input (incf array-position)))
                          (t
                           (let ((readers (channel-readers input channels)))
                             (if (= channels 1)
                                 (first readers)
                                 (lambda (i) (mapcar (lambda (reader) (funcall reader i)) readers))))))))))

(defun reference-outputs (value channels)
  "VALUE, what a :REFERENCE closure returned, as a list of CHANNELS doubles.
Signals an error when it is not a number, or a list of CHANNELS numbers."
  (let ((values (if (and (= channels 1) (realp value)) (list value) value)))
    (unless (and (nami::proper-list-p values) (= (length values) channels) (every #'realp values))
      (error "it returned ~A, not ~:[a list of ~D numbers~;a number~]"
             (let ((*print-length* 8) (*print-pretty* nil) (*package* (find-package '#:nami)))
               (prin1-to-string value))
             (= channels 1) channels))
    (mapcar (lambda (y) (coerce y 'double-float)) values)))

(defun run-reference (ugen input-widths noise frames event-at)
  "Runs UGEN's :REFERENCE, one call per sample, on the inputs of REFERENCE-RUN.
Returns (values outputs count problem): a vector per output channel, the
number of samples computed and, when an error ended the run before FRAMES, its
text. As in the compiled code, dividing by zero gives an infinity or a NaN, not
an error."
  (let ((outputs (loop repeat (output-channels ugen input-widths) collect (make-signal frames)))
        (count 0))
    (handler-case
        (sb-int:with-float-traps-masked (:invalid :overflow :divide-by-zero)
          (let ((step (funcall (nami::ugen-reference (nami::find-ugen ugen)) *sample-rate*))
                (readers (reference-input-readers ugen input-widths noise event-at)))
            (loop while (< count frames)
                  do (loop for y in (reference-outputs
                                     (funcall step (mapcar (lambda (reader) (funcall reader count)) readers))
                                     (length outputs))
                           for output in outputs
                           ;; The wrapper's OUT adds to a silent bus, so -0.0
                           ;; leaves it as 0.0: the reference's does the same.
                           do (setf (aref output count) (+ 0d0 y)))
                     (incf count))
            (values outputs count nil)))
      (error (e) (values outputs count (princ-to-string e))))))

(defun non-finite-p (v)
  (or (sb-ext:float-nan-p v) (sb-ext:float-infinity-p v)))

(defun value-text (v)
  "The double V, or the name of a NaN or infinity, for a message."
  (if (non-finite-p v) (non-finite-name v) (prin1-to-string v)))

(defun reference-verdict (compiled reference count problem)
  "Compares the first COUNT samples of a channel of the compiled ugen and of its
reference, whose run PROBLEM ended (NIL when nothing did): (values ok text).
Two samples agree when all 64 bits do and they are finite."
  (let ((i (loop for i below count
                 for a = (aref compiled i)
                 for b = (aref reference i)
                 when (or (non-finite-p a) (non-finite-p b) (/= (double-bits a) (double-bits b)))
                   return i)))
    (cond (i
           (let ((a (aref compiled i)) (b (aref reference i)))
             (values nil
                     (format nil "~:[compiled and reference first differ~;non-finite output~] at sample ~D: ~
                                  compiled ~A (#x~16,'0X), reference ~A (#x~16,'0X)"
                             (or (non-finite-p a) (non-finite-p b)) i
                             (value-text a) (double-bits a) (value-text b) (double-bits b)))))
          (problem
           (values nil (format nil "the reference failed at sample ~D: ~A" count problem)))
          (t
           (values t (format nil "compiled and reference are bit-identical on ~D samples" count))))))

(defun audio-text (ugen input-widths seed)
  "What the audio inputs of UGEN carry, for a message."
  (let ((seeds (noise-seeds ugen input-widths seed)))
    (if seeds (format nil "white-noise ~A" (seeds-text seeds)) "no audio input")))

(defun constant-from-p (signal start)
  "True when every sample of SIGNAL from START on has the bits of the one there."
  (loop with bits = (double-bits (aref signal start))
        for i from start below (length signal)
        always (= bits (double-bits (aref signal i)))))

(defun note-little-compared (ugen signals event-at channels)
  "Notes that an output channel that check 7 passed is silent, or constant from
sample EVENT-AT on, in every one of its runs, whose signals are SIGNALS;
CHANNELS names it."
  (cond ((loop for signal in signals always (every #'zerop signal))
         (note 7 ugen "~Athe compared output is 0.0 at every sample" channels))
        ((loop for signal in signals always (constant-from-p signal event-at))
         (note 7 ugen "~Athe compared output is ~{~S~^ or ~} at every sample from sample ~D on" channels
               (remove-duplicates (loop for signal in signals collect (aref signal event-at)) :from-end t)
               event-at))))

(defun different-lengths (lists &optional (own (mapcar (constantly nil) lists)))
  "A length from each of LISTS: the first that is not the array's in OWN, a
list of a length per array, and that no array before it takes, if there is one."
  (let ((taken '()))
    (loop for lengths in lists
          for free = (remove (pop own) lengths)
          for length = (or (find-if-not (lambda (n) (member n taken)) free) (first free))
          do (push length taken)
          collect length)))

(defun reference-lengths (ugen event-at)
  "The values of *ARRAY-LENGTHS* for check 7's runs of UGEN; (NIL), one run, when
it has no array input. A run starts with each of LENGTHS-TOGETHER, and moves at
sample EVENT-AT to the next; with several array inputs one more gives them
DIFFERENT-LENGTHS, longest first, and then others, the first input's short."
  (let* ((maxima (array-maxima ugen))
         (together (lengths-together maxima))
         (edges (mapcar #'edge-lengths maxima)))
    (append (or (loop for (lengths . more) on together
                      collect (list lengths event-at (or (first more) (first together))))
                '(nil))
            (when (rest maxima)
              (let ((start (different-lengths edges)))
                (list (list start event-at
                            (different-lengths (loop for lengths in edges
                                                     ;; 1 and up, then 0.
                                                     collect (append (rest (reverse lengths)) '(0)))
                                               start))))))))

(defun check-reference (ugen seed &optional input-widths)
  "Check 7: UGEN's compiled output and its :REFERENCE are equal bit for bit, on
every output channel, in REFERENCE-RUN's run at *BLOCK-SIZE* with the moves of
DISTINCT-EVENT-PARAMS, and with array inputs in one run for each of
REFERENCE-LENGTHS. There is no tolerance. Non-finite output fails even
when both have it. The compiled output is read from the wrapper's bus, where
-0.0 is 0.0, so the sign of a zero is not compared. A failure is explained by
flushing to zero only when the compiled code, run once more without it,
matches the reference on that channel. A channel that passed but says little
is noted (NOTE-LITTLE-COMPARED)."
  (if (null (nami::ugen-reference (nami::find-ugen ugen)))
      (record-skip 7 ugen "no :reference")
      (let* ((frames +reference-frames+)
             (event-at +reference-event-at+)
             (k (output-channels ugen input-widths))
             (moves (distinct-event-params ugen input-widths))
             (noise (noise-inputs ugen input-widths frames seed))
             (passed (make-list k :initial-element '())) ; per channel, its signals
             (failed (make-list k :initial-element nil)))
        (dolist (*array-lengths* (reference-lengths ugen event-at))
          (let ((unflushed nil))
            (flet ((compiled (ftz)
                     (reference-run ugen seed *block-size* input-widths
                                    :frames frames :event-at event-at :moves moves :ftz ftz)))
              (multiple-value-bind (outputs count problem)
                  (run-reference ugen input-widths noise frames event-at)
                (loop for compiled in (compiled t)
                      for reference in outputs
                      for c from 0
                      do (multiple-value-bind (ok text) (reference-verdict compiled reference count problem)
                           (record ok 7 ugen "~A~A, ~A, moved at sample ~D to ~A: ~A~:[~; (the compiled code matches the reference when run without flushing subnormal numbers to zero, which the engine does and Lisp does not)~]"
                                   (channel-text c k) (audio-text ugen input-widths seed)
                                   (default-params-text ugen input-widths) event-at
                                   (format-params (reduce #'append moves))
                                   text
                                   (unless (or ok problem)
                                     (unless unflushed (setf unflushed (compiled nil)))
                                     (values (reference-verdict (nth c unflushed) reference count problem))))
                           (if ok
                               (push compiled (nth c passed))
                               (setf (nth c failed) t))))))))
        (loop for signals in passed
              for c from 0
              unless (nth c failed)
                do (note-little-compared ugen (reverse signals) event-at (channel-text c k))))))

(defparameter +range-event-at+ 48040
  "When check 8 moves the parameters: after as many samples as check 2 runs,
and off a block boundary.")
(defparameter +range-frames+ (+ +range-event-at+ 8192))

(defun first-outside (signal lo hi)
  "The index of the first sample of SIGNAL outside [LO, HI], where a NaN always
is, or NIL."
  (declare (type dvec signal) (type double-float lo hi))
  (position-if (lambda (v) (or (sb-ext:float-nan-p v) (< v lo) (> v hi))) signal))

(defun check-output-range (ugen seed &optional input-widths)
  "Check 8: every output sample of UGEN is in its :OUTPUT-RANGE, with check 2's
parameter draws, array lengths and white noise on the audio inputs. Each run
moves the parameters and arrays to the next draw's at +RANGE-EVENT-AT+ and
goes on."
  (let ((range (nami::ugen-output-range (nami::find-ugen ugen))))
    (if (null range)
        (record-skip 8 ugen "no :output-range")
        (destructuring-bind (lo hi) range
          (let ((k (output-channels ugen input-widths))
                (noise (noise-inputs ugen input-widths +range-frames+ seed))
                (draws (draw-params ugen input-widths +bounded-draws+ seed))
                (array-draws (draw-lengths ugen input-widths +bounded-draws+ seed)))
            (with-wrapper (lib ugen :input-widths input-widths)
              (loop for (params . more) on draws
                    for (lengths . more-lengths) on array-draws
                    for next = (or (first more) (first draws))
                    do (let ((*array-lengths* (and lengths (list lengths +range-event-at+
                                                                 (or (first more-lengths) (first array-draws))))))
                         (loop for out in (run-outputs lib +range-frames+
                                                       :args params :inputs noise
                                                       :events (loop for (key value) on next by #'cddr
                                                                     collect (list +range-event-at+ key value)))
                               for c from 0
                               for i = (first-outside out lo hi)
                               do (record (null i) 8 ugen
                                          "~A~A, params ~A, moved at sample ~D to ~A, seed ~D: ~:[every sample is~*~;~:*sample ~D is ~A, not~] in the :output-range (~A ~A)"
                                          (channel-text c k) (audio-text ugen input-widths seed)
                                          (format-params params) +range-event-at+ (format-params next) seed
                                          i (and i (value-text (aref out i)))
                                          (prin1-to-string lo) (prin1-to-string hi)))))))))))

(defun run-contract-checks (ugen seed &optional input-widths)
  "Runs the contract checks of UGEN (a symbol, matched by name) in order, all of
them for each of LITERAL-VARIANTS, recording results in the current Parachute
test. INPUT-WIDTHS is a plist from the name of an :expand nil input to its width."
  (unless (nami::find-ugen ugen)
    (error "No ugen named ~S is defined." ugen))
  (let ((*sample-rate* 48000)
        (*block-size* 64))
    (note-fallback-widths ugen input-widths)
    (dolist (*literals* (literal-variants ugen))
      (check-latency ugen input-widths)
      (check-bounded ugen seed input-widths)
      (check-special-params ugen seed input-widths)
      (check-block-size ugen seed input-widths)
      (check-sample-rate ugen input-widths)
      (check-simd ugen seed input-widths)
      (check-determinism ugen seed input-widths)
      (check-reference ugen seed input-widths)
      (check-output-range ugen seed input-widths))))

(defun registered-ugen-names ()
  (sort (loop for u being the hash-values of nami::*ugens* collect (nami::ugen-name u))
        #'string< :key #'symbol-name))

(defun check-contract-input-widths (names input-widths)
  "Signals an error unless INPUT-WIDTHS is a list of (ugen-name :input width
...), each for a different ugen of NAMES and right for it."
  (unless (and (nami::proper-list-p input-widths) (every #'consp input-widths))
    (error "define-contract-tests: :input-widths ~S is not a list of (ugen-name :input width ...)."
           input-widths))
  (loop for ((name . widths) . more) on input-widths
        do (unless (and (symbolp name) (member name names :test #'string=))
             (error "define-contract-tests: :input-widths names ~S, which is not among the ugens tested." name))
           (when (member name more :key #'first :test #'string=)
             (error "define-contract-tests: :input-widths has two entries for ~S." name))
           (unless widths
             (error "define-contract-tests: :input-widths gives no width for ~S." name))
           (nami::ugen-input-channels (nami::find-ugen name) widths)))

(defmacro define-contract-tests (&key (ugens :all) (seed 1) input-widths)
  "Defines a Parachute test contract/<ugen> in the current package for each of
UGENS (a list of names, or :ALL for every ugen registered when the form is
expanded), running its contract checks in order: (1) latency, (2) bounded and
finite output, (3) block-size independence, (4) sample-rate independence of
the characteristic frequency, (5) SIMD vs scalar (the wrapper at widths 2, 3
(one pad lane) and 4, each lane with its own parameters and noise, built with
:simd t and :simd nil: bit-equal, and each lane bit-equal to a width-1 run
with its parameters, unless the ugen draws random numbers: each channel then
has a stream of its own), (6) determinism, (7) the :reference (see DEFUGEN):
over 8192 samples of white noise, with default parameters, all moved at sample
1000, no two to the same value, the compiled output has the bits of the
reference's; no tolerance, and a NaN or infinity on either side fails (only
the sign of a zero is not compared: a bus turns -0.0 into 0.0); a note says so
when an output channel is silent, or constant from sample 1000 on, (8) the
:output-range: with each of check 2's parameter draws, moved late in the run
to the next draw, every sample is within it, and a NaN is not. A check is
skipped, with a reason, for a ugen that declares nothing for it to check.
Parameters are drawn with SEED. Each failure's message names the check, the
ugen, the input signal, the parameters and the seed. UGENS is not evaluated.
Returns the number of tests defined.

An input declared :expand nil gets the channels its :width declares.
INPUT-WIDTHS, not evaluated, gives a width to those that declare none: a list
of (ugen-name :input width ...). An input with neither runs at one channel,
and the test prints a note that says so.

A ugen with literal inputs (:ONE-OF, see DEFUGEN) runs every check for each value
of each of them, the others at their defaults; one that has no default is at its
first value there. So a combination of two values that are not defaults is not
run. The messages name the values, as in \"contract 2 (bounded) shaper (:mode
:x4)\", and the :reference is given the value, as :ONE-OF has it, in the input's
place.

Every audio channel has noise of its own, seeded SEED, SEED + 1 and so on (in
(5) the lanes too, by other seeds, which the message gives).

Latency is measured with an impulse into each audio input (each channel of a
wide one) in turn. The onset is the first change it makes from a run without
it, counted from the impulse: the earliest of that with the other inputs
silent, that with them at 1, as a factor of a product may show only there, and
that with white noise in them (seeded 1, 2 and so on, by channel), as a gain
that only a changing input opens shows only there. They start a second, and
the declared latency, before the impulse. A path that needs one of them
delayed by more, or that is open in none of the three, does not show: its
input gets a note, if nothing else of it shows. The earliest onset each input
causes, and the earliest in each output channel, must never be before the
declared latency, with the default parameters, with every ranged one at its
minimum or with every one at its maximum, and must be the latency in one of
the three; a later one on a single path is a note. So a dry/wet mix whose dry
signal is not delayed fails, even if it is fully wet by default. An input's
own response, with the others silent, decides first: when that is early at
any of the three it fails, and when it is the declared latency at one, an
earlier onset with something in the other inputs, at any of the three, is a
note. The same holds for an output channel. Output that is not finite at the
minimum or the maximum is a note when the rest pass. So a limiter
passes whose inputs, each delayed by its look-ahead, share a gain that each
of them lowers at once. An input that reaches no output is a note; an output
channel that no input reaches fails if it is silent, and is a note if it has
a signal of its own. An input declared :ALIGN NIL (see DEFUGEN) is not
checked, which is a note too. That is for an input whose timing against the
others is part of the effect, such as a key, and wrong for one that also
carries the sound: delay compensation would leave the sound out of line.

Every check covers every output channel, and names the channel when the ugen
has several. For a ugen with several output channels or an input several
channels wide:
- a :cutoff or :center frequency is measured from every input channel to
  every output channel it reaches, with the other parameters at their
  defaults, so every path must have the :characteristic; a ugen with one that
  does not must omit it. A response 240 dB below the strongest is a note;
- with no input that expands, or random numbers, (5) also compares SIMD and
  scalar at width 1.

An array input is full, with all its :max elements, but in (2), (7) and (8).
In (7) there is a run from each of the lengths max, max - 1, 1 and 0, which
moves to the next at sample 1000, and with several array inputs one more with
lengths that differ; the reference is given a vector of the current elements.
In (2) and (8) the draws take these lengths, then random ones from 0 to max;
the special values of (2) sent through parameters meet full arrays. The
messages give the lengths, and forms that return the elements.

Examples:
(define-contract-tests :ugens (onepole) :seed 7)
=> 1
(nami:defugen doc-spread ((x :expand nil)) (- x (mix x)))
(define-contract-tests :ugens (doc-spread) :input-widths ((doc-spread :x 5)))
=> 1
(nami:defugen doc-shape (x (mode :one-of (:plain :cubed) :default :plain))
  :reference (lambda (sample-rate)
               (declare (ignore sample-rate))
               (lambda (inputs)
                 (destructuring-bind (x mode) inputs
                   (if (eq mode :plain) x (* x x x)))))
  (if (eq mode :plain) x (* x x x)))
(define-contract-tests :ugens (doc-shape))
=> 1"
  (check-type seed integer)
  (let ((names (if (eq ugens :all) (registered-ugen-names) ugens)))
    (dolist (name names)
      (unless (nami::find-ugen name)
        (error "define-contract-tests: no ugen named ~S." name)))
    (check-contract-input-widths names input-widths)
    `(progn
       ,@(loop for name in names
               for widths = (rest (assoc name input-widths :test #'string=))
               collect `(parachute:define-test ,(intern (format nil "CONTRACT/~A" (symbol-name name)))
                          (run-contract-checks ',name ,seed ,@(when widths `(',widths)))))
       ',(length names))))
