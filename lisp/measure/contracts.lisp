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

(defun input-channels (ugen input-widths)
  "The channels of each input of UGEN's width-1 wrapper, in declaration order;
NIL for an array input."
  (nami::ugen-input-channels (nami::find-ugen ugen) input-widths))

(defun output-channels (ugen input-widths)
  "The number of output channels of UGEN's width-1 wrapper."
  (nami::ugen-output-channels (nami::find-ugen ugen) input-widths))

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
(An array input is a parameter of the wrapper, not an audio input.)"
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

(defun log-uniform-p (input)
  "Frequency-like inputs (units Hz, range above 0) are drawn log-uniformly."
  (let ((range (nami::input-range input)))
    (and range (equal (getf (rest input) :units) "Hz")
         (plusp (first range)) (< (first range) (second range)))))

(defun draw-params (ugen input-widths count seed)
  "COUNT parameter plists for UGEN's wrapper, each value drawn from its
input's range by the xoshiro256** of WHITE-NOISE seeded with SEED:
log-uniform for frequency-like inputs (LOG-UNIFORM-P), else uniform."
  (let* ((params (wrapper-params ugen input-widths))
         (u (white-noise (* count (max 1 (length params))) :seed seed))
         (k 0))
    (loop repeat count
          collect (loop for param in params
                        for input = (wrapper-param-input param)
                        for x = (/ (+ (aref u k) 1d0) 2d0) ; [0, 1)
                        for range = (nami::input-range input)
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
        for range = (nami::input-range input)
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
             (destructuring-bind (lo hi) (nami::input-range input)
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

(defmacro with-wrapper ((lib ugen &key (block-size '*block-size*) (sample-rate '*sample-rate*)
                                      (width 1) (simd t) input-widths)
                        &body body)
  "Runs BODY with LIB bound to the library of UGEN's test wrapper. Signals an
error when the wrapper of one lane does not have as many outputs as the ugen
has output channels, so that no check covers fewer."
  (let ((bs (gensym "BLOCK-SIZE")))
    `(let* ((,bs ,block-size)
            (,lib (open-synthdef-library (ugen-wrapper-path ,ugen ,bs :width ,width :simd ,simd
                                                                 :input-widths ,input-widths)
                                         :sample-rate ,sample-rate :block-size ,bs)))
       (unwind-protect (progn
                         (when (= ,width 1)
                           (check-wrapper-outputs ,lib ,ugen ,input-widths))
                         ,@body)
         (close-synthdef-library ,lib)))))

(defun check-wrapper-outputs (lib ugen input-widths)
  (let ((outputs (synthdef-info-num-out (aref (library-defs lib) 0)))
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

(defun array-args (lib)
  "The arguments, a plist, that fill every array parameter of the wrapper LIB,
one per array input of its ugen, in declaration order, with CONTRACT-ARRAY."
  (loop with position = -1
        for (name nil nil nil kind max) in (synthdef-info-params (aref (library-defs lib) 0))
        when (eq kind :array)
          append (list name (contract-array max (incf position)))))

(defun run-outputs (lib frames &key args events inputs (ftz t))
  "The output channels of a run of the wrapper LIB, its array inputs full
(ARRAY-ARGS). FTZ is RUN-SYNTHDEF's."
  (run-synthdef lib :frames frames :args (append (array-args lib) args) :events events :inputs inputs :ftz ftz))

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
  (format nil "contract ~D (~A) ~(~A~)" check (cdr (assoc check +contract-checks+)) ugen))

(defun arrays-text (ugen)
  "\"; array input a: (nami-engine/measure::contract-array 4 0)\" for each array
input of UGEN, a form that returns the elements the checks give it."
  (loop with position = -1
        for input in (nami::ugen-inputs (nami::find-ugen ugen))
        when (nami::input-array-max input)
          collect (format nil "; array input ~(~A~): (nami-engine/measure::contract-array ~D ~D)"
                          (nami::input-name input) (nami::input-array-max input) (incf position))
            into texts
        finally (return (format nil "~{~A~}" texts))))

(defun record (ok check ugen control &rest args)
  "Records a result: passed if OK, else failed, described by CHECK's label
and the formatted message; a failure also gives the elements of UGEN's array
inputs."
  (let ((description (let ((*print-pretty* nil))
                       (format nil "~A: ~?~A" (check-label check ugen) control args
                               (if ok "" (arrays-text ugen))))))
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
                (nami::input-width input)
                (loop for (key) on input-widths by #'cddr
                        thereis (string= (symbol-name key) (symbol-name (nami::input-name input)))))
      (note-result (format nil "contract ~(~A~): input ~(~A~): run at the fallback width 1; ~
                                declare :width or give :input-widths"
                           ugen (nami::input-name input))))))

(defun note-array-inputs (ugen)
  "Notes each array input of UGEN: every check runs it with one full array."
  (dolist (input (nami::ugen-inputs (nami::find-ugen ugen)))
    (when (nami::input-array-max input)
      (note-result (format nil "contract ~(~A~): array input ~(~A~): run with one fixed array of ~
                                all ~D elements; no shorter array is checked"
                           ugen (nami::input-name input) (nami::input-array-max input))))))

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

(defun check-latency (ugen &optional input-widths)
  "Check 1: the onset of UGEN's response to an impulse is its declared latency.
Non-finite output has no onset: it fails, naming the output channel."
  (let* ((latency (nami::ugen-latency (nami::find-ugen ugen)))
         (n (ugen-audio-input-count ugen input-widths))
         (k (output-channels ugen input-widths))
         (multichannel (multichannel-p ugen input-widths))
         (frames (+ 4096 latency)))
    (flet ((onsets (lib channel)
             (loop for out in (run-outputs lib frames :inputs (impulse-into channel n frames))
                   for o from 0
                   for bad = (first-non-finite out)
                   when bad
                     do (record nil 1 ugen
                                "~Aimpulse at sample 0~@[ of input channel ~D~], default params: non-finite output at sample ~D (~A)"
                                (channel-text o k) (and multichannel channel) bad
                                (non-finite-name (aref out bad)))
                   collect (if bad :non-finite (onset-sample out :threshold 1d-12)))))
      (cond ((zerop n)
             (record-skip 1 ugen "no audio input"))
            (multichannel
             (check-latency-channels ugen latency
                                     (with-wrapper (lib ugen :input-widths input-widths)
                                       (loop for c below n collect (onsets lib c)))))
            (t
             (let ((onset (with-wrapper (lib ugen :input-widths input-widths) (first (onsets lib 0)))))
               (unless (eq onset :non-finite)
                 (record (eql onset latency) 1 ugen
                         "impulse at sample 0, default params: output onset at ~:[no sample~;~:*sample ~D~], declared latency ~D"
                         onset latency))))))))

(defun check-latency-channels (ugen latency onsets)
  "Check 1 for a multichannel UGEN. ONSETS has, for an impulse into each audio
channel in turn, the onset of each output channel, NIL for none, or
:NON-FINITE, for which a failure is already recorded. The earliest
onset of each output channel, and the earliest that each input channel
causes, must be LATENCY. An input channel that reaches no output (one not
selected, say) and an onset later than LATENCY on one path (crossfeed through
a delay, say) can be meant: they are notes."
  (flet ((earliest (list) (let ((found (remove-if-not #'integerp list))) (and found (reduce #'min found)))))
    (dotimes (o (length (first onsets)))
      (let* ((column (mapcar (lambda (row) (nth o row)) onsets))
             (onset (earliest column)))
        (unless (member :non-finite column)
          (record (eql onset latency) 1 ugen
                  "output channel ~D: impulse at sample 0 of each input channel in turn, default params: earliest onset at ~:[no sample~;~:*sample ~D~], declared latency ~D"
                  o onset latency))))
    (loop for row in onsets
          for c from 0
          for onset = (earliest row)
          do (cond (onset
                    (record (eql onset latency) 1 ugen
                            "input channel ~D: impulse at sample 0, default params: earliest onset in any output channel at sample ~D, declared latency ~D"
                            c onset latency))
                   ((not (member :non-finite row))
                    (note 1 ugen "input channel ~D reaches no output with default params: its latency is not checked" c)))
             (loop for late in row
                   for o from 0
                   when (and (integerp late) (eql onset latency) (> late latency))
                     do (note 1 ugen "input channel ~D reaches output channel ~D at sample ~D, later than the declared latency ~D (reported, not a failure)"
                              c o late latency)))))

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
         ;; (special-name output-channel) -> (count-non-finite first-params)
         (non-finite (loop for (name) in specials
                           append (loop for c below k collect (list (list name c) 0 nil)))))
    (with-wrapper (lib ugen :input-widths input-widths)
      (dolist (params draws)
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
                              (unless (third entry) (setf (third entry) params)))))))
    (if (zerop n)
        (record-skip 2 ugen "special values: no audio input")
        (loop for ((name c) count params) in non-finite
              do (if (plusp count)
                     (note 2 ugen "~Ainput ~(~S~) (64 samples, then zeros), seed ~D: non-finite output in ~D of ~D runs, first with params ~A (reported, not a failure)"
                           (channel-text c k) name seed count +bounded-draws+ (format-params params))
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
  (and (nami::synthdef-block-size-dependent-p (nami:ugen-test-synthdef ugen :input-widths input-widths))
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
         (random (nami::ugen-random-p (nami::find-ugen ugen)))
         (multichannel (multichannel-p ugen input-widths))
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
one per channel for an input several channels wide, or an array input's
vector."
  (let ((params (wrapper-params ugen input-widths))
        (moved (distinct-event-params ugen input-widths))
        (array-position -1))
    (flet ((channel-readers (input channels)
             (if (nami::input-range input)
                 (loop with default = (nami::ugen-input-default input)
                       for param in params
                       when (eq (wrapper-param-input param) input)
                         collect (let ((to (second (assoc (wrapper-param-key param) moved))))
                                   (lambda (i) (if (< i event-at) default to))))
                 (loop repeat channels
                       collect (let ((signal (pop noise)))
                                 (lambda (i) (aref signal i)))))))
      (loop for input in (nami::ugen-inputs (nami::find-ugen ugen))
            for channels in (input-channels ugen input-widths)
            collect (if (null channels)
                        (constantly (contract-array (nami::input-array-max input) (incf array-position)))
                        (let ((readers (channel-readers input channels)))
                          (if (= channels 1)
                              (first readers)
                              (lambda (i) (mapcar (lambda (reader) (funcall reader i)) readers)))))))))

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

(defun note-little-compared (ugen signal event-at channels)
  "Notes that SIGNAL, an output channel check 7 passed, is silent, or constant
from sample EVENT-AT on; CHANNELS names it."
  (let ((v (aref signal event-at)))
    (cond ((every #'zerop signal)
           (note 7 ugen "~Athe compared output is 0.0 at every sample" channels))
          ((constant-from-p signal event-at)
           (note 7 ugen "~Athe compared output is ~S at every sample from sample ~D on" channels v event-at)))))

(defun check-reference (ugen seed &optional input-widths)
  "Check 7: UGEN's compiled output and its :REFERENCE are equal bit for bit, on
every output channel, in REFERENCE-RUN's run at *BLOCK-SIZE* with the moves of
DISTINCT-EVENT-PARAMS. There is no tolerance. Non-finite output fails even
when both have it. The compiled output is read from the wrapper's bus, where
-0.0 is 0.0, so the sign of a zero is not compared. A failure is explained by
flushing to zero only when the compiled code, run once more without it,
matches the reference on that channel. A channel that passed but says little
is noted (NOTE-LITTLE-COMPARED)."
  (if (null (nami::ugen-reference (nami::find-ugen ugen)))
      (record-skip 7 ugen "no :reference")
      (let ((frames +reference-frames+)
            (event-at +reference-event-at+)
            (k (output-channels ugen input-widths))
            (moves (distinct-event-params ugen input-widths))
            (unflushed nil))
        (flet ((compiled (ftz)
                 (reference-run ugen seed *block-size* input-widths
                                :frames frames :event-at event-at :moves moves :ftz ftz)))
          (multiple-value-bind (outputs count problem)
              (run-reference ugen input-widths (noise-inputs ugen input-widths frames seed) frames event-at)
            (loop for compiled in (compiled t)
                  for reference in outputs
                  for c from 0
                  do (multiple-value-bind (ok text) (reference-verdict compiled reference count problem)
                       (record ok 7 ugen "~A~A, default params, moved at sample ~D to ~A: ~A~:[~; (the compiled code matches the reference when run without flushing subnormal numbers to zero, which the engine does and Lisp does not)~]"
                               (channel-text c k) (audio-text ugen input-widths seed) event-at
                               (format-params (reduce #'append moves))
                               text
                               (unless (or ok problem)
                                 (unless unflushed (setf unflushed (compiled nil)))
                                 (values (reference-verdict (nth c unflushed) reference count problem))))
                       (when ok
                         (note-little-compared ugen compiled event-at (channel-text c k))))))))))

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
parameter draws and white noise on the audio inputs. Each run moves the
parameters to the next draw's at +RANGE-EVENT-AT+ and goes on."
  (let ((range (nami::ugen-output-range (nami::find-ugen ugen))))
    (if (null range)
        (record-skip 8 ugen "no :output-range")
        (destructuring-bind (lo hi) range
          (let ((k (output-channels ugen input-widths))
                (noise (noise-inputs ugen input-widths +range-frames+ seed))
                (draws (draw-params ugen input-widths +bounded-draws+ seed)))
            (with-wrapper (lib ugen :input-widths input-widths)
              (loop for (params . more) on draws
                    for next = (or (first more) (first draws))
                    do (loop for out in (run-outputs lib +range-frames+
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
                                        (prin1-to-string lo) (prin1-to-string hi))))))))))

(defun run-contract-checks (ugen seed &optional input-widths)
  "Runs the contract checks of UGEN (a symbol, matched by name) in order,
recording results in the current Parachute test. INPUT-WIDTHS is a plist from
the name of an :expand nil input to its width."
  (unless (nami::find-ugen ugen)
    (error "No ugen named ~S is defined." ugen))
  (let ((*sample-rate* 48000)
        (*block-size* 64))
    (note-fallback-widths ugen input-widths)
    (note-array-inputs ugen)
    (check-latency ugen input-widths)
    (check-bounded ugen seed input-widths)
    (check-special-params ugen seed input-widths)
    (check-block-size ugen seed input-widths)
    (check-sample-rate ugen input-widths)
    (check-simd ugen seed input-widths)
    (check-determinism ugen seed input-widths)
    (check-reference ugen seed input-widths)
    (check-output-range ugen seed input-widths)))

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

Every audio channel has noise of its own, seeded SEED, SEED + 1 and so on (in
(5) the lanes too, by other seeds, which the message gives).

Every check covers every output channel, and names the channel when the ugen
has several. For a ugen with several output channels or an input several
channels wide:
- latency is measured with an impulse into each input channel in turn. The
  earliest onset of each output channel, and the earliest each input channel
  causes, must be the declared latency; a later one on a single path is a
  note, and so is an input channel that reaches no output;
- a :cutoff or :center frequency is measured from every input channel to
  every output channel it reaches, with the other parameters at their
  defaults, so every path must have the :characteristic; a ugen with one that
  does not must omit it. A response 240 dB below the strongest is a note;
- with no input that expands, or random numbers, (5) also compares SIMD and
  scalar at width 1.

An array input gets the same full array, of all its :max elements, in every
check, and the test prints a note that says so. No shorter array is checked: a
reference is given the elements, not their number.

Examples:
(define-contract-tests :ugens (onepole) :seed 7)
=> 1
(nami:defugen doc-spread ((x :expand nil)) (- x (mix x)))
(define-contract-tests :ugens (doc-spread) :input-widths ((doc-spread :x 5)))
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
