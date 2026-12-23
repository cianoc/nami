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

(defun ugen-param-inputs (ugen)
  "The inputs of UGEN that are parameters of its test wrapper (each input
with a range; see NAMI::UGEN-TEST-SYNTHDEF), in declaration order."
  (remove-if-not #'nami::input-range (nami::ugen-inputs (nami::find-ugen ugen))))

(defun ugen-audio-input-count (ugen)
  (- (length (nami::ugen-inputs (nami::find-ugen ugen))) (length (ugen-param-inputs ugen))))

(defun input-keyword (input)
  (intern (symbol-name (nami::input-name input)) :keyword))

(defun log-uniform-p (input)
  "Frequency-like inputs (units Hz, range above 0) are drawn log-uniformly."
  (let ((range (nami::input-range input)))
    (and range (equal (getf (rest input) :units) "Hz")
         (plusp (first range)) (< (first range) (second range)))))

(defun draw-params (ugen count seed)
  "COUNT parameter plists for UGEN's wrapper, each value drawn from its
input's range by the xoshiro256** of WHITE-NOISE seeded with SEED:
log-uniform for frequency-like inputs (LOG-UNIFORM-P), else uniform."
  (let* ((inputs (ugen-param-inputs ugen))
         (u (white-noise (* count (max 1 (length inputs))) :seed seed))
         (k 0))
    (loop repeat count
          collect (loop for input in inputs
                        for x = (/ (+ (aref u k) 1d0) 2d0) ; [0, 1)
                        for range = (nami::input-range input)
                        do (incf k)
                        append (list (input-keyword input)
                                     (cond ((log-uniform-p input)
                                            (* (first range)
                                               (expt (/ (second range) (first range)) x)))
                                           (t (+ (first range) (* x (- (second range) (first range)))))))))))

(defun event-params (ugen)
  "Events at sample 0-relative position (filled in by the caller): each
parameter moves to a quarter of the way through its range (three quarters
if that is its default)."
  (loop for input in (ugen-param-inputs ugen)
        for range = (nami::input-range input)
        when range
          collect (let* ((lo (first range)) (hi (second range))
                         (v (+ lo (* 0.25d0 (- hi lo)))))
                    (list (input-keyword input)
                          (if (= v (nami::ugen-input-default input))
                              (+ lo (* 0.75d0 (- hi lo)))
                              v)))))

(defmacro with-wrapper ((lib ugen &key (block-size '*block-size*) (sample-rate '*sample-rate*)
                                      (width 1) (simd t))
                        &body body)
  (let ((bs (gensym "BLOCK-SIZE")))
    `(let* ((,bs ,block-size)
            (,lib (open-synthdef-library (ugen-wrapper-path ,ugen ,bs :width ,width :simd ,simd)
                                         :sample-rate ,sample-rate :block-size ,bs)))
       (unwind-protect (progn ,@body)
         (close-synthdef-library ,lib)))))

(defun run-output (lib frames &key args events inputs)
  (first (run-synthdef lib :frames frames :args args :events events :inputs inputs)))

(defun run-outputs (lib frames &key args events inputs)
  (run-synthdef lib :frames frames :args args :events events :inputs inputs))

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
    (5 . "simd vs scalar") (6 . "determinism")))

(defun format-params (plist)
  "PLIST as (:name value ...), with no package prefixes or line breaks."
  (format nil "(~{~(~S~) ~F~^ ~})" plist))

(defun check-label (check ugen)
  (format nil "contract ~D (~A) ~(~A~)" check (cdr (assoc check +contract-checks+)) ugen))

(defun record (ok check ugen control &rest args)
  "Records a result: passed if OK, else failed, described by CHECK's label
and the formatted message."
  (let ((description (let ((*print-pretty* nil))
                       (format nil "~A: ~?" (check-label check ugen) control args))))
    (parachute:true ok "~A" description)))

(defun record-skip (check ugen reason)
  (parachute:skip ("~A: skipped: ~A" (check-label check ugen) reason)
    (parachute:true t)))

(defun note (check ugen control &rest args)
  "Records a passing result that reports something (and prints it)."
  (let ((description (let ((*print-pretty* nil))
                       (format nil "~A: ~?" (check-label check ugen) control args))))
    (format t "~&~A~%" description)
    (parachute:true t "~A" description)))

;;; The checks

(defparameter +bounded-draws+ 32)
(defparameter +bounded-frames+ 48000)
(defparameter +sample-rate-tolerance+ 0.005d0 "0.5%.")
(defparameter +characteristic-test-frequency+ 1000d0
  "Not on an FFT bin at any of the tested rates (the standing rule for spectral checks).")

(defun check-latency (ugen)
  (let ((latency (nami::ugen-latency (nami::find-ugen ugen)))
        (n (ugen-audio-input-count ugen)))
    (if (zerop n)
        (record-skip 1 ugen "no audio input")
        (let* ((frames (+ 4096 latency))
               (out (with-wrapper (lib ugen)
                      (run-output lib frames
                                  :inputs (cons (impulse frames)
                                                (loop repeat (1- n) collect (silence frames))))))
               (onset (onset-sample out :threshold 1d-12)))
          (record (eql onset latency) 1 ugen
                  "impulse at sample 0, default params: output onset at ~:[no sample~;~:*sample ~D~], declared latency ~D"
                  onset latency)))))

(defun check-bounded (ugen seed)
  (let* ((max-output (nami::ugen-max-output (nami::find-ugen ugen)))
         (n (ugen-audio-input-count ugen))
         (frames +bounded-frames+)
         (noise (white-noise frames :seed seed))
         (specials (loop for (name . values) in (special-values)
                         collect (let ((x (silence frames)))
                                   (replace x values)
                                   (cons name x))))
         (draws (draw-params ugen +bounded-draws+ seed))
         ;; special name -> (count-non-finite . first-params); unfinished runs
         (non-finite (mapcar (lambda (s) (list (car s) 0 nil)) specials)))
    (with-wrapper (lib ugen)
      (dolist (params draws)
        (let ((out (run-output lib frames :args params
                                          :inputs (loop repeat n collect noise))))
          (record (stable-p out :bound max-output) 2 ugen
                  "input white-noise, params ~A, seed ~D: output must be finite with |y| <= ~F; peak |y| = ~F"
                  (format-params params) seed max-output (peak out)))
        (when (plusp n)
          (loop for (name . x) in specials
                for entry = (assoc name non-finite)
                do (let ((out (handler-case (run-output lib frames :args params
                                                                   :inputs (loop repeat n collect x))
                                (harness-error (e)
                                  (record nil 2 ugen
                                          "input ~(~S~) (64 samples, then zeros), params ~A, seed ~D: the run did not finish: ~A"
                                          name (format-params params) seed e)
                                  nil))))
                     (when (and out (not (stable-p out :bound most-positive-double-float)))
                       (incf (second entry))
                       (unless (third entry) (setf (third entry) params))))))))
    (if (zerop n)
        (record-skip 2 ugen "special values: no audio input")
        (loop for (name count params) in non-finite
              do (if (plusp count)
                     (note 2 ugen "input ~(~S~) (64 samples, then zeros), seed ~D: non-finite output in ~D of ~D runs, first with params ~A (reported, not a failure)"
                           name seed count +bounded-draws+ (format-params params))
                     (record t 2 ugen "input ~(~S~) (64 samples, then zeros), seed ~D: finite output in all ~D runs"
                             name seed +bounded-draws+))))))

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

(defun first-non-finite (signal)
  "The index of the first NaN or infinity in SIGNAL, or NIL."
  (position-if (lambda (v) (or (sb-ext:float-nan-p v) (sb-ext:float-infinity-p v)))
               (signal-vector signal 'first-non-finite)))

(defun non-finite-name (v)
  (cond ((sb-ext:float-nan-p v) "NaN")
        ((plusp v) "+inf")
        (t "-inf")))

(defun check-special-params (ugen seed)
  "Check 2, special values through parameters: each parameter of UGEN's
wrapper is set to NaN, +inf, -inf, 1d300, -1d300 and +-most-positive-double-float, once as a start argument
and once as an event at +SPECIAL-PARAM-EVENT-AT+, the others at their
defaults, with white noise (SEED) on the audio inputs. Non-finite output is
a note naming the first non-finite sample (as for special audio inputs, a
plan 2 ruling); a run that errors or does not finish fails."
  (let* ((n (ugen-audio-input-count ugen))
         (frames +special-param-frames+)
         (noise (white-noise frames :seed seed)))
    (with-wrapper (lib ugen)
      (dolist (input (ugen-param-inputs ugen))
        (let ((key (input-keyword input)))
          (loop for (name . value) in (special-param-values)
                do (dolist (mode '("start" "event"))
                     (let ((out (handler-case
                                    (run-output lib frames
                                                :args (when (string= mode "start") (list key value))
                                                :events (when (string= mode "event")
                                                          (list (list +special-param-event-at+ key value)))
                                                :inputs (loop repeat n collect noise))
                                  (harness-error (e)
                                    (record nil 2 ugen
                                            "parameter ~(~S~) = ~A at ~A: the run did not finish: ~A"
                                            key name mode e)
                                    nil))))
                       (when out
                         (let ((i (first-non-finite out)))
                           (if i
                               (note 2 ugen "parameter ~(~S~) = ~A at ~A: non-finite output at sample ~D (~A) (reported, not a failure)"
                                     key name mode i (non-finite-name (aref (signal-vector out 'check-special-params) i)))
                               (record t 2 ugen "parameter ~(~S~) = ~A at ~A: finite output"
                                       key name mode))))))))))))

(defun reference-run (ugen seed block-size &key (frames 8192) (event-at 1000))
  "UGEN's output at BLOCK-SIZE: white noise (SEED) on every audio input,
default params, and every ranged parameter moved at sample EVENT-AT."
  (let ((n (ugen-audio-input-count ugen))
        (noise (white-noise frames :seed seed)))
    (with-wrapper (lib ugen :block-size block-size)
      (run-output lib frames
                  :inputs (loop repeat n collect noise)
                  :events (loop for (param value) in (event-params ugen)
                                collect (list event-at param value))))))

(defun block-size-check-skip-reason (ugen)
  "Why the block-size check skips UGEN, or NIL: a ugen whose output depends
on the block size by design, through (local-feedback (y :block) ...)
(spec, \"Contract tests for every ugen\")."
  (and (nami::synthdef-block-size-dependent-p (nami:ugen-test-synthdef ugen))
       "it uses (LOCAL-FEEDBACK (y :BLOCK) ...), whose delay is the block size by design"))

(defun check-block-size (ugen seed)
  (let ((reason (block-size-check-skip-reason ugen)))
    (if reason
        (record-skip 3 ugen reason)
        (let* ((min (nami::ugen-min-block-size (nami::find-ugen ugen)))
               (a (reference-run ugen seed 64))
               (b (reference-run ugen seed min))
               (i (first-difference a b)))
          (record (null i) 3 ugen
                  "white-noise (seed ~D), params moved at sample 1000 to ~A: block 64 and block ~D ~:[are bit-identical~;~:*first differ at sample ~D (~F vs ~F)~]"
                  seed (format-params (reduce #'append (event-params ugen))) min i (and i (aref a i)) (and i (aref b i)))))))

(defun check-sample-rate (ugen)
  (let ((characteristic (nami::ugen-characteristic (nami::find-ugen ugen))))
    (if (null characteristic)
        (record-skip 4 ugen "no :characteristic")
        (destructuring-bind (kind input) characteristic
          (let ((spec (list ugen (intern (symbol-name input) :keyword) +characteristic-test-frequency+))
                (want +characteristic-test-frequency+))
            (dolist (sr '(44100 48000 96000))
              (let ((f (handler-case (characteristic-frequency spec kind :sample-rate sr)
                         (measurement-error (e)
                           (record nil 4 ugen "at ~D Hz, ~(~A~) = ~F Hz: ~A" sr input want e)
                           nil))))
                (when f
                  (let ((err (/ (abs (- f want)) want)))
                    (record (<= err +sample-rate-tolerance+) 4 ugen
                            "at ~D Hz, ~(~A~) = ~F Hz: ~(~A~) frequency ~,3F Hz (error ~,3F%, at most ~,1F%)"
                            sr input want kind f (* 100 err) (* 100 +sample-rate-tolerance+)))))))))))

(defparameter +simd-widths+ '(2 3 4))
(defparameter +simd-frames+ 8192)
(defparameter +simd-event-at+ 1000)

(defun simd-lane-run (ugen width lane draws seed frames)
  "The run of lane LANE of UGEN's wrapper of WIDTH lanes, as a plist:
:PARAMS, the lane's parameters (DRAWS's LANE-th, but an :expand nil input
takes lane 0's, as it is shared); :ARGS, :EVENTS and :INPUTS, the lane's
part of the wide run (wrapper parameter names for WIDTH; an :expand nil
input's only in lane 0); and :NARROW-ARGS, :NARROW-EVENTS and
:NARROW-INPUTS, the run of the width-1 wrapper with the lane's parameters
and inputs. At +SIMD-EVENT-AT+ the lane's expanding parameters move to the
next lane's drawn values; the lane's audio inputs are white noise seeded
SEED + LANE (an :expand nil input's, SEED)."
  (let ((params (nth lane draws))
        (next (nth (mod (1+ lane) width) draws))
        (args '()) (events '()) (inputs '())
        (narrow-args '()) (narrow-events '()) (narrow-inputs '())
        (lane-params '()))
    (dolist (input (nami::ugen-inputs (nami::find-ugen ugen)))
      (let ((expands (nami::input-expands-p input)))
        (if (nami::input-range input)
            (let* ((key (input-keyword input))
                   (wide-key (intern (symbol-name (nami::ugen-test-param-name input lane width)) :keyword))
                   (value (getf (if expands params (first draws)) key)))
              (setf lane-params (append lane-params (list key value))
                    narrow-args (append narrow-args (list key value)))
              (when (or expands (zerop lane))
                (setf args (append args (list wide-key value))))
              (when expands
                (setf events (append events (list (list +simd-event-at+ wide-key (getf next key))))
                      narrow-events (append narrow-events (list (list +simd-event-at+ key (getf next key)))))))
            (let ((noise (white-noise frames :seed (if expands (+ seed lane) seed))))
              (setf narrow-inputs (append narrow-inputs (list noise)))
              (when (or expands (zerop lane))
                (setf inputs (append inputs (list noise))))))))
    (list :params lane-params :args args :events events :inputs inputs
          :narrow-args narrow-args :narrow-events narrow-events :narrow-inputs narrow-inputs)))

(defun wide-inputs (ugen lanes)
  "The audio inputs of UGEN's wrapper of (LENGTH LANES) lanes, from LANES (SIMD-LANE-RUN
plists): input by input, lane by lane."
  (let ((k 0))
    (loop for input in (nami::ugen-inputs (nami::find-ugen ugen))
          unless (nami::input-range input)
            append (prog1 (if (nami::input-expands-p input)
                              (loop for lane in lanes collect (nth k (getf lane :inputs)))
                              (list (nth k (getf (first lanes) :inputs))))
                     (incf k)))))

(defun check-simd (ugen seed)
  "Contract 5: per width and lane, SIMD against scalar, and the lane against
a width-1 run. A ugen that draws random numbers skips the second half: lane
L is random call K + L, a stream of its own (spec, \"Random numbers\")."
  (if (notany #'nami::input-expands-p (nami::ugen-inputs (nami::find-ugen ugen)))
      (record-skip 5 ugen "no input expands, so the wrapper is one channel at any width")
      (let ((frames +simd-frames+)
            (random (nami::ugen-random-p (nami::find-ugen ugen))))
        (when random
          (record-skip 5 ugen (format nil "the lane-vs-width-1 comparison: the ugen draws random ~
                                           numbers, and lane l is random call k + l, a stream of ~
                                           its own, so only SIMD vs scalar is compared")))
        (dolist (width +simd-widths+)
          (let* ((draws (draw-params ugen width seed))
                 (lanes (loop for lane below width collect (simd-lane-run ugen width lane draws seed frames)))
                 (args (loop for lane in lanes append (getf lane :args)))
                 (events (loop for lane in lanes append (getf lane :events)))
                 (inputs (wide-inputs ugen lanes))
                 (simd (with-wrapper (lib ugen :width width :simd t)
                         (run-outputs lib frames :args args :events events :inputs inputs)))
                 (scalar (with-wrapper (lib ugen :width width :simd nil)
                           (run-outputs lib frames :args args :events events :inputs inputs))))
            (if (not (and (= (length simd) width) (= (length scalar) width)))
                (record nil 5 ugen "width ~D, seed ~D: the wrapper has ~D outputs (SIMD) and ~D (scalar), not ~D"
                        width seed (length simd) (length scalar) width)
                (with-wrapper (narrow ugen)
                  (loop for lane in lanes
                        for l from 0
                        for a in simd
                        for b in scalar
                        for c = (unless random
                                  (run-output narrow frames :args (getf lane :narrow-args)
                                                            :events (getf lane :narrow-events)
                                                            :inputs (getf lane :narrow-inputs)))
                        for i = (first-difference a b)
                        for j = (and c (first-difference a c))
                        do (record (and (null i) (null j)) 5 ugen
                                   "width ~D, lane ~D, white-noise (seed ~D), params ~A, moved at sample ~D to the next lane's, seed ~D: ~
~:[SIMD and scalar are bit-identical~2*~;~:*SIMD and scalar first differ at sample ~D (~S vs ~S)~]; ~
~:[the lane is not compared with a width-1 run~3*~;~
~:[the lane is bit-identical to a width-1 run~2*~;~:*the lane first differs from a width-1 run at sample ~D (~S vs ~S)~]~]"
                                   width l (+ seed l) (format-params (getf lane :params)) +simd-event-at+ seed
                                   i (and i (aref a i)) (and i (aref b i))
                                   c j (and j (aref a j)) (and j (aref c j)))))))))))

(defun check-determinism (ugen seed)
  (let* ((a (reference-run ugen seed 64))
         (b (reference-run ugen seed 64))
         (i (first-difference a b)))
    (record (null i) 6 ugen
            "white-noise (seed ~D), params moved at sample 1000: two runs ~:[are bit-identical~;~:*first differ at sample ~D~]"
            seed i)))

(defun run-contract-checks (ugen seed)
  "Runs the contract checks of UGEN (a symbol, matched by name) in order,
recording results in the current Parachute test."
  (unless (nami::find-ugen ugen)
    (error "No ugen named ~S is defined." ugen))
  (let ((*sample-rate* 48000)
        (*block-size* 64))
    (check-latency ugen)
    (check-bounded ugen seed)
    (check-special-params ugen seed)
    (check-block-size ugen seed)
    (check-sample-rate ugen)
    (check-simd ugen seed)
    (check-determinism ugen seed)))

(defun registered-ugen-names ()
  (sort (loop for u being the hash-values of nami::*ugens* collect (nami::ugen-name u))
        #'string< :key #'symbol-name))

(defmacro define-contract-tests (&key (ugens :all) (seed 1))
  "Defines a Parachute test contract/<ugen> in the current package for each
of UGENS (a list of names, or :ALL for every ugen registered when the form is
expanded), running its contract checks in order: (1) latency, (2) bounded
and finite output, (3) block-size independence, (4) sample-rate
independence of the characteristic frequency, (5) SIMD vs scalar (the
wrapper at widths 2, 3 (one pad lane) and 4, each lane with its own parameters and noise,
built with :simd t and :simd nil: bit-equal, and each lane bit-equal to a
width-1 run with its parameters, unless the ugen draws random numbers: each
channel then has a stream of its own), (6) determinism. Parameters are drawn with SEED. Each
failure's message names the check, the ugen, the input signal, the
parameters and the seed. UGENS is not evaluated. Returns the number of tests
defined.

Examples:
(define-contract-tests :ugens (onepole) :seed 7)
=> 1"
  (check-type seed integer)
  (let ((names (if (eq ugens :all) (registered-ugen-names) ugens)))
    (dolist (name names)
      (unless (nami::find-ugen name)
        (error "define-contract-tests: no ugen named ~S." name)))
    `(progn
       ,@(loop for name in names
               collect `(parachute:define-test ,(intern (format nil "CONTRACT/~A" (symbol-name name)))
                          (run-contract-checks ',name ,seed)))
       ',(length names))))
