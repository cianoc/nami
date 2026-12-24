(in-package #:nami-engine/measure)

;;;; Measurements: frequency response, distortion, aliasing, latency,
;;;; stability and cost, on double vectors, by the engine's own FFT and
;;;; windows. Every FFT is the next power of two at or above the length a
;;;; measurement needs, zero-padded; results record :FFT-SIZE and :PADDED.
;;;; Bad input signals MEASUREMENT-ERROR, whose message names the minimum.

;;; *SAMPLE-RATE* and *BLOCK-SIZE* are defined in harness.lisp, which reads
;;; them too (RUN-SYNTHDEF of a synthdef name).

(define-condition measurement-error (error)
  ((message :initarg :message :reader measurement-error-message))
  (:report (lambda (c s) (write-string (measurement-error-message c) s)))
  (:documentation "A measurement cannot be made: its input is too short, empty or
malformed, or an ASSERT-DB outside a test failed. MEASUREMENT-ERROR-MESSAGE
says why, naming the minimum where there is one; the report is the message.

Examples:
(handler-case (dc-offset #())
  (measurement-error (c) (princ-to-string c)))
=> \"dc-offset: empty signal: at least 1 sample is needed.\""))

(setf (documentation 'measurement-error-message 'function)
      "Returns why the measurement cannot be made, a string, from the
MEASUREMENT-ERROR C.

Examples:
(handler-case (ugen-spec '(no-such-ugen :freq 1))
  (measurement-error (c) (measurement-error-message c)))
=> \"ugen-spec: no ugen named NO-SUCH-UGEN.\"")

(defun measurement-error (control &rest args)
  "Signals a MEASUREMENT-ERROR whose message is CONTROL formatted with ARGS.

Examples:
(handler-case (measurement-error \"~D samples\" 3)
  (measurement-error (c) (princ-to-string c)))
=> \"3 samples\""
  (error 'measurement-error :message (apply #'format nil control args)))

;;; Helpers

(deftype dvec () '(simple-array double-float (*)))

(defun signal-vector (x who)
  (handler-case (reals->double-vector x)
    (error () (measurement-error "~(~A~): ~S is not a vector of reals." who x))))

(defun next-power-of-two (n)
  "The smallest power of two >= N, and at least 2."
  (max 2 (ash 1 (integer-length (1- (max n 1))))))

(defun power-db (ratio)
  (* 10d0 (log (max (float ratio 1d0) 1d-300) 10d0)))

(defun positive-rate (sr who)
  (unless (and (realp sr) (plusp sr))
    (measurement-error "~(~A~): sample rate ~S is not a positive number." who sr))
  (float sr 1d0))

(defun power-spectrum (re im)
  (let ((p (make-array (length re) :element-type 'double-float)))
    (dotimes (k (length re) p)
      (setf (aref p k) (+ (expt (aref re k) 2) (expt (aref im k) 2))))))

(defun inverse-fft-real (re im size)
  "The real signal of length SIZE whose half spectrum (as FFT-REAL returns)
is RE, IM: y[t] = (Re DFT(a)[t] + Im DFT(b)[t]) / SIZE for the Hermitian
extension a + jb, by two forward transforms."
  (let ((a (make-array size :element-type 'double-float))
        (b (make-array size :element-type 'double-float))
        (half (floor size 2)))
    (dotimes (k (1+ half))
      (setf (aref a k) (aref re k) (aref b k) (aref im k)))
    (loop for k from (1+ half) below size
          do (setf (aref a k) (aref re (- size k))
                   (aref b k) (- (aref im (- size k)))))
    (multiple-value-bind (ar ai) (fft-real a)
      (declare (ignore ai))
      (multiple-value-bind (br bi) (fft-real b)
        (declare (ignore br))
        (let ((y (make-array size :element-type 'double-float)))
          (dotimes (tt size y)
            (setf (aref y tt)
                  (/ (if (> tt half)
                         (- (aref ar (- size tt)) (aref bi (- size tt)))
                         (+ (aref ar tt) (aref bi tt)))
                     size))))))))

;;; Running ugens through their test wrappers

(defvar *wrapper-paths* (make-hash-table :test 'equal)
  "(ugen name, block size, width, simd, input channels, literal inputs' values,
cache directory) -> (ugen object library-path hash).")

(defun ugen-wrapper-path (ugen block-size &key (width 1) (simd t) input-widths literals)
  "The library of UGEN's test wrapper of WIDTH lanes (see
NAMI:UGEN-TEST-SYNTHDEF, also for INPUT-WIDTHS and LITERALS) for BLOCK-SIZE,
built with :SIMD SIMD, once per ugen definition, block size, width, SIMD, width
of each input, value of each literal input and synthdef cache directory. The
sample rate is not part of the build; it is given when the library is
opened. The second value is the wrapper's hash, OPEN-SYNTHDEF-LIBRARY's :HASH."
  (let* ((object (nami::find-ugen ugen))
         (key (list (symbol-name ugen) block-size width (and simd t)
                    (nami::ugen-input-channels object input-widths)
                    (nami::ugen-literal-values object literals)
                    (namestring (nami::synthdef-cache-directory))))
         (entry (gethash key *wrapper-paths*)))
    (if (and entry (eq (first entry) object) (probe-file (second entry)))
        (values-list (rest entry))
        (multiple-value-bind (name path hash)
            (nami:ugen-test-synthdef ugen :block-size block-size :width width :simd simd
                                        :input-widths input-widths :literals literals)
          (declare (ignore name))
          (setf (gethash key *wrapper-paths*) (list object path hash))
          (values path hash)))))

(defun open-ugen-wrapper (ugen block-size sample-rate &rest keys)
  "The library of UGEN-WRAPPER-PATH (KEYS are its keys) opened at SAMPLE-RATE
to run the wrapper, whatever else a batch put in it."
  (multiple-value-bind (path hash) (apply #'ugen-wrapper-path ugen block-size keys)
    (open-synthdef-library path :sample-rate sample-rate :block-size block-size :hash hash)))

(defun spec-double (x)
  "X as a double, by the path PLAY and RUN-SYNTHDEF use
(NAMI::REAL-TO-DOUBLE): a single float becomes the double of its shortest
decimal form, so 0.707 (read as a single float) means 0.707d0, not
0.70700001...."
  (nami::real-to-double x))

(defun ugen-spec (spec &optional (who 'ugen-spec))
  "Parses the ugen spec SPEC, (ugen-name :param value ...), e.g. (lpf :freq
1000 :q 0.707): returns (values ugen-name plist simd literals), the values as
doubles (a single float as the double of the same decimal). The ugen is
matched by name. A literal input (DEFUGEN's :ONE-OF) is given like any other,
(my-shaper :mode :x4); it is no parameter, so it is not in PLIST but in
LITERALS, a plist too, with the value as :ONE-OF has it. One that SPEC does not
give has its default or, unlike in a call in a synth, where one without a
default is required, its first value. :SIMD T or NIL (default T) is not a
parameter: it chooses how the ugen's test wrapper is built (BUILD-SYNTHDEF's
:SIMD), so the measurements of the spec run SIMD or scalar code. The key is
reserved: an input named SIMD cannot be given through a spec. Signals
MEASUREMENT-ERROR if SPEC is malformed, names no ugen or gives a literal input
a value it does not take. Inside DEFTEST-UGEN, (lpf :freq 1000 :q 0.707)
written as a form evaluates to such a spec.

Examples:
(ugen-spec '(lpf :freq 1000 :q 0.707))
=> LPF
(nth-value 1 (ugen-spec '(lpf :freq 1000 :q 0.707)))
=> (:FREQ 1000.0d0 :Q 0.707d0)
(nth-value 2 (ugen-spec '(lpf :freq 1000 :simd nil)))
=> NIL
(nami:defugen doc-shaper (x (mode :one-of (:soft :hard) :default :soft))
  (if (eq mode :soft) (/ x (+ 1 (abs x))) (max -1 (min 1 x))))
(nth-value 3 (ugen-spec '(doc-shaper :mode :hard)))
=> (:MODE :HARD)
(ugen-output '(doc-shaper :mode :hard) 2 :inputs (list (dc 2 3)))
=> #(1.0d0 1.0d0)"
  (unless (and (consp spec) (symbolp (first spec)) (first spec)
               (listp (rest spec)) (evenp (length (rest spec))))
    (measurement-error "~(~A~): ~S is not a ugen spec (ugen-name :param value ...)." who spec))
  (unless (nami:ugen-metadata (first spec))
    (measurement-error "~(~A~): no ugen named ~S." who (first spec)))
  (let ((simd t)
        (object (nami::find-ugen (first spec)))
        (literals '()))
    (values (first spec)
            (loop for (key value) on (rest spec) by #'cddr
                  if (eq key :simd)
                    do (unless (member value '(t nil))
                         (measurement-error "~(~A~): ~S: :simd ~S is not T or NIL." who spec value))
                       (setf simd value)
                  else if (let ((input (named-input object key))) (and input (nami::input-one-of input)))
                    do (setf literals (append literals (list key (literal-value spec object key value literals who))))
                  else
                    do (unless (and (symbolp key) key (realp value))
                         (measurement-error "~(~A~): ~S: ~S ~S is not a parameter name and a number."
                                            who spec key value))
                    and append (list key (spec-double value)))
            simd
            literals)))

(defun literal-value (spec ugen key value given who)
  "VALUE as the literal input that KEY names of the UGEN object has it in its
:one-of. A MEASUREMENT-ERROR when it is not there or KEY is in the plist GIVEN."
  (let ((input (named-input ugen key)))
    (when (loop for (k) on given by #'cddr thereis (string= k key))
      (measurement-error "~(~A~): ~S gives ~S twice." who spec key))
    (multiple-value-bind (known found) (nami::one-of-value input value)
      (unless found
        (measurement-error "~(~A~): ~S: ~S takes one of ~A, not ~S."
                           who spec key (nami::literal-values-text input) value))
      known)))

(defun parse-ugen-spec (spec who)
  "(ugen-name . param-plist) -> (values ugen-name plist simd literals), by
UGEN-SPEC."
  (ugen-spec spec who))

(defun call-with-ugen-run (spec sample-rate frames input-fn who fn &key (seed 0))
  "Runs SPEC's test wrapper at SAMPLE-RATE for FRAMES frames, input channel
I reading (FUNCALL INPUT-FN I), and calls FN with (values output elapsed-ns)
of RUN-SYNTHDEF's channel 0. SEED is the node's random seed."
  (multiple-value-bind (ugen args simd literals) (parse-ugen-spec spec who)
    (unless (typep frames '(integer 1))
      (measurement-error "~(~A~): ~S frames: at least 1 is needed." who frames))
    (let* ((sr (positive-rate sample-rate who))
           (lib (open-ugen-wrapper ugen *block-size* sr :simd simd :literals literals)))
      (unwind-protect
           (let ((num-in (synthdef-info-num-in (library-default-info lib))))
             (multiple-value-bind (outs elapsed)
                 (run-synthdef lib :frames frames :args (wide-args ugen args 1) :seed seed
                                   :inputs (loop for i below num-in collect (funcall input-fn i)))
               (funcall fn (first outs) elapsed)))
        (close-synthdef-library lib)))))

(defun ugen-output (ugen-spec frames &key (sample-rate *sample-rate*) inputs (seed 0))
  "Channel 0 of UGEN-SPEC's test wrapper run for FRAMES frames at
SAMPLE-RATE. INPUTS gives the audio inputs in order (missing ones are
silence). UGEN-SPEC is (ugen-name . param-plist), e.g. (saw :freq 440).
SEED, an (unsigned-byte 64), is the node's random seed, as RUN-SYNTHDEF's.
Returns a (simple-array double-float (FRAMES)).

Examples:
(ugen-output '(sin-osc :freq 12000) 4)
=> #(0.0d0 1.0d0 1.2246467991473532d-16 -1.0d0)
(ugen-output '(white-noise) 3 :seed 1)
=> #(0.40584366631770097d0 0.04087323987771385d0 0.148211400039445d0)"
  (check-type seed (unsigned-byte 64))
  (call-with-ugen-run ugen-spec sample-rate frames
                      (lambda (i) (or (nth i inputs) (silence frames)))
                      'ugen-output
                      (lambda (out elapsed) (declare (ignore elapsed)) out)
                      :seed seed))

(defun impulse-response (ugen-spec &key (sample-rate *sample-rate*) (n 65536))
  "The first N samples of UGEN-SPEC's output with a unit impulse at sample 0
on its first audio input (any others silent). UGEN-SPEC is (ugen-name .
param-plist), e.g. (lpf :freq 1000 :q 0.707). Returns a
(simple-array double-float (N)).

Examples:
(length (impulse-response '(onepole :freq 1000) :n 64))
=> 64
(measured-latency (impulse-response '(onepole :freq 1000) :n 64) (impulse 64))
=> 0"
  (ugen-output ugen-spec n :sample-rate sample-rate :inputs (list (impulse n))))

;;; Frequency response

(defstruct (response (:constructor %make-response))
  "A measured frequency response: the impulse response and its spectrum
(magnitude in dB and unwrapped phase in radians, per bin of an FFT-SIZE
transform at SAMPLE-RATE). INFO is a plist: :N :FFT-SIZE :PADDED :SAMPLE-RATE.
MEASURE-RESPONSE makes one; RESPONSE-IMPULSE-RESPONSE, -SAMPLE-RATE,
-FFT-SIZE, -MAGNITUDE-DB, -PHASE and -INFO read it.

Examples:
(typep (measure-response '(lpf :freq 1000 :q 0.707) :n 8192) 'response)
=> T"
  (impulse-response nil :type dvec :read-only t)
  (sample-rate 0d0 :type double-float :read-only t)
  (fft-size 0 :type fixnum :read-only t)
  (magnitude-db nil :type dvec :read-only t)
  (phase nil :type dvec :read-only t)
  (info '() :type list :read-only t))

(setf (documentation 'response-impulse-response 'function)
      "Returns the measured impulse response of the RESPONSE R, a
(simple-array double-float (n)).

Examples:
(length (response-impulse-response (measure-response '(lpf :freq 1000 :q 0.707) :n 8192)))
=> 8192"
      (documentation 'response-sample-rate 'function)
      "Returns the sample rate of the RESPONSE R, a double-float.

Examples:
(response-sample-rate (measure-response '(lpf :freq 1000 :q 0.707) :n 8192))
=> 48000.0d0"
      (documentation 'response-fft-size 'function)
      "Returns the FFT size of the RESPONSE R: the impulse response's length
rounded up to a power of two.

Examples:
(response-fft-size (measure-response '(lpf :freq 1000 :q 0.707) :n 6000))
=> 8192"
      (documentation 'response-magnitude-db 'function)
      "Returns the magnitude of the RESPONSE R in dB, one double-float per bin
from DC to Nyquist (FFT-SIZE/2 + 1 of them).

Examples:
(length (response-magnitude-db (measure-response '(lpf :freq 1000 :q 0.707) :n 8192)))
=> 4097"
      (documentation 'response-phase 'function)
      "Returns the unwrapped phase of the RESPONSE R in radians, one
double-float per bin from DC to Nyquist.

Examples:
(aref (response-phase (measure-response '(lpf :freq 1000 :q 0.707) :n 8192)) 0)
=> 0.0d0"
      (documentation 'response-info 'function)
      "Returns the plist (:N n :FFT-SIZE size :PADDED padded :SAMPLE-RATE sr)
of the RESPONSE R.

Examples:
(response-info (measure-response '(lpf :freq 1000 :q 0.707) :n 8192))
=> (:N 8192 :FFT-SIZE 8192 :PADDED NIL :SAMPLE-RATE 48000)")

(defun unwrap-phase (re im)
  (let* ((n (length re))
         (phase (make-array n :element-type 'double-float))
         (offset 0d0)
         (previous 0d0))
    (dotimes (k n phase)
      (let ((p (atan (aref im k) (aref re k))))
        (when (plusp k)
          (let ((step (- p previous)))
            (cond ((> step pi) (decf offset (* 2 pi)))
                  ((< step (- pi)) (incf offset (* 2 pi))))))
        (setf previous p
              (aref phase k) (+ p offset))))))

(defun measure-response (ugen-spec &key (sample-rate *sample-rate*) (n 65536))
  "The frequency response of UGEN-SPEC (see IMPULSE-RESPONSE) from its first
N samples, zero-padded to the next power of two. Returns a RESPONSE; query it
with MAGNITUDE-AT, PHASE-AT and GROUP-DELAY-AT. Signals MEASUREMENT-ERROR
for N below 2.

Examples:
(format nil \"~,2F\" (magnitude-at (measure-response '(lpf :freq 1000 :q 0.707) :n 8192) 1000))
=> \"-3.01\""
  (unless (typep n '(integer 2))
    (measurement-error "measure-response: n = ~S: at least 2 samples are needed." n))
  (response-of (impulse-response ugen-spec :sample-rate sample-rate :n n) sample-rate))

(defun response-of (ir sample-rate)
  "The RESPONSE of the impulse response IR (at least 2 samples)."
  (let* ((n (length ir))
         (size (next-power-of-two n))
         (padded (/= size n))
         (x (make-array size :element-type 'double-float :initial-element 0d0)))
    (replace x ir)
    (multiple-value-bind (re im) (fft-real x)
      (let ((mag (make-array (length re) :element-type 'double-float)))
        (dotimes (k (length re))
          (setf (aref mag k) (power-db (+ (expt (aref re k) 2) (expt (aref im k) 2)))))
        (%make-response :impulse-response ir :sample-rate (float sample-rate 1d0)
                        :fft-size size :magnitude-db mag :phase (unwrap-phase re im)
                        :info (list :n n :fft-size size :padded padded
                                    :sample-rate sample-rate))))))

(defun response-bin (r hz who)
  "HZ as a fractional bin of R; signals unless 0 <= HZ <= Nyquist."
  (let ((nyquist (/ (response-sample-rate r) 2)))
    (unless (and (realp hz) (<= 0 hz nyquist))
      (measurement-error "~(~A~): ~S Hz is outside 0 to ~F Hz (Nyquist)." who hz nyquist))
    (/ (* (float hz 1d0) (response-fft-size r)) (response-sample-rate r))))

(defun interpolate-bins (fn bin last)
  "FN (of a bin index) linearly interpolated at fractional BIN."
  (multiple-value-bind (k frac) (floor bin)
    (let ((k (min k last)))
      (if (or (zerop frac) (= k last))
          (funcall fn k)
          (+ (* (- 1 frac) (funcall fn k)) (* frac (funcall fn (1+ k))))))))

(defun magnitude-at (r hz)
  "Returns the magnitude of response R at HZ, in dB, interpolated linearly in
dB between bins. HZ outside 0 to Nyquist signals MEASUREMENT-ERROR.

Examples:
(let ((r (measure-response '(lpf :freq 1000 :q 0.707) :n 8192)))
  (list (format nil \"~,2F\" (magnitude-at r 1000))
        (format nil \"~,2F\" (magnitude-at r 0))))
=> (\"-3.01\" \"0.00\")"
  (let ((mag (response-magnitude-db r)))
    (interpolate-bins (lambda (k) (aref mag k)) (response-bin r hz 'magnitude-at)
                      (1- (length mag)))))

(defun phase-at (r hz)
  "Returns the unwrapped phase of response R at HZ, in radians, interpolated
linearly between bins. HZ outside 0 to Nyquist signals MEASUREMENT-ERROR.

Examples:
(format nil \"~,3F\" (phase-at (measure-response '(lpf :freq 1000 :q 0.707) :n 8192) 1000))
=> \"-1.571\""
  (let ((phase (response-phase r)))
    (interpolate-bins (lambda (k) (aref phase k)) (response-bin r hz 'phase-at)
                      (1- (length phase)))))

(defun group-delay-at (r hz)
  "The group delay of response R at HZ in samples: -dphi/domega by central
difference of the unwrapped phase, interpolated linearly between bins. At DC
and Nyquist the phase's symmetry makes the central difference one-sided.
HZ outside 0 to Nyquist signals MEASUREMENT-ERROR.

Examples:
(format nil \"~,2F\" (group-delay-at (measure-response '(lpf :freq 1000 :q 0.707) :n 8192) 100))
=> \"10.90\""
  (let* ((phase (response-phase r))
         (last (1- (length phase)))
         (domega (/ (* 2 pi) (response-fft-size r))))
    (flet ((delay (k)
             (let ((lo (max 0 (1- k))) (hi (min last (1+ k))))
               (- (/ (- (aref phase hi) (aref phase lo)) (* (- hi lo) domega))))))
      (interpolate-bins #'delay (response-bin r hz 'group-delay-at) last))))

;;; Distortion and aliasing. THD sums harmonic energy in a Blackman-Harris
;;; spectrum: the window covers the last 2^k samples, k the largest that
;;; fits; it must cover at least 8 periods of f0, so that the +-3-bin regions
;;; around harmonics never overlap. A signal of 4 to 8 periods is used whole
;;; and zero-padded (:PADDED T): the window's main lobe is then wider than 3
;;; bins, so results are approximate. THD+N and alias energy are residuals of
;;; a least-squares harmonic fit (FIT-HARMONIC-MODEL), which a windowed
;;; spectrum cannot match between bins: the main lobe's edge (about -64 dB)
;;; falls outside +-3 bins. The window gives only their starting frequency.
;;; Fewer than 4 periods signals MEASUREMENT-ERROR throughout.

(defparameter +harmonic-half-width+ 3
  "Bins either side of a harmonic counted as that harmonic.")

(defun analysis-spectrum (signal sr f0 who)
  "(values power-spectrum fft-size padded sr) of SIGNAL for a fundamental F0."
  (let* ((x (signal-vector signal who))
         (sr (positive-rate sr who))
         (len (length x)))
    (unless (and (realp f0) (< 0 f0 (/ sr 2)))
      (measurement-error "~(~A~): f0 = ~S Hz is not between 0 and ~F Hz (Nyquist)." who f0 (/ sr 2)))
    (let* ((period (/ sr f0))
           (minimum (ceiling (* 4 period)))
           (wanted (ceiling (* 8 period))))
      (when (< len minimum)
        (measurement-error "~(~A~): ~D samples is too short: at least ~D are needed (4 periods of ~F Hz at ~F Hz)."
                           who len minimum f0 sr))
      (let ((largest (ash 1 (1- (integer-length len)))))
        (multiple-value-bind (size start count padded)
            (if (>= largest (max wanted 2))
                (values largest (- len largest) largest nil)
                (values (next-power-of-two (max len wanted)) 0 len t))
          (let ((w (window :blackman-harris count))
                (buffer (make-array size :element-type 'double-float :initial-element 0d0)))
            (dotimes (i count)
              (setf (aref buffer i) (* (aref w i) (aref x (+ start i)))))
            (multiple-value-bind (re im) (fft-real buffer)
              (values (power-spectrum re im) size padded sr))))))))

(defun harmonic-bin (h f0 size sr)
  (round (* h f0 size) sr))

(defun region-energy (power center)
  (loop for k from (max 0 (- center +harmonic-half-width+))
          to (min (1- (length power)) (+ center +harmonic-half-width+))
        sum (aref power k) of-type double-float))

(defun thd (signal sr f0 &key (harmonics 10))
  "Total harmonic distortion of SIGNAL (fundamental F0 Hz, sample rate SR), in
dB relative to the fundamental: the energy of harmonics 2 to HARMONICS below
Nyquist, each summed over +-3 bins. Returns (values dB info), info a plist
:FFT-SIZE :PADDED.

Examples:
(let ((x (map 'vector #'+ (bin-sine 4096 64) (bin-sine 4096 128 :amp 1/100))))
  (format nil \"~,2F\" (thd x 48000 750)))
=> \"-40.00\""
  (multiple-value-bind (power size padded sr) (analysis-spectrum signal sr f0 'thd)
    (let ((fundamental (region-energy power (harmonic-bin 1 f0 size sr)))
          (distortion (loop for h from 2 to harmonics
                            while (< (* h f0) (/ sr 2))
                            sum (region-energy power (harmonic-bin h f0 size sr)))))
      (values (power-db (/ distortion (max fundamental 1d-300)))
              (list :fft-size size :padded padded)))))

(defun fft-peak-frequency (signal sr f0 who)
  "F0 refined to the parabolic-interpolated (in dB) peak of SIGNAL's
Blackman-Harris spectrum within +-3 bins of F0's bin."
  (multiple-value-bind (power size padded sr) (analysis-spectrum signal sr f0 who)
    (declare (ignore padded))
    (let* ((db (map 'dvec #'power-db power))
           (c (harmonic-bin 1 f0 size sr))
           (k (loop with best = (max 1 (- c 3))
                    for j from (max 1 (- c 3)) to (min (- (length db) 2) (+ c 3))
                    when (> (aref db j) (aref db best)) do (setf best j)
                    finally (return best))))
      (/ (* (+ k (parabolic-peak db k)) sr) size))))

(defun solve-normal-equations (gram rhs m who)
  "Solves GRAM x = RHS (M x M, symmetric positive definite, upper triangle
used) by Cholesky after scaling every column to unit norm; returns x."
  (declare (type dvec gram rhs) (type fixnum m))
  (let ((scale (make-array m :element-type 'double-float))
        (l (make-array (* m m) :element-type 'double-float :initial-element 0d0))
        (y (make-array m :element-type 'double-float)))
    (dotimes (i m)
      (let ((d (aref gram (+ (* i m) i))))
        (unless (plusp d)
          (measurement-error "~(~A~): the harmonic basis is degenerate (column ~D is zero)." who i))
        (setf (aref scale i) (/ 1d0 (sqrt d)))))
    ;; Cholesky of S G S, lower triangle in L.
    (dotimes (j m)
      (let ((sum (- (* (aref gram (+ (* j m) j)) (aref scale j) (aref scale j))
                    (loop for k below j sum (expt (aref l (+ (* j m) k)) 2) of-type double-float))))
        (unless (> sum 1d-12)
          (measurement-error "~(~A~): the harmonic fit is ill-conditioned (pivot ~A at column ~D)." who sum j))
        (setf (aref l (+ (* j m) j)) (sqrt sum))
        (loop for i from (1+ j) below m
              do (setf (aref l (+ (* i m) j))
                       (/ (- (* (aref gram (+ (* j m) i)) (aref scale i) (aref scale j))
                             (loop for k below j
                                   sum (* (aref l (+ (* i m) k)) (aref l (+ (* j m) k)))
                                   of-type double-float))
                          (aref l (+ (* j m) j)))))))
    ;; L y = S rhs; L^T z = y; x = S z.
    (dotimes (i m)
      (setf (aref y i) (/ (- (* (aref scale i) (aref rhs i))
                             (loop for k below i sum (* (aref l (+ (* i m) k)) (aref y k))
                                   of-type double-float))
                          (aref l (+ (* i m) i)))))
    (loop for i downfrom (1- m) to 0
          do (setf (aref y i) (/ (- (aref y i)
                                    (loop for k from (1+ i) below m
                                          sum (* (aref l (+ (* k m) i)) (aref y k))
                                          of-type double-float))
                                 (aref l (+ (* i m) i)))))
    (dotimes (i m y)
      (setf (aref y i) (* (aref y i) (aref scale i))))))

(defun fill-harmonic-row (row tc omega harmonics previous)
  "ROW := [1, cos w t, sin w t, ..., cos K w t, sin K w t] at centred time TC,
and with PREVIOUS coefficients (of that layout) a last column d/dw of the
PREVIOUS model."
  (declare (type dvec row) (type double-float tc omega) (type fixnum harmonics)
           (optimize speed))
  (let* ((theta (* omega tc))
         (c1 (cos theta)) (s1 (sin theta))
         (c 1d0) (s 0d0) (d 0d0))
    (declare (type double-float theta c1 s1 c s d))
    (setf (aref row 0) 1d0)
    (loop for k of-type fixnum from 1 to harmonics
          do (psetf c (- (* c c1) (* s s1))
                    s (+ (* s c1) (* c s1)))
             (setf (aref row (- (* 2 k) 1)) c
                   (aref row (* 2 k)) s)
             (when previous
               (let ((a (aref (the dvec previous) (- (* 2 k) 1)))
                     (b (aref (the dvec previous) (* 2 k))))
                 (incf d (* k tc (- (* b c) (* a s)))))))
    (when previous
      (setf (aref row (1+ (* 2 harmonics))) d))
    row))

;;; The design of the harmonic fit: at centred times tc = t - (n-1)/2,
;;; t = 0 .. n-1, the columns 1, cos k w tc, sin k w tc (k = 1 .. K) and, when
;;; refining f0, d(tc) = sum_k k tc (b_k cos k w tc - a_k sin k w tc), the
;;; derivative with respect to w of the previous model (a_k, b_k its cos and
;;; sin coefficients). Every Gram entry is a sum over the symmetric tc of a
;;; product of these, which reduces by product-to-sum to three closed forms
;;; in alpha = s w (s an integer from 0 to 2K), with x = alpha/2:
;;;   D(alpha) = sum cos(alpha tc)       = sin(n x) / sin(x)         (Dirichlet)
;;;   T(alpha) = sum tc sin(alpha tc)    = -dD/dalpha
;;;   U(alpha) = sum tc^2 cos(alpha tc)  = -d2D/dalpha2
;;; (sums of odd functions of tc vanish). So the Gram matrix costs O(K^2)
;;; instead of O(n K^2); the projections X^T A cost O(n K).

(defun dirichlet-sums (s omega n)
  "(values D T U) at alpha = S OMEGA over N centred samples (see above).
S = 0 is the exact limit; 0 < S OMEGA < 2 pi otherwise."
  (declare (type fixnum s n) (type double-float omega))
  (if (zerop s)
      (values (float n 1d0) 0d0 (/ (* n (- (* (float n 1d0) n) 1)) 12d0))
      (let* ((x (/ (* s omega) 2))
             (sx (sin x)) (cx (cos x))
             (snx (sin (* n x))) (cnx (cos (* n x)))
             (f (/ snx sx))
             (f1 (/ (- (* n cnx sx) (* snx cx)) (* sx sx)))   ; df/dx
             (f2 (- (* (- 1 (* (float n 1d0) n)) f) (/ (* 2 cx f1) sx)))) ; d2f/dx2
        (values f (* -0.5d0 f1) (* -0.25d0 f2)))))

(defun harmonic-gram (n omega harmonics previous)
  "The Gram matrix (M x M, row-major, full) of the harmonic design (see
above) over N samples, by the closed forms of DIRICHLET-SUMS: O(HARMONICS^2)."
  (declare (type fixnum n harmonics) (type double-float omega))
  (let* ((m (+ 1 (* 2 harmonics) (if previous 1 0)))
         (gram (make-array (* m m) :element-type 'double-float :initial-element 0d0))
         (top (* 2 harmonics))
         (dd (make-array (1+ top) :element-type 'double-float))
         (tt (make-array (1+ top) :element-type 'double-float))
         (uu (make-array (1+ top) :element-type 'double-float)))
    (dotimes (s (1+ top))
      (multiple-value-bind (d tsum u) (dirichlet-sums s omega n)
        (setf (aref dd s) d (aref tt s) tsum (aref uu s) u)))
    (labels ((ci (k) (- (* 2 k) 1))
             (si (k) (* 2 k))
             (put (i j v) (setf (aref gram (+ (* i m) j)) v
                                (aref gram (+ (* j m) i)) v))
             (tsigned (s) (if (minusp s) (- (aref tt (- s))) (aref tt s))))
      (put 0 0 (float n 1d0))
      (loop for k from 1 to harmonics
            do (put 0 (ci k) (aref dd k))
               (loop for j from 1 to k
                     do (let ((minus (aref dd (- k j))) (plus (aref dd (+ k j))))
                          (put (ci j) (ci k) (* 0.5d0 (+ minus plus)))
                          (put (si j) (si k) (* 0.5d0 (- minus plus))))))
      (when previous
        (let ((dcol (1- m)))
          (flet ((a (k) (aref previous (ci k)))
                 (b (k) (aref previous (si k))))
            (put 0 dcol (- (loop for k from 1 to harmonics
                                 sum (* k (a k) (aref tt k)) of-type double-float)))
            (loop for j from 1 to harmonics
                  do (put (ci j) dcol
                          (- (loop for k from 1 to harmonics
                                   sum (* k (a k) 0.5d0 (+ (aref tt (+ k j)) (tsigned (- k j))))
                                   of-type double-float)))
                     (put (si j) dcol
                          (loop for k from 1 to harmonics
                                sum (* k (b k) 0.5d0 (+ (aref tt (+ j k)) (tsigned (- j k))))
                                of-type double-float)))
            (put dcol dcol
                 (loop for k from 1 to harmonics
                       sum (loop for l from 1 to harmonics
                                 sum (let ((minus (aref uu (abs (- k l)))) (plus (aref uu (+ k l))))
                                       (* k l 0.5d0
                                          (+ (* (b k) (b l) (+ minus plus))
                                             (* (a k) (a l) (- minus plus)))))
                                 of-type double-float)
                       of-type double-float))))))
    gram))

(defun harmonic-gram-direct (n omega harmonics previous)
  "HARMONIC-GRAM by summing the products of the design's rows over the N
samples, O(n HARMONICS^2): the check on the closed forms."
  (let* ((m (+ 1 (* 2 harmonics) (if previous 1 0)))
         (centre (/ (1- n) 2d0))
         (row (make-array m :element-type 'double-float))
         (gram (make-array (* m m) :element-type 'double-float :initial-element 0d0)))
    (dotimes (tt n)
      (fill-harmonic-row row (- tt centre) omega harmonics previous)
      (dotimes (i m)
        (dotimes (j m)
          (incf (aref gram (+ (* i m) j)) (* (aref row i) (aref row j))))))
    gram))

(defun harmonic-fit (x omega harmonics previous who)
  "Least-squares coefficients of DC and HARMONICS cos/sin pairs at OMEGA
(radians per sample, time centred on the window) for X; with PREVIOUS, one
more coefficient, the linearised frequency correction dw. The Gram matrix is
HARMONIC-GRAM's closed form; the projections are summed over X."
  (declare (type dvec x) (type double-float omega) (type fixnum harmonics))
  (let* ((n (length x))
         (m (+ 1 (* 2 harmonics) (if previous 1 0)))
         (centre (/ (1- n) 2d0))
         (row (make-array m :element-type 'double-float))
         (rhs (make-array m :element-type 'double-float :initial-element 0d0)))
    (declare (type fixnum n m) (type dvec row rhs))
    (dotimes (tt n)
      (fill-harmonic-row row (- tt centre) omega harmonics previous)
      (let ((v (aref x tt)))
        (dotimes (i m)
          (incf (aref rhs i) (* (aref row i) v)))))
    (solve-normal-equations (harmonic-gram n omega harmonics previous) rhs m who)))

(defparameter +fit-max-iterations+ 50)

(defparameter +fit-max-deviation-bins+ 3
  "How far, in bins of the analysis length (sr/N), the fitted f0 may end up
from the requested one before the fit signals MEASUREMENT-ERROR.")

(defun fittable-harmonics (f sr n)
  "The number of harmonics k f of F that lie more than one bin (SR/N) below
Nyquist. Harmonics closer to Nyquist (one exactly at it, when SR/(2F) is an
integer) are left out of the fit: there the cos and sin columns are nearly
parallel to (-1)^t and to nothing, so the fit is degenerate."
  (loop for k from 1 while (< (* k f) (- (/ sr 2) (/ sr n))) finally (return (1- k))))

(defun fit-harmonic-model (x sr f0 harmonics who)
  "Least-squares fit to X of DC and HARMONICS cos/sin pairs (NIL: every
harmonic of f0 more than one bin, sr/N, below Nyquist; see
FITTABLE-HARMONICS) with f0 refined, IEEE 1057 four-parameter style. F0
starts at the parabolic-interpolated Blackman-Harris FFT peak near F0 (this
also checks the 4-period minimum); then each iteration fits the model
together with a linearised frequency term (the derivative of the previous
fit's harmonic model with respect to omega) and moves omega by its
coefficient, until the phase drift of the correction over the window is
under 1e-10 rad. With HARMONICS NIL the harmonic count is recounted at every
refined f0 (so a starting estimate just below a round f0 and a fitted one
just above choose the same rule). Time is centred on the window; the Gram
matrix is in closed form (HARMONIC-GRAM), so a fit costs O(N K) for the
projections plus O(K^2) for the Gram matrix and O(K^3) for the solution;
the normal equations are solved by Cholesky on unit-norm columns.

Returns (values residual-energy fundamental-energy fitted-f0 harmonics
iterations), the energies summed over X's samples. Signals
MEASUREMENT-ERROR if the fit does not converge, if no harmonic fits below
Nyquist, if a given HARMONICS puts a harmonic at Nyquist, or if f0 ends more
than 3 bins (of sr/N) from F0."
  (let* ((n (length x))
         (start (fft-peak-frequency x sr f0 who))
         (auto (null harmonics))
         (harmonics (or harmonics (fittable-harmonics start sr n)))
         (omega (/ (* 2 pi start) sr))
         (iterations 0))
    (when (< harmonics 1)
      (measurement-error "~(~A~): f0 ~F Hz is within one bin (~F Hz) of Nyquist; no harmonic can be fitted."
                         who start (/ sr n)))
    (let ((coefs (harmonic-fit x omega harmonics nil who)))
      (loop
        (when (>= iterations +fit-max-iterations+)
          (measurement-error "~(~A~): the frequency fit did not converge in ~D iterations (at ~F Hz)."
                             who iterations (/ (* omega sr) (* 2 pi))))
        (incf iterations)
        (let* ((extended (harmonic-fit x omega harmonics coefs who))
               (dw (aref extended (1- (length extended))))
               (recounted nil))
          (incf omega dw)
          (if auto
              (let ((k (fittable-harmonics (/ (* omega sr) (* 2 pi)) sr n)))
                (when (< k 1)
                  (measurement-error "~(~A~): the fitted frequency ~F Hz is within one bin of Nyquist."
                                     who (/ (* omega sr) (* 2 pi))))
                (unless (= k harmonics)
                  (setf harmonics k recounted t)))
              (when (>= (* harmonics omega) pi)
                (measurement-error "~(~A~): the fitted frequency ~F Hz puts harmonic ~D at Nyquist."
                                   who (/ (* omega sr) (* 2 pi)) harmonics)))
          (setf coefs (harmonic-fit x omega harmonics nil who))
          (when (and (not recounted) (< (abs (* dw n)) 1d-10)) (return))))
      (let ((fitted (/ (* omega sr) (* 2 pi))))
        (when (> (abs (- fitted f0)) (* +fit-max-deviation-bins+ (/ sr n)))
          (measurement-error "~(~A~): the signal's fundamental fits at ~,4F Hz, more than ~D bins (~,4F Hz) from the requested ~F Hz."
                             who fitted +fit-max-deviation-bins+ (* +fit-max-deviation-bins+ (/ sr n)) f0))
        (let ((row (make-array (length coefs) :element-type 'double-float))
              (centre (/ (1- n) 2d0))
              (residual 0d0)
              (fundamental 0d0))
          (dotimes (tt n)
            (fill-harmonic-row row (- tt centre) omega harmonics nil)
            (let ((e (- (aref x tt) (loop for i below (length coefs)
                                          sum (* (aref coefs i) (aref row i)) of-type double-float)))
                  (f (+ (* (aref coefs 1) (aref row 1)) (* (aref coefs 2) (aref row 2)))))
              (incf residual (* e e))
              (incf fundamental (* f f))))
          (values residual fundamental fitted harmonics iterations))))))

;;; The energy that ALIAS-ENERGY and SWEEP-ALIAS-ENERGY divide by.

(defun energy-without-offset (x what who)
  "The energy of X less its mean (its offset). WHAT names X in the errors: X is
silent, or nothing but an offset. The differences from X's first sample are
taken first, and their mean from them, so that a large offset costs no more
than the rounding X already has: the difference of X's energy and the mean's
would lose as many digits as the offset's energy has over the rest.

X is nothing but an offset when what varies is, in RMS, at most
DOUBLE-FLOAT-EPSILON times 2, 2^-52, of the offset. That is one unit in the last
place of the offset, or less: no more than the rounding of a constant output,
and nothing can be measured in it."
  (declare (type dvec x))
  (let ((n (length x)))
    (if (zerop n)
        0d0
        (let* ((first (aref x 0))
               (mean (/ (loop for v across x sum (- v first) of-type double-float) n))
               (energy (loop for v across x sum (expt (- v first mean) 2) of-type double-float))
               (offset (+ first mean)))
          (when (zerop (loop for v across x sum (* v v) of-type double-float))
            (measurement-error "~(~A~): ~A is silent." who what))
          (when (<= (sqrt (/ energy n)) (* (scale-float 1d0 -52) (abs offset)))
            (measurement-error "~(~A~): ~A is nothing but an offset, ~A: what varies is no more than its rounding."
                               who what offset))
          energy))))

(defun alias-energy (signal sr f0)
  "The energy of SIGNAL that is neither DC nor harmonic of F0, in dB relative
to SIGNAL's total energy without its DC offset (the energy of SIGNAL less its
mean), so an offset does not change the reading.

Method: FIT-HARMONIC-MODEL with every harmonic k f0 below Nyquist, a
least-squares harmonic fit in the style of IEEE 1057's four-parameter sine
fit over the whole signal (harmonics within one bin, sr/N, of Nyquist are
left out, so energy there counts as alias energy), with f0 refined (from the parabolic-interpolated
FFT peak, then by a linearised frequency term until it converges). The fitted
DC and harmonics are subtracted; the residual's energy over that total is the
result. So an oscillator slightly off F0 is not counted as aliasing; anything
between harmonics is. Fewer than 4 periods of F0, a fit that does not
converge, or a fitted f0 more than 3 bins from F0 signals MEASUREMENT-ERROR; so
does a SIGNAL that is silent or nothing but an offset. With an offset about 1e6
times the rest of SIGNAL the fit does not converge.

Returns (values dB info), info a plist :F0 (the fitted frequency in Hz)
:HARMONICS :ITERATIONS :SAMPLES. For a fundamental that sweeps, see
SWEEP-ALIAS-ENERGY.

Examples:
(let ((x (map 'vector #'+ (bin-sine 4096 64) (bin-sine 4096 100 :amp 1/1000))))
  (format nil \"~,2F\" (alias-energy x 48000 750)))
=> \"-60.00\""
  (let* ((x (signal-vector signal 'alias-energy))
         (sr (positive-rate sr 'alias-energy))
         (total (energy-without-offset x "the signal" 'alias-energy)))
    (multiple-value-bind (residual fundamental fitted harmonics iterations)
        (fit-harmonic-model x sr f0 nil 'alias-energy)
      (declare (ignore fundamental))
      (values (power-db (/ residual total))
              (list :f0 fitted :harmonics harmonics :iterations iterations :samples (length x))))))

;;; Alias energy over a sweep. The harmonics of a swept oscillator are not
;;; stationary, so FIT-HARMONIC-MODEL cannot remove them (at the defaults below
;;; f0 rises 48% within a frame). They follow the sweep's own phase instead,
;;; which is known: in each frame, least squares on DC and, for every harmonic
;;; k, the columns L_p(t) cos(2 pi k phase[t]) and L_p(t) sin(2 pi k phase[t]),
;;; p = 0 .. ORDER, L_p the Legendre polynomials over the frame. Harmonic k's
;;; columns are 0 from the sample where k f0 reaches Nyquist, so that what
;;; folds back there is not fitted.
;;;
;;; At 100 Hz and 48 kHz that is 239 harmonics, 1435 columns at order 2. The
;;; Gram matrix comes from sums of L_p L_q cos(2 pi s phase) and sin(...), s up
;;; to twice the highest harmonic (product to sum), so it costs O(frame
;;; harmonics order^2), not O(frame columns^2). f0 only rises, so the harmonics
;;; stop from the highest down: the sums up to the sample where harmonic k
;;; stops are those of its products with every harmonic below it.

(defun sweep-frequencies (from ratio n)
  "The N values f[0] = FROM, f[i+1] = f[i] RATIO, double-floats."
  (let ((f (make-signal n)) (v from))
    (declare (type double-float v ratio) (type dvec f))
    (dotimes (i n f)
      (setf (aref f i) v
            v (* v ratio)))))

(defun sweep-phases (frequencies sr)
  "The running sum of FREQUENCIES / SR in cycles, from 0 at sample 0, wrapped
to [0, 1): what an oscillator that adds freq / sr after each sample holds."
  (declare (type dvec frequencies) (type double-float sr))
  (let* ((n (length frequencies)) (phases (make-signal n)) (phase 0d0))
    (declare (type double-float phase))
    (dotimes (i n phases)
      (setf (aref phases i) phase)
      (incf phase (/ (aref frequencies i) sr))
      (decf phase (ffloor phase)))))

(defun legendre-table (order n)
  "L_0 .. L_ORDER at N points from -1 to 1: a vector of N-vectors."
  (let ((table (make-array (1+ order))))
    (dotimes (p (1+ order) table)
      (let ((l (make-signal n)))
        (dotimes (i n)
          (let ((u (- (/ (* 2d0 i) (max 1 (1- n))) 1d0)))
            (setf (aref l i)
                  (case p
                    (0 1d0)
                    (1 u)
                    (t (/ (- (* (- (* 2 p) 1) u (aref (the dvec (aref table (- p 1))) i))
                             (* (- p 1) (aref (the dvec (aref table (- p 2))) i)))
                          p))))))
        (setf (aref table p) l)))))

(defun harmonic-stops (frequencies start frame sr)
  "A vector whose element k, k from 1 to the harmonics below Nyquist at sample
START, is the number of samples of the frame at START for which k f0 is below
Nyquist. (Element 0 is FRAME.) FREQUENCIES must not fall."
  (declare (type dvec frequencies))
  (let* ((nyquist (/ sr 2))
         (harmonics (loop for k from 1 while (< (* k (aref frequencies start)) nyquist)
                          finally (return (1- k))))
         (stops (make-array (1+ harmonics) :element-type 'fixnum :initial-element frame)))
    (loop with end = 0
          for k from harmonics downto 1
          do (loop while (and (< end frame) (< (* k (aref frequencies (+ start end))) nyquist))
                   do (incf end))
             (setf (aref stops k) end))
    stops))

(defun fill-harmonics (c s phase top)
  "C[k], S[k] := cos, sin of 2 pi k PHASE, k = 0 .. TOP."
  (declare (type dvec c s) (type double-float phase) (type fixnum top) (optimize speed))
  (let* ((theta (* 2 pi phase)) (c1 (cos theta)) (s1 (sin theta)) (a 1d0) (b 0d0))
    (declare (type (double-float 0d0 7d0) theta) (type double-float c1 s1 a b))
    (loop for k of-type fixnum from 0 to top
          do (setf (aref c k) a (aref s k) b)
             (psetf a (- (* a c1) (* b s1))
                    b (+ (* b c1) (* a s1))))))

(defun sweep-gram (phases start stops legendre)
  "The Gram matrix (row-major, lower triangle) of the frame's columns: DC, then
for each harmonic and each order the cos and the sin column."
  (declare (type dvec phases) (type fixnum start) (type (simple-array fixnum (*)) stops)
           (type simple-vector legendre) (optimize speed))
  (let* ((orders (length legendre))
         (harmonics (1- (length stops)))
         (frame (aref stops 0))
         (width (* 2 orders))
         (m (1+ (* harmonics width)))
         (top (* 2 harmonics))
         (gram (make-signal (* m m)))
         (c (make-signal (1+ top)))
         (s (make-signal (1+ top)))
         (cos-sums (make-array (* orders orders)))
         (sin-sums (make-array (* orders orders)))
         (tt 0))
    (declare (type (integer 1 1000) orders) (type (integer 0 100000) harmonics top width)
             (type (integer 0 10000000) m) (type dvec gram c s) (type fixnum frame tt))
    (dotimes (i (* orders orders))
      (setf (aref cos-sums i) (make-signal (1+ top))
            (aref sin-sums i) (make-signal (1+ top))))
    (flet ((advance (end top)
             (declare (type fixnum end top))
             (loop while (< tt end)
                   do (fill-harmonics c s (aref phases (+ start tt)) top)
                      (dotimes (p orders)
                        (loop for q of-type fixnum from p below orders
                              for w of-type double-float = (* (aref (the dvec (aref legendre p)) tt)
                                                              (aref (the dvec (aref legendre q)) tt))
                              for cc of-type dvec = (aref cos-sums (+ (* p orders) q))
                              for ss of-type dvec = (aref sin-sums (+ (* p orders) q))
                              do (loop for i of-type fixnum from 0 to top
                                       do (incf (aref cc i) (* w (aref c i)))
                                          (incf (aref ss i) (* w (aref s i))))))
                      (incf tt))))
      (loop for k of-type fixnum from harmonics downto 1
            do (advance (aref stops k) (* 2 k))
               (dotimes (q orders)
                 (let* ((row (+ 1 (* (- k 1) width) (* 2 q)))
                        (cos-row (* m row))
                        (sin-row (+ cos-row m)))
                   (declare (type fixnum row cos-row sin-row))
                   (setf (aref gram cos-row) (aref (the dvec (aref cos-sums q)) k)
                         (aref gram sin-row) (aref (the dvec (aref sin-sums q)) k))
                   (dotimes (p orders)
                     (let ((cc (aref cos-sums (+ (* (min p q) orders) (max p q))))
                           (ss (aref sin-sums (+ (* (min p q) orders) (max p q)))))
                       (declare (type dvec cc ss))
                       (loop for j of-type fixnum from 1 to k
                             for column of-type fixnum = (+ 1 (* (- j 1) width) (* 2 p))
                             for c- = (aref cc (- k j)) for c+ = (aref cc (+ k j))
                             for s- = (aref ss (- k j)) for s+ = (aref ss (+ k j))
                             do (setf (aref gram (+ cos-row column)) (* 0.5d0 (+ c- c+))
                                      (aref gram (+ cos-row column 1)) (* 0.5d0 (- s+ s-))
                                      (aref gram (+ sin-row column)) (* 0.5d0 (+ s+ s-))
                                      (aref gram (+ sin-row column 1)) (* 0.5d0 (- c- c+))))))))))
    (setf (aref gram 0) (float frame 1d0))
    gram))

(defun row-product (a i j n)
  "The sum of A[I + k] A[J + k] for k below N, in four interleaved sums (a
factorisation is almost all this)."
  (declare (type dvec a) (type (integer 0 100000000) i j n) (optimize speed (safety 0)))
  (let ((s0 0d0) (s1 0d0) (s2 0d0) (s3 0d0) (k 0))
    (declare (type double-float s0 s1 s2 s3) (type (integer 0 100000000) k))
    (loop while (<= (+ k 4) n)
          do (incf s0 (* (aref a (+ i k)) (aref a (+ j k))))
             (incf s1 (* (aref a (+ i k 1)) (aref a (+ j k 1))))
             (incf s2 (* (aref a (+ i k 2)) (aref a (+ j k 2))))
             (incf s3 (* (aref a (+ i k 3)) (aref a (+ j k 3))))
             (incf k 4))
    (loop while (< k n)
          do (incf s0 (* (aref a (+ i k)) (aref a (+ j k))))
             (incf k))
    (+ (+ s0 s1) (+ s2 s3))))

(defun factor-gram (gram m)
  "Replaces GRAM's lower triangle by its Cholesky factor, its columns scaled to
unit norm first, and returns the scales. A column of which all but 1e-5 of the
energy is a combination of those before it is dropped: scale 0. Those are the
ones of harmonics with little of the frame left before Nyquist, which a few
samples cannot tell apart; kept, they make the solution blow up (at orders 3
and 4 with a threshold of 1e-8). Dropping one can only raise the residual."
  (declare (type dvec gram) (type (integer 0 10000000) m) (optimize speed))
  (let ((scale (make-signal m)))
    (declare (type dvec scale))
    (dotimes (i m scale)
      (let ((ri (* i m)) (energy (aref gram (+ (* i m) i))))
        (declare (type fixnum ri))
        (when (> energy 0d0)
          (setf (aref scale i) (/ 1d0 (the (double-float (0d0)) (sqrt energy)))))
        (dotimes (j i)
          (let ((rj (* j m)) (sum (* (aref gram (+ ri j)) (aref scale i) (aref scale j))))
            (declare (type fixnum rj) (type double-float sum))
            (cond ((= (aref scale j) 0d0) (setf (aref gram (+ ri j)) 0d0))
                  (t (setf (aref gram (+ ri j))
                           (/ (- sum (the double-float (row-product gram ri rj j)))
                              (aref gram (+ rj j))))))))
        (let ((pivot (- 1d0 (the double-float (row-product gram ri ri i)))))
          (if (and (> energy 0d0) (> pivot 1d-5))
              (setf (aref gram (+ ri i)) (sqrt pivot))
              (setf (aref scale i) 0d0)))))))

(defun solve-factored (l scale rhs)
  "The solution for RHS of the system FACTOR-GRAM factored into L and SCALE."
  (declare (type dvec l scale rhs) (optimize speed))
  (let* ((m (length scale)) (y (make-signal m)))
    (declare (type (integer 0 10000000) m) (type dvec y))
    (dotimes (i m)
      (unless (= (aref scale i) 0d0)
        (let ((sum (* (aref scale i) (aref rhs i))) (ri (* i m)))
          (declare (type double-float sum) (type fixnum ri))
          (dotimes (k i) (decf sum (* (aref l (+ ri k)) (aref y k))))
          (setf (aref y i) (/ sum (aref l (+ ri i)))))))
    (loop for i of-type fixnum from (1- m) downto 0
          do (if (= (aref scale i) 0d0)
                 (setf (aref y i) 0d0)
                 (let ((ri (* i m)))
                   (declare (type fixnum ri))
                   (setf (aref y i) (/ (aref y i) (aref l (+ ri i))))
                   (dotimes (k i) (decf (aref y k) (* (aref l (+ ri k)) (aref y i)))))))
    (dotimes (i m y)
      (setf (aref y i) (* (aref y i) (aref scale i))))))

(defun sweep-residual (x phases start stops legendre coefs)
  "The frame of X at START less the model COEFS, and the products of that with
every column: (values residual projections)."
  (declare (type dvec x phases coefs) (type fixnum start) (type (simple-array fixnum (*)) stops)
           (type simple-vector legendre) (optimize speed))
  (let* ((orders (length legendre))
         (harmonics (1- (length stops)))
         (frame (aref stops 0))
         (residual (make-signal frame))
         (projections (make-signal (length coefs)))
         (c (make-signal (1+ harmonics)))
         (s (make-signal (1+ harmonics)))
         (active harmonics))
    (declare (type (integer 1 1000) orders) (type (integer 0 100000) harmonics active)
             (type dvec residual projections c s) (type fixnum frame))
    (dotimes (tt frame (values residual projections))
      (loop while (and (plusp active) (<= (aref stops active) tt)) do (decf active))
      (fill-harmonics c s (aref phases (+ start tt)) active)
      (let ((e (- (aref x (+ start tt)) (aref coefs 0))) (i 1))
        (declare (type double-float e) (type fixnum i))
        (loop for k of-type fixnum from 1 to active
              do (dotimes (p orders)
                   (decf e (* (aref (the dvec (aref legendre p)) tt)
                              (+ (* (aref coefs i) (aref c k)) (* (aref coefs (1+ i)) (aref s k)))))
                   (incf i 2)))
        (setf (aref residual tt) e
              i 1)
        (incf (aref projections 0) e)
        (loop for k of-type fixnum from 1 to active
              do (dotimes (p orders)
                   (let ((w (* e (aref (the dvec (aref legendre p)) tt))))
                     (incf (aref projections i) (* w (aref c k)))
                     (incf (aref projections (1+ i)) (* w (aref s k))))
                   (incf i 2)))))))

(defun sweep-frame-residual (x frequencies phases sr start legendre who)
  "What is left of the frame of X at START once DC and the harmonics are
removed: least squares by the normal equations, corrected with the residual's
own projections G until the energy it has above the least possible, G . step, is
nothing beside its own or the frame's. Signals if that does not happen."
  (let* ((frame (length (the dvec (aref legendre 0))))
         (stops (harmonic-stops frequencies start frame sr))
         (m (1+ (* 2 (length legendre) (1- (length stops))))))
    (when (> (* 2 m) frame)
      (measurement-error "~(~A~): at ~,1F Hz ~D harmonics are below Nyquist, ~D unknowns at :order ~D: ~
too many for a frame of ~D samples (at least ~D are needed). Use a longer :frame, a lower :order or a higher :from."
                         who (aref frequencies start) (1- (length stops)) m (1- (length legendre))
                         frame (* 2 m)))
    (let* ((l (sweep-gram phases start stops legendre))
           (scale (factor-gram l m))
           (coefs (make-signal m))
           (energy (loop for i from start below (+ start frame)
                         sum (expt (aref (the dvec x) i) 2) of-type double-float)))
      (loop repeat 8
            do (multiple-value-bind (residual projections)
                   (sweep-residual x phases start stops legendre coefs)
                 (declare (type dvec residual projections))
                 (let ((step (solve-factored l scale projections)))
                   (declare (type dvec step))
                   (when (<= (loop for a across step for b across projections
                                   sum (* a b) of-type double-float)
                             (max (* 1d-20 energy)
                                  (* 1d-6 (loop for v across residual sum (* v v) of-type double-float))))
                     (return-from sweep-frame-residual residual))
                   (dotimes (i m) (incf (aref coefs i) (aref step i))))))
      (measurement-error "~(~A~): the fit of ~D harmonics at :order ~D did not settle at ~,1F Hz. Use a lower :order."
                         who (1- (length stops)) (1- (length legendre)) (aref frequencies start)))))

(defun finite-seconds (key seconds who)
  "SECONDS, the value of the argument KEY, unless it is an infinity or a NaN:
then a MEASUREMENT-ERROR."
  (if (and (floatp seconds)
           (or (sb-ext:float-infinity-p seconds) (sb-ext:float-nan-p seconds)))
      (measurement-error "~(~A~): ~S ~A is not a finite number of seconds." who key seconds)
      seconds))

(defun check-sweep (from to seconds settle order frame hop sr who)
  "Signals unless these describe a sweep that can be measured. Returns (values
from ratio samples settle-samples)."
  (unless (and (realp from) (plusp from))
    (measurement-error "~(~A~): :from ~S is not a positive frequency." who from))
  (unless (and (realp to) (> to from))
    (measurement-error "~(~A~): :to ~S is not a frequency above :from, ~S Hz." who to from))
  (unless (< to (/ sr 2))
    (measurement-error "~(~A~): :to ~S Hz is not below Nyquist, ~F Hz." who to (/ sr 2)))
  (finite-seconds :seconds seconds who)
  (finite-seconds :settle settle who)
  (unless (and (realp seconds) (plusp seconds))
    (measurement-error "~(~A~): :seconds ~S is not a positive number." who seconds))
  (unless (typep order '(integer 0))
    (measurement-error "~(~A~): :order ~S is not an integer of at least 0." who order))
  (unless (typep frame '(integer 2))
    (measurement-error "~(~A~): :frame ~S is not an integer of at least 2." who frame))
  (unless (typep hop `(integer 1 ,frame))
    (measurement-error "~(~A~): :hop ~S is not an integer from 1 to :frame, ~D." who hop frame))
  (unless (typep settle '(or null (real 0)))
    (measurement-error "~(~A~): :settle ~S is not a number of seconds, 0 or more." who settle))
  (let* ((from (spec-double from))
         (samples (round (* (rational (spec-double seconds)) (rational sr))))
         (settle-samples (if settle
                             (round (* (rational (spec-double settle)) (rational sr)))
                             frame))
         (left (max 0 (- samples settle-samples))))
    (when (< samples frame)
      (measurement-error "~(~A~): the sweep has ~D samples: at least ~D, one :frame, are needed."
                         who samples frame))
    (when (< left frame)
      (measurement-error "~(~A~): the sweep has ~D samples, and ~:[the default :settle, one :frame~;:settle ~:*~S~], leaves ~D samples: ~
at least ~D, one :frame, are needed."
                         who samples settle left frame))
    (values from
            (expt (/ (spec-double to) from) (/ 1d0 (* (spec-double seconds) sr)))
            samples settle-samples)))

(defun sweep-alias-energy-of-signal (signal frequencies phases sr &key (order 2) (frame 8192) (hop 2048)
                                                                    (who 'sweep-alias-energy))
  "The energy of SIGNAL that is neither DC nor a harmonic of the sweep, in dB
relative to SIGNAL's total without its offset: see SWEEP-ALIAS-ENERGY. FREQUENCIES and PHASES are
the sweep's (SWEEP-FREQUENCIES, SWEEP-PHASES), as long as SIGNAL. A sample that
several frames cover counts once: the mean of its squared residuals."
  (declare (type dvec signal frequencies phases))
  (let* ((n (length signal))
         (legendre (legendre-table order frame))
         (squares (make-signal n))
         (covers (make-array n :element-type 'fixnum :initial-element 0))
         (total (if (stable-p signal :bound 1d100)
                    (energy-without-offset signal "the output" who)
                    (measurement-error "~(~A~): the output is not finite." who))))
    (flet ((add (start)
             (let ((e (sweep-frame-residual signal frequencies phases sr start legendre who)))
               (declare (type dvec e))
               (dotimes (i frame)
                 (incf (aref squares (+ start i)) (expt (aref e i) 2))
                 (incf (aref covers (+ start i)))))))
      (loop for start from 0 to (- n frame) by hop do (add start))
      ;; The last samples, where aliasing is at its worst.
      (when (plusp (mod (- n frame) hop))
        (add (- n frame))))
    (power-db (/ (loop for e across squares for c across covers sum (/ e c) of-type double-float)
                 total))))

(defun named-input (ugen key)
  "The input of the UGEN object that KEY names, or NIL."
  (and key (symbolp key)
       (find (symbol-name key) (nami::ugen-inputs ugen)
             :key (lambda (i) (symbol-name (nami::input-name i))) :test #'string=)))

(defun check-can-be-swept (input name who)
  "Signals when INPUT, an input of the ugen NAME or NIL, takes an array or is
literal: neither :PARAM nor :INPUT can sweep one."
  (when (and input (or (nami::input-array-max input) (nami::input-one-of input)))
    (measurement-error "~(~A~): :~A of ~A is ~:[an array~;a literal~] input: it cannot be swept."
                       who (nami::input-name input) name (nami::input-one-of input))))

(defun define-sweep-synthdef (ugen param &optional literals)
  "Defines, and returns, the synthdef SWEEP-SYNTHDEF builds: one that calls the
UGEN object, its literal inputs' values those of the plist LITERALS, with its
input PARAM (a list, as UGEN-INPUTS holds it) swept: parameters %SWEEP-FROM and
%SWEEP-RATIO, and the others of UGEN's test wrapper, whose other inputs it has
too. Output 0 is the ugen's first, output 1 the frequencies."
  (let ((params '()) (ranges '()) (args '()) (channel 0)
        (literal-values (nami::ugen-literal-values ugen literals)))
    (loop for input in (nami::ugen-inputs ugen)
          for channels in (nami::ugen-input-channels ugen)
          do (cond ((eq input param) (push '%sweep args))
                   ((nami::input-one-of input) (push (pop literal-values) args))
                   ((nami::input-array-max input)
                    (push (list (nami::input-name input)
                                :type (list 'array :max (nami::input-array-max input)))
                          params)
                    (push (nami::input-name input) args))
                   (t
                    (let ((values
                            (loop for i below channels
                                  collect (if (nami::input-range input)
                                              (let ((name (nami::ugen-test-param-name input 0 1 i channels)))
                                                (push (list name (nami::ugen-input-default input)) params)
                                                (push (nami::ugen-input-param-range ugen input name) ranges)
                                                name)
                                              (prog1 `(%input ,channel) (incf channel))))))
                      (push (if (rest values) `(list ,@values) (first values)) args)))))
    (let ((name (intern (format nil "SWEEP-TEST/~A" (symbol-name (nami::ugen-name ugen))) '#:nami)))
      (bt2:with-recursive-lock-held (nami::*definition-lock*)
        (nami::define-synthdef
         name
         (list* '(%sweep-from 100d0) '(%sweep-ratio 1d0) (nreverse params))
         `((out 0 (let ((%sweep (local-feedback (f :delay 1)
                                       (select (= f 0) %sweep-from (* f %sweep-ratio)))))
                         (list (chan ,(nami::ugen-call-form ugen (nreverse args)) 0) %sweep))))
         :param-ranges ranges :internal t :test-wrapper t)
        (nami::find-synthdef name)))))

(defun sweep-synthdef (ugen param simd &optional literals)
  "Builds DEFINE-SWEEP-SYNTHDEF's synthdef, with BUILD-SYNTHDEF's SIMD. Returns
the library's path and the synthdef's hash, which picks it out of a library of
several."
  (nami:build-synthdef (define-sweep-synthdef ugen param literals) :block-size *block-size* :simd simd))

(defun swept-output (ugen-spec param from ratio frames sr who)
  "Channel 0 of UGEN-SPEC for FRAMES frames with its parameter PARAM swept by
the ramp in SWEEP-SYNTHDEF, and that ramp."
  (multiple-value-bind (name args simd literals) (parse-ugen-spec ugen-spec who)
    (let* ((ugen (nami::find-ugen name))
           (input (named-input ugen param))
           (to (* from (expt ratio frames))))
      (check-can-be-swept input name who)
      (cond ((null input)
             (measurement-error "~(~A~): ~A has no parameter ~S; its inputs are ~{~(~A~)~^ ~}."
                                who name param (mapcar #'nami::input-name (nami::ugen-inputs ugen))))
            ((not (nami::input-range input))
             (measurement-error "~(~A~): ~S of ~A is an audio input, not a parameter: give it as :input."
                                who param name))
            ((/= 1 (or (nami::input-width input) 1))
             (measurement-error "~(~A~): ~S of ~A is ~D channels wide: only one channel can be swept."
                                who param name (nami::input-width input)))
            ((loop for key in args by #'cddr thereis (string= key param))
             (measurement-error "~(~A~): ~S gives ~S a value, but the sweep drives it." who ugen-spec param))
            ((multiple-value-bind (lo hi) (nami:range-at (nami::input-range-form input) sr)
               (when (or (< from lo) (> (/ to ratio) hi))
                 (measurement-error "~(~A~): the sweep leaves the range of ~S of ~A, ~F to ~F."
                                    who param name lo hi)))))
      (let ((lib (multiple-value-bind (path hash) (sweep-synthdef ugen input simd literals)
                   (open-synthdef-library path :sample-rate sr :block-size *block-size* :hash hash))))
        (unwind-protect
             (values-list (run-synthdef lib :frames frames
                                            :args (list* :%sweep-from from :%sweep-ratio ratio
                                                         (wide-args name args 1))))
          (close-synthdef-library lib))))))

(defun processed-sweep (ugen-spec input phases level sr who)
  "Channel 0 of UGEN-SPEC with LEVEL sin(2 pi PHASES) on its audio input INPUT
and silence on the others."
  (let* ((name (parse-ugen-spec ugen-spec who))
         (ugen (nami::find-ugen name))
         (swept (named-input ugen input))
         (n (length phases))
         (sine (make-signal n)))
    (declare (type dvec phases))
    (check-can-be-swept swept name who)
    (cond ((null swept)
           (measurement-error "~(~A~): ~A has no input ~S; its inputs are ~{~(~A~)~^ ~}."
                              who name input (mapcar #'nami::input-name (nami::ugen-inputs ugen))))
          ((nami::input-range swept)
           (measurement-error "~(~A~): ~S of ~A is a parameter, not an audio input: give it as :param."
                              who input name)))
    (dotimes (i n) (setf (aref sine i) (* level (sin (* 2 pi (aref phases i))))))
    (let ((channels (loop for i in (nami::ugen-inputs ugen)
                          for width in (nami::ugen-input-channels ugen)
                          unless (or (nami::input-range i) (nami::input-array-max i) (nami::input-one-of i))
                            append (loop repeat width collect (eq i swept)))))
      (ugen-output ugen-spec n :sample-rate sr
                               :inputs (loop for swept-p in channels
                                             collect (if swept-p sine (silence n)))))))

(defun sweep-alias-energy (ugen-spec &key param input level (from 100) (to 10000)
                                       (seconds 2) (order 2) (frame 8192) (hop 2048)
                                       settle (sample-rate *sample-rate*))
  "The energy of a ugen's output that is neither DC nor a harmonic of its
fundamental, while that sweeps exponentially from FROM to TO Hz over SECONDS,
in dB relative to the output's total energy without its DC offset (the energy
of the output less its mean): its aliasing, if it is otherwise clean. An offset
does not change the reading, except that a very large one raises a clean ugen's
floor by rounding (a sine reads about -108 dB on an offset of 1e9). UGEN-SPEC is (ugen-name . param-plist), as for UGEN-OUTPUT; channel 0 of
the output is measured. The sweep drives one of:
- PARAM (default :FREQ), the parameter that sets an oscillator's fundamental.
  The oscillator must add freq / sample-rate to its phase each sample; the
  phase may start anywhere;
- INPUT, an audio input of a processor such as a waveshaper, which gets a sine
  of amplitude LEVEL (default 1; only with INPUT). Its other audio inputs are
  silent.

The function makes the sweep itself, so the harmonics' phases are known, and
takes no signal. In each FRAME of samples, one every HOP and one at the end,
it fits DC and every harmonic by least squares and subtracts them. Harmonic k
stops at the sample where k times the fundamental reaches Nyquist; what an
oscillator folds back from there is left, and counts. ORDER is the order of the
polynomial in time that each harmonic's amplitude may follow within a frame, so
that a filter's changing gain is not read as aliasing. Every sample after SETTLE
counts once, however many frames cover it. A FRAME near the shortest allowed
reads low, by up to about 3 dB on a naive saw: with so few samples per unknown
the fit takes up some of the aliasing.

The first SETTLE seconds of the output (default: one FRAME, FRAME /
SAMPLE-RATE) count in nothing, so that a filter's start-up from silence is not
read as aliasing. The ugen runs from the start of the sweep all the same, so
what is measured starts above FROM: at 148 Hz for the default sweep. With
SETTLE 0 every sample counts.

The floor. A ugen whose gain or delay changes with frequency does not read as
clean even with no aliasing at all. At the defaults a sine reads about -79 dB
through a mean of two samples, -76 dB through ONEPOLE, -58 dB through LPF and
HPF and -54 dB through BPF (each at 1 kHz and its default q), and a band-limited
saw -61 dB through the mean and -69 dB through a one-pole at 1 kHz. A resonant
filter's floor is much higher: about -8.5 dB for LPF at q 10, -4.2 dB for BPF at
q 20. A reading at or below the floor of a comparable filter means nothing: the
aliasing may be far lower.
For the sines each step of ORDER lowers the floor by 18 dB or more, and for the
three SVF filters half the FRAME does by about 18 dB. The saw's hardly moves
above ORDER 2: the filter rings on after each harmonic stops at Nyquist, and
that is no harmonic.
A saw's harmonics end one after the other at Nyquist, at full strength until they
do, and in a fast sweep their amplitudes move much within a FRAME. So for a
band-limited saw or pulse the defaults read far too high. What a clean saw with
SAW's spectrum reads, swept from 400 Hz to 10 kHz with a HOP of half a FRAME or
less:

  seconds  order  frame  reading
  2        2      8192    -25 dB (the defaults)
  2        3      2048    -71 dB
  2        4      2048    -88 dB
  2        4      1536   -100 dB
  2        5      2048   -106 dB
  4        4      2048   -117 dB

SETTLE hardly matters once it covers SAW's 32 samples of start-up. At order 5 a
FRAME of 2048 allows no sweep from below about 283 Hz.
A delay reads as aliasing unless the ugen declares it as its :latency, which is
allowed for: a sine one sample late reads about -73 dB, 16 samples late about
-15 dB. Aliasing that falls on a harmonic, or that the fit can imitate, is
missed: a naive saw reads 0.02 dB low at ORDER 0 and 0.05 dB low at ORDER 3, and
a steady tone 0.1 dB low at the defaults.

The fit has 2 (ORDER + 1) unknowns per harmonic below Nyquist, and FRAME must
be at least twice their number. The default sweep takes a few seconds, most of
it at the low end: a higher FROM is much faster.

Signals MEASUREMENT-ERROR when both PARAM and INPUT are given, when UGEN-SPEC
gives PARAM a value, for a name the ugen does not have, for a sweep that does
not rise, reaches Nyquist, leaves PARAM's range or has less than one FRAME left
after SETTLE, for a FRAME too short for the harmonics, and for an output that is
silent, nothing but an offset, or not finite.

Examples:
(> (sweep-alias-energy '(lf-saw) :from 1000) (sweep-alias-energy '(sin-osc) :from 1000))
=> T
(handler-case (sweep-alias-energy '(onepole :freq 1000) :input :in :to 24000)
  (measurement-error (c) (princ-to-string c)))
=> \"sweep-alias-energy: :to 24000 Hz is not below Nyquist, 24000.0 Hz.\""
  (let* ((who 'sweep-alias-energy)
         (sr (positive-rate sample-rate who)))
    (when (and param input)
      (measurement-error "~(~A~): both :param ~S and :input ~S are given; the sweep drives one." who param input))
    (when (and level (not input))
      (measurement-error "~(~A~): :level ~S is the amplitude of the sine on :input, and no :input is given." who level))
    (unless (typep level '(or null (real (0))))
      (measurement-error "~(~A~): :level ~S is not a positive number." who level))
    (multiple-value-bind (from ratio samples settle)
        (check-sweep from to seconds settle order frame hop sr who)
      (let* ((latency (nami::ugen-latency (nami::find-ugen (parse-ugen-spec ugen-spec who))))
             ;; Output sample i + LATENCY belongs to sweep sample i.
             (frames (+ samples latency))
             (frequencies (sweep-frequencies from ratio frames))
             (phases (sweep-phases frequencies sr))
             (out (if input
                      (processed-sweep ugen-spec input phases (spec-double (or level 1)) sr who)
                      (multiple-value-bind (out ramp)
                          (swept-output ugen-spec (or param :freq) from ratio frames sr who)
                        (unless (equalp ramp frequencies)
                          (measurement-error "~(~A~): the synthdef's sweep differs from the measurement's." who))
                        out))))
        ;; Also over the samples that do not count.
        (unless (stable-p out :bound 1d100)
          (measurement-error "~(~A~): the output is not finite." who))
        (sweep-alias-energy-of-signal (subseq out (+ latency settle))
                                      (subseq frequencies settle samples) (subseq phases settle samples) sr
                                      :order order :frame frame :hop hop :who who)))))

(defun thd+n (signal sr f0)
  "Total harmonic distortion plus noise of SIGNAL, in dB relative to the
fundamental: what is left after a least-squares fit of DC and the fundamental
(FIT-HARMONIC-MODEL with one harmonic, f0 refined) is subtracted, over the
fitted fundamental's energy. Exact for any f0, on a bin or not. Fewer than 4
periods of F0, a fit that does not converge, or a fitted f0 more than 3 bins
from F0 signals MEASUREMENT-ERROR. Returns (values dB info), info a plist :F0
(fitted, Hz) :ITERATIONS :SAMPLES.

Examples:
(let ((x (map 'vector #'+ (bin-sine 4096 64) (bin-sine 4096 100 :amp 1/1000))))
  (format nil \"~,2F\" (thd+n x 48000 750)))
=> \"-60.00\""
  (let ((x (signal-vector signal 'thd+n))
        (sr (positive-rate sr 'thd+n)))
    (multiple-value-bind (residual fundamental fitted harmonics iterations)
        (fit-harmonic-model x sr f0 1 'thd+n)
      (declare (ignore harmonics))
      (when (zerop fundamental)
        (measurement-error "thd+n: the signal has no component at ~F Hz." f0))
      (values (power-db (/ residual fundamental))
              (list :f0 fitted :iterations iterations :samples (length x))))))

;;; Intermodulation. FIT-HARMONIC-MODEL's least squares, for frequencies that
;;; are not one series: DC, both tones, their harmonics and the products are
;;; fitted at once, so that a tone does not leak into a product 100 dB below it.
;;; Over centred times the products of two columns sum to DIRICHLET-SUMS, and
;;; those of a cosine and a sine to 0.

(defun fit-sines (x omegas who)
  "Least squares on X of DC and a sine at each of OMEGAS, radians per sample,
all different, above 0 and below pi. Returns (values powers residual): the mean
power of each sine, a vector, and that of what is left."
  (declare (type dvec x))
  (let* ((n (length x))
         (omegas (coerce omegas 'dvec))
         (sines (length omegas))
         (m (1+ (* 2 sines)))
         (centre (/ (1- n) 2d0))
         (gram (make-signal (* m m)))
         (row (make-signal m 1d0))
         (rhs (make-signal m))
         (powers (make-signal sines))
         (residual 0d0))
    (declare (type dvec omegas gram row rhs powers) (type fixnum n m sines)
             (type double-float centre residual))
    (labels ((sum (alpha) (values (dirichlet-sums (if (zerop alpha) 0 1) alpha n)))
             (put (i j v) (setf (aref gram (+ (* i m) j)) v))
             (fill-row (i)
               (declare (type fixnum i))
               (dotimes (k sines)
                 (let ((theta (* (aref omegas k) (- i centre))))
                   (setf (aref row (+ 1 (* 2 k))) (cos theta)
                         (aref row (+ 2 (* 2 k))) (sin theta))))))
      ;; The upper triangle, which SOLVE-NORMAL-EQUATIONS reads.
      (put 0 0 (float n 1d0))
      (dotimes (k sines)
        (put 0 (+ 1 (* 2 k)) (sum (aref omegas k)))
        (dotimes (j (1+ k))
          (let ((minus (sum (abs (- (aref omegas k) (aref omegas j)))))
                (plus (sum (+ (aref omegas k) (aref omegas j)))))
            (put (+ 1 (* 2 j)) (+ 1 (* 2 k)) (/ (+ minus plus) 2))
            (put (+ 2 (* 2 j)) (+ 2 (* 2 k)) (/ (- minus plus) 2)))))
      (dotimes (i n)
        (fill-row i)
        (dotimes (j m) (incf (aref rhs j) (* (aref row j) (aref x i)))))
      (let ((coefs (solve-normal-equations gram rhs m who)))
        (declare (type dvec coefs))
        (dotimes (i n)
          (fill-row i)
          (let ((e (aref x i)))
            (declare (type double-float e))
            (dotimes (j m) (decf e (* (aref row j) (aref coefs j))))
            (incf residual (* e e))))
        (dotimes (k sines)
          (setf (aref powers k) (/ (+ (expt (aref coefs (+ 1 (* 2 k))) 2) (expt (aref coefs (+ 2 (* 2 k))) 2)) 2)))
        (values powers (/ residual n))))))

(defun combination-name (m n)
  "How an error names the frequency |M f1 + N f2|, given that M f1 + N f2 is not
negative: \"2 f1 - f2\"."
  (flet ((term (k f) (format nil "~[~;~:;~:*~D ~]~A" (abs k) f)))
    (cond ((zerop n) (term m "f1"))
          ((zerop m) (term n "f2"))
          ((minusp n) (format nil "~A - ~A" (term m "f1") (term n "f2")))
          ((minusp m) (format nil "~A - ~A" (term n "f2") (term m "f1")))
          (t (format nil "~A + ~A" (term m "f1") (term n "f2"))))))

(defun intermodulation-frequencies (f1 f2 order sr samples who)
  "What INTERMODULATION fits besides DC, as two lists of (m n hz), the frequency
|m f1 + n f2|: f1, f2 and their harmonics; and the products. Signals when there
is no product, or when SAMPLES samples are less than a period of f1 or f2, or
cannot separate one of these or a product from another frequency or Nyquist."
  (let* ((nyquist (/ sr 2))
         (bin (/ sr samples))
         (tones (list (list 1 0 f1) (list 0 1 f2)))
         (harmonics '())
         (products '()))
    (labels ((same-p (a b) (< (abs (- a b)) (* 1d-6 bin)))
             (known-p (hz entries) (find hz entries :key #'third :test #'same-p))
             (multiple-p (hz f) (and (> hz (/ f 2)) (same-p hz (* f (fround hz f)))))
             (show (hz) (/ (fround hz 1d-6) 1d6))
             (check-apart (a a-hz b b-hz)
               (let ((apart (abs (- a-hz b-hz))))
                 (when (< apart (* bin (- 1 1d-6)))
                   (measurement-error "~(~A~): ~A (~F Hz) and ~A (~F Hz) are ~F Hz apart: ~D samples are too few to separate them, at least ~D are needed."
                                      who a (show a-hz) b (show b-hz) (show apart)
                                      samples (ceiling sr apart)))))
             (name (entry)
               (destructuring-bind (m n hz) entry
                 (declare (ignore hz))
                 (if (minusp (+ (* m f1) (* n f2)))
                     (combination-name (- m) (- n))
                     (combination-name m n)))))
      (loop for (m n f) in tones
            do (when (< f bin)
                 (measurement-error "~(~A~): ~D samples are less than one period of ~A, ~F Hz: at least ~D are needed."
                                    who samples (combination-name m n) f (ceiling sr f))))
      ;; As in FITTABLE-HARMONICS, none within one bin of Nyquist.
      (loop for (m n f) in tones
            do (loop for k from 2 while (< (* k f) (- nyquist bin))
                     unless (known-p (* k f) (append tones harmonics))
                       do (push (list (* k m) (* k n) (* k f)) harmonics)))
      (loop for terms from 2 to order
            do (loop for m from (1- terms) downto 1
                     for n = (- terms m)
                     do (dolist (n (list (- n) n))
                          (let ((hz (abs (+ (* m f1) (* n f2)))))
                            (unless (or (same-p hz 0) (same-p hz nyquist) (> hz nyquist)
                                        (multiple-p hz f1) (multiple-p hz f2)
                                        (known-p hz products))
                              (push (list m n hz) products))))))
      (setf harmonics (nreverse harmonics)
            products (nreverse products))
      (when (null products)
        (measurement-error "~(~A~): there is no product to measure up to :order ~D of ~F and ~F Hz: each is 0 Hz, a harmonic of one of them, or not below Nyquist, ~F Hz."
                           who order f1 f2 nyquist))
      ;; Two harmonics may be closer: the fit then shares their energy between
      ;; them, and no reading depends on how. A product that close to 0 Hz needs
      ;; no check: if m f1 is so close to n f2, then (m - 1) f1 is to n f2 - f1,
      ;; or f1 is to n f2.
      (loop for (a . more) on (append tones harmonics products)
            do (dolist (b more)
                 (unless (and (member a harmonics) (member b harmonics))
                   (check-apart (name a) (third a) (name b) (third b)))))
      (dolist (entry (append tones products))
        (check-apart (name entry) (third entry) "Nyquist" nyquist))
      (values (append tones harmonics) products))))

(defun intermodulation (signal sr f1 f2 &key (order 3))
  "The intermodulation of the tones F1 and F2 in SIGNAL (sample rate SR), in dB:
the power at the products |m F1 + n F2| and |m F1 - n F2|, m and n at least 1 and
m + n at most ORDER, relative to the power at F1 and F2. SIGNAL is what a ugen
makes of the sum of two sines (UGEN-OUTPUT's :INPUTS), without its start-up. A
linear ugen makes no products.

A frequency counts once, however many m and n give it. Left out are products at
0 Hz, those that fall on F1, F2 or a harmonic of either, where they cannot be
told from harmonic distortion (THD), and those at Nyquist or above: what folds
back from there is aliasing, which ALIAS-ENERGY measures. So choose tones of
which neither is a simple multiple of the other or of their difference.

Method: least squares on the whole of SIGNAL, of DC, F1, F2, all their harmonics
up to one bin (SR / samples) below Nyquist, and the products, all in one fit, so
that the tones do not leak into the products. Tones on no bin are measured as
exactly as any. F1 and F2 are taken as given, not refined: a sine of 1000.01 Hz
measured as one of 1000 Hz leaves a residue near it that reads as products.

Returns (values dB info), info a plist :PRODUCTS, a list of (m n Hz dB) with n
below 0 for a difference and dB relative to F1 and F2 as well; :RESIDUAL, the
power that the fit leaves, in the same dB; and :SAMPLES. A reading far below
:RESIDUAL may come from noise, a mistuned tone or products above ORDER.

Signals MEASUREMENT-ERROR when F1 or F2 is not between 0 and Nyquist, or both
are the same; when no product is left; when SIGNAL is shorter than a period of
either; when a product, F1 or F2 is less than one bin from another of the
frequencies or Nyquist, so that SIGNAL is too short to separate them (the error
names both, and the length they need); when F1 or F2 is not in SIGNAL, its power
being 10 dB or more below what the fit leaves; and for a SIGNAL that is not
finite.

Examples:
(let ((x (multitone 48000 '(1013 1187))))   ; each of amplitude 1/2
  (format nil \"~,2F\" (intermodulation (map 'vector (lambda (v) (+ v (* 1/100 v v))) x)
                                     48000 1013 1187)))
=> \"-46.02\"
(let ((x (multitone 48000 '(1013 1187))))
  (mapcar (lambda (p) (subseq p 0 3))
          (getf (nth-value 1 (intermodulation x 48000 1013 1187 :order 2)) :products)))
=> ((1 -1 174.0d0) (1 1 2200.0d0))
(handler-case (intermodulation (multitone 48000 '(1000 2000)) 48000 1000 2000)
  (measurement-error (c) (subseq (princ-to-string c) 0 48)))
=> \"intermodulation: there is no product to measure \""
  (let* ((who 'intermodulation)
         (x (signal-vector signal who))
         (sr (positive-rate sr who))
         (nyquist (/ sr 2)))
    (unless (typep order '(integer 2))
      (measurement-error "~(~A~): :order ~S is not an integer of at least 2." who order))
    (flet ((tone (name f)
             (unless (and (realp f) (nami::finite-number-p f) (< 0 f nyquist))
               (measurement-error "~(~A~): ~A = ~S Hz is not between 0 and ~F Hz (Nyquist)." who name f nyquist))
             (spec-double f)))
      (let ((f1 (tone "f1" f1)) (f2 (tone "f2" f2)))
        (when (= f1 f2)
          (measurement-error "~(~A~): f1 and f2 are both ~F Hz." who f1))
        (when (zerop (length x))
          (measurement-error "~(~A~): empty signal." who))
        (unless (stable-p x :bound 1d100)
          (measurement-error "~(~A~): the signal is not finite." who))
        (multiple-value-bind (tones products) (intermodulation-frequencies f1 f2 order sr (length x) who)
          (multiple-value-bind (powers residual)
              (fit-sines x (mapcar (lambda (entry) (/ (* 2 pi (third entry)) sr)) (append tones products)) who)
            (let ((carrier (+ (aref powers 0) (aref powers 1)))
                  (product-powers (subseq powers (length tones))))
              ;; The second bound is for a tone missing from a signal without noise.
              (unless (> (min (aref powers 0) (aref powers 1)) (max (/ residual 10) (* 1d-20 carrier)))
                (multiple-value-bind (name f)
                    (if (< (aref powers 1) (aref powers 0)) (values "f2" f2) (values "f1" f1))
                  (measurement-error "~(~A~): the signal has no tone at ~A, ~F Hz. Both must be in it, at exactly f1 and f2."
                                     who name f)))
              (values (power-db (/ (reduce #'+ product-powers) carrier))
                      (list :products (loop for (m n hz) in products for power across product-powers
                                            collect (list m n hz (power-db (/ power carrier))))
                            :residual (power-db (/ residual carrier))
                            :samples (length x))))))))))

;;; Zipper noise

(defparameter +zipper-samples+ 4800
  "The length of ZIPPER-NOISE's ramp, and of the segment it measures.")

(defparameter +zipper-taper+ 960
  "The length of the taper at the end of that segment. With it a 1 kHz sine that
is still at amplitude 1 there reads -164 dB above 4 kHz, at 48 kHz; with 480
samples, -146, and with a raised cosine of 960, -132.")

(defun zipper-sine (frames at sr &optional (phase 0d0))
  "FRAMES samples of a 1 kHz sine of amplitude 1, PHASE radians past its peak at
sample AT."
  (let ((x (make-signal frames)))
    (dotimes (i frames x)
      (setf (aref x i) (cos (+ phase (/ (* 2 pi 1000 (- i at)) sr)))))))

(defun zipper-param (ugen param from to args spec sr who)
  "The input of the UGEN object that PARAM names. Signals unless ZIPPER-NOISE can
move it from FROM to TO at SR."
  (let ((input (named-input ugen param))
        (name (nami::ugen-name ugen)))
    (cond ((null input)
           (measurement-error "~(~A~): ~A has no parameter ~S; its inputs are ~{~(~A~)~^ ~}."
                              who name param (mapcar #'nami::input-name (nami::ugen-inputs ugen))))
          ((nami::input-one-of input)
           (measurement-error "~(~A~): ~S of ~A is a literal input: it cannot change while the ugen runs."
                              who param name))
          ((nami::input-array-max input)
           (measurement-error "~(~A~): ~S of ~A is an array input: only a parameter of one number can be measured."
                              who param name))
          ((not (nami::input-range input))
           (measurement-error "~(~A~): ~S of ~A is an audio input, not a parameter: it has no :range."
                              who param name))
          ((/= 1 (or (nami::input-width input) 1))
           (measurement-error "~(~A~): ~S of ~A is ~D channels wide: only one channel can be measured."
                              who param name (nami::input-width input)))
          ((loop for key in args by #'cddr thereis (string= key param))
           (measurement-error "~(~A~): ~S gives ~S a value, but the measurement moves it." who spec param)))
    (multiple-value-bind (lo hi) (nami:range-at (nami::input-range-form input) sr)
      (loop for (key value) in (list (list :from from) (list :to to))
            do (unless (and (realp value) (nami::finite-number-p value))
                 (measurement-error "~(~A~): ~(~S~) ~S is not a number." who key value))
               (unless (<= lo (spec-double value) hi)
                 (measurement-error "~(~A~): ~(~S~) ~S is outside the range of ~S of ~A, ~F to ~F."
                                    who key value param name lo hi))))
    (when (= (spec-double from) (spec-double to))
      (measurement-error "~(~A~): :from and :to are both ~S: nothing changes." who from))
    input))

(defun zipper-inputs (ugen sine who)
  "The input channels of UGEN's test wrapper: SINE on the one audio input without
a default, the others held at theirs."
  (let* ((audio (loop for input in (nami::ugen-inputs ugen)
                      for channels in (nami::ugen-input-channels ugen)
                      unless (or (nami::input-range input) (nami::input-array-max input)
                                 (nami::input-one-of input))
                        collect (cons input channels)))
         (required (remove-if #'nami::input-default audio :key #'car)))
    (unless (= 1 (length required))
      (measurement-error "~(~A~): ~A has ~:[~D audio inputs, ~{~(~A~)~^ ~}~;no audio input~2*~]: the measurement needs exactly one (an input with no :range and no :default) to feed a sine to."
                         who (nami::ugen-name ugen) (null required) (length required)
                         (mapcar (lambda (entry) (nami::input-name (car entry))) required)))
    (loop for (input . channels) in audio
          append (loop repeat channels
                       collect (if (nami::input-default input)
                                   (dc (length sine) (nami::input-default input))
                                   sine)))))

(defun zipper-outputs (spec param from to at frames sr who &optional (phase 0d0))
  "Channel 0 of SPEC for FRAMES frames on ZIPPER-SINE at PHASE, PARAM stepped in one run
and ramped in the other: (values stepped ramped sine). Both runs set PARAM at each
of the samples AT to AT + 4799 that is below FRAMES, so that they differ in
nothing but its values."
  (multiple-value-bind (name args simd literals) (parse-ugen-spec spec who)
    (let* ((ugen (nami::find-ugen name))
           (input (zipper-param ugen param from to args spec sr who))
           (key (intern (symbol-name (nami::input-name input)) :keyword))
           (from (rational (spec-double from)))
           (to (rational (spec-double to)))
           (sine (zipper-sine frames at sr phase))
           (inputs (zipper-inputs ugen sine who))
           (lib (open-ugen-wrapper name *block-size* sr :simd simd :literals literals)))
      (unwind-protect
           (flet ((run (value)
                    (let ((out (first (run-synthdef
                                       lib :frames frames :inputs inputs
                                           :args (wide-args name (list* key (float from 1d0) args) 1)
                                           :events (loop for k below +zipper-samples+
                                                         while (< (+ at k) frames)
                                                         collect (list (+ at k) key (float (funcall value k) 1d0)))))))
                      (unless (stable-p out :bound 1d100)
                        (measurement-error "~(~A~): the output is not finite." who))
                      out)))
             (values (run (constantly to))
                     (run (lambda (k) (+ from (* (- to from) (/ (1+ k) +zipper-samples+)))))
                     sine))
        (close-synthdef-library lib)))))

(defun energy-above (x cutoff sr)
  "The energy of X above CUTOFF Hz, by Parseval from its spectrum, padded with
zeros to a power of two: the bins above CUTOFF, each twice but the one at Nyquist."
  (let* ((size (next-power-of-two (length x)))
         (padded (make-signal size)))
    (replace padded x)
    (multiple-value-bind (re im) (fft-real padded)
      (let ((power (power-spectrum re im)))
        (/ (loop for bin from 1 to (floor size 2)
                 when (> (/ (* bin sr) size) cutoff)
                   sum (* (if (= bin (floor size 2)) 1 2) (aref power bin)) of-type double-float)
           size)))))

(defun zipper-noise (ugen-spec &key param from to (at 4800) (frames 48000) (cutoff 4000)
                                 (phase 0) (sample-rate *sample-rate*))
  "The noise that a jump of a ugen's parameter adds, in dB relative to the input's
power: the clicks, or zipper noise, of a parameter that is not smoothed.
UGEN-SPEC is (ugen-name . param-plist), as for UGEN-OUTPUT, without PARAM; channel
0 of the output is measured. The ugen must have exactly one audio input, not
counting those with a :default, which are held at it.

It runs twice for FRAMES samples on a 1 kHz sine of amplitude 1. PARAM is FROM up
to sample AT. In one run it is TO from sample AT on. In the other it ramps there
over 4800 samples, linearly in the value sent: at sample AT + k, k from 0 to 4799,
it is FROM + (TO - FROM) (k + 1) / 4800. The reading is the energy above CUTOFF Hz
of the difference of the two outputs in the samples AT to AT + 4799, over the
energy of the sine in the same samples. A declared latency is allowed for: the
output's samples are taken that much later. Nothing after them counts, so FRAMES
only has to be at least AT + 4800.

How to read it. A bare gain that jumps from 0 to 1 reads -36 dB, and half the jump
6 dB less. Smoothed, the same gain reads (at 48 kHz):

  smoothing                              reading
  ONEPOLE at 10 Hz                        -91 dB
  the mean of the last 4800 values       -107 dB
  two ONEPOLEs at 10 Hz                  -144 dB
  the mean of 2400, twice                -157 dB

The first two still leave a corner in the gain at AT, though no jump. The reading
depends on FROM, TO and the ugen's other parameters, so test the jumps that will be
played. It is a comparison with the ramped run: a ugen that gives the same output
for both reads -300 dB or so, which says only that. With a CUTOFF near 1 kHz or
below it, the changing level of the sine counts too.

PHASE says where in its cycle the sine is at sample AT, in radians past its peak,
at every sample rate. At 0, the default, it is at its peak, because the click of a
gain is as high as the sine is when the gain jumps. At (/ pi 2) it crosses zero,
and the bare gain reads 16 dB less, -52 dB. A filter's worst moment may be
elsewhere: try several phases and take the highest reading.

The details. The difference is exactly 0 before AT, so its start in the segment
is real, and is not windowed. Its end may be cut off while it is still large,
which would add a click, so its last 960 samples are tapered: sample 3840 + j is
multiplied by 10 v^3 - 15 v^4 + 6 v^5 with v = 1 - (j + 1/2) / 960. A difference
that is still as large as the sine there reads -164 dB with the default CUTOFF at
48 kHz, -143 dB at 96 kHz and -122 dB at 192 kHz: a floor for such ugens. The 4800
samples are then padded with zeros to 8192, and the energy is the sum over the
spectrum's bins above CUTOFF of the squared magnitude over 8192, twice for each but
the one at Nyquist.
The parameter moves by events in both runs, one a sample, as SET-PARAM sends them.
Both runs have the same random seed.

Signals MEASUREMENT-ERROR for a PARAM that the ugen does not have, that is an
audio, literal or array input or several channels wide, or that UGEN-SPEC gives a
value; when FROM or TO is outside PARAM's range at SAMPLE-RATE, or both are the
same; when AT + 4800 is above FRAMES; for a CUTOFF not between 0 and Nyquist, a
PHASE that is not a finite number, a SAMPLE-RATE of 2000 or less, a ugen without
exactly one audio input, and an output that is not finite.

Examples:
(nami:defugen doc-gain (in (gain :range (0 1) :default 1)) (* in gain))
(format nil \"~,1F\" (zipper-noise '(doc-gain) :param :gain :from 0 :to 1))
=> \"-35.9\"
(nami:defugen doc-smooth-gain (in (gain :range (0 1) :default 1)) (* in (onepole gain 10)))
(< (zipper-noise '(doc-smooth-gain) :param :gain :from 0 :to 1)
   (zipper-noise '(doc-gain) :param :gain :from 0 :to 1))
=> T
(handler-case (zipper-noise '(doc-gain) :param :gain :from 0 :to 2)
  (measurement-error (c) (princ-to-string c)))
=> \"zipper-noise: :to 2 is outside the range of :GAIN of DOC-GAIN, 0.0 to 1.0.\""
  (let* ((who 'zipper-noise)
         (sr (positive-rate sample-rate who)))
    (unless (> sr 2000)
      (measurement-error "~(~A~): sample rate ~S has no room for a 1 kHz sine: it must be above 2000." who sample-rate))
    (unless (typep at '(integer 0))
      (measurement-error "~(~A~): :at ~S is not a sample, an integer of at least 0." who at))
    (unless (and (integerp frames) (>= frames (+ at +zipper-samples+)))
      (measurement-error "~(~A~): :frames ~S is too short: at least ~D are needed, ~D after sample :at."
                         who frames (+ at +zipper-samples+) +zipper-samples+))
    (unless (and (realp cutoff) (nami::finite-number-p cutoff) (< 0 cutoff (/ sr 2)))
      (measurement-error "~(~A~): :cutoff ~S is not between 0 and ~F Hz (Nyquist)." who cutoff (/ sr 2)))
    (unless (and (realp phase) (nami::finite-number-p phase))
      (measurement-error "~(~A~): :phase ~S is not a finite number of radians." who phase))
    (let ((latency (nami::ugen-latency (nami::find-ugen (parse-ugen-spec ugen-spec who))))
          (difference (make-signal +zipper-samples+)))
      (multiple-value-bind (stepped ramped sine)
          (zipper-outputs ugen-spec param from to at (+ frames latency) sr who (spec-double phase))
        (dotimes (k +zipper-samples+)
          (let ((v (min 1d0 (/ (- +zipper-samples+ k 0.5d0) +zipper-taper+)))
                (i (+ at latency k)))
            (setf (aref difference k)
                  (* (- (aref stepped i) (aref ramped i))
                     (* v v v (+ 10 (* v (- (* 6 v) 15))))))))
        (power-db (/ (energy-above difference (spec-double cutoff) sr)
                     (loop for i from at repeat +zipper-samples+
                           sum (expt (aref sine i) 2) of-type double-float)))))))

;;; Time domain

(defun snr (signal reference)
  "Signal-to-noise ratio of SIGNAL against REFERENCE in dB: reference
energy over the energy of their difference (+infinity if identical).
Signals MEASUREMENT-ERROR for empty signals or signals of different lengths.

Examples:
(format nil \"~,2F\" (snr #(1d0 1d0) #(1d0 1.1d0)))
=> \"23.44\"
(sb-ext:float-infinity-p (snr (dc 4 1) (dc 4 1)))
=> T"
  (let ((x (signal-vector signal 'snr))
        (r (signal-vector reference 'snr)))
    (unless (= (length x) (length r))
      (measurement-error "snr: the signal has ~D samples and the reference ~D; they must match."
                         (length x) (length r)))
    (when (zerop (length x))
      (measurement-error "snr: empty signals: at least 1 sample is needed."))
    (let ((signal-energy (loop for v across r sum (* v v) of-type double-float))
          (noise (loop for a across x for b across r sum (expt (- a b) 2) of-type double-float)))
      (if (zerop noise)
          sb-ext:double-float-positive-infinity
          (power-db (/ signal-energy noise))))))

(defun dc-offset (signal)
  "Returns the mean of SIGNAL, a double-float. Signals MEASUREMENT-ERROR for an
empty signal.

Examples:
(dc-offset #(1d0 2d0 3d0))
=> 2.0d0"
  (let ((x (signal-vector signal 'dc-offset)))
    (when (zerop (length x))
      (measurement-error "dc-offset: empty signal: at least 1 sample is needed."))
    (/ (loop for v across x sum v of-type double-float) (length x))))

(defun measured-latency (output input)
  "The lag in samples (>= 0) at which OUTPUT best matches INPUT: the peak of
|cross-correlation|, by FFT. Returns (values lag info), info a plist
:FFT-SIZE :PADDED.

Examples:
(measured-latency (impulse 16 :at 3) (impulse 16))
=> 3"
  (let ((y (signal-vector output 'measured-latency))
        (x (signal-vector input 'measured-latency)))
    (when (or (zerop (length y)) (zerop (length x)))
      (measurement-error "measured-latency: output has ~D samples and input ~D: at least 1 each is needed."
                         (length y) (length x)))
    (let* ((needed (+ (length y) (length x) -1))
           (size (next-power-of-two needed))
           (py (make-array size :element-type 'double-float :initial-element 0d0))
           (px (make-array size :element-type 'double-float :initial-element 0d0)))
      (replace py y)
      (replace px x)
      (multiple-value-bind (yr yi) (fft-real py)
        (multiple-value-bind (xr xi) (fft-real px)
          ;; Y conj(X): c[m] = sum_t y[t+m] x[t].
          (let ((cr (make-array (length yr) :element-type 'double-float))
                (ci (make-array (length yr) :element-type 'double-float)))
            (dotimes (k (length yr))
              (setf (aref cr k) (+ (* (aref yr k) (aref xr k)) (* (aref yi k) (aref xi k)))
                    (aref ci k) (- (* (aref yi k) (aref xr k)) (* (aref yr k) (aref xi k)))))
            (let* ((c (inverse-fft-real cr ci size))
                   (best 0) (peak -1d0))
              (dotimes (m (length y))
                (when (> (abs (aref c m)) peak)
                  (setf peak (abs (aref c m)) best m)))
              (when (<= peak 0d0)
                (measurement-error "measured-latency: no correlation: a signal is silent."))
              (values best (list :fft-size size :padded (/= size needed))))))))))

(defun onset-sample (signal &key (threshold 1d-9))
  "Returns the index of the first sample of SIGNAL with |x| > THRESHOLD, or
NIL.

Examples:
(onset-sample (impulse 8 :at 5))
=> 5
(onset-sample (silence 4))
=> NIL"
  (position-if (lambda (v) (> (abs v) threshold)) (signal-vector signal 'onset-sample)))

(defun stable-p (signal &key (bound 1d6))
  "Returns true if every sample of SIGNAL is finite and |x| <= BOUND, else
NIL.

Examples:
(stable-p (dc 4 1))
=> T
(stable-p (cdr (assoc :nan (special-values))))
=> NIL"
  (every (lambda (v)
           (and (not (sb-ext:float-nan-p v))
                (not (sb-ext:float-infinity-p v))
                (<= (abs v) bound)))
         (signal-vector signal 'stable-p)))

;;; Cost

(defun cost-ns-per-sample (ugen-spec &key (sample-rate *sample-rate*) (frames 1048576) (repeat 5))
  "The wall time of UGEN-SPEC's test wrapper per sample, in nanoseconds: the
best of REPEAT runs of FRAMES frames (white noise on audio inputs), timed by
ah_now_ns around ah_run alone. Returns (values ns info), info a plist
:FRAMES :REPEAT :TIMES-NS.

Examples:
(plusp (cost-ns-per-sample '(onepole :freq 1000) :frames 4096 :repeat 1))
=> T"
  (unless (typep repeat '(integer 1))
    (measurement-error "cost-ns-per-sample: repeat = ~S: at least 1 is needed." repeat))
  (let* ((noise (and (typep frames '(integer 1)) (white-noise frames)))
         (times (loop repeat repeat
                      collect (call-with-ugen-run ugen-spec sample-rate frames
                                                  (lambda (i) (declare (ignore i)) noise)
                                                  'cost-ns-per-sample
                                                  (lambda (out elapsed)
                                                    (declare (ignore out))
                                                    elapsed)))))
    (values (/ (float (reduce #'min times) 1d0) frames)
            (list :frames frames :repeat repeat :times-ns times))))

;;; Cost (spec, "Measurements": nanoseconds per sample and per block, scalar
;;; against SIMD, and cost spikes from denormals on decaying input), by the
;;; monotonic clock (not a cycle counter: on Apple silicon, macOS and Linux,
;;; it ticks every 41.67 ns, a few ticks per 64-frame block). MEASURE-COST
;;; makes two runs of the same input (COST-DATA). The per-block run
;;; (ah_run_timed) times each block's `process` call: it gives
;;; :MAX-NS-PER-BLOCK and sizes the groups, but each reading also carries one
;;; clock read (about 15-20 ns on macOS, about 120 ns in a Linux VM), too much to
;;; take per-sample costs from. The grouped run (ah_run_grouped, after the
;;; warm-up blocks by ah_run) reads the clock once before and once after each
;;; group of consecutive blocks of at least +COST-GROUP-NS+, with only the
;;; blocks' context stores and `process` calls between (inputs staged and
;;; outputs mixed outside the timed region): :NS-PER-SAMPLE is the median over
;;; its groups. The first +COST-WARM-UP-BLOCKS+ blocks of each run are a
;;; warm-up and are not counted.

(defparameter +cost-warm-up-blocks+ 16
  "Blocks at the start of a MEASURE-COST run that are not counted.")

(defparameter +cost-group-ns+ 10000
  "The time a group of blocks is sized to take at least, in nanoseconds (10 us).")

(defparameter +cost-min-groups+ 32
  "The fewest groups MEASURE-COST takes a median over.")

(defun median (vector)
  "The median of the non-empty VECTOR of reals (the mean of the middle two
for an even length), as a double."
  (let* ((v (sort (copy-seq vector) #'<))
         (n (length v)))
    (if (oddp n)
        (float (aref v (floor n 2)) 1d0)
        (/ (+ (aref v (1- (floor n 2))) (aref v (floor n 2))) 2d0))))

(defun spec-simd-given (spec)
  "The :SIMD value written in the ugen spec SPEC, or :ABSENT."
  (if (consp spec)
      (loop for (k v) on (rest spec) by #'cddr
            when (eq k :simd) return v
            finally (return :absent))
      :absent))

(defun wide-args (ugen args width)
  "The ugen spec plist ARGS as arguments of UGEN's test wrapper of WIDTH
lanes: an expanding input's value goes to every lane's parameter, and that of
an :expand nil input declared several channels wide (:width) to each of its
channels' parameters."
  (loop for (key value) on args by #'cddr
        for input = (find (string key) (nami::ugen-inputs (nami::find-ugen ugen))
                          :key (lambda (i) (symbol-name (nami::input-name i))) :test #'string-equal)
        append (if (and input (nami::input-range input))
                   (loop with channels = (or (nami::input-width input) 1)
                         for i below (if (nami::input-expands-p input) width channels)
                         append (list (intern (symbol-name (nami::ugen-test-param-name input i width i channels))
                                              :keyword)
                                      value))
                   (list key value))))

(defun call-with-cost-library (spec simd simd-p block-size sample-rate width who fn)
  "Opens the library SPEC names (a ugen spec's test wrapper of WIDTH lanes, or
a synthdef by name) built for BLOCK-SIZE with :SIMD, and calls FN with the
library and the start arguments; closes it after."
  (multiple-value-bind (path hash args)
      (cond ((consp spec)
             (multiple-value-bind (ugen params spec-simd literals) (parse-ugen-spec spec who)
               (let ((given (spec-simd-given spec)))
                 (when (and simd-p (not (eq given :absent)) (not (eq given simd)))
                   (measurement-error "~(~A~): ~S has :simd ~S, and :simd ~S was given." who spec given simd))
                 (multiple-value-call #'values
                   (ugen-wrapper-path ugen block-size :width width :simd (if simd-p simd spec-simd)
                                                      :literals literals)
                   (wide-args ugen params width)))))
            ((and spec (symbolp spec))
             (unless (= width 1)
               (measurement-error "~(~A~): a synthdef by name (~S) has no width-~D wrapper; widths apply to ugen specs."
                                  who spec width))
             (nami:build-synthdef spec :block-size block-size :simd simd))
            (t (measurement-error "~(~A~): ~S is neither a ugen spec (ugen-name :param value ...) nor a synthdef name."
                                  who spec)))
    (let ((lib (open-synthdef-library path :sample-rate (positive-rate sample-rate who)
                                           :block-size block-size :hash hash
                                           :name (and (symbolp spec) spec))))
      (unwind-protect (funcall fn lib args)
        (close-synthdef-library lib)))))

(defun cost-group-blocks (counted who)
  "The number of consecutive blocks per group, from the per-block times
COUNTED: enough that a group takes at least +COST-GROUP-NS+, sized from the
mean of the faster half of the blocks (so a few slow blocks do not shrink the
groups), or of all of them when that is 0. Each per-block time includes one
clock read, so this can come out small; COST-DATA enlarges the groups once
if their median is below +COST-GROUP-NS+."
  (let* ((sorted (sort (copy-seq counted) #'<))
         (half (subseq sorted 0 (max 1 (floor (length sorted) 2))))
         (estimate (let ((fast (/ (reduce #'+ half) (length half))))
                     (if (plusp fast) fast (/ (reduce #'+ sorted) (length sorted))))))
    (unless (plusp estimate)
      (measurement-error "~(~A~): every block read 0 ns: the synthdef is faster than the clock can resolve." who))
    (max 1 (ceiling +cost-group-ns+ estimate))))

(defun cost-data (spec &key frames block-size sample-rate (simd t) simd-p (ftz t) (width 1)
                         (input-fn (lambda (i n) (white-noise n :seed (1+ i))))
                         (who 'measure-cost))
  "The two runs of MEASURE-COST, on fresh instances of SPEC's library with the
same inputs. A plist:
:BLOCK-NS, :BLOCK-OUTPUTS: the per-block run of FRAMES frames by
ah_run_timed (every block's `process` time, warm-up included, and the outputs);
:GROUP-BLOCKS, :GROUP-NS, :GROUP-OUTPUTS, :GROUP-WALL-NS: the grouped run,
the warm-up blocks by ah_run, then as many whole groups as fit by
ah_run_grouped (one time per group, the outputs from the end of the warm-up,
and the wall time of the ah_run_grouped call)."
  (call-with-cost-library
   spec simd simd-p block-size sample-rate width who
   (lambda (lib args)
     (let* ((info (library-default-info lib))
            (inputs (loop for i below (synthdef-info-num-in info) collect (funcall input-fn i frames)))
            (warm-up (* +cost-warm-up-blocks+ block-size))
            (block-ns (make-array (floor frames block-size) :element-type '(unsigned-byte 64)
                                                            :initial-element 0)))
       (multiple-value-bind (in-vectors event-list)
           (parse-run lib info frames inputs '() block-size (string-downcase who))
         (multiple-value-bind (arg-list offset frac)
             (parse-start-args info args 0 (string-downcase who))
           (let* ((block-outputs (with-synthdef-instance (inst lib :ftz ftz)
                                   (%start-instance inst arg-list offset frac)
                                   (%render-instance inst frames block-size in-vectors event-list block-ns)))
                  (counted (subseq block-ns +cost-warm-up-blocks+))
                  (group-blocks (cost-group-blocks counted who)))
             (flet ((grouped (group-blocks)
                      (let ((groups (floor (length counted) group-blocks)))
                        (when (< groups +cost-min-groups+)
                          (measurement-error "~(~A~): ~D frames give ~D groups of ~D blocks (each at least ~D ns); at least ~D groups are needed: ~D frames."
                                             who frames groups group-blocks +cost-group-ns+ +cost-min-groups+
                                             (* (+ +cost-warm-up-blocks+ (* +cost-min-groups+ group-blocks))
                                                block-size)))
                        (with-synthdef-instance (inst lib :ftz ftz)
                          (%start-instance inst arg-list offset frac)
                          (%render-instance inst warm-up block-size in-vectors '())
                          (multiple-value-list
                           (%render-instance-grouped inst (* groups group-blocks block-size) block-size
                                                     group-blocks in-vectors warm-up))))))
               (destructuring-bind (outputs group-ns wall) (grouped group-blocks)
                 (let ((m (median group-ns)))
                   (unless (plusp m)
                     (measurement-error "~(~A~): the median group read 0 ns: the synthdef is faster than the clock can resolve." who))
                   (when (< m +cost-group-ns+)
                     (setf group-blocks (ceiling (* group-blocks +cost-group-ns+) m))
                     (destructuring-bind (o g w) (grouped group-blocks)
                       (setf outputs o group-ns g wall w))))
                 (list :block-ns block-ns :block-outputs block-outputs
                       :group-blocks group-blocks :group-ns group-ns
                       :group-outputs outputs :group-wall-ns wall))))))))))

(defun cost-summary (data block-size)
  "MEASURE-COST's plist from DATA, COST-DATA's. A group's time is that of its
blocks together, so one of them took at least their average: the slowest
group's, rounded up as a clock reads whole ns, counts as a block's time."
  (let* ((counted (subseq (getf data :block-ns) +cost-warm-up-blocks+))
         (group-blocks (getf data :group-blocks))
         (group-ns (getf data :group-ns))
         (per-sample (/ (median group-ns) (* group-blocks block-size))))
    (list :ns-per-sample per-sample
          :ns-per-block (* per-sample block-size)
          :max-ns-per-block (max (reduce #'max counted)
                                 (values (ceiling (reduce #'max group-ns) group-blocks)))
          :blocks (length counted)
          :groups (length group-ns)
          :group-blocks group-blocks)))

(defun %measure-cost (spec &rest keys &key frames block-size (who 'measure-cost) &allow-other-keys)
  (unless (and (typep block-size '(integer 1)) (zerop (logand block-size (1- block-size))))
    (measurement-error "~(~A~): block size ~S is not a power of two." who block-size))
  (let ((minimum (* (+ +cost-warm-up-blocks+ +cost-min-groups+) block-size)))
    (unless (and (typep frames '(integer 1)) (zerop (mod frames block-size)) (>= frames minimum))
      (measurement-error "~(~A~): ~S frames: a whole number of ~D-frame blocks is needed, at least ~D (~D warm-up blocks and ~D groups of at least 1 block)."
                         who frames block-size minimum +cost-warm-up-blocks+ +cost-min-groups+)))
  (cost-summary (apply #'cost-data spec keys) block-size))

(defun measure-cost (spec &key (frames 480000) (block-size *block-size*) (sample-rate *sample-rate*)
                            (simd t simd-p) (ftz t))
  "The cost of running SPEC, block by block: SPEC is a ugen spec (its test
wrapper; see UGEN-SPEC) or the name of a synthdef (a symbol), built for
BLOCK-SIZE with :SIMD SIMD (a ugen spec's own :simd applies when SIMD is not
given; giving both, different, signals MEASUREMENT-ERROR), opened at
SAMPLE-RATE and run for FRAMES frames, white noise (seed 1 + channel) on
every audio input, the spec's parameters as start arguments, with
flush-to-zero when FTZ (RUN-SYNTHDEF's :FTZ), twice on fresh instances. The
first 16 blocks of each run are a warm-up and are not counted. The first run
times each block's `process` call (ah_run_timed, monotonic clock); from it
comes the group size: enough consecutive blocks to take
at least about 10 us on this machine (from the faster half of the blocks,
enlarged once if the groups' median falls short). The second run times whole
groups (ah_run_grouped: one clock read before and one after each group's
`process` calls). Returns a plist:
:NS-PER-SAMPLE, the median over groups of group time / group frames (per
frame: for a wrapper of several channels, all of them);
:NS-PER-BLOCK, that times BLOCK-SIZE;
:MAX-NS-PER-BLOCK, the slowest counted block of the first run, or, when that
is more, the slowest group's average per block, rounded up: some block took at
least so long, and it is never below :NS-PER-BLOCK;
:BLOCKS, the number of blocks counted (FRAMES / BLOCK-SIZE - 16);
:GROUPS, the number of groups timed (blocks after the last whole group are
not run in the grouped run); :GROUP-BLOCKS, blocks per group.
FRAMES must be a whole number of blocks giving at least 32 groups after the
warm-up (at least 48 blocks; for a synthdef taking T ns per block,
16 + 32 * ceiling(10000 / T) blocks), else MEASUREMENT-ERROR names the
frames needed. The default, 480000, gives 32 groups down to about 43 ns per
64-frame block.
A single call has no repeat: on macOS a slow spell of the machine can make
it read up to twice as slow, so compare costs by repeated runs (as
SIMD-GAIN and DENORMAL-COST do, best of 3 alternating) or by ratios.

Examples:
(loop for (key) on (measure-cost '(onepole :freq 1000)) by #'cddr collect key)
=> (:NS-PER-SAMPLE :NS-PER-BLOCK :MAX-NS-PER-BLOCK :BLOCKS :GROUPS :GROUP-BLOCKS)
(handler-case (measure-cost '(onepole :freq 1000) :frames 1000)
  (measurement-error () :too-short))
=> :TOO-SHORT"
  (%measure-cost spec :frames frames :block-size block-size :sample-rate sample-rate
                      :simd simd :simd-p simd-p :ftz ftz))

(defun cost-ratio (a b who)
  "(:NS-PER-SAMPLE A) / (:NS-PER-SAMPLE B); MEASUREMENT-ERROR if B's is 0."
  (let ((x (getf a :ns-per-sample)) (y (getf b :ns-per-sample)))
    (unless (plusp y)
      (measurement-error "~(~A~): a cost of 0 ns per sample: the synthdef is faster than the clock can resolve." who))
    (/ x y)))

(defun best-cost (costs)
  "The MEASURE-COST plist of COSTS with the lowest :NS-PER-SAMPLE."
  (reduce (lambda (a b) (if (<= (getf a :ns-per-sample) (getf b :ns-per-sample)) a b)) costs))

(defun alternate-costs (repeat fn-a fn-b)
  "Calls FN-A then FN-B, REPEAT times, alternating, so slow spells of the
machine (frequency changes, a move to another core) fall on both; returns
(values best-a best-b) by BEST-COST."
  (unless (typep repeat '(integer 1))
    (measurement-error "repeat = ~S: at least 1 is needed." repeat))
  (let ((as '()) (bs '()))
    (loop repeat repeat
          do (push (funcall fn-a) as)
             (push (funcall fn-b) bs))
    (values (best-cost as) (best-cost bs))))

(defun simd-gain (spec &key (width 1) (frames 480000) (repeat 3))
  "SPEC's cost (MEASURE-COST, FRAMES frames) for its test wrapper of WIDTH
lanes, built scalar (:simd nil: no SIMD at all) and with SIMD. SPEC is a ugen
spec without :simd, or a synthdef name (WIDTH 1 only). Each is measured
REPEAT times, alternating, and the fastest run kept. Returns a plist:
:SCALAR and :SIMD, each a MEASURE-COST plist, and :RATIO, scalar
:NS-PER-SAMPLE divided by SIMD :NS-PER-SAMPLE (above 1: SIMD is faster). The
cost is per frame of all WIDTH channels together, not per channel: a width-4
wrapper at 5.3 ns per frame takes 1.3 ns per channel-sample. Reported, not
judged: a ratio below 1 is a result too.

Examples:
(loop for (key) on (simd-gain '(lpf :freq 1000) :frames 192000 :repeat 1) by #'cddr
      collect key)
=> (:SCALAR :SIMD :RATIO)"
  (unless (typep width '(integer 1))
    (measurement-error "simd-gain: width ~S is not a positive integer." width))
  (unless (eq (spec-simd-given spec) :absent)
    (measurement-error "simd-gain: ~S chooses :simd; simd-gain measures both." spec))
  (flet ((cost (simd)
           (lambda ()
             (%measure-cost spec :frames frames :block-size *block-size* :sample-rate *sample-rate*
                                 :simd simd :simd-p t :width width :who 'simd-gain))))
    (multiple-value-bind (scalar simd) (alternate-costs repeat (cost nil) (cost t))
      (list :scalar scalar :simd simd :ratio (cost-ratio scalar simd 'simd-gain)))))

(defun decaying-input (frames block-size)
  "DENORMAL-COST's decaying input: silence over the 16 warm-up blocks, then
(DENORMAL-TAIL n), n = 16 * BLOCK-SIZE, from 1 down through the subnormal
range to about 1e-315, then silence to FRAMES. The decay, and a filter's
own decay after it into the subnormal range (where a recursive filter's
state often stays: for onepole, b*z rounds back to z), fall in the counted
blocks, so a spike while crossing reaches :MAX-NS-PER-BLOCK."
  (let* ((x (silence frames))
         (start (min frames (* +cost-warm-up-blocks+ block-size)))
         (n (min (- frames start) (* +cost-warm-up-blocks+ block-size))))
    (replace x (denormal-tail n) :start1 start)
    x))

(defun denormal-cost (spec &key (ftz t) (frames 480000) (repeat 3))
  "The cost of SPEC (MEASURE-COST, FRAMES frames, flush-to-zero when FTZ) on
normal input, white noise, and on decaying input (DECAYING-INPUT: silence,
a DENORMAL-TAIL starting at the first counted block, then silence) on every
audio input, each measured REPEAT times, alternating, and the fastest run
kept. Returns a plist: :NORMAL and :DECAYING, each a MEASURE-COST plist, and
:RATIO, decaying ns per sample divided by normal ns per sample: subnormal
arithmetic slows some CPUs (x86 without FTZ and DAZ) many times over; with
FTZ (the engine's mode) the ratio should be about 1. Compare
:MAX-NS-PER-BLOCK for spikes.

Examples:
(loop for (key) on (denormal-cost '(lpf :freq 1000) :frames 192000 :repeat 1) by #'cddr
      collect key)
=> (:NORMAL :DECAYING :RATIO)"
  (let ((decaying-x nil))
    (flet ((cost (input-fn)
             (lambda ()
               (%measure-cost spec :frames frames :block-size *block-size* :sample-rate *sample-rate*
                                   :ftz ftz :input-fn input-fn :who 'denormal-cost))))
      (multiple-value-bind (normal decaying)
          (alternate-costs repeat
                           (cost (lambda (i n) (white-noise n :seed (1+ i))))
                           (cost (lambda (i n)
                                   (declare (ignore i))
                                   (or decaying-x (setf decaying-x (decaying-input n *block-size*))))))
        (list :normal normal :decaying decaying
              :ratio (cost-ratio decaying normal 'denormal-cost))))))

;;; Characteristic frequencies

(defun parabolic-peak (values k)
  "The fractional offset of the vertex of the parabola through VALUES at
K-1, K, K+1."
  (if (or (zerop k) (>= k (1- (length values))))
      0d0
      (let ((a (aref values (1- k))) (b (aref values k)) (c (aref values (1+ k))))
        (let ((d (+ a (* -2 b) c)))
          (if (zerop d) 0d0 (/ (* 0.5d0 (- a c)) d))))))

(defun peak-bin (values start)
  (let ((best start))
    (loop for k from start below (length values)
          when (> (aref values k) (aref values best)) do (setf best k))
    best))

(defparameter +half-power-db+ (* 10 (log 2d0 10d0)) "3.0103 dB.")

(defparameter +passband-max-below-peak-db+ 40
  "The most the passband end (DC or Nyquist) may lie below the response's peak
for :CUTOFF: a resonant filter peaks at most about 32 dB (Q 40) above its
passband, while a bandpass falls without limit towards both ends.")

(defun cutoff-frequency (r)
  "Where R's magnitude falls 3.01 dB below its passband: DC if the response
is lowpass (DC at least Nyquist), else Nyquist; by bisection on MAGNITUDE-AT.
Signals MEASUREMENT-ERROR if neither end is a passband (both more than 40 dB
below the peak, as for a bandpass)."
  (let* ((mag (response-magnitude-db r))
         (last (1- (length mag)))
         (bin-hz (/ (response-sample-rate r) (response-fft-size r)))
         (lowpass (>= (aref mag 0) (aref mag last)))
         (reference (aref mag (if lowpass 0 last)))
         (peak (reduce #'max mag))
         (target (- reference +half-power-db+))
         (crossing (if lowpass
                       (loop for k from 1 to last when (< (aref mag k) target) return k)
                       (loop for k downfrom (1- last) to 0 when (< (aref mag k) target) return k))))
    (when (< reference (- peak +passband-max-below-peak-db+))
      (measurement-error "characteristic-frequency: :cutoff needs a passband at DC or Nyquist, but both (~,2F and ~,2F dB) are more than ~D dB below the peak (~,2F dB); use :center for a bandpass."
                         (aref mag 0) (aref mag last) +passband-max-below-peak-db+ peak))
    (unless crossing
      (measurement-error "characteristic-frequency: the response never falls 3.01 dB below its ~:[Nyquist~;DC~] level."
                         lowpass))
    ;; Bisect between the last passband bin and CROSSING.
    (let ((pass (* bin-hz (if lowpass (1- crossing) (1+ crossing))))
          (stop (* bin-hz crossing)))
      (loop repeat 60
            do (let ((mid (/ (+ pass stop) 2)))
                 (if (>= (magnitude-at r mid) target)
                     (setf pass mid)
                     (setf stop mid))))
      (/ (+ pass stop) 2))))

(defparameter +fundamental-frames+ 65536
  "The samples CHARACTERISTIC-FREQUENCY takes a :FUNDAMENTAL from (a power of two).")

(defun fundamental-frequency (out sample-rate)
  "The parabolic-interpolated peak above DC's main lobe, in Hz, of the signal
OUT (its length a power of two)."
  (let* ((n (length out))
         (w (window :blackman-harris n))
         (x (make-array n :element-type 'double-float)))
    (dotimes (i n) (setf (aref x i) (* (aref w i) (aref out i))))
    (multiple-value-bind (re im) (fft-real x)
      (let* ((power (power-spectrum re im))
             (db (map 'dvec #'power-db power))
             (k (peak-bin db 4)))
        (/ (* (+ k (parabolic-peak db k)) sample-rate) n)))))

(defun response-frequency (r kind)
  "The :CUTOFF or :CENTER frequency of the RESPONSE R (see
CHARACTERISTIC-FREQUENCY)."
  (ecase kind
    (:cutoff (cutoff-frequency r))
    (:center
     (let* ((mag (response-magnitude-db r))
            (k (peak-bin mag 0)))
       (/ (* (+ k (parabolic-peak mag k)) (response-sample-rate r)) (response-fft-size r))))))

(defun characteristic-frequency (ugen-spec kind &key (sample-rate *sample-rate*))
  "UGEN-SPEC's characteristic frequency in Hz. KIND :FUNDAMENTAL is the
parabolic-interpolated peak (in dB, Blackman-Harris window, above DC's main
lobe) of 65536 samples of its output; :CUTOFF the -3.01 dB point of its
response relative to the passband (DC for lowpass, Nyquist for highpass);
:CENTER the frequency of maximum magnitude, parabolic-interpolated.

Examples:
(format nil \"~,1F\" (characteristic-frequency '(lpf :freq 1000 :q 0.707) :cutoff))
=> \"999.8\"
(round (characteristic-frequency '(sin-osc :freq 1000) :fundamental))
=> 1000
(round (characteristic-frequency '(bpf :freq 1000 :q 2) :center))
=> 1000"
  (ecase kind
    (:fundamental
     (fundamental-frequency (ugen-output ugen-spec +fundamental-frames+ :sample-rate sample-rate)
                            sample-rate))
    ((:cutoff :center)
     (response-frequency (measure-response ugen-spec :sample-rate sample-rate) kind))))

;;; Assertions

(defun assert-db (actual expected &key (tolerance 0.1d0) at-most at-least)
  "Checks a level in dB: ACTUAL within TOLERANCE of EXPECTED, or with
AT-MOST, ACTUAL <= EXPECTED, or with AT-LEAST, ACTUAL >= EXPECTED. Inside a
Parachute test it records a result like PARACHUTE:TRUE and returns its value;
elsewhere it returns T or signals MEASUREMENT-ERROR. (The examples bind
Parachute's context to NIL, as outside a test.)

Examples:
(let ((parachute:*context* nil))
  (assert-db -60.05d0 -60))
=> T
(let ((parachute:*context* nil))
  (handler-case (assert-db -50 -60 :at-most t)
    (measurement-error (c) (measurement-error-message c))))
=> \"assert-db failed: -50 dB, expected at most -60 dB.\""
  (when (and at-most at-least)
    (measurement-error "assert-db: give at most one of :at-most and :at-least."))
  (let* ((ok (and (realp actual)
                  (cond (at-most (<= actual expected))
                        (at-least (>= actual expected))
                        (t (<= (abs (- actual expected)) tolerance)))))
         (description (cond (at-most (format nil "~A dB, expected at most ~A dB" actual expected))
                            (at-least (format nil "~A dB, expected at least ~A dB" actual expected))
                            (t (format nil "~A dB, expected ~A ± ~A dB" actual expected tolerance))))
         (parachute (find-package '#:org.shirakumo.parachute))
         (context (and parachute (symbol-value (find-symbol "*CONTEXT*" parachute)))))
    (cond (context
           (funcall (find-symbol "EVAL-IN-CONTEXT" parachute)
                    context
                    (make-instance (find-symbol "COMPARISON-RESULT" parachute)
                                   :expression `(assert-db ,actual ,expected
                                                           ,@(cond (at-most '(:at-most t))
                                                                   (at-least '(:at-least t))
                                                                   (t `(:tolerance ,tolerance))))
                                   :value-form 'actual
                                   :body (lambda () ok)
                                   :expected t
                                   :comparison 'eq
                                   :description description)))
          (ok t)
          (t (measurement-error "assert-db failed: ~A." description)))))
