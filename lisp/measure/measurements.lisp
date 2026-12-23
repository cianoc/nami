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
  "(ugen name, block size, width, simd, input channels, cache directory) ->
(ugen object . library path).")

(defun ugen-wrapper-path (ugen block-size &key (width 1) (simd t) input-widths)
  "The library of UGEN's test wrapper of WIDTH lanes (see
NAMI:UGEN-TEST-SYNTHDEF, also for INPUT-WIDTHS) for BLOCK-SIZE, built with
:SIMD SIMD, once per ugen definition, block size, width, SIMD, width of each
input and synthdef cache directory. The
sample rate is not part of the build; it is given when the library is
opened."
  (let* ((object (nami::find-ugen ugen))
         (key (list (symbol-name ugen) block-size width (and simd t)
                    (nami::ugen-input-channels object input-widths)
                    (namestring (nami::synthdef-cache-directory))))
         (entry (gethash key *wrapper-paths*)))
    (if (and entry (eq (car entry) object) (probe-file (cdr entry)))
        (cdr entry)
        (let ((path (nth-value 1 (nami:ugen-test-synthdef ugen :block-size block-size
                                                             :width width :simd simd
                                                             :input-widths input-widths))))
          (setf (gethash key *wrapper-paths*) (cons object path))
          path))))

(defun spec-double (x)
  "X as a double, by the path PLAY and RUN-SYNTHDEF use
(NAMI::REAL-TO-DOUBLE): a single float becomes the double of its shortest
decimal form, so 0.707 (read as a single float) means 0.707d0, not
0.70700001...."
  (nami::real-to-double x))

(defun ugen-spec (spec &optional (who 'ugen-spec))
  "Parses the ugen spec SPEC, (ugen-name :param value ...), e.g. (lpf :freq
1000 :q 0.707): returns (values ugen-name plist simd), the values as
doubles (a single float as the double of the same decimal). The ugen is
matched by name. :SIMD T or NIL (default T) is not a parameter: it chooses
how the ugen's test wrapper is built (BUILD-SYNTHDEF's :SIMD), so the
measurements of the spec run SIMD or scalar code. The key is reserved: an
input named SIMD cannot be given through a spec. Signals MEASUREMENT-ERROR
if SPEC is malformed or names no ugen. Inside DEFTEST-UGEN, (lpf :freq 1000
:q 0.707) written as a form evaluates to such a spec.

Examples:
(ugen-spec '(lpf :freq 1000 :q 0.707))
=> LPF
(nth-value 1 (ugen-spec '(lpf :freq 1000 :q 0.707)))
=> (:FREQ 1000.0d0 :Q 0.707d0)
(nth-value 2 (ugen-spec '(lpf :freq 1000 :simd nil)))
=> NIL"
  (unless (and (consp spec) (symbolp (first spec)) (first spec)
               (listp (rest spec)) (evenp (length (rest spec))))
    (measurement-error "~(~A~): ~S is not a ugen spec (ugen-name :param value ...)." who spec))
  (unless (nami:ugen-metadata (first spec))
    (measurement-error "~(~A~): no ugen named ~S." who (first spec)))
  (let ((simd t))
    (values (first spec)
            (loop for (key value) on (rest spec) by #'cddr
                  if (eq key :simd)
                    do (unless (member value '(t nil))
                         (measurement-error "~(~A~): ~S: :simd ~S is not T or NIL." who spec value))
                       (setf simd value)
                  else
                    do (unless (and (symbolp key) key (realp value))
                         (measurement-error "~(~A~): ~S: ~S ~S is not a parameter name and a number."
                                            who spec key value))
                    and append (list key (spec-double value)))
            simd)))

(defun parse-ugen-spec (spec who)
  "(ugen-name . param-plist) -> (values ugen-name plist simd), by UGEN-SPEC."
  (ugen-spec spec who))

(defun call-with-ugen-run (spec sample-rate frames input-fn who fn &key (seed 0))
  "Runs SPEC's test wrapper at SAMPLE-RATE for FRAMES frames, input channel
I reading (FUNCALL INPUT-FN I), and calls FN with (values output elapsed-ns)
of RUN-SYNTHDEF's channel 0. SEED is the node's random seed."
  (multiple-value-bind (ugen args simd) (parse-ugen-spec spec who)
    (unless (typep frames '(integer 1))
      (measurement-error "~(~A~): ~S frames: at least 1 is needed." who frames))
    (let* ((sr (positive-rate sample-rate who))
           (lib (open-synthdef-library (ugen-wrapper-path ugen *block-size* :simd simd)
                                       :sample-rate sr :block-size *block-size*)))
      (unwind-protect
           (let ((num-in (synthdef-info-num-in (aref (library-defs lib) 0))))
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

(defun alias-energy (signal sr f0)
  "The energy of SIGNAL that is neither DC nor harmonic of F0, in dB relative
to SIGNAL's total energy.

Method: FIT-HARMONIC-MODEL with every harmonic k f0 below Nyquist, a
least-squares harmonic fit in the style of IEEE 1057's four-parameter sine
fit over the whole signal (harmonics within one bin, sr/N, of Nyquist are
left out, so energy there counts as alias energy), with f0 refined (from the parabolic-interpolated
FFT peak, then by a linearised frequency term until it converges). The fitted
DC and harmonics are subtracted; the residual's energy over the total is the
result. So an oscillator slightly off F0 is not counted as aliasing; anything
between harmonics is. Fewer than 4 periods of F0, a fit that does not
converge, or a fitted f0 more than 3 bins from F0 signals MEASUREMENT-ERROR.

Returns (values dB info), info a plist :F0 (the fitted frequency in Hz)
:HARMONICS :ITERATIONS :SAMPLES. (The spec's sweep form arrives with
rate-varying wrappers.)

Examples:
(let ((x (map 'vector #'+ (bin-sine 4096 64) (bin-sine 4096 100 :amp 1/1000))))
  (format nil \"~,2F\" (alias-energy x 48000 750)))
=> \"-60.00\""
  (let* ((x (signal-vector signal 'alias-energy))
         (sr (positive-rate sr 'alias-energy))
         (total (loop for v across x sum (* v v) of-type double-float)))
    (when (and (plusp (length x)) (zerop total))
      (measurement-error "alias-energy: the signal is silent."))
    (multiple-value-bind (residual fundamental fitted harmonics iterations)
        (fit-harmonic-model x sr f0 nil 'alias-energy)
      (declare (ignore fundamental))
      (values (power-db (/ residual total))
              (list :f0 fitted :harmonics harmonics :iterations iterations :samples (length x))))))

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
  (multiple-value-bind (lib-path args)
      (cond ((consp spec)
             (multiple-value-bind (ugen params spec-simd) (parse-ugen-spec spec who)
               (let ((given (spec-simd-given spec)))
                 (when (and simd-p (not (eq given :absent)) (not (eq given simd)))
                   (measurement-error "~(~A~): ~S has :simd ~S, and :simd ~S was given." who spec given simd))
                 (values (ugen-wrapper-path ugen block-size :width width
                                                            :simd (if simd-p simd spec-simd))
                         (wide-args ugen params width)))))
            ((and spec (symbolp spec))
             (unless (= width 1)
               (measurement-error "~(~A~): a synthdef by name (~S) has no width-~D wrapper; widths apply to ugen specs."
                                  who spec width))
             (values (nami:build-synthdef spec :block-size block-size :simd simd) '()))
            (t (measurement-error "~(~A~): ~S is neither a ugen spec (ugen-name :param value ...) nor a synthdef name."
                                  who spec)))
    (let ((lib (open-synthdef-library lib-path :sample-rate (positive-rate sample-rate who)
                                               :block-size block-size)))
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
     (let* ((info (aref (library-defs lib) 0))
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

(defun %measure-cost (spec &rest keys &key frames block-size (who 'measure-cost) &allow-other-keys)
  (unless (and (typep block-size '(integer 1)) (zerop (logand block-size (1- block-size))))
    (measurement-error "~(~A~): block size ~S is not a power of two." who block-size))
  (let ((minimum (* (+ +cost-warm-up-blocks+ +cost-min-groups+) block-size)))
    (unless (and (typep frames '(integer 1)) (zerop (mod frames block-size)) (>= frames minimum))
      (measurement-error "~(~A~): ~S frames: a whole number of ~D-frame blocks is needed, at least ~D (~D warm-up blocks and ~D groups of at least 1 block)."
                         who frames block-size minimum +cost-warm-up-blocks+ +cost-min-groups+)))
  (let* ((data (apply #'cost-data spec keys))
         (counted (subseq (getf data :block-ns) +cost-warm-up-blocks+))
         (group-blocks (getf data :group-blocks))
         (group-ns (getf data :group-ns))
         (per-sample (/ (median group-ns) (* group-blocks block-size))))
    (list :ns-per-sample per-sample
          :ns-per-block (* per-sample block-size)
          :max-ns-per-block (reduce #'max counted)
          :blocks (length counted)
          :groups (length group-ns)
          :group-blocks group-blocks)))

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
come :MAX-NS-PER-BLOCK and the group size: enough consecutive blocks to take
at least about 10 us on this machine (from the faster half of the blocks,
enlarged once if the groups' median falls short). The second run times whole
groups (ah_run_grouped: one clock read before and one after each group's
`process` calls). Returns a plist:
:NS-PER-SAMPLE, the median over groups of group time / group frames (per
frame: for a wrapper of several channels, all of them);
:NS-PER-BLOCK, that times BLOCK-SIZE;
:MAX-NS-PER-BLOCK, the slowest counted block (per block, not per group);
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
