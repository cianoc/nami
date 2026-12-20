(in-package #:nami-engine/measure)

;;; Deterministic test signals. Every generator returns a fresh
;;; (simple-array double-float (*)); none uses CL:RANDOM.

(defun make-signal (n &optional (initial 0d0))
  (check-type n (integer 0))
  (make-array n :element-type 'double-float :initial-element initial))

(defun clip-index (i n) (and (< -1 i n) i))

;;; Basic shapes

(defun impulse (n &key (at 0) (amp 1d0))
  "Returns N zeros with AMP at sample AT (none when AT is outside the signal).

Examples:
(impulse 4 :at 1)
=> #(0.0d0 1.0d0 0.0d0 0.0d0)"
  (let ((x (make-signal n)))
    (when (clip-index at n) (setf (aref x at) (float amp 1d0)))
    x))

(defun step-signal (n &key (at 0))
  "Returns N samples: zeros before sample AT, ones from AT on.

Examples:
(step-signal 4 :at 2)
=> #(0.0d0 0.0d0 1.0d0 1.0d0)"
  (let ((x (make-signal n)))
    (loop for i from (max at 0) below n do (setf (aref x i) 1d0))
    x))

(defun dc (n value)
  "Returns N samples of the constant VALUE (a real, as a double-float).

Examples:
(dc 3 1/2)
=> #(0.5d0 0.5d0 0.5d0)"
  (make-signal n (float value 1d0)))

(defun silence (n)
  "Returns N zeros.

Examples:
(silence 2)
=> #(0.0d0 0.0d0)"
  (make-signal n))

;;; Tones

(defun bin-sine (n bin &key (fft-size n) (amp 1d0) (phase 0d0))
  "AMP * sin(2 pi BIN i / FFT-SIZE + PHASE): exactly on bin BIN of an FFT-SIZE
transform. The angle is reduced mod 2 pi in exact integer arithmetic first.
Returns N samples.

Examples:
(bin-sine 4 1)
=> #(0.0d0 1.0d0 1.2246467991473532d-16 -1.0d0)"
  (let ((x (make-signal n)))
    (dotimes (i n x)
      (let ((turns (/ (mod (* bin i) fft-size) fft-size)))
        (setf (aref x i)
              (* amp (sin (+ (* 2 pi (float turns 1d0)) phase))))))))

(defun multitone (n bins &key (fft-size n) (amp 1d0))
  "Returns N samples, the sum of a BIN-SINE per element of BINS, each of
amplitude AMP/(length BINS).

Examples:
(multitone 4 '(1 2) :amp 2)
=> #(0.0d0 1.0000000000000002d0 1.2246467991473532d-16 -0.9999999999999999d0)"
  (let ((x (make-signal n))
        (a (/ amp (max 1 (length bins)))))
    (dolist (b bins x)
      (let ((s (bin-sine n b :fft-size fft-size :amp a)))
        (dotimes (i n) (incf (aref x i) (aref s i)))))))

;;; Sweeps

(defun linear-sweep (n f0 f1 sr)
  "Returns a unit-amplitude sine sweeping linearly from F0 to F1 Hz over N
samples at sample rate SR.

Examples:
(length (linear-sweep 480 100 1000 48000))
=> 480"
  (let ((x (make-signal n))
        (tt (/ n (float sr 1d0))))
    (dotimes (i n x)
      (let ((time (/ i (float sr 1d0))))
        (setf (aref x i)
              (sin (* 2 pi (+ (* f0 time) (* (/ (- f1 f0) (* 2 tt)) time time)))))))))

(defun exp-sweep-constants (n f0 f1 sr)
  (let* ((tt (/ n (float sr 1d0)))
         (ratio (log (/ (float f1 1d0) f0)))
         (k (/ (* 2 pi f0 tt) ratio))
         (l (/ tt ratio)))
    (values k l)))

(defun exp-sweep (n f0 f1 sr &key (fade 0))
  "Farina's exponential sweep, sin(K (exp(t/L) - 1)), from F0 to F1 Hz over N
samples. FADE (samples, default 0: none) applies a half-Hann fade-in and
fade-out of that length, which tames the ripple of the abrupt ends.
Returns N samples at sample rate SR.

Examples:
(length (exp-sweep 4800 20 20000 48000 :fade 64))
=> 4800"
  (multiple-value-bind (k l) (exp-sweep-constants n f0 f1 sr)
    (let ((x (make-signal n)))
      (dotimes (i n)
        (setf (aref x i) (sin (* k (- (exp (/ (/ i (float sr 1d0)) l)) 1d0)))))
      (dotimes (i (min fade (floor n 2)) x)
        (let ((w (* 0.5d0 (- 1d0 (cos (/ (* pi i) fade))))))
          (setf (aref x i) (* w (aref x i))
                (aref x (- n 1 i)) (* w (aref x (- n 1 i)))))))))

(defun exp-sweep-inverse (n f0 f1 sr)
  "The inverse filter of `exp-sweep`: the sweep reversed in time with an
amplitude envelope exp((t - T)/L), t measured along the original sweep: it
starts at 1 (the sweep's highest frequency) and falls 6 dB per octave of time,
which flattens the sweep's 1/sqrt(f) spectrum. Convolving the two gives a
band-limited impulse at lag N-1. Returns N samples.

Examples:
(length (exp-sweep-inverse 4800 20 20000 48000))
=> 4800"
  (multiple-value-bind (k l) (exp-sweep-constants n f0 f1 sr)
    (let ((x (make-signal n)))
      (dotimes (i n x)
        (let ((time (/ (- n 1 i) (float sr 1d0))))
          (setf (aref x i) (* (exp (/ (- time (/ n (float sr 1d0))) l))
                              (sin (* k (- (exp (/ time l)) 1d0))))))))))

;;; Noise: xoshiro256** (Blackman and Vigna, public domain), state seeded by
;;; four splitmix64 outputs. Outputs are identical across platforms.

(defmacro u64 (form) `(ldb (byte 64 0) ,form))

(defun white-noise (n &key (seed 1))
  "Returns N samples in [-1, 1): (u >> 11) * 2^-53 * 2 - 1 from xoshiro256**
seeded through splitmix64 from SEED. The same SEED gives the same samples
on every platform.

Examples:
(white-noise 3)
=> #(0.40584366631770097d0 0.04087323987771385d0 0.148211400039445d0)
(every (lambda (x) (<= -1 x 1)) (white-noise 1000 :seed 7))
=> T"
  (check-type seed integer)
  (let ((x (make-signal n))
        (sm (ldb (byte 64 0) seed))
        (s0 0) (s1 0) (s2 0) (s3 0))
    (declare (type (unsigned-byte 64) sm s0 s1 s2 s3))
    (flet ((splitmix ()
             (setf sm (u64 (+ sm #x9e3779b97f4a7c15)))
             (let ((z sm))
               (declare (type (unsigned-byte 64) z))
               (setf z (u64 (* (logxor z (ash z -30)) #xbf58476d1ce4e5b9)))
               (setf z (u64 (* (logxor z (ash z -27)) #x94d049bb133111eb)))
               (logxor z (ash z -31)))))
      (setf s0 (splitmix) s1 (splitmix) s2 (splitmix) s3 (splitmix)))
    (flet ((rotl (v k)
             (declare (type (unsigned-byte 64) v) (type (integer 0 63) k))
             (u64 (logior (ash v k) (ash v (- k 64))))))
      (declare (inline rotl))
      (dotimes (i n x)
        (let ((result (u64 (* (rotl (u64 (* s1 5)) 7) 9)))
              (tmp (u64 (ash s1 17))))
          (declare (type (unsigned-byte 64) result tmp))
          (setf s2 (logxor s2 s0)
                s3 (logxor s3 s1)
                s1 (logxor s1 s2)
                s0 (logxor s0 s3)
                s2 (logxor s2 tmp)
                s3 (rotl s3 45))
          (setf (aref x i)
                (- (* (float (ash result -11) 1d0) (scale-float 1d0 -53) 2d0) 1d0)))))))

(defun pink-noise (n &key (seed 1))
  "Paul Kellett's refined pink-noise filter applied to `white-noise`, scaled by
0.11 as in the published code. Returns N samples.

Examples:
(pink-noise 2)
=> #(0.07353498273106943d0 0.05071233128734874d0)"
  (let ((w (white-noise n :seed seed))
        (x (make-signal n))
        (b0 0d0) (b1 0d0) (b2 0d0) (b3 0d0) (b4 0d0) (b5 0d0) (b6 0d0))
    (declare (type double-float b0 b1 b2 b3 b4 b5 b6))
    (dotimes (i n x)
      (let ((white (aref w i)))
        (setf b0 (+ (* 0.99886d0 b0) (* white 0.0555179d0))
              b1 (+ (* 0.99332d0 b1) (* white 0.0750759d0))
              b2 (+ (* 0.96900d0 b2) (* white 0.1538520d0))
              b3 (+ (* 0.86650d0 b3) (* white 0.3104856d0))
              b4 (+ (* 0.55000d0 b4) (* white 0.5329522d0))
              b5 (- (* -0.7616d0 b5) (* white 0.0168980d0)))
        (setf (aref x i) (* 0.11d0 (+ b0 b1 b2 b3 b4 b5 b6 (* white 0.5362d0))))
        (setf b6 (* white 0.115926d0))))))

;;; Bursts and extremes

(defun burst (n &key (at 0) (length 64) (freq 1000d0) (sr 48000))
  "Returns N samples holding a Hann-windowed sine burst of FREQ Hz (at sample
rate SR) and LENGTH samples starting at AT; zeros elsewhere.

Examples:
(position-if #'plusp (burst 16 :at 4 :length 8))
=> 5"
  (let ((x (make-signal n)))
    (dotimes (j length x)
      (let ((i (+ at j)))
        (when (clip-index i n)
          (setf (aref x i)
                (* (sin (* 2 pi freq (/ j (float sr 1d0))))
                   (* 0.5d0 (- 1d0 (cos (/ (* 2 pi j) length)))))))))))

(defun click (n &key (at 0))
  "Returns N samples holding a DC-free click: +1 at AT, -1 at AT+1.

Examples:
(click 4 :at 1)
=> #(0.0d0 1.0d0 -1.0d0 0.0d0)"
  (let ((x (make-signal n)))
    (when (clip-index at n) (setf (aref x at) 1d0))
    (when (clip-index (1+ at) n) (setf (aref x (1+ at)) -1d0))
    x))

(defun denormal-tail (n)
  "An exponential decay from 1 whose last sample is about 1e-315, so it
crosses the subnormal range (below 2.2e-308) before the end. Returns N
samples.

Examples:
(let ((x (denormal-tail 1000)))
  (list (aref x 0) (< 0 (aref x 999) least-positive-normalized-double-float)))
=> (1.0d0 T)"
  (let ((x (make-signal n))
        (rate (if (> n 1) (/ (log 1d-315) (1- n)) 0d0)))
    (dotimes (i n x)
      (setf (aref x i) (exp (* rate i))))))

(defun special-values ()
  "An alist of name -> 64-sample signal: :nan, :+inf, :-inf, :huge (1d300),
:tiny (least-positive-normalized-double-float).

Examples:
(mapcar #'car (special-values))
=> (:NAN :+INF :-INF :HUGE :TINY)"
  (list (cons :nan (make-signal 64 (sb-kernel:make-double-float #x7ff80000 0)))
        (cons :+inf (make-signal 64 sb-ext:double-float-positive-infinity))
        (cons :-inf (make-signal 64 sb-ext:double-float-negative-infinity))
        (cons :huge (make-signal 64 1d300))
        (cons :tiny (make-signal 64 least-positive-normalized-double-float))))

;;; Parameter changes (event lists for `run-synthdef`: (position param value))

(defun param-step (param value at)
  "Returns an event list for RUN-SYNTHDEF's :EVENTS with one event: PARAM
set to VALUE at sample AT.

Examples:
(param-step :freq 880 100)
=> ((100 :FREQ 880))"
  (list (list at param value)))

(defun param-ramp (param from to start end &key (steps 64))
  "STEPS events moving PARAM from FROM (at START) to TO (at END), linearly in
value and position, as an event list for RUN-SYNTHDEF's :EVENTS.

Examples:
(param-ramp :freq 100 400 0 30 :steps 4)
=> ((0 :FREQ 100.0d0) (10 :FREQ 200.0d0) (20 :FREQ 300.0d0) (30 :FREQ 400.0d0))"
  (check-type steps (integer 1))
  (loop for k below steps
        for frac = (if (= steps 1) 1d0 (/ k (float (1- steps) 1d0)))
        collect (list (round (+ start (* frac (- end start))))
                      param
                      (+ from (* frac (- to from))))))
