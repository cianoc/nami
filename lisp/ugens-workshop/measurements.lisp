;;;; Measurement helpers: a filter under an audio-rate cutoff sweep, the
;;;; static curve and the step response of dynamics ugens, and RT60 from an
;;;; impulse response. Plain Lisp over the harness (nami-engine/measure).

(in-package #:nami-ugens-workshop)

(defun rms-db (signal &key (start 0) (end (length signal)))
  "The RMS of SIGNAL's samples START to END, in dB relative to 1."
  (let ((sum 0d0))
    (loop for i from start below end
          do (incf sum (expt (float (aref signal i) 1d0) 2)))
    (* 10 (log (/ sum (- end start)) 10d0))))

(defun sine-signal (frames hz amplitude sample-rate)
  (let ((x (make-array frames :element-type 'double-float)))
    (dotimes (i frames x)
      (setf (aref x i) (* amplitude (sin (/ (* 2 pi hz i) sample-rate)))))))

(defvar *sweep-counter* 0)

(defun run-sweep-synth (ugen args cutoff-input source-form sweep-form frames sample-rate)
  "Defines a synth calling UGEN on SOURCE-FORM with its CUTOFF-INPUT set to
SWEEP-FORM and ARGS (a plist of its other inputs), runs it for FRAMES at
SAMPLE-RATE and returns its output."
  (let ((name (intern (format nil "FILTER-SWEEP-~D" (incf *sweep-counter*)) '#:nami-ugens-workshop)))
    (eval `(defsynth ,name ()
             (out 0 (,ugen ,source-form ,cutoff-input ,sweep-form ,@args))))
    (first (measure:run-synthdef name :frames frames :sample-rate sample-rate))))

(defun window-peak (signal end width)
  "The largest |x| of the WIDTH samples of SIGNAL ending at END, and the
index of the sample where it is (the last, on a tie)."
  (let ((peak -1d0) (at end))
    (loop for k from (- end (1- width)) to end
          do (when (>= (abs (aref signal k)) peak)
               (setf peak (abs (aref signal k)) at k)))
    (values peak at)))

(defun measure-filter-sweep (ugen-spec &key (cutoff-input :freq) (from 20) (to 20000)
                                            (seconds 4) (sample-rate 48000) (level 1/2)
                                            (probes '(110.3d0 1234.5d0 5432.1d0)))
  "Sweeps the cutoff of the filter UGEN-SPEC, (ugen-name . plist of its
other inputs), exponentially from FROM to TO Hz over SECONDS, at audio rate
(computed per sample inside the synth), and measures it. The cutoff input
is CUTOFF-INPUT (a keyword); the filter's first input is its audio input.
Returns a plist:

- :STABLE, true when the output, driven by a saw at 97.3 Hz of amplitude
  LEVEL, stays finite and within 1e6 (MEASURE:STABLE-P);
- :PEAK, that output's largest |y|;
- :TRACKING, for each probe frequency in PROBES, a sine of amplitude LEVEL
  through the same sweep: (probe cutoff cents), where CUTOFF is the swept
  cutoff at the moment the output's level crosses −3 dB relative to LEVEL
  (its level is the largest |y| over the last two periods of the probe,
  every 1/16 of the window; the crossing's time is that of the sample
  where the largest |y| is when the level rises, and the window's end when
  it falls), and CENTS is 1200 log2(cutoff / probe).
  For a lowpass or highpass whose cutoff is its −3 dB point, CENTS is the
  tracking error, the filter's lag behind the sweep included. NIL for a
  probe whose level never crosses.

Examples:
(let ((r (measure-filter-sweep '(workshop-lowpass) :seconds 1 :probes '(1234.5d0))))
  (list (getf r :stable) (< (getf r :peak) 1) (length (getf r :tracking))))
=> (T T 1)"
  (destructuring-bind (ugen &rest args) ugen-spec
    (let* ((frames (round (* seconds sample-rate)))
           (sweep `(* ,(float from 1d0)
                      (exp (* ,(log (/ (float to 1d0) from)) (phase-advance ,(/ 1 seconds))))))
           (driven (run-sweep-synth ugen args cutoff-input `(* ,level (saw 97.3d0))
                                    sweep frames sample-rate))
           (threshold (* level (expt 10 (/ -3 20d0)))))
      (list :stable (measure:stable-p driven)
            :peak (reduce #'max driven :key #'abs)
            :tracking
            (loop for probe in probes
                  collect
                  (let* ((out (run-sweep-synth ugen args cutoff-input
                                               `(* ,level (sin-osc ,probe)) sweep frames sample-rate))
                         (width (ceiling (* 2 sample-rate) probe))
                         (hop (max 1 (floor width 16)))
                         (start (1- width))
                         (above (>= (window-peak out start width) threshold))
                         (at (loop for i from start below frames by hop
                                   do (multiple-value-bind (peak where) (window-peak out i width)
                                        (unless (eq above (>= peak threshold))
                                          (return (if above i where)))))))
                    (if at
                        (let* ((time (/ at sample-rate))
                               (cutoff (* from (expt (/ to from) (/ time seconds)))))
                          (list probe (float cutoff 1d0)
                                (* 1200 (log (/ cutoff probe) 2d0))))
                        (list probe nil nil))))))))

(defun measure-gain-reduction (ugen-spec &key (levels-db '(-60 -50 -40 -30 -20 -10 0))
                                              (hz 997.3d0) (seconds 1) (sample-rate 48000))
  "The static input/output curve of the dynamics ugen UGEN-SPEC, (ugen-name
. plist of its parameters): for each level in LEVELS-DB, a sine at HZ whose
RMS is that level (dB relative to 1) goes into its first audio input for
SECONDS, and the RMS of input and output over the second half (after the
detector has settled) is measured. Returns a list, one per level, of
(input-db output-db gain-db), gain-db being output-db − input-db: negative
where the ugen reduces the gain. Read threshold, ratio and knee from where
and how the gain changes.

Examples:
(mapcar (lambda (row) (format nil \"~,1F\" (third row)))
        (measure-gain-reduction '(workshop-lowpass :freq 997.3) :levels-db '(-20 0) :seconds 1/10))
=> (\"-3.0\" \"-3.0\")"
  (let ((frames (round (* seconds sample-rate))))
    (loop for level in levels-db
          collect (let* ((in (sine-signal frames hz (* (sqrt 2d0) (expt 10 (/ level 20d0))) sample-rate))
                         (out (measure:ugen-output ugen-spec frames :inputs (list in)
                                                                    :sample-rate sample-rate))
                         (in-db (rms-db in :start (floor frames 2)))
                         (out-db (rms-db out :start (floor frames 2))))
                    (list in-db out-db (- out-db in-db))))))

(defun crossing-time (signal start end threshold rising sample-rate)
  "Seconds from sample START, counting START's sample as the first after
the step, until SIGNAL first reaches THRESHOLD (from below when RISING,
else from above) before END, interpolated linearly between samples. NIL
when it does not."
  (loop for i from start below end
        for prev = (if (> i start) (aref signal (1- i)) nil)
        when (if rising (>= (aref signal i) threshold) (<= (aref signal i) threshold))
          return (let ((frac (if prev
                                 (/ (- threshold prev) (- (aref signal i) prev))
                                 1)))
                   (/ (+ (- i start) frac) sample-rate))))

(defun measure-attack-release (ugen-spec &key (low 0) (high 1) (seconds 1/2) (sample-rate 48000)
                                              (fraction (- 1 (exp -1d0))))
  "The step response of UGEN-SPEC, (ugen-name . plist of its parameters),
whose output is a level, such as an envelope follower's or a gain
computer's: its first audio input is LOW for SECONDS, HIGH for SECONDS,
then LOW for SECONDS. Returns a plist:

- :ATTACK, seconds from the step up until the output has covered FRACTION
  (default 1 − 1/e, about 63%) of its change, from its value at the end of
  the first segment to its value at the end of the second;
- :RELEASE, the same for the step down, to the value at the end;
- :OVERSHOOT, how far the output went beyond its settled value during the
  second segment, as a fraction of the change (0 when it never did).

The step's own sample counts as the first: a one-pole of time constant τ
crosses 1 − 1/e at τ exactly. Make SECONDS at least ten times the longest
time constant, so that each segment settles: the times are measured
against the values at the segments' ends.

Examples:
(let ((r (measure-attack-release '(env-follow-ar-peak :attack 1/100 :release 1/20))))
  (list (format nil \"~,4F\" (getf r :attack)) (format nil \"~,4F\" (getf r :release)) (getf r :overshoot)))
=> (\"0.0100\" \"0.0500\" 0)"
  (let* ((n (round (* seconds sample-rate)))
         (in (make-array (* 3 n) :element-type 'double-float)))
    (dotimes (i (* 3 n))
      (setf (aref in i) (float (if (< -1 (- i n) n) high low) 1d0)))
    (let* ((out (measure:ugen-output ugen-spec (* 3 n) :inputs (list in) :sample-rate sample-rate))
           (before (aref out (1- n)))
           (settled (aref out (1- (* 2 n))))
           (after (aref out (1- (* 3 n))))
           (rising (> settled before))
           (extreme (loop for i from n below (* 2 n)
                          for y = (aref out i)
                          if rising maximize y else minimize y))
           (overshoot (/ (- extreme settled) (- settled before))))
      (list :attack (crossing-time out n (* 2 n) (+ before (* fraction (- settled before)))
                                   rising sample-rate)
            :release (crossing-time out (* 2 n) (* 3 n) (+ settled (* fraction (- after settled)))
                                    (> after settled) sample-rate)
            :overshoot (if (plusp overshoot) overshoot 0)))))

(defun measure-rt60 (signal &key (sample-rate 48000) (from -5) (to -35) band (q 1.4d0))
  "The reverberation time of the impulse response SIGNAL (a vector of
reals): its Schroeder backward integral, E(t) = the energy from t to the
end, in dB relative to E(0), has a straight line fitted (least squares)
over the samples where it is between FROM and TO dB, and the time that
line takes to fall 60 dB is returned (default −5 to −35 dB: T30). The
second value is the line's slope in dB per second. With BAND, a frequency
in Hz, SIGNAL is first filtered by BPF at BAND with Q. Signals an error if
the integral never falls to TO.

Examples:
(let ((h (make-array 48000 :element-type 'double-float)))
  (dotimes (i 48000) (setf (aref h i) (expt 10 (/ (* -3 i) 24000d0))))
  (format nil \"~,3F s\" (measure-rt60 h)))
=> \"0.500 s\""
  (let* ((signal (if band
                     (measure:ugen-output `(bpf :freq ,band :q ,q) (length signal)
                                          :inputs (list (map '(vector double-float)
                                                             (lambda (x) (float x 1d0)) signal))
                                          :sample-rate sample-rate)
                     signal))
         (n (length signal))
         (energy (make-array n :element-type 'double-float)))
    (loop with sum = 0d0
          for i from (1- n) downto 0
          do (incf sum (expt (float (aref signal i) 1d0) 2))
             (setf (aref energy i) sum))
    (let ((total (aref energy 0))
          (sx 0d0) (sy 0d0) (sxx 0d0) (sxy 0d0) (count 0))
      (dotimes (i n)
        (let ((db (if (plusp (aref energy i))
                      (* 10 (log (/ (aref energy i) total) 10d0))
                      most-negative-double-float)))
          (when (<= to db from)
            (let ((x (/ i (float sample-rate 1d0))))
              (incf sx x) (incf sy db) (incf sxx (* x x)) (incf sxy (* x db)) (incf count)))))
      (when (< count 2)
        (error "measure-rt60: the integral does not fall from ~D to ~D dB." from to))
      (let ((slope (/ (- (* count sxy) (* sx sy)) (- (* count sxx) (* sx sx)))))
        (values (/ -60 slope) slope)))))
