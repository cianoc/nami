(in-package #:nami-sound)

;;;; Time-stretching (TIME-STRETCH) and pitch-shifting (PITCH-SHIFT).
;;;; Good method: :RUBBERBAND (offline two-pass R3 Finer with R2 Faster fallback).
;;;; Characterful bad methods: :GRANULAR, :OLA, :DROP-REPEAT, and :ZERO-ORDER.

(defun %pitch-amount->ratio (amount unit)
  "Converts pitch AMOUNT in UNIT (:SEMITONES, :CENTS, or :RATIO) to a positive
double-float frequency ratio."
  (check-type amount real)
  (ecase unit
    (:semitones (expt 2.0d0 (/ (float amount 1.0d0) 12.0d0)))
    (:cents     (expt 2.0d0 (/ (float amount 1.0d0) 1200.0d0)))
    (:ratio
     (unless (plusp amount)
       (error 'sound-error
              :message (format nil "pitch-shift: :RATIO amount must be positive, got ~S." amount)))
     (float amount 1.0d0))))

(defun %hann-window (n)
  (let ((w (make-array n :element-type 'double-float)))
    (if (<= n 1)
        (when (= n 1) (setf (aref w 0) 1.0d0))
        (dotimes (i n)
          (setf (aref w i)
                (* 0.5d0 (- 1.0d0 (cos (/ (* 2.0d0 pi i) (float (1- n) 1.0d0))))))))
    w))

(defun %ola-or-granular-channels (in-channels out-frames grain-frames jitter-frames
                                  pitch-scale seed &optional cancel-check)
  "Deterministic Hann overlap-add stretcher/pitch-shifter.
When JITTER-FRAMES = 0, performs plain unaligned OLA (smears and phases);
when JITTER-FRAMES > 0, performs deterministic granular synthesis with audible
grain scatter keyed by SEED. PITCH-SCALE != 1.0 resamples inside each grain."
  (let* ((nch (length in-channels))
         (in-frames (if (plusp nch) (length (aref in-channels 0)) 0))
         (out (allocate-f64-channels nch out-frames)))
    (when (or (zerop nch) (zerop in-frames) (zerop out-frames))
      (return-from %ola-or-granular-channels out))
    (let* ((g (max 16 (min grain-frames (max 16 in-frames) (max 16 out-frames))))
           (hop-out (max 1 (floor g 2)))
           (win (%hann-window g))
           (norm (make-array out-frames :element-type 'double-float :initial-element 0.0d0))
           (seed64 (logand (if (integerp seed) seed 20261220) #xFFFFFFFFFFFFFFFF))
           (ps (float pitch-scale 1.0d0))
           (max-src-start (max 0 (- in-frames (ceiling (* g ps)))))
           (last-in (1- in-frames)))
      (declare (type (simple-array double-float (*)) win norm)
               (type double-float ps))
      (loop for out-start from 0 below out-frames by hop-out
            for grain-idx from 0
            do (%check-cancel cancel-check)
               (when (zerop (logand grain-idx 15))
                 (%report-progress (/ (float out-start 1.0d0) (float (max 1 out-frames) 1.0d0))))
               (let* ((base-src (if (<= out-frames 1)
                                    0.0d0
                                    (* (/ (float out-start 1.0d0) (float out-frames 1.0d0))
                                       (float in-frames 1.0d0))))
                      (jit (if (plusp jitter-frames)
                               (* (float jitter-frames 1.0d0)
                                  (- (* 2.0d0 (%u64->unit-double
                                               (%splitmix64
                                                (logand (logxor seed64
                                                                (logand (* grain-idx #x9E3779B97F4A7C15)
                                                                        #xFFFFFFFFFFFFFFFF))
                                                        #xFFFFFFFFFFFFFFFF))))
                                     1.0d0))
                               0.0d0))
                      (src-start (max 0.0d0 (min (float max-src-start 1.0d0)
                                                 (+ base-src jit))))
                      (span (min g (- out-frames out-start))))
                 (dotimes (i span)
                   (let* ((wi (aref win i))
                          (oi (+ out-start i))
                          (spos (+ src-start (* (float i 1.0d0) ps)))
                          (i0 (min last-in (max 0 (floor spos))))
                          (i1 (min last-in (1+ i0)))
                          (frac (- spos (float i0 1.0d0))))
                     (incf (aref norm oi) wi)
                     (dotimes (c nch)
                       (let* ((src (aref in-channels c))
                              (dst (aref out c))
                              (val (+ (aref src i0) (* frac (- (aref src i1) (aref src i0))))))
                         (declare (type (simple-array double-float (*)) src dst))
                         (incf (aref dst oi) (* val wi))))))))
      ;; Normalise by accumulated Hann window sum
      (dotimes (i out-frames out)
        (let ((wsum (aref norm i)))
          (when (> wsum 1.0d-9)
            (let ((inv (/ 1.0d0 wsum)))
              (dotimes (c nch)
                (setf (aref (the (simple-array double-float (*)) (aref out c)) i)
                      (* (aref (the (simple-array double-float (*)) (aref out c)) i) inv))))))))))

(defun %drop-repeat-stretch-channels (in-channels out-frames block-frames &optional cancel-check)
  "Crudest digital time-stretch: drops or repeats whole blocks of BLOCK-FRAMES
samples with no crossfading or interpolation."
  (let* ((nch (length in-channels))
         (in-frames (if (plusp nch) (length (aref in-channels 0)) 0))
         (out (allocate-f64-channels nch out-frames)))
    (when (or (zerop nch) (zerop in-frames) (zerop out-frames))
      (return-from %drop-repeat-stretch-channels out))
    (let* ((blk (max 1 (min block-frames in-frames)))
           (n-out-blks (ceiling out-frames blk))
           (n-in-blks (max 1 (ceiling in-frames blk))))
      (dotimes (b n-out-blks out)
        (%check-cancel cancel-check)
        (when (zerop (logand b 15))
          (%report-progress (/ (float b 1.0d0) (float (max 1 n-out-blks) 1.0d0))))
        (let* ((out-off (* b blk))
               (in-blk (min (1- n-in-blks) (floor (* b n-in-blks) (max 1 n-out-blks))))
               (in-off (min (- in-frames blk) (* in-blk blk)))
               (len (min blk (- out-frames out-off) (- in-frames in-off))))
          (when (plusp len)
            (dotimes (c nch)
              (let ((src (aref in-channels c))
                    (dst (aref out c)))
                (declare (type (simple-array double-float (*)) src dst))
                (replace dst src :start1 out-off :end1 (+ out-off len)
                                 :start2 in-off :end2 (+ in-off len))))))))))

(defun %zero-order-stretch-channels (in-channels out-frames &optional cancel-check)
  "Zero-order sample drop/repeat with no interpolation at all."
  (let* ((nch (length in-channels))
         (in-frames (if (plusp nch) (length (aref in-channels 0)) 0))
         (out (allocate-f64-channels nch out-frames)))
    (when (or (zerop nch) (zerop in-frames) (zerop out-frames))
      (return-from %zero-order-stretch-channels out))
    (let ((last-in (1- in-frames))
          (total (float (max 1 (* nch out-frames)) 1.0d0)))
      (dotimes (c nch out)
        (%check-cancel cancel-check)
        (let ((src (aref in-channels c))
              (dst (aref out c))
              (base (* c out-frames)))
          (declare (type (simple-array double-float (*)) src dst))
          (dotimes (i out-frames)
            (when (zerop (logand i 8191))
              (%check-cancel cancel-check)
              (%report-progress (/ (float (+ base i) 1.0d0) total)))
            (let ((idx (min last-in (floor (* i in-frames) out-frames))))
              (setf (aref dst i) (aref src idx)))))
        (%report-progress (/ (float (* (1+ c) out-frames) 1.0d0) total))))))

(defun %zero-order-pitch-channels (in-channels pitch-scale out-frames block-frames &optional cancel-check)
  "Zero-order hold pitch shift (no interpolation at all): stretches via crude
block drop/repeat by PITCH-SCALE then resamples back to OUT-FRAMES with
zero-order hold."
  (let* ((in-frames (if (plusp (length in-channels)) (length (aref in-channels 0)) 0))
         (mid-frames (max 1 (round (* in-frames (float pitch-scale 1.0d0)))))
         (stretched (%drop-repeat-stretch-channels in-channels mid-frames block-frames cancel-check)))
    (%zero-order-stretch-channels stretched out-frames cancel-check)))

(defun %check-inapplicable-options (fn-name method supplied-alist allowed-keys)
  "Signals SOUND-ERROR if any (KEY . SUPPLIED-P) in SUPPLIED-ALIST has SUPPLIED-P
true and KEY is not in ALLOWED-KEYS for METHOD."
  (dolist (entry supplied-alist)
    (when (and (cdr entry) (not (member (car entry) allowed-keys)))
      (error 'sound-error
             :message (format nil "~A: option ~S does not apply to :METHOD ~S."
                              fn-name (car entry) method)))))

(defun %resolve-transient-reset-spec (spec sound who)
  "Validates :TRANSIENT-RESET SPEC against SOUND for WHO.
Returns NIL, T, or a sorted list of integer sample positions in [0, SOUND-FRAMES]."
  (cond
    ((null spec) nil)
    ((eq spec t) t)
    ((consp spec)
     (unless (and (listp (cdr spec)) (null (cdr (last spec))))
       (error 'sound-error
              :message (format nil "~A: :TRANSIENT-RESET must be NIL, T, or a proper list of hit times, got ~S."
                               who spec)))
     (let* ((sr (sound-rate sound))
            (n (sound-frames sound))
            (positions '()))
       (dolist (item spec)
         (let ((fr (handler-case (time->frames item sr)
                     (error (e)
                       (error 'sound-error
                              :message (format nil "~A: invalid hit time ~S in :TRANSIENT-RESET: ~A"
                                               who item e))))))
           (when (or (< fr 0) (> fr n))
             (error 'sound-error
                    :message (format nil "~A: hit time ~S (~D frames) in :TRANSIENT-RESET is outside [0, ~D]."
                                     who item fr n)))
           (push fr positions)))
       (sort (remove-duplicates positions) #'<)))
    (t
     (error 'sound-error
            :message (format nil "~A: :TRANSIENT-RESET must be NIL, T, or a list of hit times, got ~S."
                             who spec)))))

(defun %transient-reset-for-region (spec sound region who)
  "Validates :TRANSIENT-RESET SPEC in original SOUND coordinates and translates
any explicit hit-time list into REGION-local sample positions, ignoring hits
outside the region so all of SOUND-MARKS can be passed."
  (let ((resolved (%resolve-transient-reset-spec spec sound who)))
    (if (consp resolved)
        (multiple-value-bind (r-start r-end) (resolve-region sound region)
          (loop for p in resolved
                when (<= r-start p r-end)
                  collect (nami:samples (- p r-start))))
        resolved)))

(defun %default-pv-fft-size (sample-rate &optional (target-ms 43.0d0))
  "Returns the power of two nearest TARGET-MS at SAMPLE-RATE.
At 43 ms (default): 1024 at 22.05 kHz, 2048 at 44.1/48 kHz, 4096 at 96 kHz.
At 85 ms: 2048 at 22.05 kHz, 4096 at 44.1/48 kHz, 8192 at 96 kHz."
  (let ((target (max 64.0d0 (* 1.0d-3 (float target-ms 1.0d0) (float sample-rate 1.0d0)))))
    (max 64 (min 65536 (ash 1 (round (log target 2.0d0)))))))

(defun time-stretch (sound ratio &key (method :rubberband)
                                      (grain-size 0.05d0 grain-size-p)
                                      (jitter 0.01d0 jitter-p)
                                      (block-size 0.015d0 block-size-p)
                                      (seed 20261220 seed-p)
                                      (fft-size nil fft-size-p)
                                      (min-fft-size 512 min-fft-size-p)
                                      (max-fft-size 65536 max-fft-size-p)
                                      (hop nil hop-p)
                                      (window :hann window-p)
                                      (phase-locking :identity phase-locking-p)
                                      (transient-reset nil transient-reset-p)
                                      (channel-link t channel-link-p)
                                      region (crossfade *default-crossfade*))
  "Changes the duration of SOUND (or REGION) by RATIO without changing pitch,
returning a new lazy SOUND version. RATIO > 1 lengthens; 0 < RATIO < 1 shortens.
METHOD selects the algorithm:
- :RUBBERBAND (default) — offline two-pass R3 Finer with R2 Faster fallback
  (R3 repeats exactly; on macOS, R2's first stretch in a process can differ
  slightly from later ones);
- :PHASE-VOCODER — streaming STFT phase vocoder using the engine's FFT/IFFT and
  windows (:FFT-SIZE defaults to the power of two nearest 43 ms — 1024 at
  22.05 kHz, 2048 at 44.1/48 kHz, 4096 at 96 kHz; use 2048 for voice and
  percussion, 4096 for bass and notes below about 100 Hz, and a larger
  :FFT-SIZE for notes below about 50 Hz; :HOP defaults to FFT-SIZE/4 when
  RATIO >= 0.5 and scales to round(RATIO * FFT-SIZE/2) when RATIO < 0.5 so
  input steps stay <= FFT-SIZE/2 and short hits are not skipped; :WINDOW default
  :HANN, :PHASE-LOCKING :IDENTITY [default] or :NONE, :TRANSIENT-RESET NIL
  [default], T, or a list of hit times, :CHANNEL-LINK T [default] or NIL).
  Hop limits: :PHASE-LOCKING :NONE requires HOP <= FFT-SIZE/4; :IDENTITY allows
  up to FFT-SIZE/2, though hops above FFT-SIZE/4 degrade moving pitches (glides
  and vibrato); :RECT at HOP = FFT-SIZE is refused. An explicit :HOP is always
  honoured even when HOP/RATIO >= FFT-SIZE (which can attenuate or skip short
  hits); for crisp heavy shortening, :METHOD :RUBBERBAND is recommended. With
  :PHASE-LOCKING :NONE, steady tones can lose level (e.g. ~6 dB at 2x) across
  abrupt starts or onsets because unlocked adjacent bins drift out of phase;
  :IDENTITY avoids this.
  Timing (:TRANSIENT-RESET):
  - NIL (default): straight stretch.
  - T: automatic multi-band SuperFlux detection (85 ms Hann window, hits closer
    than about 60 ms are not separated). Meant for drums and percussion, though
    it can miss drum hits too (e.g. kicks and full-kit hits), miss hits near
    the start, weaken hits in the first 20 ms, place hits late on bass and
    keys, and miss soft or tonal attacks. Pass an explicit hit-time list when
    every hit matters.
  - A list of hit times in the original sound (any time unit accepted by
    TIME->FRAMES, e.g. seconds or NAMI:SAMPLES): passed straight to the time
    map with no detection. With :REGION, times still refer to the original
    sound and hits outside the region are ignored so all of a sound's marks
    can be passed. Bad or out-of-range times (for the original sound) signal
    SOUND-ERROR.
  Detected or supplied hits run through short 1:1 zones so hits land on time while
  audio between hits may shift by up to |RATIO - 1| times the zone length; zones
  shrink or drop so local stretch/compression never exceeds 2.5x the requested
  RATIO. Regions, marks, labels, and loops always follow the straight scaled map.
  Stereo: :CHANNEL-LINK T preserves inter-channel phase differences across
  channels but pulls detuned channels toward each other; :CHANNEL-LINK NIL
  avoids this while still sharing one transient time map so channels do not
  drift apart;
- :PAULSTRETCH — large-window extreme stretcher with deterministic SplitMix64
  random phases and incoherent-RMS WOLA (:FFT-SIZE default 16384, :WINDOW
  default :HANN, :SEED default 20261220, :CHANNEL-LINK T [default, preserves
  input IPD] or NIL [decorrelates channels]);
- :NESSSTRETCH — multi-resolution octave-band stretcher combining parallel
  powers-of-two FFT bands from :MIN-FFT-SIZE (default 512, top octave) up to
  :MAX-FFT-SIZE (default 65536, bottom band down to DC) with power-complementary
  sin/cos crossovers (:WINDOW default :HANN, :SEED default 20261220,
  :CHANNEL-LINK T or NIL), preserving sharp high-frequency timing while
  resolving closely spaced low partials;
- :GRANULAR — deterministic overlapping Hann grains (:GRAIN-SIZE, :JITTER, :SEED);
- :OLA — plain overlap-add with no phase alignment (:GRAIN-SIZE);
- :DROP-REPEAT — drops or repeats whole blocks (:BLOCK-SIZE, default 15 ms);
- :ZERO-ORDER — zero-order sample drop/repeat with no interpolation.

Supplying an option that does not apply to the chosen METHOD signals SOUND-ERROR.
Regions, marks, labels, and loops scale with the length change; regions
straddling a :REGION-scoped stretch continue across its boundaries. Exactness
is dropped.

Examples:
(let* ((s (make-silence 0.1d0 :sample-rate 48000 :format :f64))
       (st (time-stretch s 1.5d0)))
  (sound-frames st))
=> 7200

Examples (engine):
(let* ((s (add-mark (make-silence 0.2d0 :sample-rate 48000 :format :f64)
                    :hit 0.05d0))
       (hits (mapcar (lambda (m) (nami:samples (mark-position m)))
                     (sound-marks s)))
       (st (time-stretch s 1.5d0 :method :phase-vocoder :transient-reset hits)))
  (sound-frames st))
=> 14400"
  (check-type sound sound)
  (unless (and (realp ratio) (plusp ratio))
    (error 'sound-error
           :message (format nil "time-stretch: RATIO must be a positive real number, got ~S." ratio)))
  (unless (member method '(:rubberband :phase-vocoder :paulstretch :nessstretch
                           :granular :ola :drop-repeat :zero-order))
    (error 'sound-error
           :message (format nil "Unknown time-stretch method ~S; expected :RUBBERBAND, :PHASE-VOCODER, :PAULSTRETCH, :NESSSTRETCH, :GRANULAR, :OLA, :DROP-REPEAT, or :ZERO-ORDER."
                            method)))
  (let ((supplied (list (cons :grain-size grain-size-p)
                        (cons :jitter jitter-p)
                        (cons :block-size block-size-p)
                        (cons :seed seed-p)
                        (cons :fft-size fft-size-p)
                        (cons :min-fft-size min-fft-size-p)
                        (cons :max-fft-size max-fft-size-p)
                        (cons :hop hop-p)
                        (cons :window window-p)
                        (cons :phase-locking phase-locking-p)
                        (cons :transient-reset transient-reset-p)
                        (cons :channel-link channel-link-p)))
        (allowed (ecase method
                   (:rubberband    '())
                   (:phase-vocoder '(:fft-size :hop :window :phase-locking :transient-reset :channel-link))
                   (:paulstretch   '(:fft-size :window :seed :channel-link))
                   (:nessstretch   '(:min-fft-size :max-fft-size :window :seed :channel-link))
                   (:granular      '(:grain-size :jitter :seed))
                   (:ola           '(:grain-size))
                   (:drop-repeat   '(:block-size))
                   (:zero-order    '()))))
    (%check-inapplicable-options "time-stretch" method supplied allowed))
  (let* ((eff-fft-size (if fft-size-p
                           fft-size
                           (case method
                             (:paulstretch 16384)
                             (:phase-vocoder (%default-pv-fft-size (sound-rate sound)))
                             (otherwise 2048))))
         (eff-hop (or hop
                      (cond
                        ((and (eq method :phase-vocoder)
                              (integerp eff-fft-size) (>= eff-fft-size 4)
                              (< ratio 1/2))
                         (let ((q4 (floor eff-fft-size 4))
                               (min-h (if (>= eff-fft-size 256) 16 1)))
                           (max min-h (min q4 (round (* (float ratio 1.0d0)
                                                        (floor eff-fft-size 2)))))))
                        ((and (integerp eff-fft-size) (>= eff-fft-size 4))
                         (floor eff-fft-size 4))
                        (t
                         (max 1 (if (integerp eff-fft-size) (floor eff-fft-size 2) 1)))))))
    (when (eq method :phase-vocoder)
      (%validate-fft-size-and-hop eff-fft-size eff-hop "time-stretch")
      (%validate-window-spec window)
      (unless (member phase-locking '(:identity :none))
        (error 'sound-error
               :message (format nil "time-stretch: :PHASE-LOCKING must be :IDENTITY or :NONE, got ~S."
                                phase-locking)))
      (when (and (eq window :rect) (= eff-hop eff-fft-size))
        (error 'sound-error
               :message (format nil "time-stretch: :PHASE-VOCODER refuses :WINDOW :RECT at :HOP ~D (= :FFT-SIZE); use :HOP <= ~D."
                                eff-hop (floor eff-fft-size 4))))
      (if (eq phase-locking :none)
          (when (> eff-hop (floor eff-fft-size 4))
            (error 'sound-error
                   :message (format nil "time-stretch: :PHASE-VOCODER with :PHASE-LOCKING :NONE requires :HOP <= ~D (FFT-SIZE/4), got ~D."
                                    (floor eff-fft-size 4) eff-hop)))
          (when (> eff-hop (floor eff-fft-size 2))
            (error 'sound-error
                   :message (format nil "time-stretch: :PHASE-VOCODER with :PHASE-LOCKING :IDENTITY requires :HOP <= ~D (FFT-SIZE/2), got ~D."
                                    (floor eff-fft-size 2) eff-hop))))
      (when (%ensure-harness-loaded :if-missing :ignore)
        (%validate-wola-window-and-hop window eff-fft-size eff-hop)))
    (when (eq method :paulstretch)
      (%validate-fft-size-and-hop eff-fft-size
                                  (if (integerp eff-fft-size) (max 1 (floor eff-fft-size 2)) 1)
                                  "time-stretch")
      (%validate-window-spec window)
      (unless (integerp seed)
        (error 'sound-error
               :message (format nil "time-stretch: :SEED must be an integer, got ~S." seed))))
    (when (eq method :nessstretch)
      (%validate-fft-size-and-hop min-fft-size
                                  (if (integerp min-fft-size) (max 1 (floor min-fft-size 2)) 1)
                                  "time-stretch")
      (%validate-fft-size-and-hop max-fft-size
                                  (if (integerp max-fft-size) (max 1 (floor max-fft-size 2)) 1)
                                  "time-stretch")
      (when (< min-fft-size 64)
        (error 'sound-error
               :message (format nil "time-stretch: :NESSSTRETCH requires :MIN-FFT-SIZE >= 64, got ~S." min-fft-size)))
      (when (> min-fft-size max-fft-size)
        (error 'sound-error
               :message (format nil "time-stretch: :NESSSTRETCH requires :MIN-FFT-SIZE (~D) <= :MAX-FFT-SIZE (~D)."
                                min-fft-size max-fft-size)))
      (%validate-window-spec window)
      (unless (integerp seed)
        (error 'sound-error
               :message (format nil "time-stretch: :SEED must be an integer, got ~S." seed))))
    (if region
        (let ((reg-tr (when (eq method :phase-vocoder)
                        (%transient-reset-for-region transient-reset sound region "time-stretch"))))
          (apply-to-region
           sound region
           (lambda (sub)
             (ecase method
               (:rubberband    (time-stretch sub ratio :method :rubberband))
               (:phase-vocoder (time-stretch sub ratio :method :phase-vocoder
                                                       :fft-size eff-fft-size :hop eff-hop :window window
                                                       :phase-locking phase-locking
                                                       :transient-reset reg-tr
                                                       :channel-link channel-link))
               (:paulstretch   (time-stretch sub ratio :method :paulstretch
                                                       :fft-size eff-fft-size :window window
                                                       :seed seed :channel-link channel-link))
               (:nessstretch   (time-stretch sub ratio :method :nessstretch
                                                       :min-fft-size min-fft-size :max-fft-size max-fft-size
                                                       :window window :seed seed :channel-link channel-link))
               (:granular      (time-stretch sub ratio :method :granular
                                                       :grain-size grain-size :jitter jitter :seed seed))
               (:ola           (time-stretch sub ratio :method :ola :grain-size grain-size))
               (:drop-repeat   (time-stretch sub ratio :method :drop-repeat :block-size block-size))
               (:zero-order    (time-stretch sub ratio :method :zero-order))))
           :crossfade crossfade))
        (let* ((in-frames (sound-frames sound))
               (sr (sound-rate sound))
               (resolved-tr (when (eq method :phase-vocoder)
                              (%resolve-transient-reset-spec transient-reset sound "time-stretch")))
               (ratio-r (rational ratio))
               (out-frames (if (zerop in-frames)
                               0
                               (max 1 (round (* in-frames ratio-r)))))
               (g-frames (max 16 (time->frames grain-size sr)))
               (j-frames (max 0 (time->frames jitter sr)))
               (b-frames (max 1 (time->frames block-size sr)))
               (engine (when (eq method :rubberband) (rubberband-engine-version)))
               (alg-name (ecase method
                           (:rubberband    (if (eq engine :r3) "rubberband:r3" "rubberband:r2"))
                           (:phase-vocoder "nami:phase-vocoder")
                           (:paulstretch   "nami:paulstretch")
                           (:nessstretch   "nami:nessstretch")
                           (:granular      "nami:granular")
                           (:ola           "nami:ola")
                           (:drop-repeat   "nami:drop-repeat")
                           (:zero-order    "nami:zero-order")))
               (map (scaled-map sound out-frames))
               (extra (cond
                        (engine
                         (list :stretch-algorithm alg-name :rubberband-engine engine))
                        ((eq method :phase-vocoder)
                         (list :stretch-algorithm alg-name
                               :fft-size eff-fft-size :hop eff-hop :window window
                               :phase-locking phase-locking
                               :transient-reset (cond ((null resolved-tr) nil)
                                                      ((eq resolved-tr t) t)
                                                      (t :list))
                               :channel-link (and channel-link t)))
                        ((eq method :paulstretch)
                         (list :stretch-algorithm alg-name
                               :fft-size eff-fft-size :window window
                               :seed seed :channel-link (and channel-link t)))
                        ((eq method :nessstretch)
                         (list :stretch-algorithm alg-name
                               :min-fft-size min-fft-size :max-fft-size max-fft-size
                               :window window :seed seed :channel-link (and channel-link t)))
                        (t
                         (list :stretch-algorithm alg-name)))))
          (if (member method '(:paulstretch :nessstretch))
              ;; Stateless random-phase WOLA: evaluate piece-by-piece via :LOCAL
              ;; chunks in *AUDIO-CACHE* so extreme stretches (20x-200x) hold O(N_max)
              ;; memory instead of allocating the full output buffer.
              (make-local-sound
               sound
               (list :time-stretch (float ratio 1.0d0) :method method :algorithm alg-name)
               map
               (if (eq method :paulstretch)
                   (%make-paulstretch-chunk-fn sound out-frames eff-fft-size window seed channel-link)
                   (%make-nessstretch-chunk-fn sound out-frames min-fft-size max-fft-size window seed channel-link))
               :frames out-frames
               :pull-parent-p nil
               :extra-metadata extra)
              (make-whole-buffer-sound
               sound
               (list :time-stretch (float ratio 1.0d0) :method method :algorithm alg-name)
               map
               (lambda (parent cancel-check)
                 (case method
                   (:phase-vocoder
                    (%pv-stretch-sound parent out-frames eff-fft-size eff-hop window
                                       phase-locking resolved-tr channel-link cancel-check))
                   (otherwise
                    (let ((in (pull-frames parent 0 (sound-frames parent))))
                      (ecase method
                        (:rubberband
                         (%rubberband-process-channels in sr ratio 1.0d0 out-frames
                                                       :formants :shift :engine engine :cancel-check cancel-check))
                        (:granular
                         (%ola-or-granular-channels in out-frames g-frames j-frames 1.0d0 seed cancel-check))
                        (:ola
                         (%ola-or-granular-channels in out-frames g-frames 0 1.0d0 seed cancel-check))
                        (:drop-repeat
                         (%drop-repeat-stretch-channels in out-frames b-frames cancel-check))
                        (:zero-order
                         (%zero-order-stretch-channels in out-frames cancel-check)))))))
               :frames out-frames
               :extra-metadata extra))))))

(defun pitch-shift (sound amount &key (unit :semitones) (method :rubberband)
                                      (formants :shift formants-p)
                                      (grain-size 0.05d0 grain-size-p)
                                      (jitter 0.01d0 jitter-p)
                                      (block-size 0.015d0 block-size-p)
                                      (seed 20261220 seed-p)
                                      (fft-size nil fft-size-p)
                                      (hop nil hop-p)
                                      (window :hann window-p)
                                      (phase-locking :identity phase-locking-p)
                                      (transient-reset nil transient-reset-p)
                                      (channel-link t channel-link-p)
                                      region (crossfade *default-crossfade*))
  "Shifts the pitch of SOUND (or REGION) by AMOUNT in UNIT (:SEMITONES default,
:CENTS, or :RATIO) without changing duration, returning a new lazy SOUND
version. METHOD selects the algorithm:
- :RUBBERBAND (default) — offline two-pass R3 Finer with R2 Faster fallback
  (:FORMANTS :SHIFT or :KEEP);
- :PHASE-VOCODER — Nami's phase vocoder time-stretch followed by libsamplerate
  :BEST resampling back to exact duration (:FORMANTS :SHIFT or :KEEP;
  :FFT-SIZE scales with sample rate, defaulting to the power of two nearest
  85 ms for :FORMANTS :SHIFT [2048 at 22.05 kHz, 4096 at 44.1/48 kHz, 8192 at
  96 kHz] and nearest 43 ms for :FORMANTS :KEEP [1024 at 22.05 kHz, 2048 at
  44.1/48 kHz, 4096 at 96 kHz]; use 2048 for voice and percussion, 4096 for
  bass and notes below about 100 Hz — including :FFT-SIZE 4096 with :FORMANTS
  :KEEP for bass — and a larger :FFT-SIZE for notes below about 50 Hz;
  :HOP defaults to FFT-SIZE/4 and scales down below -12 semitones to keep input
  hop <= FFT-SIZE/2 when :HOP is omitted; :WINDOW default :HANN,
  :PHASE-LOCKING :IDENTITY or :NONE, :TRANSIENT-RESET default NIL, T for
  percussive auto-detection (can miss drum hits too, such as kicks and full-kit
  hits, as well as soft or tonal attacks), or a list of hit times in the
  original sound (with :REGION too; hits outside the region are ignored so all
  of a sound's marks can be passed), :CHANNEL-LINK T or NIL).
  Without a hit-time list (:TRANSIENT-RESET NIL), a hit's loudest point can
  land off time because input steps round to the STFT hop grid (measured across
  12 positions: -44 to +55 ms at -24 semitones, -12 to +24 ms at -12 semitones,
  and 0 to +10 ms at -5 semitones); an explicit hit-time list keeps error around
  0.5 ms.
  Shifting up anti-aliases cleanly via sinc resampling without foldback.
  Shifting down rolls off smoothly over the top 15% below Nyquist*ratio instead
  of leaving a brick-wall silence cliff (and does not refill above the cutoff
  from the original). With :FORMANTS :KEEP, the shifted sound is filtered by the
  ratio of original to shifted pitch-following Röbel & Rodet (2005) true
  envelopes (with smooth peak-gap bridging across wide polyphonic chasms, 20 ms
  gain smoothing that releases on attacks and note leaps, oversampled period
  estimation at <= 32 kHz so bright 8 and 16 kHz tones track cleanly,
  per-channel envelopes blended by spectral similarity under :CHANNEL-LINK T so
  different high notes on L and R stay balanced (alike stereo shares one joint
  envelope, while dense unlike stereo estimates per-channel envelopes and takes
  about 1.6x as long), envelope level held below the lowest partial after
  smoothing, and never mixing original audio back in).
  Formant correction fades out locally per bin for sparse partials spaced
  700-1000 Hz apart so high notes behave like :SHIFT even while a lower note
  plays underneath and equal-level high dyads keep both notes. :FORMANTS :KEEP
  can still be up to about 8 dB too loud around 400-700 Hz on tones whose lowest
  partial is the strongest, and on dense polyphonic chords where a low note's
  upper harmonics come within 16 dB of a simultaneous high note the high note
  can still lose level; it suits single voices and solo instruments, while for
  dense chords, full mixes, or piano at large shifts :METHOD :RUBBERBAND is
  recommended. A shift of 0 returns the input almost unchanged.
- :GRANULAR — deterministic overlapping Hann grains (:GRAIN-SIZE, :JITTER, :SEED);
- :OLA — plain overlap-add with no phase alignment (:GRAIN-SIZE);
- :DROP-REPEAT — block drop/repeat stretch + zero-order resample (:BLOCK-SIZE);
- :ZERO-ORDER — zero-order pitch shift with no interpolation (:BLOCK-SIZE).

Supplying an option that does not apply to the chosen METHOD signals SOUND-ERROR.
Duration, regions, marks, labels, and loops stay in place. Exactness is dropped.

Examples:
(let* ((s (make-silence 0.1d0 :sample-rate 48000 :format :f64))
       (ps (pitch-shift s 7 :unit :semitones)))
  (sound-frames ps))
=> 4800

Examples (engine):
(let* ((s (make-silence 0.1d0 :sample-rate 48000 :format :f64))
       (ps (pitch-shift s 7 :method :phase-vocoder :formants :keep)))
  (sound-frames ps))
=> 4800"
  (check-type sound sound)
  (unless (member unit '(:semitones :cents :ratio))
    (error 'sound-error
           :message (format nil "pitch-shift: UNIT must be :SEMITONES, :CENTS, or :RATIO, got ~S." unit)))
  (unless (member formants '(:shift :keep))
    (error 'sound-error
           :message (format nil "pitch-shift: FORMANTS must be :SHIFT or :KEEP, got ~S." formants)))
  (unless (member method '(:rubberband :phase-vocoder :granular :ola :drop-repeat :zero-order))
    (error 'sound-error
           :message (format nil "Unknown pitch-shift method ~S; expected :RUBBERBAND, :PHASE-VOCODER, :GRANULAR, :OLA, :DROP-REPEAT, or :ZERO-ORDER."
                            method)))
  (let ((supplied (list (cons :formants formants-p)
                        (cons :grain-size grain-size-p)
                        (cons :jitter jitter-p)
                        (cons :block-size block-size-p)
                        (cons :seed seed-p)
                        (cons :fft-size fft-size-p)
                        (cons :hop hop-p)
                        (cons :window window-p)
                        (cons :phase-locking phase-locking-p)
                        (cons :transient-reset transient-reset-p)
                        (cons :channel-link channel-link-p)))
        (allowed (ecase method
                   (:rubberband    '(:formants))
                   (:phase-vocoder '(:formants :fft-size :hop :window :phase-locking
                                     :transient-reset :channel-link))
                   (:granular      '(:grain-size :jitter :seed))
                   (:ola           '(:grain-size))
                   (:drop-repeat   '(:block-size))
                   (:zero-order    '(:block-size)))))
    (%check-inapplicable-options "pitch-shift" method supplied allowed))
  (let* ((pitch-scale (%pitch-amount->ratio amount unit))
         (eff-fft-size (if fft-size-p
                           fft-size
                           (%default-pv-fft-size (sound-rate sound)
                                                 (if (eq formants :keep) 43.0d0 85.0d0))))
         (eff-hop (or hop
                      (cond
                        ((and (eq method :phase-vocoder)
                              (integerp eff-fft-size) (>= eff-fft-size 4)
                              (< pitch-scale 0.5d0))
                         (let ((q4 (floor eff-fft-size 4))
                               (min-h (if (>= eff-fft-size 256) 16 1)))
                           (max min-h (min q4 (round (* (float pitch-scale 1.0d0)
                                                        (floor eff-fft-size 2)))))))
                        ((and (integerp eff-fft-size) (>= eff-fft-size 4))
                         (floor eff-fft-size 4))
                        (t
                         (max 1 (if (integerp eff-fft-size) (floor eff-fft-size 2) 1)))))))
    (when (eq method :phase-vocoder)
      (when (or (< pitch-scale (/ 1.0d0 256.0d0)) (> pitch-scale 256.0d0))
        (error 'sound-error
               :message (format nil "pitch-shift: :PHASE-VOCODER ratio ~,6F is outside supported range [1/256, 256]."
                                pitch-scale)))
      (%validate-fft-size-and-hop eff-fft-size eff-hop "pitch-shift")
      (%validate-window-spec window)
      (unless (member phase-locking '(:identity :none))
        (error 'sound-error
               :message (format nil "pitch-shift: :PHASE-LOCKING must be :IDENTITY or :NONE, got ~S."
                                phase-locking)))
      (when (and (eq window :rect) (= eff-hop eff-fft-size))
        (error 'sound-error
               :message (format nil "pitch-shift: :PHASE-VOCODER refuses :WINDOW :RECT at :HOP ~D (= :FFT-SIZE); use :HOP <= ~D."
                                eff-hop (floor eff-fft-size 4))))
      (if (eq phase-locking :none)
          (when (> eff-hop (floor eff-fft-size 4))
            (error 'sound-error
                   :message (format nil "pitch-shift: :PHASE-VOCODER with :PHASE-LOCKING :NONE requires :HOP <= ~D (FFT-SIZE/4), got ~D."
                                    (floor eff-fft-size 4) eff-hop)))
          (when (> eff-hop (floor eff-fft-size 2))
            (error 'sound-error
                   :message (format nil "pitch-shift: :PHASE-VOCODER with :PHASE-LOCKING :IDENTITY requires :HOP <= ~D (FFT-SIZE/2), got ~D."
                                    (floor eff-fft-size 2) eff-hop))))
      (when (%ensure-harness-loaded :if-missing :ignore)
        (%validate-wola-window-and-hop window eff-fft-size eff-hop)))
    (if region
        (let ((reg-tr (when (eq method :phase-vocoder)
                        (%transient-reset-for-region transient-reset sound region "pitch-shift"))))
          (apply-to-region
           sound region
           (lambda (sub)
             (ecase method
               (:rubberband    (pitch-shift sub amount :unit unit :method :rubberband :formants formants))
               (:phase-vocoder (pitch-shift sub amount :unit unit :method :phase-vocoder
                                                       :formants formants :fft-size eff-fft-size
                                                       :hop eff-hop :window window
                                                       :phase-locking phase-locking
                                                       :transient-reset reg-tr
                                                       :channel-link channel-link))
               (:granular      (pitch-shift sub amount :unit unit :method :granular
                                                       :grain-size grain-size :jitter jitter :seed seed))
               (:ola           (pitch-shift sub amount :unit unit :method :ola :grain-size grain-size))
               (:drop-repeat   (pitch-shift sub amount :unit unit :method :drop-repeat :block-size block-size))
               (:zero-order    (pitch-shift sub amount :unit unit :method :zero-order :block-size block-size))))
           :crossfade crossfade))
        (let* ((frames (sound-frames sound))
               (sr (sound-rate sound))
               (resolved-tr (when (eq method :phase-vocoder)
                              (%resolve-transient-reset-spec transient-reset sound "pitch-shift")))
               (g-frames (max 16 (time->frames grain-size sr)))
               (j-frames (max 0 (time->frames jitter sr)))
               (b-frames (max 1 (time->frames block-size sr)))
               (engine (when (eq method :rubberband) (rubberband-engine-version)))
               (alg-name (ecase method
                           (:rubberband    (if (eq engine :r3) "rubberband:r3" "rubberband:r2"))
                           (:phase-vocoder "nami:phase-vocoder")
                           (:granular      "nami:granular")
                           (:ola           "nami:ola")
                           (:drop-repeat   "nami:drop-repeat")
                           (:zero-order    "nami:zero-order")))
               (extra (cond
                        (engine
                         (list :pitch-algorithm alg-name :rubberband-engine engine :formants formants))
                        ((eq method :phase-vocoder)
                         (list :pitch-algorithm alg-name :formants formants
                               :fft-size eff-fft-size :hop eff-hop :window window
                               :phase-locking phase-locking
                               :transient-reset (cond ((null resolved-tr) nil)
                                                      ((eq resolved-tr t) t)
                                                      (t :list))
                               :channel-link (and channel-link t)))
                        (t
                         (list :pitch-algorithm alg-name)))))
          (make-whole-buffer-sound
           sound
           (list :pitch-shift (float amount 1.0d0) :unit unit :method method
                 :formants formants :algorithm alg-name)
           (identity-map sound)
           (lambda (parent cancel-check)
             (case method
               (:phase-vocoder
                (%pv-pitch-shift-sound parent pitch-scale eff-fft-size eff-hop window
                                       phase-locking resolved-tr formants channel-link cancel-check))
               (otherwise
                (let ((in (pull-frames parent 0 (sound-frames parent))))
                  (ecase method
                    (:rubberband
                     (%rubberband-process-channels in sr 1.0d0 pitch-scale frames
                                                   :formants formants :engine engine :cancel-check cancel-check))
                    (:granular
                     (%ola-or-granular-channels in frames g-frames j-frames pitch-scale seed cancel-check))
                    (:ola
                     (%ola-or-granular-channels in frames g-frames 0 pitch-scale seed cancel-check))
                    (:drop-repeat
                     (%zero-order-pitch-channels in pitch-scale frames b-frames cancel-check))
                    (:zero-order
                     (%zero-order-pitch-channels in pitch-scale frames (max 1 (floor b-frames 2)) cancel-check)))))))
           :frames frames
           :extra-metadata extra)))))
