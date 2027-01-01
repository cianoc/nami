(in-package #:nami-sound)

;;;; Two-sound spectral operations (S2c):
;;;; - Shared input compatibility, :LENGTH, :REGION, and :AMOUNT validators (Task 1)
;;;; - CROSS-SYNTHESISE (Task 2)
;;;; - MORPH-SPECTRUM   (Task 3)
;;;;
;;;; Implemented cleanly from scratch under GPL-3.0-or-later.

;;; Shared S2c validators

(defun %validate-s2c-length (length who)
  "Validates :LENGTH keyword for two-sound spectral ops (:MIN or :MAX)."
  (unless (member length '(:min :max))
    (error 'sound-error
           :message (format nil "~A: :LENGTH must be :MIN or :MAX, got ~S." who length)))
  length)

(defun %check-unit-amount (val who context)
  "Validates that VAL is a finite real in [0, 1], returning it as DOUBLE-FLOAT.
Signals SOUND-ERROR on non-real, NaN, +-Inf, or out-of-range values."
  (let ((d (%check-finite-real val who context)))
    (unless (<= 0.0d0 d 1.0d0)
      (error 'sound-error
             :message (format nil "~A: ~A must be in [0, 1], got ~S." who context val)))
    d))

(defun %validate-s2c-amount (amount who)
  "Validates :AMOUNT (finite real in [0, 1], ENVELOPE with all levels in [0, 1],
or 1-arg pure function or symbol naming a function). Returns (VALUES KIND VALUE)
where KIND is :SCALAR, :ENVELOPE, or :FUNCTION."
  (cond
    ((realp amount)
     (values :scalar (%check-unit-amount amount who ":AMOUNT")))
    ((envelope-p amount)
     (let ((lvs (envelope-levels amount)))
       (dotimes (i (length lvs))
         (%check-unit-amount (aref lvs i) who ":AMOUNT envelope level")))
     (values :envelope amount))
    ((functionp amount)
     (values :function amount))
    ((and (symbolp amount) (fboundp amount)
          (not (macro-function amount)) (not (special-operator-p amount)))
     (values :function (symbol-function amount)))
    (t
     (error 'sound-error
            :message (format nil "~A: :AMOUNT must be a real in [0, 1], an ENVELOPE, or a 1-arg function (or symbol naming one), got ~S."
                             who amount)))))

(defun %eval-s2c-amount (kind amount time-sec who)
  "Evaluates validated :AMOUNT at TIME-SEC (double-float).
Envelope levels are validated eagerly in [0, 1], so curve evaluation clamps
tiny floating-point rounding drift into [0, 1] (still rejecting NaN/Inf).
Function return values are checked strictly against [0, 1]."
  (ecase kind
    (:scalar amount)
    (:envelope
     (let ((d (%check-finite-real (envelope-at amount time-sec) who ":AMOUNT envelope value")))
       (max 0.0d0 (min 1.0d0 d))))
    (:function
     (%check-unit-amount (funcall amount time-sec) who ":AMOUNT function return value"))))

(defun %s2c-frame-time (frame-idx fft-size hop sr dur)
  "Returns the clamped frame-centre time in seconds for FRAME-IDX."
  (declare (type fixnum frame-idx fft-size hop sr)
           (type double-float dur))
  (let* ((start (%stft-frame-start frame-idx fft-size hop))
         (center (/ (+ (float start 1.0d0) (* 0.5d0 (float fft-size 1.0d0)))
                    (float sr 1.0d0))))
    (max 0.0d0 (min dur center))))

(defun %check-two-sounds-compatible (a b who)
  "Checks that SOUNDs A and B share sample rate and channel count, signalling
SOUND-ERROR with actionable advice on mismatch."
  (unless (= (sound-rate a) (sound-rate b))
    (error 'sound-error
           :message (format nil "~A: sample-rate mismatch (~D Hz vs ~D Hz); use RESAMPLE first."
                            who (sound-rate a) (sound-rate b))))
  (unless (= (sound-channels a) (sound-channels b))
    (error 'sound-error
           :message (format nil "~A: channel-count mismatch (~D vs ~D); use TO-STEREO or TO-MONO first."
                            who (sound-channels a) (sound-channels b)))))

(defun %check-two-spectrals-compatible (a b who)
  "Checks that SPECTRALs A and B share sample rate, channel count, FFT size,
hop, and window, signalling SOUND-ERROR on mismatch."
  (unless (= (spectral-rate a) (spectral-rate b))
    (error 'sound-error
           :message (format nil "~A: sample-rate mismatch (~D Hz vs ~D Hz)."
                            who (spectral-rate a) (spectral-rate b))))
  (unless (= (spectral-channels a) (spectral-channels b))
    (error 'sound-error
           :message (format nil "~A: channel-count mismatch (~D vs ~D)."
                            who (spectral-channels a) (spectral-channels b))))
  (unless (= (spectral-fft-size a) (spectral-fft-size b))
    (error 'sound-error
           :message (format nil "~A: FFT-size mismatch (~D vs ~D)."
                            who (spectral-fft-size a) (spectral-fft-size b))))
  (unless (= (spectral-hop a) (spectral-hop b))
    (error 'sound-error
           :message (format nil "~A: hop mismatch (~D vs ~D)."
                            who (spectral-hop a) (spectral-hop b))))
  (unless (equal (spectral-window a) (spectral-window b))
    (error 'sound-error
           :message (format nil "~A: window mismatch (~S vs ~S)."
                            who (spectral-window a) (spectral-window b)))))

(defun %resolve-two-spectral-inputs (a b who
                                     &key fft-size fft-size-p hop hop-p
                                          (window :hann window-p) region
                                          (length :min) (default-ms 43.0d0))
  "Validates two polymorphic inputs (both SOUND or both SPECTRAL) for WHO.
Refuses mixed SOUND/SPECTRAL, sample-rate/channel mismatches, and (for SPECTRAL)
FFT/hop/window mismatches or SOUND-only options (:REGION, :FFT-SIZE, :HOP, :WINDOW).
Promotes storage format to :F64 if either input is :F64.
Returns (VALUES SP-A SP-B RETURN-SOUND-P OUT-FRAMES OUT-FORMAT)."
  (%validate-s2c-length length who)
  (cond
    ((and (spectralp a) (spectralp b))
     (when region
       (error 'sound-error
              :message (format nil "~A: :REGION applies only when inputs are SOUNDs, not SPECTRALs." who)))
     (when (or fft-size-p hop-p window-p)
       (error 'sound-error
              :message (format nil "~A: :FFT-SIZE, :HOP, and :WINDOW apply only when inputs are SOUNDs; SPECTRAL inputs already carry their STFT parameters."
                               who)))
     (%check-two-spectrals-compatible a b who)
     (let* ((fa (spectral-audio-frames a))
            (fb (spectral-audio-frames b))
            (out-frames (if (eq length :min) (min fa fb) (max fa fb)))
            (out-fmt (if (or (eq (spectral-format a) :f64)
                             (eq (spectral-format b) :f64))
                         :f64
                         :f32)))
       (values a b nil out-frames out-fmt)))
    ((and (soundp a) (soundp b))
     (%check-two-sounds-compatible a b who)
     (let* ((sr (sound-rate a))
            (eff-size (if fft-size-p
                          fft-size
                          (let ((target (max 64.0d0 (* 1.0d-3 (float default-ms 1.0d0)
                                                       (float sr 1.0d0)))))
                            (max 64 (min 65536 (ash 1 (round (log target 2.0d0))))))))
            (eff-hop (if hop-p
                         hop
                         (if (and (integerp eff-size) (>= eff-size 4))
                             (floor eff-size 4)
                             (max 1 (if (integerp eff-size) (floor eff-size 2) 1)))))
            (out-fmt (if (or (eq (sound-format a) :f64)
                             (eq (sound-format b) :f64))
                         :f64
                         :f32))
            (sp-a (analyse a :size eff-size :hop eff-hop :window window :format out-fmt))
            (sp-b (analyse b :size eff-size :hop eff-hop :window window :format out-fmt))
            (fa (sound-frames a))
            (fb (sound-frames b))
            (out-frames (if (eq length :min) (min fa fb) (max fa fb))))
       (values sp-a sp-b t out-frames out-fmt)))
    ((or (and (soundp a) (spectralp b))
         (and (spectralp a) (soundp b)))
     (error 'sound-error
            :message (format nil "~A: cannot mix SOUND and SPECTRAL inputs; pass either two SOUNDs or two SPECTRALs." who)))
    (t
     (error 'sound-error
            :message (format nil "~A: expected two SOUNDs or two SPECTRALs, got ~S and ~S." who a b)))))

(defun %apply-two-sound-region (a b region crossfade who fn)
  "Applies two-sound operation FN to REGION of SOUND A aligned with the prefix
of SOUND B, splicing the result back into A with CROSSFADE. Keeps the region's
exact length; signals SOUND-ERROR if B is shorter than the region. When REGION
targets a channel subset of A, untargeted channels stay bit-identical and B's
matching channels (or all of B when B's channel count equals the subset length)
line up with the targeted channels."
  (unless (and (soundp a) (soundp b))
    (error 'sound-error
           :message (format nil "~A: :REGION applies only when both inputs are SOUNDs." who)))
  (unless (= (sound-rate a) (sound-rate b))
    (error 'sound-error
           :message (format nil "~A: sample-rate mismatch (~D Hz vs ~D Hz); use RESAMPLE first."
                            who (sound-rate a) (sound-rate b))))
  (multiple-value-bind (r-start r-end r-channels) (resolve-region a region)
    (let* ((reg-len (- r-end r-start))
           (nch-a (sound-channels a))
           (nch-b (sound-channels b)))
      (unless (or (= nch-b nch-a)
                  (and r-channels (= nch-b (length r-channels))))
        (error 'sound-error
               :message (format nil "~A: channel-count mismatch (~D vs ~D); use TO-STEREO or TO-MONO first."
                                who (if r-channels (length r-channels) nch-a) nch-b)))
      (when (< (sound-frames b) reg-len)
        (error 'sound-error
               :message (format nil "~A: second sound (~D frames) is shorter than region (~D frames)."
                                who (sound-frames b) reg-len)))
      (apply-to-region
       a region
       (lambda (sub-a)
         (let ((sub-b (%subsound-slice b 0 reg-len)))
           (if (null r-channels)
               (funcall fn sub-a sub-b)
               (let* ((a-chs (split-channels sub-a))
                      (target-a (merge-channels (mapcar (lambda (c) (nth c a-chs)) r-channels)))
                      (target-b (if (= nch-b nch-a)
                                    (let ((b-chs (split-channels sub-b)))
                                      (merge-channels (mapcar (lambda (c) (nth c b-chs)) r-channels)))
                                    sub-b))
                      (proc-target (funcall fn target-a target-b))
                      (proc-chs (split-channels proc-target)))
                 (merge-channels
                  (loop for c below nch-a
                        for pos = (position c r-channels)
                        collect (if pos (nth pos proc-chs) (nth c a-chs))))))))
       :crossfade crossfade))))
