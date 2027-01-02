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
                                          (window :hann) window-p region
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

;;; ============================================================================
;;; CROSS-SYNTHESISE (S2c Task 2)
;;; ============================================================================

(defconstant +cross-reg-floor-log+ 4.1447298858494d0
  "Regularisation floor below carrier envelope peak: 36 dB = ln(10^(36/20)).")

(defconstant +cross-sil-lo-db+ -80.0d0
  "Relative carrier RMS (dB below carrier peak frame RMS) where silence taper reaches 0.")

(defconstant +cross-sil-hi-db+ -60.0d0
  "Relative carrier RMS (dB below carrier peak frame RMS) where silence taper reaches 1.")

(defstruct (%cross-carrier-stats (:constructor %make-cross-carrier-stats))
  "Cached carrier level statistics over [0, OUT-FRAMES) for scale-invariant
relative silence gating and dynamics scaling."
  (peak-rms 0.0d0 :type double-float :read-only t)
  (active-rms 0.0d0 :type double-float :read-only t))

(declaim (inline %spectral-frame-rms))
(defun %spectral-frame-rms (mag nbins)
  "Returns Parseval spectral RMS sqrt(|X[0]|^2 + |X[N/2]|^2 + 2*sum_{1..N/2-1} |X[k]|^2)."
  (declare (type (simple-array double-float (*)) mag)
           (type fixnum nbins)
           (optimize (speed 3) (safety 1)))
  (let* ((last (1- nbins))
         (m0 (aref mag 0))
         (mn (aref mag last))
         (acc (+ (* m0 m0) (* mn mn))))
    (declare (type double-float m0 mn acc)
             (type fixnum last))
    (loop for k from 1 below last
          for mk double-float = (aref mag k)
          do (incf acc (* 2.0d0 mk mk)))
    (sqrt (max 0.0d0 acc))))

(defun %compute-cross-carrier-stats (sp-carrier out-frames cancel-check)
  "Computes joint-across-channels peak frame RMS and active-frame RMS (frames
above -60 dB from peak) of SP-CARRIER over OUT-FRAMES.
When SP-CARRIER is :ANALYSE, uses exact Parseval time-domain windowed energy
(zero FFTs); otherwise streams SP-CARRIER frames. Always returns finite
non-negative double-floats."
  (let* ((nch (spectral-channels sp-carrier))
         (fft-size (spectral-fft-size sp-carrier))
         (hop (spectral-hop sp-carrier))
         (nbins (spectral-bin-count sp-carrier))
         (mcount (min (spectral-frame-count sp-carrier)
                      (%stft-frame-count out-frames fft-size hop))))
    (when (or (zerop out-frames) (zerop mcount))
      (%report-progress 1.0d0)
      (return-from %compute-cross-carrier-stats
        (%make-cross-carrier-stats :peak-rms 0.0d0 :active-rms 0.0d0)))
    (let ((frame-rms (make-array mcount :element-type 'double-float :initial-element 0.0d0))
          (peak 0.0d0)
          (m-total (float mcount 1.0d0)))
      (declare (type double-float peak m-total))
      (if (eq (spectral-stream-kind sp-carrier) :analyse)
          ;; Fast exact Parseval scan: sqrt(N * sum_n (w[n] * x[n])^2) == %spectral-frame-rms
          (multiple-value-bind (win-vec denom-ignored) (%ensure-spectral-window sp-carrier)
            (declare (ignore denom-ignored))
            (let* ((sound (spectral-source-sound sp-carrier))
                   (total (sound-frames sound))
                   (reader (%new-audio-window-reader sound fft-size))
                   (w2 (make-array fft-size :element-type 'double-float))
                   (n-dbl (float fft-size 1.0d0)))
              (declare (type (simple-array double-float (*)) win-vec w2)
                       (type fixnum total)
                       (type double-float n-dbl))
              (dotimes (k fft-size)
                (let ((wk (aref win-vec k)))
                  (setf (aref w2 k) (* wk wk))))
              (dotimes (m mcount)
                (%check-cancel cancel-check)
                (when (zerop (logand m 15))
                  (%report-progress (* 0.95d0 (/ (float m 1.0d0) m-total))))
                (let* ((start (%stft-frame-start m fft-size hop))
                       (end (+ start fft-size)))
                  (%reader-ensure-range reader start end cancel-check)
                  (let* ((buf (%audio-window-reader-buf reader))
                         (bstart (%audio-window-reader-buf-start reader))
                         (lo (max 0 (- start)))
                         (hi (min fft-size (- total start)))
                         (m-max 0.0d0))
                    (declare (type fixnum lo hi)
                             (type double-float m-max))
                    (when (and buf (< lo hi))
                      (let ((src-base (- (+ start lo) bstart)))
                        (declare (type fixnum src-base))
                        (dotimes (c nch)
                          (let ((src (the (simple-array double-float (*)) (aref buf c)))
                                (e 0.0d0))
                            (declare (type double-float e))
                            (loop for k from lo below hi
                                  for si from src-base
                                  for x = (aref src si)
                                  do (incf e (* (aref w2 k) x x)))
                            (let ((r (sqrt (* n-dbl e))))
                              (when (> r m-max) (setf m-max r)))))))
                    (setf (aref frame-rms m) m-max)
                    (when (> m-max peak) (setf peak m-max)))))))
          ;; Derived SPECTRAL carrier: stream its frames once
          (let ((stepper (%make-spectral-stream sp-carrier cancel-check))
                (mags (allocate-f64-channels nch nbins))
                (phases (allocate-f64-channels nch nbins)))
            (dotimes (m mcount)
              (%check-cancel cancel-check)
              (when (zerop (logand m 15))
                (%report-progress (* 0.95d0 (/ (float m 1.0d0) m-total))))
              (funcall stepper m mags phases)
              (let ((m-max 0.0d0))
                (declare (type double-float m-max))
                (dotimes (c nch)
                  (let ((r (%spectral-frame-rms (aref mags c) nbins)))
                    (when (> r m-max) (setf m-max r))))
                (setf (aref frame-rms m) m-max)
                (when (> m-max peak) (setf peak m-max))))))
      (let* ((thr (* peak 1.0d-3)) ; -60 dB below peak
             (sum-sq 0.0d0)
             (n-act 0))
        (declare (type double-float thr sum-sq)
                 (type fixnum n-act))
        (when (> peak 1.0d-14)
          (dotimes (m mcount)
            (let ((r (aref frame-rms m)))
              (when (>= r thr)
                (incf sum-sq (* r r))
                (incf n-act)))))
        (let ((act-rms (if (plusp n-act)
                           (sqrt (/ sum-sq (float n-act 1.0d0)))
                           peak)))
          (%report-progress 1.0d0)
          (%make-cross-carrier-stats :peak-rms peak :active-rms act-rms))))))

(defconstant +cross-sup-lo-db+ -42.0d0
  "Relative carrier local-peak level (dB below frame peak) where carrier-support weight reaches 0.")

(defconstant +cross-sup-hi-db+ -24.0d0
  "Relative carrier local-peak level (dB below frame peak) where carrier-support weight reaches 1.")

(defun %cross-gap-close-log! (mag nbins rad dq tmp-l tmp-r dst)
  "Computes a 1D gap-closing log-magnitude envelope of MAG into DST:
g[k] = min(max_{j in [k-RAD, k]} mag[j], max_{j in [k, k+RAD]} mag[j]),
followed by a 3-tap [1 2 1] log smooth. Bridges every interior inter-partial
gap of width <= RAD without expanding outside the lowest or highest active
partial. Uses caller-supplied scratch arrays DQ, TMP-L, TMP-R in O(NBINS) time
with zero heap allocations. Returns MAX-VAL across DST."
  (declare (type (simple-array double-float (*)) mag tmp-l tmp-r dst)
           (type (simple-array fixnum (*)) dq)
           (type fixnum nbins rad)
           (optimize (speed 3) (safety 1)))
  (let* ((last (1- nbins))
         (r (max 1 (min rad last)))
         (head 0)
         (tail 0))
    (declare (type fixnum last r head tail))
    ;; Left window max: max_{j in [k-r, k]} mag[j]
    (dotimes (k nbins)
      (let ((mk (aref mag k)))
        (declare (type double-float mk))
        (loop while (and (< head tail)
                         (< (aref dq head) (- k r)))
              do (incf head))
        (loop while (and (< head tail)
                         (<= (aref mag (aref dq (1- tail))) mk))
              do (decf tail))
        (setf (aref dq tail) k)
        (incf tail)
        (setf (aref tmp-l k) (aref mag (aref dq head)))))
    ;; Right window max: max_{j in [k, k+r]} mag[j]
    (setf head 0 tail 0)
    (loop for k fixnum from last downto 0
          do (let ((mk (aref mag k)))
               (declare (type double-float mk))
               (loop while (and (< head tail)
                                (> (aref dq head) (+ k r)))
                     do (incf head))
               (loop while (and (< head tail)
                                (<= (aref mag (aref dq (1- tail))) mk))
                     do (decf tail))
               (setf (aref dq tail) k)
               (incf tail)
               (setf (aref tmp-r k) (aref mag (aref dq head)))))
    ;; Intersection min(L, R) in log domain into tmp-l
    (dotimes (k nbins)
      (let ((v (min (aref tmp-l k) (aref tmp-r k))))
        (setf (aref tmp-l k) (log (max 1.0d-15 v)))))
    ;; Light 3-tap [1 2 1] log smooth into dst
    (let ((max-v -1.0d30))
      (declare (type double-float max-v))
      (dotimes (k nbins max-v)
        (let ((acc (* 2.0d0 (aref tmp-l k)))
              (wsum 2.0d0))
          (declare (type double-float acc wsum))
          (when (> k 0)
            (incf acc (aref tmp-l (1- k)))
            (incf wsum 1.0d0))
          (when (< k last)
            (incf acc (aref tmp-l (1+ k)))
            (incf wsum 1.0d0))
          (let ((val (/ acc wsum)))
            (setf (aref dst k) val)
            (when (> val max-v) (setf max-v val))))))))

(defun %cross-step-channel! (c-mag c-phase m-mag dst-mag dst-phase
                             c-env-state m-env-state c-env-buf m-env-buf
                             dq-buf loc-tmp loc-tmp2 c-loc-buf m-loc-buf
                             nbins sr fft-size order amt c-peak-rms c-active-rms dynamics)
  "Computes one channel of one STFT frame of CROSS-SYNTHESISE into DST-MAG and DST-PHASE."
  (declare (type (simple-array double-float (*)) c-mag c-phase m-mag dst-mag dst-phase
                                                c-env-buf m-env-buf loc-tmp loc-tmp2 c-loc-buf m-loc-buf)
           (type (simple-array fixnum (*)) dq-buf)
           (type fixnum nbins sr fft-size)
           (type double-float amt c-peak-rms c-active-rms dynamics))
  ;; Always copy carrier phases verbatim
  (replace dst-phase c-phase)
  (when (<= amt 0.0d0)
    (replace dst-mag c-mag)
    (%sanitize-dc-nyquist-polar dst-mag dst-phase nbins)
    (return-from %cross-step-channel!))
  (let* ((r-c (%spectral-frame-rms c-mag nbins))
         (r-m (%spectral-frame-rms m-mag nbins))
         (one-m-a (- 1.0d0 amt)))
    (declare (type double-float r-c r-m one-m-a))
    ;; If carrier is globally or locally silent, output is exact 0 for all amounts
    (when (or (<= c-peak-rms 1.0d-14) (<= r-c 1.0d-14))
      (fill dst-mag 0.0d0)
      (%sanitize-dc-nyquist-polar dst-mag dst-phase nbins)
      (return-from %cross-step-channel!))
    ;; Relative carrier silence taper across [-80, -60] dB below carrier peak RMS
    (let* ((rel-db (* 20.0d0 (log (/ r-c c-peak-rms) 10.0d0)))
           (g-sil (%smoothstep (/ (- rel-db +cross-sil-lo-db+)
                                  (- +cross-sil-hi-db+ +cross-sil-lo-db+)))))
      (declare (type double-float rel-db g-sil))
      ;; If modulator is silent or carrier is below -80 dB relative to its peak,
      ;; wet cross-synthesis component is 0 -> dry remainder (1 - amt) * c-mag
      (when (or (<= r-m 1.0d-14) (<= g-sil 0.0d0))
        (if (<= one-m-a 0.0d0)
            (fill dst-mag 0.0d0)
            (dotimes (k nbins)
              (setf (aref dst-mag k) (* one-m-a (aref c-mag k)))))
        (%sanitize-dc-nyquist-polar dst-mag dst-phase nbins)
        (return-from %cross-step-channel!))
      ;; Extract smooth True Envelopes for both carrier and modulator
      (multiple-value-bind (ce max-lv-c ord-c)
          (%spectral-envelope-extract-log c-env-state c-mag c-env-buf :order order)
        (declare (ignore ce))
        (multiple-value-bind (me max-lv-m ord-m)
            (%spectral-envelope-extract-log m-env-state m-mag m-env-buf :order order)
          (declare (ignore me))
          (let* ((df (/ (float sr 1.0d0) (float fft-size 1.0d0)))
                 ;; Cap modulator True Envelope using 1D gap-closing matched to modulator's
                 ;; harmonic spacing (~1.25 * 0.7 * nfft / ord-m, capped at 520 Hz): bridges
                 ;; voiced harmonic combs cleanly with zero outward bleed into empty bands,
                 ;; removing pitch-shift-oriented shelves from spectral-envelope.lisp
                 ;; (-50 dB floor, sub-fundamental hold, wide-gap bridging) without touching it.
                 (harm-bins (/ (* 0.7d0 (float fft-size 1.0d0)) (float (max 4 ord-m) 1.0d0)))
                 (m-rad (max 3 (min (max 3 (round (/ 520.0d0 df)))
                                    (ceiling (+ (* 1.25d0 harm-bins) 1.0d0)))))
                 ;; Carrier support uses 1D gap-closing matched to carrier's own partial
                 ;; spacing (~1.35 * 0.7 * nfft / ord-c, capped at 1500 Hz): bridges every
                 ;; inter-partial gap (even for 300/500/900 Hz carriers) with zero bleed
                 ;; below the carrier's lowest partial or above its highest partial.
                 (c-harm-bins (/ (* 0.7d0 (float fft-size 1.0d0)) (float (max 4 ord-c) 1.0d0)))
                 (c-rad (max 3 (min (max 3 (round (/ 1500.0d0 df)))
                                    (ceiling (+ (* 1.35d0 c-harm-bins) 2.0d0)))))
                 (c-loc-max (%cross-gap-close-log! c-mag nbins c-rad dq-buf loc-tmp loc-tmp2 c-loc-buf))
                 (c-reg-lv (- max-lv-c +cross-reg-floor-log+))
                 (inv-sup-span (/ 1.0d0 (- +cross-sup-hi-db+ +cross-sup-lo-db+)))
                 (ln-to-db 8.685889638065035d0)
                 (mod-sup-sq 0.0d0)
                 (raw-sup-sq 0.0d0)
                 (last (1- nbins)))
            (declare (type double-float df harm-bins c-harm-bins c-loc-max c-reg-lv inv-sup-span
                                        ln-to-db mod-sup-sq raw-sup-sq)
                     (type fixnum m-rad c-rad last))
            (%cross-gap-close-log! m-mag nbins m-rad dq-buf loc-tmp loc-tmp2 m-loc-buf)
            ;; Scale-invariant whitened carrier magnitude shaped by capped modulator envelope,
            ;; accumulating carrier-supported modulator and output energies (like-with-like).
            (dotimes (k nbins)
              (let* ((lme-raw (aref m-env-buf k))
                     (lme-cap (min lme-raw (aref m-loc-buf k)))
                     (lce-rel (- (max (aref c-env-buf k) c-reg-lv) max-lv-c))
                     (lme-rel (- lme-cap max-lv-m))
                     (mx (* (aref c-mag k) (exp (- lme-rel lce-rel))))
                     (c-rel-db (* ln-to-db (- (aref c-loc-buf k) c-loc-max)))
                     (ws (%smoothstep (* (- c-rel-db +cross-sup-lo-db+) inv-sup-span)))
                     (wb (if (or (= k 0) (= k last)) 1.0d0 2.0d0))
                     (w (* wb ws))
                     (mmk (aref m-mag k)))
                (setf (aref dst-mag k) mx)
                (when (> w 0.0d0)
                  (incf mod-sup-sq (* w mmk mmk))
                  (incf raw-sup-sq (* w mx mx)))))
            (let ((r-m-eff (sqrt (max 0.0d0 mod-sup-sq)))
                  (r-raw-eff (sqrt (max 0.0d0 raw-sup-sq))))
              (declare (type double-float r-m-eff r-raw-eff))
              (if (or (<= r-raw-eff 1.0d-14) (<= r-m-eff 1.0d-14))
                  (if (<= one-m-a 0.0d0)
                      (fill dst-mag 0.0d0)
                      (dotimes (k nbins)
                        (setf (aref dst-mag k) (* one-m-a (aref c-mag k)))))
                  (let* ((dyn-scale (cond
                                      ((<= dynamics 0.0d0) 1.0d0)
                                      ((<= c-active-rms 1.0d-14) 1.0d0)
                                      (t
                                       (let ((ratio (/ r-c c-active-rms)))
                                         (cond
                                           ((= dynamics 1.0d0) ratio)
                                           ((= dynamics 0.5d0) (sqrt ratio))
                                           (t (expt ratio dynamics)))))))
                         (target-rms (* g-sil r-m-eff dyn-scale))
                         (norm (* amt (/ target-rms r-raw-eff))))
                    (declare (type double-float dyn-scale target-rms norm))
                    (if (<= one-m-a 0.0d0)
                        (dotimes (k nbins)
                          (setf (aref dst-mag k) (* norm (aref dst-mag k))))
                        (dotimes (k nbins)
                          (setf (aref dst-mag k)
                                (+ (* one-m-a (aref c-mag k))
                                   (* norm (aref dst-mag k)))))))))
            (%sanitize-dc-nyquist-polar dst-mag dst-phase nbins)))))))

(defun %cross-snapshot-env-states (c-states m-states nch)
  "Copies warm-start envelope state for 64-frame checkpoint caching."
  (let ((cs (make-array nch))
        (ms (make-array nch)))
    (dotimes (c nch (cons cs ms))
      (let ((ce (aref c-states c))
            (me (aref m-states c)))
        (setf (aref cs c) (cons (copy-seq (%spectral-envelope-state-prev-env ce))
                                (%spectral-envelope-state-prev-max-lv ce))
              (aref ms c) (cons (copy-seq (%spectral-envelope-state-prev-env me))
                                (%spectral-envelope-state-prev-max-lv me)))))))

(defun %cross-restore-env-states! (ckpt c-states m-states nch)
  (let ((cs (car ckpt))
        (ms (cdr ckpt)))
    (dotimes (c nch)
      (let ((ce (aref c-states c))
            (me (aref m-states c))
            (cp (aref cs c))
            (mp (aref ms c)))
        (replace (%spectral-envelope-state-prev-env ce) (car cp))
        (setf (%spectral-envelope-state-prev-max-lv ce) (cdr cp))
        (replace (%spectral-envelope-state-prev-env me) (car mp))
        (setf (%spectral-envelope-state-prev-max-lv me) (cdr mp))))))

(defun %make-cross-synthesised-spectral (sp-a sp-b out-frames out-fmt
                                         amt-kind amt-val order dynamics)
  (let* ((spec-id (next-spectral-id))
         (nch (spectral-channels sp-a))
         (sr (spectral-rate sp-a))
         (fft-size (spectral-fft-size sp-a))
         (hop (spectral-hop sp-a))
         (nbins (spectral-bin-count sp-a))
         (mcount (%stft-frame-count out-frames fft-size hop))
         (mcount-a (spectral-frame-count sp-a))
         (mcount-b (spectral-frame-count sp-b))
         (dur (if (plusp out-frames) (/ (float out-frames 1.0d0) (float sr 1.0d0)) 0.0d0))
         (static-zero-p (and (eq amt-kind :scalar) (= amt-val 0.0d0)))
         (a-analyse-p (eq (spectral-stream-kind sp-a) :analyse))
         (a-frame-fn (spectral-frame-fn sp-a))
         (stateless-zero-p (and static-zero-p (or a-analyse-p a-frame-fn)))
         (stats-lock (bt2:make-lock :name "cross-synthesise carrier stats"))
         (stats-cache nil))
    (multiple-value-bind (mk prov drops)
        (%combine-spectral-provenance sp-a sp-b out-frames)
      (flet ((ensure-stats (cancel-check)
               (or stats-cache
                   (bt2:with-lock-held (stats-lock)
                     (or stats-cache
                         (setf stats-cache
                               (%compute-cross-carrier-stats sp-a out-frames cancel-check)))))))
        (let ((pdeps (cond
                       ((zerop out-frames) (list :deps))
                       (static-zero-p (list :deps (list sp-a out-frames)))
                       (t (list :deps (list sp-a out-frames) (list sp-b out-frames)))))
              (op-desc (list :cross-synthesise
                             :amount (if (eq amt-kind :scalar) amt-val amt-kind)
                             :dynamics dynamics
                             :order order
                             :frames out-frames)))
          (%make-spectral
           :id spec-id
           :source-sound (spectral-source-sound sp-a)
           :parent sp-a
           :progress-deps pdeps
           :precompute-fn (unless (or static-zero-p (zerop out-frames)) #'ensure-stats)
           :operation op-desc
           :rate sr
           :channels nch
           :audio-frames out-frames
           :fft-size fft-size
           :hop hop
           :window (spectral-window sp-a)
           :frame-count mcount
           :bin-count nbins
           :format out-fmt
           :map-kind mk
           :provenance prov
           :dropped-sources drops
           :stream-kind :cross-synthesise
           :frame-fn
           (when stateless-zero-p
             (lambda (channel frame-idx dst-mag dst-phase)
               (if (>= frame-idx mcount-a)
                   (progn
                     (fill dst-mag 0.0d0)
                     (fill dst-phase 0.0d0))
                   (if a-frame-fn
                       (funcall a-frame-fn channel frame-idx dst-mag dst-phase)
                       (let ((x-buf (make-array fft-size :element-type 'double-float :initial-element 0.0d0))
                             (re (make-array nbins :element-type 'double-float :initial-element 0.0d0))
                             (im (make-array nbins :element-type 'double-float :initial-element 0.0d0)))
                         (%analyse-single-frame sp-a channel frame-idx dst-mag dst-phase x-buf re im))))
               (%sanitize-dc-nyquist-polar dst-mag dst-phase nbins)))
           :stream-maker
           (lambda (cancel-check)
             (if static-zero-p
                 (let ((up-a (when (plusp mcount-a) (%make-spectral-stream sp-a cancel-check))))
                   (lambda (frame-idx out-mags out-phases)
                     (if (and up-a (< frame-idx mcount-a))
                         (funcall up-a frame-idx out-mags out-phases)
                         (dotimes (c nch)
                           (fill (aref out-mags c) 0.0d0)
                           (fill (aref out-phases c) 0.0d0)))
                     (dotimes (c nch)
                       (%sanitize-dc-nyquist-polar (aref out-mags c) (aref out-phases c) nbins))))
                 (let* ((stats (ensure-stats cancel-check))
                        (c-peak (%cross-carrier-stats-peak-rms stats))
                        (c-act (%cross-carrier-stats-active-rms stats))
                        (up-a (when (plusp mcount-a) (%make-spectral-stream sp-a cancel-check)))
                        (up-b (when (plusp mcount-b) (%make-spectral-stream sp-b cancel-check)))
                        (c-mags (allocate-f64-channels nch nbins))
                        (c-phases (allocate-f64-channels nch nbins))
                        (m-mags (allocate-f64-channels nch nbins))
                        (m-phases (allocate-f64-channels nch nbins))
                        (c-states (coerce (loop repeat nch collect (%make-spectral-envelope-state fft-size sr)) 'vector))
                        (m-states (coerce (loop repeat nch collect (%make-spectral-envelope-state fft-size sr)) 'vector))
                        (c-env (make-array nbins :element-type 'double-float :initial-element 0.0d0))
                        (m-env (make-array nbins :element-type 'double-float :initial-element 0.0d0))
                        (dq-buf (make-array nbins :element-type 'fixnum :initial-element 0))
                        (loc-tmp (make-array nbins :element-type 'double-float :initial-element 0.0d0))
                        (loc-tmp2 (make-array nbins :element-type 'double-float :initial-element 0.0d0))
                        (c-loc (make-array nbins :element-type 'double-float :initial-element 0.0d0))
                        (m-loc (make-array nbins :element-type 'double-float :initial-element 0.0d0)))
                   (lambda (frame-idx out-mags out-phases)
                     (let* ((t-sec (%s2c-frame-time frame-idx fft-size hop sr dur))
                            (a (%eval-s2c-amount amt-kind amt-val t-sec "cross-synthesise")))
                       (cond
                         ((or (null up-a) (>= frame-idx mcount-a))
                          ;; Past carrier end: always silence
                          (dotimes (c nch)
                            (fill (aref out-mags c) 0.0d0)
                            (fill (aref out-phases c) 0.0d0)
                            (%sanitize-dc-nyquist-polar (aref out-mags c) (aref out-phases c) nbins)))
                         (t
                          (funcall up-a frame-idx c-mags c-phases)
                          (cond
                            ((<= a 0.0d0)
                             (dotimes (c nch)
                               (replace (aref out-mags c) (aref c-mags c))
                               (replace (aref out-phases c) (aref c-phases c))
                               (%sanitize-dc-nyquist-polar (aref out-mags c) (aref out-phases c) nbins)))
                            ((or (null up-b) (>= frame-idx mcount-b))
                             ;; Past modulator end: wet=0 -> dry remainder (1 - a) * carrier
                             (let ((one-m-a (- 1.0d0 a)))
                               (dotimes (c nch)
                                 (let ((cm (aref c-mags c))
                                       (dm (aref out-mags c)))
                                   (dotimes (k nbins)
                                     (setf (aref dm k) (* one-m-a (aref cm k)))))
                                 (replace (aref out-phases c) (aref c-phases c))
                                 (%sanitize-dc-nyquist-polar (aref out-mags c) (aref out-phases c) nbins))))
                            (t
                             (funcall up-b frame-idx m-mags m-phases)
                             (dotimes (c nch)
                               (%cross-step-channel! (aref c-mags c) (aref c-phases c)
                                                     (aref m-mags c)
                                                     (aref out-mags c) (aref out-phases c)
                                                     (aref c-states c) (aref m-states c)
                                                     c-env m-env dq-buf loc-tmp loc-tmp2 c-loc m-loc
                                                     nbins sr fft-size order a c-peak c-act dynamics)))))))))))
           :block-fn
           (unless stateless-zero-p
             (lambda (spec want-channel block-idx)
               (declare (ignore spec))
               (let* ((f-start (* block-idx +spectral-cache-block-frames+))
                      (f-end (min mcount (+ f-start +spectral-cache-block-frames+)))
                      (len (- f-end f-start))
                      (mags-by-ch (make-array nch))
                      (phases-by-ch (make-array nch)))
                 (dotimes (c nch)
                   (setf (aref mags-by-ch c) (make-array len)
                         (aref phases-by-ch c) (make-array len)))
                 (if static-zero-p
                     (let ((up-a (when (plusp mcount-a) (%make-spectral-stream sp-a nil)))
                           (tmp-m (allocate-f64-channels nch nbins))
                           (tmp-p (allocate-f64-channels nch nbins)))
                       (dotimes (f f-end)
                         (when (and up-a (< f mcount-a))
                           (funcall up-a f tmp-m tmp-p))
                         (when (>= f f-start)
                           (let ((idx (- f f-start)))
                             (dotimes (c nch)
                               (when (or (null up-a) (>= f mcount-a))
                                 (fill (aref tmp-m c) 0.0d0)
                                 (fill (aref tmp-p c) 0.0d0))
                               (%sanitize-dc-nyquist-polar (aref tmp-m c) (aref tmp-p c) nbins)
                               (setf (aref (aref mags-by-ch c) idx) (%store-polar-array (aref tmp-m c) out-fmt)
                                     (aref (aref phases-by-ch c) idx) (%store-polar-array (aref tmp-p c) out-fmt)))))))
                     (let* ((stats (ensure-stats nil))
                            (c-peak (%cross-carrier-stats-peak-rms stats))
                            (c-act (%cross-carrier-stats-active-rms stats))
                            (c-states (coerce (loop repeat nch collect (%make-spectral-envelope-state fft-size sr)) 'vector))
                            (m-states (coerce (loop repeat nch collect (%make-spectral-envelope-state fft-size sr)) 'vector))
                            (c-env (make-array nbins :element-type 'double-float :initial-element 0.0d0))
                            (m-env (make-array nbins :element-type 'double-float :initial-element 0.0d0))
                            (dq-buf (make-array nbins :element-type 'fixnum :initial-element 0))
                            (loc-tmp (make-array nbins :element-type 'double-float :initial-element 0.0d0))
                            (loc-tmp2 (make-array nbins :element-type 'double-float :initial-element 0.0d0))
                            (c-loc (make-array nbins :element-type 'double-float :initial-element 0.0d0))
                            (m-loc (make-array nbins :element-type 'double-float :initial-element 0.0d0))
                            (c-mags (allocate-f64-channels nch nbins))
                            (c-phases (allocate-f64-channels nch nbins))
                            (m-mags (allocate-f64-channels nch nbins))
                            (m-phases (allocate-f64-channels nch nbins))
                            (out-m (allocate-f64-channels nch nbins))
                            (out-p (allocate-f64-channels nch nbins))
                            ;; Find nearest cached 64-frame checkpoint <= block-idx
                            (start-block 0)
                            (ckpt nil))
                       (loop for b from block-idx downto 1
                             do (multiple-value-bind (hit found-p)
                                    (cache-get (list :cross-ckpt spec-id b))
                                  (when found-p
                                    (setf start-block b ckpt hit)
                                    (return))))
                       (when ckpt
                         (%cross-restore-env-states! ckpt c-states m-states nch))
                       (let* ((start-frame (* start-block +spectral-cache-block-frames+))
                              (a-rand-p (or a-analyse-p a-frame-fn))
                              (b-rand-p (or (eq (spectral-stream-kind sp-b) :analyse) (spectral-frame-fn sp-b)))
                              (up-a (unless a-rand-p (when (plusp mcount-a) (%make-spectral-stream sp-a nil))))
                              (up-b (unless b-rand-p (when (plusp mcount-b) (%make-spectral-stream sp-b nil))))
                              (x-buf (make-array fft-size :element-type 'double-float :initial-element 0.0d0))
                              (re (make-array nbins :element-type 'double-float :initial-element 0.0d0))
                              (im (make-array nbins :element-type 'double-float :initial-element 0.0d0)))
                         (flet ((read-src (sp rand-p up m-lim f dst-m dst-p)
                                  (cond
                                    ((>= f m-lim)
                                     (dotimes (c nch)
                                       (fill (aref dst-m c) 0.0d0)
                                       (fill (aref dst-p c) 0.0d0)))
                                    (rand-p
                                     (let ((ffn (spectral-frame-fn sp)))
                                       (dotimes (c nch)
                                         (if ffn
                                             (funcall ffn c f (aref dst-m c) (aref dst-p c))
                                             (%analyse-single-frame sp c f (aref dst-m c) (aref dst-p c) x-buf re im)))))
                                    (t
                                     (funcall up f dst-m dst-p)))))
                           ;; If upstream is stateful (not random-access), start from frame 0
                           (when (or (and (not a-rand-p) (plusp start-frame))
                                     (and (not b-rand-p) (plusp start-frame)))
                             (setf start-frame 0)
                             (dotimes (c nch)
                               (setf (aref c-states c) (%make-spectral-envelope-state fft-size sr)
                                     (aref m-states c) (%make-spectral-envelope-state fft-size sr))))
                           (loop for f from start-frame below f-end
                                 do (let* ((t-sec (%s2c-frame-time f fft-size hop sr dur))
                                           (a (%eval-s2c-amount amt-kind amt-val t-sec "cross-synthesise")))
                                      (if (>= f mcount-a)
                                          (dotimes (c nch)
                                            (fill (aref out-m c) 0.0d0)
                                            (fill (aref out-p c) 0.0d0))
                                          (progn
                                            (read-src sp-a a-rand-p up-a mcount-a f c-mags c-phases)
                                            (cond
                                              ((<= a 0.0d0)
                                               (dotimes (c nch)
                                                 (replace (aref out-m c) (aref c-mags c))
                                                 (replace (aref out-p c) (aref c-phases c))))
                                              ((>= f mcount-b)
                                               (let ((one-m-a (- 1.0d0 a)))
                                                 (dotimes (c nch)
                                                   (dotimes (k nbins)
                                                     (setf (aref (aref out-m c) k) (* one-m-a (aref (aref c-mags c) k))))
                                                   (replace (aref out-p c) (aref c-phases c)))))
                                              (t
                                               (read-src sp-b b-rand-p up-b mcount-b f m-mags m-phases)
                                               (dotimes (c nch)
                                                 (%cross-step-channel! (aref c-mags c) (aref c-phases c)
                                                                       (aref m-mags c)
                                                                       (aref out-m c) (aref out-p c)
                                                                       (aref c-states c) (aref m-states c)
                                                                       c-env m-env dq-buf loc-tmp loc-tmp2 c-loc m-loc
                                                                       nbins sr fft-size order a c-peak c-act dynamics))))))
                                      (when (>= f f-start)
                                        (let ((idx (- f f-start)))
                                          (dotimes (c nch)
                                            (%sanitize-dc-nyquist-polar (aref out-m c) (aref out-p c) nbins)
                                            (setf (aref (aref mags-by-ch c) idx) (%store-polar-array (aref out-m c) out-fmt)
                                                  (aref (aref phases-by-ch c) idx) (%store-polar-array (aref out-p c) out-fmt)))))
                                      (when (and (plusp (1+ f))
                                                 (zerop (mod (1+ f) +spectral-cache-block-frames+)))
                                        (let* ((next-b (floor (1+ f) +spectral-cache-block-frames+))
                                               (snap (%cross-snapshot-env-states c-states m-states nch))
                                               (bytes (* nch 2 nbins 8)))
                                          (cache-put (list :cross-ckpt spec-id next-b) snap bytes)))))))))
                 ;; Cache sibling channels too so multi-channel SPECTRAL-FRAME walks don't recompute
                 (let ((blk-bytes (* len nbins 2 (if (eq out-fmt :f64) 8 4))))
                   (dotimes (c nch)
                     (unless (= c want-channel)
                       (cache-put (list :spectral-block spec-id c block-idx)
                                  (cons (aref mags-by-ch c) (aref phases-by-ch c))
                                  blk-bytes))))
                 (cons (aref mags-by-ch want-channel)
                       (aref phases-by-ch want-channel)))))
           :window-vec (spectral-window-vec sp-a)
           :wola-denom-period (spectral-wola-denom-period sp-a)))))))

(defconstant +cross-onset-fast-ms+ 10.0d0
  "Short Hann RMS window length (ms) for SOUND-path wet onset gain.")

(defconstant +cross-onset-knee-db+ 15.0d0
  "Deadzone depth (dB): onset gain stays at exact 1.0 until r_fast drops more than
this many dB below r_ola (keeps held 41 Hz sawtooth, 5% duty pulse, real bass,
kick, and 80 Hz zero-phase voices at exact 1.0).")

(defconstant +cross-onset-trans-db+ 10.0d0
  "Smooth C1 transition span (dB) below the knee until onset gain reaches full 1:1
restoration (r_fast / r_ola).")

(defun %cross-make-hann-w2 (len)
  "Returns a unit-sum squared Hann window vector of length LEN."
  (let* ((w (nami-engine/measure:window :hann len))
         (w2 (make-array len :element-type 'double-float))
         (sum 0.0d0))
    (declare (type (simple-array double-float (*)) w w2)
             (type double-float sum))
    (dotimes (i len)
      (let* ((v (aref w i))
             (v2 (* v v)))
        (setf (aref w2 i) v2)
        (incf sum v2)))
    (when (> sum 0.0d0)
      (let ((inv (/ 1.0d0 sum)))
        (dotimes (i len)
          (setf (aref w2 i) (* (aref w2 i) inv)))))
    w2))

(defun %cross-hann-rms-at (src src-start src-len center w2 wlen)
  "Computes Hann-weighted RMS centred at absolute sample index CENTER from slice
SRC covering [SRC-START, SRC-START + SRC-LEN), zero-padded outside."
  (declare (type (simple-array double-float (*)) w2)
           (type fixnum src-start src-len center wlen)
           (optimize (speed 3) (safety 1)))
  (if (or (null src) (zerop src-len))
      0.0d0
      (let* ((src-arr (the (simple-array double-float (*)) src))
             (half (ash wlen -1))
             (start (- center half))
             (lo (max 0 (- src-start start)))
             (hi (min wlen (- (+ src-start src-len) start)))
             (acc 0.0d0))
        (declare (type (simple-array double-float (*)) src-arr)
                 (type fixnum half start lo hi)
                 (type double-float acc))
        (when (< lo hi)
          (let ((si (+ (- start src-start) lo)))
            (declare (type fixnum si))
            (loop for k fixnum from lo below hi
                  for x double-float = (aref src-arr si)
                  do (incf acc (* (aref w2 k) x x))
                     (incf si))))
        (sqrt (max 0.0d0 acc)))))

(declaim (inline %cross-onset-gain))
(defun %cross-onset-gain (rf rsv)
  "Downward-only C1 onset gain from fast RMS RF and OLA-scale RMS RSV.
Returns exact 1.0d0 when RF/RSV >= -+CROSS-ONSET-KNEE-DB+ and exact RF/RSV
when RF/RSV <= -(+CROSS-ONSET-KNEE-DB+ + +CROSS-ONSET-TRANS-DB+)."
  (declare (type double-float rf rsv)
           (optimize (speed 3) (safety 1)))
  (if (<= rsv 1.0d-12)
      1.0d0
      (let* ((eps 1.0d-12)
             (ratio (/ (+ rf eps) (+ rsv eps))))
        (declare (type double-float eps ratio))
        (if (>= ratio 1.0d0)
            1.0d0
            (let ((d (- (* 20.0d0 (log ratio 10.0d0)))))
              (declare (type double-float d))
              (cond
                ((<= d +cross-onset-knee-db+) 1.0d0)
                ((>= d (+ +cross-onset-knee-db+ +cross-onset-trans-db+))
                 (max 0.0d0 (min 1.0d0 ratio)))
                (t
                 (let* ((u (/ (- d +cross-onset-knee-db+) +cross-onset-trans-db+))
                        (s (* u u (- 3.0d0 (* 2.0d0 u))))
                        (atten (* d s)))
                   (declare (type double-float u s atten))
                   (expt 10.0d0 (* -0.05d0 atten))))))))))

(defun %cross-sound-static-zero (carrier sp-a sp-b out-frames out-fmt order dynamics)
  "Exact bit-identical static :AMOUNT 0 bypass for SOUND inputs: copies CARRIER
over [0, OUT-FRAMES) (zero-padded if :LENGTH :MAX extends past CARRIER), never
reads MODULATOR, and carries two-source annotations from both inputs."
  (let* ((sr (sound-rate carrier))
         (nch (sound-channels carrier))
         (c-frames (sound-frames carrier))
         (sp-zero (%make-cross-synthesised-spectral sp-a sp-b out-frames out-fmt
                                                    :scalar 0.0d0 order dynamics))
         (map (%spectral->segment-map sp-zero))
         (op (list :cross-synthesise :amount 0.0d0 :dynamics dynamics :order order :frames out-frames))
         (pdeps (if (zerop out-frames)
                    (list :deps)
                    (list :deps (list carrier 0 (min out-frames c-frames))))))
    (make-local-sound
     carrier
     op
     map
     (lambda (in-ignored c-start c-end)
       (declare (ignore in-ignored))
       (let* ((clen (- c-end c-start))
              (out (allocate-f64-channels nch clen))
              (ov-end (min c-end c-frames)))
         (when (< c-start ov-end)
           (let ((pulled (pull-frames carrier c-start ov-end
                                      :cancel-check-fn *current-cancel-check-fn*))
                 (ov-len (- ov-end c-start)))
             (dotimes (c nch)
               (replace (aref out c) (aref pulled c) :end1 ov-len :end2 ov-len))))
         out))
     :frames out-frames
     :rate sr
     :channels nch
     :format out-fmt
     :pull-parent-p nil
     :progress-deps pdeps)))

(defun %cross-sound-onset-and-blend (carrier modulator wet-sound amt-kind amt-val
                                     fft-size out-frames out-fmt order dynamics)
  "Applies the chunk-invariant time-domain wet onset gain and time-domain dry/wet
blend for SOUND-input CROSS-SYNTHESISE."
  (let* ((sr (sound-rate carrier))
         (sr-d (float sr 1.0d0))
         (nch (sound-channels carrier))
         (c-frames (sound-frames carrier))
         (m-frames (sound-frames modulator))
         (static-one-p (and (eq amt-kind :scalar) (= amt-val 1.0d0)))
         (wfast-len (max 8 (logand #xFFFFFFFE (round (* 1.0d-3 +cross-onset-fast-ms+ sr-d)))))
         (wslow-len (* 2 fft-size))
         (apply-gate-p (> wslow-len wfast-len))
         (wfast2 (when apply-gate-p (%cross-make-hann-w2 wfast-len)))
         (wslow2 (when apply-gate-p (%cross-make-hann-w2 wslow-len)))
         (half-slow (ash wslow-len -1))
         (stride-fast (max 1 (round (* 0.00036d0 sr-d))))
         (stride-slow (* 8 stride-fast))
         (inv-sf (/ 1.0d0 (float stride-fast 1.0d0)))
         (inv-ss (/ 1.0d0 (float stride-slow 1.0d0)))
         (op (list :cross-synthesise
                   :amount (if (eq amt-kind :scalar) amt-val amt-kind)
                   :dynamics dynamics
                   :order order
                   :frames out-frames))
         (pdeps (if (zerop out-frames)
                    (list :deps)
                    (let ((deps (list (list wet-sound 0 out-frames)
                                      (list modulator 0 (min m-frames (+ out-frames half-slow))))))
                      (unless static-one-p
                        (push (list carrier 0 (min c-frames out-frames)) deps))
                      (cons :deps deps)))))
    (make-local-sound
     carrier
     op
     (sound-segment-map wet-sound)
     (lambda (in-ignored c-start c-end)
       (declare (ignore in-ignored))
       (block %cross-sound-onset-and-blend-chunk
         (%check-cancel *current-cancel-check-fn*)
         (let* ((clen (- c-end c-start))
                (out (allocate-f64-channels nch clen)))
           (when (zerop clen)
             (return-from %cross-sound-onset-and-blend-chunk out))
         (let ((a-buf nil)
               (a-scalar (if (eq amt-kind :scalar) amt-val 0.0d0))
               (any-pos (if (eq amt-kind :scalar) (> amt-val 0.0d0) nil))
               (any-lt1 (if (eq amt-kind :scalar) (< amt-val 1.0d0) nil)))
           (unless (eq amt-kind :scalar)
             (setf a-buf (make-array clen :element-type 'double-float))
             (dotimes (i clen)
               (let* ((t-sec (/ (float (+ c-start i) 1.0d0) sr-d))
                      (a (%eval-s2c-amount amt-kind amt-val t-sec "cross-synthesise")))
                 (setf (aref a-buf i) a)
                 (when (> a 0.0d0) (setf any-pos t))
                 (when (< a 1.0d0) (setf any-lt1 t)))))
           ;; Pull dry carrier only when needed in this chunk
           (let ((dry-ch nil)
                 (dry-ov-len 0))
             (when any-lt1
               (let ((ov-end (min c-end c-frames)))
                 (when (< c-start ov-end)
                   (setf dry-ch (pull-frames carrier c-start ov-end
                                             :cancel-check-fn *current-cancel-check-fn*)
                         dry-ov-len (- ov-end c-start)))))
             ;; If every sample in this chunk has amount == 0, return exact dry carrier
             (unless any-pos
               (when (and dry-ch (plusp dry-ov-len))
                 (dotimes (c nch)
                   (replace (aref out c) (aref dry-ch c) :end1 dry-ov-len :end2 dry-ov-len)))
               (return-from %cross-sound-onset-and-blend-chunk out))
             ;; Pull full-wet resynthesised chunk
             (let ((wet-ch (pull-frames wet-sound c-start c-end
                                        :cancel-check-fn *current-cancel-check-fn*)))
               (%check-cancel *current-cancel-check-fn*)
               (if (not apply-gate-p)
                   ;; Tiny FFT size (<= 8 ms): no onset gate needed, time-domain blend only
                   (dotimes (c nch out)
                     (let ((dst (aref out c))
                           (wsrc (aref wet-ch c))
                           (dsrc (when (and dry-ch (plusp dry-ov-len)) (aref dry-ch c))))
                       (declare (type (simple-array double-float (*)) dst wsrc))
                       (cond
                         (static-one-p
                          (replace dst wsrc))
                         ((eq amt-kind :scalar)
                          (let ((one-m-a (- 1.0d0 a-scalar)))
                            (dotimes (i clen)
                              (let ((dv (if (and dsrc (< i dry-ov-len)) (aref dsrc i) 0.0d0)))
                                (setf (aref dst i) (+ (* one-m-a dv) (* a-scalar (aref wsrc i))))))))
                         (t
                          (let ((ab (the (simple-array double-float (*)) a-buf)))
                            (dotimes (i clen)
                              (let ((ai (aref ab i))
                                    (dv (if (and dsrc (< i dry-ov-len)) (aref dsrc i) 0.0d0)))
                                (setf (aref dst i) (+ (* (- 1.0d0 ai) dv) (* ai (aref wsrc i)))))))))))
                   ;; Fixed absolute grid for 100% chunk-size invariance
                   (let* ((jf-lo (floor c-start stride-fast))
                          (jf-hi (ceiling (1- c-end) stride-fast))
                          (nf (1+ (- jf-hi jf-lo)))
                          (js-lo (floor (* jf-lo stride-fast) stride-slow))
                          (js-hi (ceiling (* jf-hi stride-fast) stride-slow))
                          (ns (1+ (- js-hi js-lo)))
                          (mod-lo (max 0 (- (* js-lo stride-slow) half-slow)))
                          (mod-hi (min m-frames (+ (* js-hi stride-slow) (- wslow-len half-slow))))
                          (mod-len (max 0 (- mod-hi mod-lo)))
                          (mod-ch (when (plusp mod-len)
                                    (pull-frames modulator mod-lo mod-hi
                                                 :cancel-check-fn *current-cancel-check-fn*)))
                          (rs (make-array ns :element-type 'double-float :initial-element 0.0d0))
                          (ggrid (make-array nf :element-type 'double-float :initial-element 1.0d0)))
                     (dotimes (c nch out)
                       (%check-cancel *current-cancel-check-fn*)
                       (let ((msrc (when mod-ch (aref mod-ch c)))
                             (dst (aref out c))
                             (wsrc (aref wet-ch c))
                             (dsrc (when (and dry-ch (plusp dry-ov-len)) (aref dry-ch c))))
                         ;; 1. Slow OLA-scale Hann RMS on fixed absolute grid
                         (dotimes (j ns)
                           (setf (aref rs j)
                                 (%cross-hann-rms-at msrc mod-lo mod-len
                                                     (* (+ js-lo j) stride-slow)
                                                     wslow2 wslow-len)))
                         ;; 2. Fast 8 ms Hann RMS and C1 onset gain on fixed absolute grid
                         (dotimes (j nf)
                           (let* ((pos (* (+ jf-lo j) stride-fast))
                                  (rf (%cross-hann-rms-at msrc mod-lo mod-len pos wfast2 wfast-len))
                                  (s-abs (floor pos stride-slow))
                                  (si (- s-abs js-lo))
                                  (sf (* (float (- pos (* s-abs stride-slow)) 1.0d0) inv-ss))
                                  (r0 (aref rs si))
                                  (r1 (aref rs (min (1- ns) (1+ si))))
                                  (rsv (+ r0 (* sf (- r1 r0)))))
                             (setf (aref ggrid j) (%cross-onset-gain rf rsv))))
                         ;; 3. Sample-by-sample interpolated onset gain + dry/wet blend
                         (cond
                           (static-one-p
                            (dotimes (i clen)
                              (let* ((pos (+ c-start i))
                                     (g-abs (floor pos stride-fast))
                                     (gi (- g-abs jf-lo))
                                     (frac (* (float (- pos (* g-abs stride-fast)) 1.0d0) inv-sf))
                                     (g0 (aref ggrid gi))
                                     (g1 (aref ggrid (min (1- nf) (1+ gi))))
                                     (gv (+ g0 (* frac (- g1 g0)))))
                                (setf (aref dst i) (* gv (aref wsrc i))))))
                           ((eq amt-kind :scalar)
                            (let ((one-m-a (- 1.0d0 a-scalar)))
                              (dotimes (i clen)
                                (let* ((pos (+ c-start i))
                                       (g-abs (floor pos stride-fast))
                                       (gi (- g-abs jf-lo))
                                       (frac (* (float (- pos (* g-abs stride-fast)) 1.0d0) inv-sf))
                                       (g0 (aref ggrid gi))
                                       (g1 (aref ggrid (min (1- nf) (1+ gi))))
                                       (gv (+ g0 (* frac (- g1 g0))))
                                       (dv (if (and dsrc (< i dry-ov-len)) (aref dsrc i) 0.0d0)))
                                  (setf (aref dst i) (+ (* one-m-a dv) (* a-scalar gv (aref wsrc i))))))))
                           (t
                            (let ((ab (the (simple-array double-float (*)) a-buf)))
                              (dotimes (i clen)
                                (let* ((pos (+ c-start i))
                                       (g-abs (floor pos stride-fast))
                                       (gi (- g-abs jf-lo))
                                       (frac (* (float (- pos (* g-abs stride-fast)) 1.0d0) inv-sf))
                                       (g0 (aref ggrid gi))
                                       (g1 (aref ggrid (min (1- nf) (1+ gi))))
                                       (gv (+ g0 (* frac (- g1 g0))))
                                       (ai (aref ab i))
                                       (dv (if (and dsrc (< i dry-ov-len)) (aref dsrc i) 0.0d0)))
                                  (setf (aref dst i) (+ (* (- 1.0d0 ai) dv) (* ai gv (aref wsrc i)))))))))))))))))))
     :frames out-frames
     :rate sr
     :channels nch
     :format out-fmt
     :pull-parent-p nil
     :progress-deps pdeps)))

(defun cross-synthesise (carrier modulator
                         &key (amount 1.0d0)
                              (dynamics 0.0d0)
                              (order nil)
                              (length :min)
                              (fft-size nil fft-size-p)
                              (hop nil hop-p)
                              (window :hann window-p)
                              region
                              (crossfade *default-crossfade*))
  "Shapes CARRIER's spectral fine structure (pitch, harmonics, texture, and
phases) with MODULATOR's smooth spectral envelope extracted via the shared
True Envelope estimator. CROSS-SYNTHESISE reshapes CARRIER and never adds
MODULATOR's own sound; it brings out quiet, brief notes in the carrier. It
suits sustained, bright carriers with low notes and a speaking or singing
modulator. Drums work poorly on either side: to hear both sounds together, use
MIX (or MORPH-SPECTRUM).

CARRIER and MODULATOR must either both be SOUNDs (sharing sample rate and
channel count; returns a lazy SOUND) or both be SPECTRALs (sharing sample rate,
channel count, FFT size, hop, and window; returns a lazy SPECTRAL). When inputs
differ in length, :LENGTH :MIN (default) uses their overlapping prefix and
:LENGTH :MAX zero-pads the shorter input.

:AMOUNT (default 1.0) controls the blend from dry CARRIER (0) to full
cross-synthesis (1). It accepts a real number in [0, 1], an ENVELOPE (x-axis in
seconds, levels in [0, 1]), or a pure 1-argument function (or symbol naming one)
taking time in seconds and returning a real in [0, 1]. Any out-of-range or
non-finite value signals SOUND-ERROR. Because an amount function may run in any
order, more than once, and on any thread, it must be pure.

:DYNAMICS (default 0.0, real in [0, 1]) sets the exponent on CARRIER's own
relative dynamics (R_c / R_c_active_rms)^DYNAMICS: 0 follows MODULATOR's level
only, 0.5 keeps the square root of CARRIER's dynamics, and 1 keeps CARRIER's
full dynamics alongside MODULATOR's. Values outside [0, 1] or non-finite signal
SOUND-ERROR. No limiting is applied; high :DYNAMICS with percussive material
can produce peaks above 0 dBFS, so normalise or limit before writing an integer
file.

At static :AMOUNT 0, MODULATOR is never read and CARRIER is returned unmodified
over the output span (note that :LENGTH :MIN may shorten CARRIER when MODULATOR
is shorter). Carrier silence is judged relative to CARRIER's own peak level, so
attenuating CARRIER does not alter the result at :AMOUNT 1. Optional :ORDER
overrides the automatic pitch-following cepstral order (positive integer >= 4).

When inputs are SOUNDs, :FFT-SIZE defaults to the power of two nearest 43 ms
with :HOP FFT-SIZE/4. A time-domain onset gain (~10 ms short window compared
against the 2*FFT-SIZE overlap-add window, flat at exact 1.0 until the short
window drops more than 15 dB below the overlap-add window) suppresses STFT
pre-echo on the wet signal while keeping held low notes (such as 41 Hz
sawtooth, real bass, kick, and >=5% duty pulses), steady voices, and attacks
untouched; very narrow low-pitched pulses (<=2% duty at ~41 Hz) may still
trigger the gate between spikes. Dry/wet blending runs in the time domain so
:AMOUNT below 1 never gates the dry carrier. SPECTRAL-to-SPECTRAL chains do
not apply this time-domain onset gain; use :FFT-SIZE 1024 (with :HOP 256) when
tighter onsets are needed inside a spectral chain.

Optional :REGION (SOUND inputs only) applies cross-synthesis to the region of
CARRIER aligned with the prefix of MODULATOR, preserving the region's length
and signalling SOUND-ERROR if MODULATOR is shorter than the region. Annotations
(regions, marks, labels, and surviving loops) are carried from both inputs as
separate layers (like MIX), including at static :AMOUNT 0.

Examples (engine):
(let* ((a (make-silence 0.05d0 :sample-rate 48000 :format :f64))
       (b (make-silence 0.05d0 :sample-rate 48000 :format :f64))
       (c (cross-synthesise a b :fft-size 64 :hop 16)))
  (list (soundp c) (sound-frames c)))
=> (T 2400)
(let* ((a (make-sound-from-arrays #(0.5d0 -0.5d0 0.25d0 -0.25d0) :sample-rate 48000 :format :f64))
       (b (make-silence (nami:samples 4) :sample-rate 48000 :format :f64))
       (c (cross-synthesise a b :amount 0.0d0 :fft-size 64 :hop 16)))
  (getf (compare-sounds a c) :max-abs-diff))
=> 0.0d0"
  (when order
    (unless (and (integerp order) (>= order 4))
      (error 'sound-error
             :message (format nil "cross-synthesise: :ORDER must be NIL or an integer >= 4, got ~S." order))))
  (let ((dyn (%check-unit-amount dynamics "cross-synthesise" ":DYNAMICS")))
    (multiple-value-bind (amt-kind amt-val) (%validate-s2c-amount amount "cross-synthesise")
      (%validate-s2c-length length "cross-synthesise")
      (when (and region (soundp carrier) (soundp modulator))
        (return-from cross-synthesise
          (%apply-two-sound-region
           carrier modulator region crossfade "cross-synthesise"
           (lambda (sub-a sub-b)
             (apply #'cross-synthesise sub-a sub-b
                    :amount amount :dynamics dyn :order order :length :min
                    (append (when fft-size-p (list :fft-size fft-size))
                            (when hop-p (list :hop hop))
                            (when window-p (list :window window))))))))
      (multiple-value-bind (sp-a sp-b ret-sound out-frames out-fmt)
          (%resolve-two-spectral-inputs carrier modulator "cross-synthesise"
                                        :fft-size fft-size :fft-size-p fft-size-p
                                        :hop hop :hop-p hop-p
                                        :window window :window-p window-p
                                        :region region :length length
                                        :default-ms 43.0d0)
        (if ret-sound
            (if (and (eq amt-kind :scalar) (= amt-val 0.0d0))
                (%cross-sound-static-zero carrier sp-a sp-b out-frames out-fmt order dyn)
                (let* ((sp-wet (%make-cross-synthesised-spectral sp-a sp-b out-frames :f64
                                                                 :scalar 1.0d0 order dyn))
                       (wet-sound (resynthesise sp-wet)))
                  (%cross-sound-onset-and-blend carrier modulator wet-sound amt-kind amt-val
                                                (spectral-fft-size sp-a) out-frames out-fmt
                                                order dyn)))
            (%make-cross-synthesised-spectral sp-a sp-b out-frames out-fmt
                                              amt-kind amt-val order dyn))))))
