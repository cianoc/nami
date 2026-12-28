(in-package #:nami-sound)

;;;; Phase-tracking kernel and streaming phase vocoder time-stretcher (S2a Task 2).
;;;;
;;;; Implemented from scratch from published descriptions:
;;;; - Instantaneous frequency tracking (Flanagan & Golden 1966) and exact-position
;;;;   twin-frame phase advance (one synthesis hop apart, zero unwrapping, zero
;;;;   magnitude blending, exact 1.0x identity reconstruction)
;;;; - Identity phase locking with DC-skirt exclusion (Laroche & Dolson 1999)
;;;; - Local 1:1 transient zones + sticky bin-selective rising-energy phase reset
;;;;   (Röbel 2003 / piecewise-linear transient time map, shared across all channels)
;;;; - Multi-channel joint-power IPD-preserving stereo linking
;;;;
;;;; Streams input via %AUDIO-WINDOW-READER and uses pre-allocated scratch
;;;; arrays with NAMI-ENGINE/MEASURE:FFT-REAL and IFFT-REAL so working memory
;;;; stays O(fft-size + chunk).

(declaim (inline %princarg))
(defun %princarg (x)
  "Wraps angle X (radians, double-float) into [-pi, pi)."
  (declare (type double-float x))
  (let* ((two-pi #.(* 2.0d0 pi))
         (r (mod (+ x pi) two-pi)))
    (- r pi)))

(defun %instantaneous-freqs (prev-phase cur-phase out-omega fft-size hop-a nbins)
  "Computes unwrapped instantaneous frequency OUT-OMEGA[k] (radians/sample) for
each bin k in [0, NBINS) from consecutive analysis phases separated by HOP-A.
Shared helper for blur-spectrum and freeze-spectrum."
  (declare (type (simple-array double-float (*)) prev-phase cur-phase out-omega)
           (type fixnum fft-size hop-a nbins)
           (optimize (speed 3) (safety 1)))
  (let ((bin-step (/ #.(* 2.0d0 pi) (float fft-size 1.0d0)))
        (ha (float hop-a 1.0d0))
        (inv-ha (/ 1.0d0 (float hop-a 1.0d0))))
    (declare (type double-float bin-step ha inv-ha))
    (setf (aref out-omega 0) 0.0d0
          (aref out-omega (1- nbins)) pi)
    (loop for k from 1 below (1- nbins)
          do (let* ((omega-k (* bin-step (float k 1.0d0)))
                    (expected (* omega-k ha))
                    (dp (%princarg (- (aref cur-phase k) (aref prev-phase k) expected))))
               (setf (aref out-omega k) (+ omega-k (* dp inv-ha))))))
  out-omega)

(defun %dc-skirt-end (mag nbins)
  "Returns the first bin index K >= 1 outside the DC main-lobe skirt.
When bin 0 is a local maximum (DC offset present, mag[0] > 0 and mag[1] <= mag[0]),
walks monotonically falling bins up to bin 4 (covering Hann, Blackman, Nuttall,
and Kaiser main lobes) and returns the first bin after the skirt. Bins [1, K)
are locked to DC (rotation 0) and excluded from the first sinusoidal peak's
region of influence. Returns 1 when no DC peak is present."
  (declare (type (simple-array double-float (*)) mag)
           (type fixnum nbins)
           (optimize (speed 3) (safety 1)))
  (let ((m0 (aref mag 0)))
    (declare (type double-float m0))
    (if (or (<= m0 0.0d0) (< nbins 3) (> (aref mag 1) m0))
        1
        (let ((limit (min (- nbins 2) 4))
              (floor-m (* 1.0d-12 m0))
              (k 1))
          (declare (type fixnum limit k)
                   (type double-float floor-m))
          (loop while (and (<= k limit)
                           (<= (aref mag k) (aref mag (1- k)))
                           (> (aref mag k) floor-m))
                do (incf k))
          (min (- nbins 1) k)))))

(defun %find-spectral-peaks (mag peaks-out nbins &optional (start-bin 2))
  "Finds local magnitude maxima in bins [START-BIN, NBINS-2] (strictly > left,
>= right, above 1e-12 * max-mag) and writes their bin indices into PEAKS-OUT.
Returns the number of peaks found."
  (declare (type (simple-array double-float (*)) mag)
           (type (simple-array fixnum (*)) peaks-out)
           (type fixnum nbins start-bin)
           (optimize (speed 3) (safety 1)))
  (let ((last (1- nbins))
        (lo (max 1 start-bin))
        (max-m 0.0d0)
        (count 0))
    (declare (type fixnum last lo count)
             (type double-float max-m))
    (loop for k from lo below last
          do (let ((m (aref mag k)))
               (when (> m max-m) (setf max-m m))))
    (let ((floor-m (* 1.0d-12 max-m)))
      (declare (type double-float floor-m))
      (when (> max-m 0.0d0)
        (loop for k from lo below last
              do (let ((m (aref mag k)))
                   (when (and (> m floor-m)
                              (> m (aref mag (1- k)))
                              (>= m (aref mag (1+ k))))
                     (setf (aref peaks-out count) k)
                     (incf count))))))
    count))

;;; Exact-position 8-slot ring analysis cache (B1 twin-frame support)
;;; Keyed by exact integer START-SAMPLE: 0 extra FFTs at R = 1, 2, 3, 4 and
;;; inside every 1:1 transient zone; at most 1 extra forward FFT otherwise.

(defconstant +pv-cache-slots+ 8)

(defstruct (%pv-exact-cache (:constructor %make-pv-exact-cache))
  (reader nil :read-only t)
  (win-vec nil :read-only t)
  (fft-size 2048 :type fixnum :read-only t)
  (nch 1 :type fixnum :read-only t)
  (nbins 1025 :type fixnum :read-only t)
  (slot-start (make-array +pv-cache-slots+ :element-type 'fixnum :initial-element most-negative-fixnum) :read-only t)
  (slot-mags nil :read-only t)
  (slot-phases nil :read-only t)
  (next-slot 0 :type fixnum)
  (buf nil :read-only t)
  (re nil :read-only t)
  (im nil :read-only t))

(defun %new-pv-exact-cache (sound win-vec fft-size)
  (let* ((nch (sound-channels sound))
         (nbins (1+ (floor fft-size 2)))
         (sm (make-array +pv-cache-slots+))
         (sp (make-array +pv-cache-slots+)))
    (dotimes (s +pv-cache-slots+)
      (setf (aref sm s) (allocate-f64-channels nch nbins)
            (aref sp s) (allocate-f64-channels nch nbins)))
    (%make-pv-exact-cache
     :reader (%new-audio-window-reader sound fft-size)
     :win-vec win-vec
     :fft-size fft-size
     :nch nch
     :nbins nbins
     :slot-mags sm
     :slot-phases sp
     :buf (make-array fft-size :element-type 'double-float :initial-element 0.0d0)
     :re (make-array nbins :element-type 'double-float :initial-element 0.0d0)
     :im (make-array nbins :element-type 'double-float :initial-element 0.0d0))))

(defun %pv-get-frame-at (cache start-sample cancel-check)
  "Returns (VALUES MAGS-VEC PHASES-VEC) for the windowed input frame starting at
exact integer START-SAMPLE (zero-padded outside [0, IN-FRAMES)). Reuses cached
frames when START-SAMPLE is already in the 8-slot ring cache."
  (declare (type fixnum start-sample))
  (let ((starts (%pv-exact-cache-slot-start cache))
        (sm (%pv-exact-cache-slot-mags cache))
        (sp (%pv-exact-cache-slot-phases cache)))
    (dotimes (s +pv-cache-slots+)
      (when (= (aref starts s) start-sample)
        (return-from %pv-get-frame-at (values (aref sm s) (aref sp s)))))
    (let* ((slot (%pv-exact-cache-next-slot cache))
           (mags (aref sm slot))
           (phases (aref sp slot))
           (fft-size (%pv-exact-cache-fft-size cache))
           (nch (%pv-exact-cache-nch cache))
           (nbins (%pv-exact-cache-nbins cache))
           (reader (%pv-exact-cache-reader cache))
           (win-vec (%pv-exact-cache-win-vec cache))
           (buf (%pv-exact-cache-buf cache))
           (re (%pv-exact-cache-re cache))
           (im (%pv-exact-cache-im cache)))
      (%reader-ensure-range reader start-sample (+ start-sample fft-size) cancel-check)
      (dotimes (c nch)
        (%reader-fill-windowed-frame reader start-sample fft-size win-vec c buf cancel-check)
        (nami-engine/measure:fft-real buf re im)
        (%cartesian->polar re im (aref mags c) (aref phases c) nbins))
      (setf (aref starts slot) start-sample
            (%pv-exact-cache-next-slot cache) (mod (1+ slot) +pv-cache-slots+))
      (values mags phases))))

;;; Multi-band SuperFlux transient detector (Böck & Widmer 2013) + waveform localizer.
;;;
;;; - Physical 85 ms Hann window (>= 2.125 cycles of 25 Hz) zero-padded into power-of-two FFT,
;;;   10 ms hop (100 fps), all time constants in ms (consistent across 8–96 kHz).
;;; - Streams continuously via %AUDIO-WINDOW-READER (zero dropped samples at chunk edges,
;;;   independent of the vocoder's hop).
;;; - Log-frequency semitone filterbank (35 Hz .. min(16 kHz, 0.45*sr), bin >= 3),
;;;   Parseval band energy normalized by local +/- 0.50 s RMS (100% scale-invariant,
;;;   purely local — never depends on global sound peak).
;;; - Frequency max-filter (+/- 2 bands = +/- 200 cents) absorbs vibrato and glides,
;;;   local-median adaptive threshold + monotonic-swell rejection keeps false hits at 0.
;;; - Stage 2 waveform onset localizer refines each candidate to the exact sample
;;;   (so hits 2–6 ms from the start land at their true position, never snapped to 0).

(defstruct (%sf-band (:constructor %make-sf-band))
  (start-bin 0 :type fixnum :read-only t)
  (end-bin 0 :type fixnum :read-only t)
  (weights #() :type (simple-array double-float (*)) :read-only t)
  (freq 0.0d0 :type double-float :read-only t))

(defun %pv-make-superflux-filterbank (sr nfft &key (fmin 35.0d0) (fmax 16000.0d0) (bpo 12))
  "Builds a compact semitone-spaced triangular filterbank over FFT bins >= 3
(excluding DC and its Hann skirt) up to MIN(FMAX, 0.45*SR)."
  (let* ((fmax-eff (min (float fmax 1.0d0) (* 0.45d0 (float sr 1.0d0))))
         (df (/ (float sr 1.0d0) (float nfft 1.0d0)))
         (nbins (1+ (floor nfft 2)))
         (kmin (max 3 (ceiling fmin df)))
         (step (expt 2.0d0 (/ 1.0d0 (float bpo 1.0d0))))
         (inv-step (/ 1.0d0 step))
         (freqs '())
         (last-k -1))
    (loop for f = (float fmin 1.0d0) then (* f step)
          while (<= f fmax-eff)
          do (let ((k (round (/ f df))))
               (when (and (>= k kmin) (/= k last-k))
                 (push f freqs)
                 (setf last-k k))))
    (let* ((fvec (coerce (nreverse freqs) '(simple-array double-float (*))))
           (nb (length fvec))
           (bands (make-array nb)))
      (dotimes (i nb bands)
        (let* ((fc (aref fvec i))
               (fl (if (plusp i) (aref fvec (1- i)) (max (* (1- kmin) df) (* fc inv-step))))
               (fr (if (< (1+ i) nb) (aref fvec (1+ i)) (min (* 0.5d0 sr) (* fc step))))
               (kl (max kmin (floor (/ fl df))))
               (kr (min (1- nbins) (ceiling (/ fr df))))
               (len (max 1 (1+ (- kr kl))))
               (w (make-array len :element-type 'double-float :initial-element 0.0d0))
               (wsum 0.0d0))
          (loop for k from kl to kr
                for idx from 0
                do (let* ((fk (* (float k 1.0d0) df))
                          (val (if (<= fk fc)
                                   (/ (- fk fl) (max (- fc fl) 1.0d-9))
                                   (/ (- fr fk) (max (- fr fc) 1.0d-9)))))
                     (when (plusp val)
                       (setf (aref w idx) val)
                       (incf wsum val))))
          (when (zerop wsum)
            (let* ((kc (min (1- nbins) (max kmin (round (/ fc df)))))
                   (idx (max 0 (min (1- len) (- kc kl)))))
              (setf (aref w idx) 1.0d0)))
          (setf (aref bands i)
                (%make-sf-band :start-bin kl :end-bin kr :weights w :freq fc)))))))

(defun %pv-median-slice (arr lo hi scratch)
  "Returns the exact median of ARR[LO..HI] (inclusive) using SCRATCH without consing."
  (declare (type (simple-array double-float (*)) arr scratch)
           (type fixnum lo hi))
  (let ((cnt (1+ (- hi lo))))
    (when (<= cnt 0) (return-from %pv-median-slice 0.0d0))
    (dotimes (i cnt)
      (setf (aref scratch i) (aref arr (+ lo i))))
    ;; Insertion sort on tiny window (<= 25 elements)
    (loop for i from 1 below cnt
          do (let ((key (aref scratch i))
                   (j (1- i)))
               (loop while (and (>= j 0) (> (aref scratch j) key))
                     do (setf (aref scratch (1+ j)) (aref scratch j))
                        (decf j))
               (setf (aref scratch (1+ j)) key)))
    (let ((mid (ash cnt -1)))
      (if (oddp cnt)
          (aref scratch mid)
          (* 0.5d0 (+ (aref scratch (1- mid)) (aref scratch mid)))))))

(defun %pv-localize-onset (sound channel sr start end low-only-p cancel-check)
  "Stage 2 waveform onset localizer: refines a SuperFlux candidate inside [START, END)
to the exact sample using a 1 ms trailing RMS envelope of either a 2nd-difference HP
signal (broadband/mid/high hits, rejecting held low tones) or a 2-pole 95 Hz LP signal
(low-only kicks, rejecting 110+ Hz pads)."
  (let* ((n (sound-frames sound))
         (a (max 0 start))
         (b (min n end)))
    (when (< (- b a) 4)
      (return-from %pv-localize-onset a))
    (let* ((pre (max 4 (round (* 0.002d0 sr))))
           (a0 (max 0 (- a pre)))
           (ch-vec (pull-frames sound a0 b :cancel-check-fn cancel-check))
           (seg (aref ch-vec channel))
           (len (length seg))
           (sig (make-array len :element-type 'double-float :initial-element 0.0d0)))
      (declare (type (simple-array double-float (*)) seg sig))
      (if low-only-p
          ;; 2-pole ~95 Hz LP so 110+ Hz pads do not mask 50-55 Hz kick onset
          (let ((alpha (- 1.0d0 (exp (/ (* -2.0d0 pi 95.0d0) (float sr 1.0d0)))))
                (s1 (aref seg 0))
                (s2 (aref seg 0)))
            (declare (type double-float alpha s1 s2))
            (dotimes (i len)
              (incf s1 (* alpha (- (aref seg i) s1)))
              (incf s2 (* alpha (- s1 s2)))
              (setf (aref sig i) (abs s2))))
          ;; 2nd-order difference (strong HP) cleanly isolates clicks/attacks over held tones
          (let ((p1 0.0d0)
                (p2 0.0d0))
            (declare (type double-float p1 p2))
            (dotimes (i len)
              (let* ((x (aref seg i))
                     (d1 (if (zerop i) 0.0d0 (- x p1)))
                     (d2 (if (zerop i) 0.0d0 (- d1 p2))))
                (setf p1 x p2 d1
                      (aref sig i) (abs d2))))))
      (let* ((sw (max 2 (round (* 0.001d0 sr))))
             (cs (make-array (1+ len) :element-type 'double-float :initial-element 0.0d0))
             (env (make-array len :element-type 'double-float :initial-element 0.0d0)))
        (dotimes (i len)
          (let ((v (aref sig i)))
            (setf (aref cs (1+ i)) (+ (aref cs i) (* v v)))))
        (dotimes (i len)
          (let* ((lo-i (max 0 (1+ (- i sw))))
                 (cnt (float (1+ (- i lo-i)) 1.0d0)))
            (setf (aref env i) (sqrt (/ (- (aref cs (1+ i)) (aref cs lo-i)) cnt)))))
        (let* ((off (- a a0))
               (sub-len (- len off))
               (pk 0.0d0)
               (pk-rel 0))
          (when (<= sub-len 0)
            (return-from %pv-localize-onset a))
          (dotimes (i sub-len)
            (let ((v (aref env (+ off i))))
              (when (> v pk)
                (setf pk v pk-rel i))))
          (when (<= pk 0.0d0)
            (return-from %pv-localize-onset a))
          (let* ((base-end (min (1- len) (+ off (max 1 (floor pk-rel 3)))))
                 (base-len (1+ base-end))
                 (tmp (make-array base-len :element-type 'double-float))
                 (base (progn
                         (dotimes (i base-len) (setf (aref tmp i) (aref env i)))
                         (sort tmp #'<)
                         (aref tmp (ash base-len -1))))
                 (thresh (+ base (* 0.25d0 (- pk base))))
                 (pos-rel pk-rel))
            (loop while (and (> pos-rel 0) (>= (aref env (+ off (1- pos-rel))) thresh))
                  do (decf pos-rel))
            (+ a pos-rel)))))))

(defun %pv-detect-transient-positions (sound fft-size hop cancel-check)
  "Multi-band SuperFlux (Böck & Widmer 2013) transient detector with Stage 2
waveform onset localization. Uses an 85 ms Hann window (>= 2.125 cycles of 25 Hz),
10 ms hop, purely local +/- 0.50 s RMS normalization (100% scale-invariant), and
frequency max-filtering (+/- 200 cents) via NAMI-ENGINE/MEASURE:FFT-REAL.
Returns a sorted list of onset sample positions merged across all channels."
  (declare (ignore fft-size hop))
  (let* ((n (sound-frames sound))
         (nch (sound-channels sound))
         (sr (sound-rate sound)))
    (when (or (< n 8) (zerop nch))
      (return-from %pv-detect-transient-positions '()))
    (%ensure-harness-loaded :if-missing :error)
    (let* ((win-len (max 64 (min 16384 (round (* 0.085d0 sr)))))
           (det-fft (let ((p 256))
                      (loop while (and (< p win-len) (< p 16384)) do (setf p (* p 2)))
                      p))
           (win-len (min win-len det-fft))
           (det-hop (max 1 (round (* 0.010d0 sr))))
           (half-w (floor win-len 2))
           (max-c (max 0 (- n half-w)))
           (m-cnt (1+ (floor max-c det-hop))))
      (when (< m-cnt 4)
        (return-from %pv-detect-transient-positions '()))
      (let* ((win (nami-engine/measure:window :hann win-len))
             (win-l2 (sqrt (loop for k below win-len sum (let ((v (aref win k))) (* v v)))))
             (pow-scale (/ 2.0d0 (* (float det-fft 1.0d0) win-l2 win-l2)))
             (nbins (1+ (floor det-fft 2)))
             (bands (%pv-make-superflux-filterbank sr det-fft))
             (nb (length bands))
             (low-idx '()) (mid-idx '()) (hi-idx '()) (above200-idx '()))
        (dotimes (b nb)
          (let ((f (%sf-band-freq (aref bands b))))
            (cond ((< f 250.0d0) (push b low-idx))
                  ((< f 2000.0d0) (push b mid-idx))
                  (t (push b hi-idx)))
            (when (>= f 200.0d0) (push b above200-idx))))
        (let* ((low-vec (coerce (nreverse low-idx) '(simple-array fixnum (*))))
               (mid-vec (coerce (nreverse mid-idx) '(simple-array fixnum (*))))
               (hi-vec  (coerce (nreverse hi-idx)  '(simple-array fixnum (*))))
               (a200-vec (coerce (nreverse above200-idx) '(simple-array fixnum (*))))
               (n-low (length low-vec))
               (n-mid (length mid-vec))
               (n-hi  (length hi-vec))
               (n-a200 (length a200-vec))
               (gamma 1000.0d0)
               (delta 0.50d0)
               (ratio-min 2.0d0)
               (wloc (max 5 (round (* 0.50d0 sr) det-hop)))
               (pre-avg (max 3 (round (* 0.15d0 sr) det-hop)))
               (post-avg (max 2 (round (* 0.05d0 sr) det-hop)))
               (step-20ms (max 1 (round (* 0.020d0 sr) det-hop)))
               (step-10ms (max 1 (round (* 0.010d0 sr) det-hop)))
               (min-gap-samples (max 1 (round (* 0.022d0 sr))))
               ;; Pre-allocated streaming buffers (reused across channels -> O(M) tiny memory)
               (frame-rms (make-array m-cnt :element-type 'double-float :initial-element 0.0d0))
               (cs-rms    (make-array (1+ m-cnt) :element-type 'double-float :initial-element 0.0d0))
               (loc-ref   (make-array m-cnt :element-type 'double-float :initial-element 0.0d0))
               (sf        (make-array m-cnt :element-type 'double-float :initial-element 0.0d0))
               (sf-mid-a  (make-array m-cnt :element-type 'double-float :initial-element 0.0d0))
               (sf-hi-a   (make-array m-cnt :element-type 'double-float :initial-element 0.0d0))
               (win-zone  (make-array m-cnt :element-type '(unsigned-byte 8) :initial-element 0))
               (z-full    (make-array m-cnt :element-type 'double-float :initial-element 0.0d0))
               (z-low     (make-array m-cnt :element-type 'double-float :initial-element 0.0d0))
               (z-mid     (make-array m-cnt :element-type 'double-float :initial-element 0.0d0))
               (z-hi      (make-array m-cnt :element-type 'double-float :initial-element 0.0d0))
               (buf       (make-array det-fft :element-type 'double-float :initial-element 0.0d0))
               (re        (make-array nbins :element-type 'double-float :initial-element 0.0d0))
               (im        (make-array nbins :element-type 'double-float :initial-element 0.0d0))
               (spec-pow  (make-array nbins :element-type 'double-float :initial-element 0.0d0))
               (band-rms  (make-array nb :element-type 'double-float :initial-element 0.0d0))
               (l-ring    (vector (make-array nb :element-type 'double-float :initial-element 0.0d0)
                                  (make-array nb :element-type 'double-float :initial-element 0.0d0)
                                  (make-array nb :element-type 'double-float :initial-element 0.0d0)))
               (lm-ring   (vector (make-array nb :element-type 'double-float :initial-element 0.0d0)
                                  (make-array nb :element-type 'double-float :initial-element 0.0d0)
                                  (make-array nb :element-type 'double-float :initial-element 0.0d0)))
               (med-scr   (make-array (+ pre-avg post-avg 4) :element-type 'double-float :initial-element 0.0d0))
               (first-s   (pull-frames sound 0 1 :cancel-check-fn cancel-check))
               (last-s    (pull-frames sound (1- n) n :cancel-check-fn cancel-check))
               (all-hits  '()))
          (declare (type (simple-array double-float (*)) win frame-rms cs-rms loc-ref sf sf-mid-a sf-hi-a
                         z-full z-low z-mid z-hi buf re im spec-pow band-rms med-scr)
                   (type double-float pow-scale gamma delta ratio-min))
          (dotimes (c nch)
            (let ((reader (%new-audio-window-reader sound win-len))
                  (x0 (aref (aref first-s c) 0))
                  (xlast (aref (aref last-s c) 0))
                  (e0-hi 0.0d0)
                  (elat-hi-sum 0.0d0)
                  (elat-hi-cnt 0)
                  (ch-hits '()))
              ;; Pass 1: streaming frame RMS -> +/- 0.50 s local RMS reference
              (dotimes (m m-cnt)
                (%check-cancel cancel-check)
                (let* ((s0 (- (* m det-hop) half-w))
                       (lo (max 0 (- s0)))
                       (hi (min win-len (- n s0))))
                  (%reader-ensure-range reader s0 (+ s0 win-len) cancel-check)
                  (let ((rbuf (%audio-window-reader-buf reader))
                        (bstart (%audio-window-reader-buf-start reader))
                        (ss 0.0d0))
                    (declare (type double-float ss))
                    (when (and rbuf (< lo hi))
                      (let ((src (aref rbuf c))
                            (sb (- (+ s0 lo) bstart)))
                        (declare (type (simple-array double-float (*)) src)
                                 (type fixnum sb))
                        (loop for k from lo below hi
                              for si from sb
                              do (let ((v (aref src si)))
                                   (incf ss (* v v))))))
                    (let ((cnt (max 1 (- hi lo))))
                      (setf (aref frame-rms m) (sqrt (/ ss (float cnt 1.0d0))))))))
              (setf (aref cs-rms 0) 0.0d0)
              (dotimes (m m-cnt)
                (let ((v (aref frame-rms m)))
                  (setf (aref cs-rms (1+ m)) (+ (aref cs-rms m) (* v v)))))
              (dotimes (m m-cnt)
                (let* ((a (max 0 (- m wloc)))
                       (b (min m-cnt (+ m wloc 1)))
                       (cnt (float (max 1 (- b a)) 1.0d0)))
                  (setf (aref loc-ref m) (sqrt (/ (- (aref cs-rms b) (aref cs-rms a)) cnt)))))

              ;; Pass 2: streaming SuperFlux with 3-frame ring buffer
              (setf reader (%new-audio-window-reader sound win-len))
              (dotimes (m m-cnt)
                (%check-cancel cancel-check)
                (let* ((s0 (- (* m det-hop) half-w))
                       (lo (max 0 (- s0)))
                       (hi (min win-len (- n s0)))
                       (slot (mod m 3))
                       (lcur (aref l-ring slot))
                       (lmcur (aref lm-ring slot)))
                  (%reader-ensure-range reader s0 (+ s0 win-len) cancel-check)
                  (let ((rbuf (%audio-window-reader-buf reader))
                        (bstart (%audio-window-reader-buf-start reader))
                        (mean-v 0.0d0))
                    (declare (type double-float mean-v))
                    (dotimes (k (min lo win-len))
                      (setf (aref buf k) x0)
                      (incf mean-v x0))
                    (when (and rbuf (< lo hi))
                      (let ((src (aref rbuf c))
                            (sb (- (+ s0 lo) bstart)))
                        (declare (type (simple-array double-float (*)) src)
                                 (type fixnum sb))
                        (loop for k from lo below hi
                              for si from sb
                              do (let ((v (aref src si)))
                                   (setf (aref buf k) v)
                                   (incf mean-v v)))))
                    (loop for k from (max 0 (min win-len (max lo hi))) below win-len
                          do (setf (aref buf k) xlast)
                             (incf mean-v xlast))
                    (setf mean-v (/ mean-v (float win-len 1.0d0)))
                    (dotimes (k win-len)
                      (setf (aref buf k) (* (- (aref buf k) mean-v) (aref win k))))
                    (loop for k from win-len below det-fft
                          do (setf (aref buf k) 0.0d0)))
                  (nami-engine/measure:fft-real buf re im)
                  (dotimes (k nbins)
                    (let ((rv (aref re k))
                          (iv (aref im k)))
                      (setf (aref spec-pow k) (* (+ (* rv rv) (* iv iv)) pow-scale))))
                  ;; Parseval band RMS + zone energies
                  (let ((lr (aref loc-ref m))
                        (sum-all 0.0d0))
                    (declare (type double-float lr sum-all))
                    (dotimes (b nb)
                      (let* ((bd (aref bands b))
                             (sb (%sf-band-start-bin bd))
                             (eb (%sf-band-end-bin bd))
                             (wv (%sf-band-weights bd))
                             (acc 0.0d0))
                        (declare (type (simple-array double-float (*)) wv)
                                 (type fixnum sb eb)
                                 (type double-float acc))
                        (loop for k from sb to eb
                              for wi from 0
                              do (incf acc (* (aref wv wi) (aref spec-pow k))))
                        (let ((br (sqrt (max 0.0d0 acc))))
                          (setf (aref band-rms b) br)
                          (incf sum-all br)
                          (setf (aref lcur b)
                                (if (plusp lr)
                                    (log (+ 1.0d0 (* gamma (/ br lr))))
                                    0.0d0)))))
                    (setf (aref z-full m) (/ sum-all (float (max 1 nb) 1.0d0))
                          (aref z-low m) (if (plusp n-low)
                                             (/ (loop for i below n-low sum (aref band-rms (aref low-vec i)))
                                                (float n-low 1.0d0))
                                             (aref z-full m))
                          (aref z-mid m) (if (plusp n-mid)
                                             (/ (loop for i below n-mid sum (aref band-rms (aref mid-vec i)))
                                                (float n-mid 1.0d0))
                                             (aref z-full m))
                          (aref z-hi m)  (if (plusp n-hi)
                                             (/ (loop for i below n-hi sum (aref band-rms (aref hi-vec i)))
                                                (float n-hi 1.0d0))
                                             (aref z-full m)))
                    (let ((e-a200 (if (plusp n-a200)
                                      (/ (loop for i below n-a200 sum (aref band-rms (aref a200-vec i)))
                                         (float n-a200 1.0d0))
                                      (aref z-full m))))
                      (when (zerop m) (setf e0-hi e-a200))
                      (when (and (>= m 4) (<= m 8))
                        (incf elat-hi-sum e-a200)
                        (incf elat-hi-cnt))))
                  ;; Frequency max-filter (+/- 2 bands = +/- 200 cents)
                  (dotimes (b nb)
                    (let ((mx (aref lcur b)))
                      (declare (type double-float mx))
                      (loop for d from -2 to 2
                            do (let* ((bi (max 0 (min (1- nb) (+ b d))))
                                      (v (aref lcur bi)))
                                 (when (> v mx) (setf mx v))))
                      (setf (aref lmcur b) mx)))
                  ;; SuperFlux positive difference (lag=2 = 20 ms for m>=2, lag=1 for m=1)
                  (if (zerop m)
                      (setf (aref sf 0) 0.0d0
                            (aref sf-mid-a 0) 0.0d0
                            (aref sf-hi-a 0) 0.0d0
                            (aref win-zone 0) 0)
                      (let* ((ref-slot (mod (- m (if (= m 1) 1 2)) 3))
                             (lmref (aref lm-ring ref-slot))
                             (d-all 0.0d0) (d-low 0.0d0) (d-mid 0.0d0) (d-hi 0.0d0))
                        (declare (type (simple-array double-float (*)) lmref)
                                 (type double-float d-all d-low d-mid d-hi))
                        (dotimes (b nb)
                          (let ((dv (- (aref lcur b) (aref lmref b))))
                            (when (plusp dv) (incf d-all dv))))
                        (dotimes (i n-low)
                          (let* ((b (aref low-vec i))
                                 (dv (- (aref lcur b) (aref lmref b))))
                            (when (plusp dv) (incf d-low dv))))
                        (dotimes (i n-mid)
                          (let* ((b (aref mid-vec i))
                                 (dv (- (aref lcur b) (aref lmref b))))
                            (when (plusp dv) (incf d-mid dv))))
                        (dotimes (i n-hi)
                          (let* ((b (aref hi-vec i))
                                 (dv (- (aref lcur b) (aref lmref b))))
                            (when (plusp dv) (incf d-hi dv))))
                        (let* ((v-full (/ d-all (float (max 1 nb) 1.0d0)))
                               (v-low  (if (plusp n-low) (* 0.85d0 (/ d-low (float n-low 1.0d0))) v-full))
                               (v-mid  (if (plusp n-mid) (/ d-mid (float n-mid 1.0d0)) v-full))
                               (v-hi   (if (plusp n-hi)  (/ d-hi  (float n-hi  1.0d0)) v-full))
                               (best   v-full)
                               (bz     0))
                          (when (> v-mid best) (setf best v-mid bz 1))
                          (when (> v-hi best)  (setf best v-hi  bz 2))
                          (when (> v-low best) (setf best v-low bz 3))
                          (setf (aref sf m) best
                                (aref sf-mid-a m) v-mid
                                (aref sf-hi-a m) v-hi
                                (aref win-zone m) bz))))))

              ;; Stage 2a: Start-of-file transient check [0 .. 15 ms]
              ;; Must decay sharply by 40..85 ms in both AC RMS and >= 200 Hz band energy
              ;; (rejects stationary white/pink/brown noise, DC, and steady tones).
              (when (and (>= n (round (* 0.080d0 sr))) (plusp (aref loc-ref 0)))
                (let* ((w-early (min n (max 4 (round (* 0.015d0 sr)))))
                       (w-la (min n (round (* 0.040d0 sr))))
                       (w-lb (min n (round (* 0.085d0 sr))))
                       (head (pull-frames sound 0 w-lb :cancel-check-fn cancel-check))
                       (hv (aref head c))
                       (m-e (/ (loop for i below w-early sum (aref hv i)) (float w-early 1.0d0)))
                       (e0-all (sqrt (/ (loop for i below w-early
                                              sum (let ((d (- (aref hv i) m-e))) (* d d)))
                                        (float w-early 1.0d0))))
                       (el-cnt (max 1 (- w-lb w-la)))
                       (m-l (/ (loop for i from w-la below w-lb sum (aref hv i)) (float el-cnt 1.0d0)))
                       (el-all (if (> w-lb w-la)
                                   (sqrt (/ (loop for i from w-la below w-lb
                                                  sum (let ((d (- (aref hv i) m-l))) (* d d)))
                                            (float el-cnt 1.0d0)))
                                   0.0d0))
                       (elat-hi (if (plusp elat-hi-cnt) (/ elat-hi-sum (float elat-hi-cnt 1.0d0)) 0.0d0)))
                  (when (and (> e0-all (* 0.15d0 (aref loc-ref 0)))
                             (> e0-all (* 3.0d0 (max el-all 1.0d-30)))
                             (> e0-hi (* 2.5d0 (max elat-hi 1.0d-30))))
                    ;; Localize inside [0 .. 15 ms] so 2-6 ms hits land where they are, not at 0!
                    (let ((pos0 (%pv-localize-onset sound c sr 0 w-early nil cancel-check)))
                      (push pos0 ch-hits)))))

              ;; Stage 2b: Interior SuperFlux peak picking + waveform localization
              (loop for m from 1 below m-cnt
                    do (let* ((cur (aref sf m))
                              (left (aref sf (1- m)))
                              (right (if (< (1+ m) m-cnt) (aref sf (1+ m)) 0.0d0)))
                         (when (and (plusp cur)
                                    (>= cur left)
                                    (>= cur right)
                                    (not (and (= cur left) (> m 1) (>= (aref sf (1- m)) (aref sf (- m 2))))))
                           (let* ((lo (max 0 (- m pre-avg)))
                                  (hi (min (1- m-cnt) (+ m post-avg)))
                                  (lmed (%pv-median-slice sf lo hi med-scr)))
                             (when (and (> cur (+ lmed delta))
                                        (> cur (* ratio-min lmed)))
                               ;; Reject slow swells / fade-ins whose winning zone keeps rising monotonically
                               (let* ((z-arr (ecase (aref win-zone m)
                                               (0 z-full) (1 z-mid) (2 z-hi) (3 z-low)))
                                      (m2 (+ m step-20ms))
                                      (m3 (+ m2 step-10ms))
                                      (m4 (+ m3 step-10ms))
                                      (m5 (+ m4 step-10ms))
                                      (swell-p (and (< m5 m-cnt)
                                                    (< (aref z-arr m2) (aref z-arr m3))
                                                    (< (aref z-arr m3) (aref z-arr m4))
                                                    (< (aref z-arr m4) (aref z-arr m5))
                                                    (> (aref z-arr m5) (* 1.25d0 (aref z-arr m2))))))
                                 (unless swell-p
                                   (let* ((center (* m det-hop))
                                          (low-only (< (max (aref sf-mid-a m) (aref sf-hi-a m))
                                                       (* 0.35d0 delta)))
                                          (pos (%pv-localize-onset sound c sr
                                                                   (max 0 (- center (floor det-hop 2)))
                                                                   (min n (+ center half-w))
                                                                   low-only cancel-check)))
                                     (when (or (null ch-hits)
                                               (>= (- pos (first ch-hits)) min-gap-samples))
                                       (push pos ch-hits))))))))))

              ;; Stage 2c: End-of-file transient check in final 20 ms
              ;; Only fires on a sharp > 5x HP delta jump over the preceding 40 ms
              ;; (rejects abrupt-ending DC, sines, swells, and stationary noise).
              (when (>= n (round (* 0.080d0 sr)))
                (let* ((tail-a (max 0 (- n (round (* 0.020d0 sr)))))
                       (pre-a  (max 0 (- tail-a (round (* 0.040d0 sr)))))
                       (pre-len (- tail-a pre-a)))
                  (when (and (> pre-len 8)
                             (or (null ch-hits) (>= (- tail-a (first ch-hits)) min-gap-samples)))
                    (let* ((tail-ch (pull-frames sound pre-a n :cancel-check-fn cancel-check))
                           (seg (aref tail-ch c))
                           (slen (length seg))
                           (d2 (make-array slen :element-type 'double-float :initial-element 0.0d0))
                           (p1 0.0d0) (p2 0.0d0))
                      (dotimes (i slen)
                        (let* ((x (aref seg i))
                               (d1 (if (zerop i) 0.0d0 (- x p1)))
                               (v  (if (zerop i) 0.0d0 (- d1 p2))))
                          (setf p1 x p2 d1 (aref d2 i) v)))
                      (let* ((r-pre (sqrt (/ (loop for i below pre-len sum (let ((v (aref d2 i))) (* v v)))
                                             (float pre-len 1.0d0))))
                             (sub (max 4 (round (* 0.003d0 sr))))
                             (best-r 0.0d0))
                        (loop for off from pre-len to (- slen sub) by sub
                              do (let ((rr (sqrt (/ (loop for k below sub
                                                          sum (let ((v (aref d2 (+ off k)))) (* v v)))
                                                    (float sub 1.0d0)))))
                                   (when (> rr best-r) (setf best-r rr))))
                        (when (and (> best-r (* 5.0d0 (max r-pre 1.0d-30)))
                                   (> best-r (* 0.08d0 (max (aref loc-ref (1- m-cnt)) 1.0d-30))))
                          (let ((pos-e (%pv-localize-onset sound c sr tail-a n nil cancel-check)))
                            (when (or (null ch-hits)
                                      (>= (- pos-e (first ch-hits)) min-gap-samples))
                              (push pos-e ch-hits)))))))))

              (setf all-hits (nconc (nreverse ch-hits) all-hits))))

          ;; Union & merge hits across all channels (shared time map for linked & unlinked stereo)
          (let ((sorted (sort all-hits #'<))
                (merged '()))
            (dolist (pos sorted (nreverse merged))
              (when (or (null merged)
                        (>= (- pos (first merged)) min-gap-samples))
                (push pos merged)))))))))

;;; Piecewise-linear monotonic time map with local 1:1 transient zones and 2.5x speed cap

(defstruct (%pv-time-map (:constructor %make-pv-time-map))
  ;; Parallel arrays of knot points (OUT-POS[i] -> IN-POS[i]), strictly non-decreasing.
  ;; ZONE-ID[i] is an integer >= 0 if segment [i, i+1] is a 1:1 transient zone, else NIL.
  (in-frames 0 :type fixnum :read-only t)
  (out-frames 0 :type fixnum :read-only t)
  (ratio 1.0d0 :type double-float :read-only t)
  (knot-out #() :type (simple-array double-float (*)) :read-only t)
  (knot-in  #() :type (simple-array double-float (*)) :read-only t)
  (seg-zone #() :type simple-vector :read-only t)
  (num-zones 0 :type fixnum :read-only t))

(defun %pv-gap-zone-cap (din dout ratio &optional (max-speed-mult 2.5d0))
  "Maximum total 1:1 zone width W (carved equally from DIN and DOUT) that keeps
the remaining gap non-empty (din_rem >= 1, dout_rem >= 1) and its local speed
within MAX-SPEED-MULT (default 2.5x) of RATIO."
  (declare (type fixnum din dout)
           (type double-float ratio max-speed-mult))
  (when (or (<= din 1) (<= dout 1))
    (return-from %pv-gap-zone-cap 0))
  (let* ((max-w (1- (min din dout)))
         (w 0))
    (cond
      ((> ratio 1.0d0)
       (let* ((s (* max-speed-mult ratio))
              (num (- (* s (float din 1.0d0)) (float dout 1.0d0)))
              (den (- s 1.0d0)))
         (setf w (if (and (plusp num) (plusp den))
                     (min max-w (floor num den))
                     0))
         (loop while (and (> w 0)
                          (> (float (- dout w) 1.0d0) (* s (float (- din w) 1.0d0))))
               do (decf w))))
      ((< ratio 1.0d0)
       (let* ((s-min (/ ratio max-speed-mult))
              (num (- (float dout 1.0d0) (* s-min (float din 1.0d0))))
              (den (- 1.0d0 s-min)))
         (setf w (if (and (plusp num) (plusp den))
                     (min max-w (floor num den))
                     0))
         (loop while (and (> w 0)
                          (> (* s-min (float (- din w) 1.0d0)) (float (- dout w) 1.0d0)))
               do (decf w))))
      (t (setf w max-w)))
    (max 0 w)))

(defun %pv-build-time-map (in-frames out-frames hit-positions fft-size hop
                           &key (pre-fraction 0.5d0) (post-fraction 0.5d0) (max-speed-mult 2.5d0))
  "Builds a strictly monotonic piecewise-linear time map OUT-CENTER -> IN-CENTER
with local 1:1 zones anchored on each detected hit T_i -> R*T_i.
Shrinks or drops zones at both ends and between hits so every gap remains
strictly positive (no frozen holds or cut-off endings) and stays within
MAX-SPEED-MULT (default 2.5x) of RATIO."
  (declare (ignore hop))
  (let ((ratio (if (plusp in-frames) (/ (float out-frames 1.0d0) (float in-frames 1.0d0)) 1.0d0)))
    (when (or (null hit-positions) (<= in-frames 1) (<= out-frames 1) (= in-frames out-frames))
      (return-from %pv-build-time-map
        (%make-pv-time-map
         :in-frames in-frames :out-frames out-frames :ratio ratio
         :knot-out (coerce (list 0.0d0 (float out-frames 1.0d0)) '(simple-array double-float (*)))
         :knot-in  (coerce (list 0.0d0 (float in-frames 1.0d0))  '(simple-array double-float (*)))
         :seg-zone (vector nil)
         :num-zones 0)))
    ;; Clean & filter hit positions so (t_i, o_i) are strictly increasing in [0, in/out-frames],
    ;; and never collide at 0 or end with a nonzero partner (which would freeze or cut off).
    (let ((clean-t '())
          (clean-o '()))
      (dolist (raw (sort (copy-list hit-positions) #'<))
        (let* ((ti (max 0 (min in-frames (round raw))))
               (oi (max 0 (min out-frames (round (* ratio ti))))))
          (unless (or (and (plusp ti) (zerop oi))
                      (and (zerop ti) (plusp oi))
                      (and (< ti in-frames) (= oi out-frames))
                      (and (= ti in-frames) (< oi out-frames)))
            (when (or (null clean-t)
                      (and (> ti (first clean-t)) (> oi (first clean-o))))
              (push ti clean-t)
              (push oi clean-o)))))
      (when (null clean-t)
        (return-from %pv-build-time-map
          (%make-pv-time-map
           :in-frames in-frames :out-frames out-frames :ratio ratio
           :knot-out (coerce (list 0.0d0 (float out-frames 1.0d0)) '(simple-array double-float (*)))
           :knot-in  (coerce (list 0.0d0 (float in-frames 1.0d0))  '(simple-array double-float (*)))
           :seg-zone (vector nil)
           :num-zones 0)))
      (let* ((t-vec (coerce (nreverse clean-t) '(simple-array fixnum (*))))
             (o-vec (coerce (nreverse clean-o) '(simple-array fixnum (*))))
             (k (length t-vec))
             (w-pre-des (round (* pre-fraction fft-size)))
             (w-post-des (round (* post-fraction fft-size)))
             (p-vec (make-array k :element-type 'fixnum :initial-element w-pre-des))
             (q-vec (make-array k :element-type 'fixnum :initial-element w-post-des)))
        ;; 1. Start boundary [0, t_0] -> [0, o_0]:
        ;;    When the first hit lies within the very first half-window (0 < t_0 < N/2 and
        ;;    0 < o_0 < N/2), extend zone 0 cleanly to out=0 (knot-in[0] = t_0 - o_0) so
        ;;    boundary WOLA frames align 1:1 with the hit and preserve full level at 3..10 ms.
        (let ((start-zone-at-zero nil))
          (cond
            ((zerop (aref t-vec 0))
             (setf (aref p-vec 0) 0))
            ((and (< (aref t-vec 0) w-pre-des)
                  (< (aref o-vec 0) w-pre-des))
             (setf (aref p-vec 0) (aref o-vec 0)
                   start-zone-at-zero t))
            (t
             (setf (aref p-vec 0)
                   (min (aref p-vec 0)
                        (%pv-gap-zone-cap (aref t-vec 0) (aref o-vec 0) ratio max-speed-mult)))))
          ;; 2. Cap each interior gap [t_i, t_{i+1}] -> [o_i, o_{i+1}]
          (dotimes (i (1- k))
            (let* ((din  (- (aref t-vec (1+ i)) (aref t-vec i)))
                   (dout (- (aref o-vec (1+ i)) (aref o-vec i)))
                   (wcap (%pv-gap-zone-cap din dout ratio max-speed-mult))
                   (qi (aref q-vec i))
                   (pn (aref p-vec (1+ i))))
              (when (> (+ qi pn) wcap)
                (let ((half (floor wcap 2)))
                  (cond
                    ((<= qi half)
                     (setf (aref p-vec (1+ i)) (- wcap qi)))
                    ((<= pn half)
                     (setf (aref q-vec i) (- wcap pn)))
                    (t
                     (setf (aref q-vec i) half
                           (aref p-vec (1+ i)) (- wcap half))))))))
          ;; 3. Cap end boundary gap [t_{k-1}, in-frames] -> [o_{k-1}, out-frames]
          (let ((last-i (1- k)))
            (if (= (aref t-vec last-i) in-frames)
                (setf (aref q-vec last-i) 0)
                (setf (aref q-vec last-i)
                      (min (aref q-vec last-i)
                           (%pv-gap-zone-cap (- in-frames (aref t-vec last-i))
                                             (- out-frames (aref o-vec last-i))
                                             ratio max-speed-mult)))))
          ;; 4. Emit strictly increasing knot sequence (out, in) + zone tags
          (let ((kout (list 0.0d0))
                (kin  (list (if start-zone-at-zero
                                (float (- (aref t-vec 0) (aref o-vec 0)) 1.0d0)
                                0.0d0)))
                (sz   '())
                (nz   0))
            (dotimes (i k)
              (let* ((ti (aref t-vec i))
                     (oi (aref o-vec i))
                     (wp (aref p-vec i))
                     (wq (aref q-vec i)))
                (when (plusp (+ wp wq))
                  (let ((os (float (- oi wp) 1.0d0))
                        (oe (float (+ oi wq) 1.0d0))
                        (is (float (- ti wp) 1.0d0))
                        (ie (float (+ ti wq) 1.0d0)))
                    ;; Gap from previous knot to zone start (guaranteed din>=1, dout>=1 when os>prev)
                    (when (> os (first kout))
                      (push nil sz)
                      (push os kout)
                      (push is kin))
                    ;; Exact 1:1 transient zone
                    (when (> oe (first kout))
                      (push nz sz)
                      (push oe kout)
                      (push ie kin)
                      (incf nz))))))
            ;; Final gap to exact (out-frames, in-frames)
            (let ((of (float out-frames 1.0d0))
                  (inf (float in-frames 1.0d0)))
              (when (> of (first kout))
                (push nil sz)
                (push of kout)
                (push inf kin)))
            (%make-pv-time-map
             :in-frames in-frames :out-frames out-frames :ratio ratio
             :knot-out (coerce (nreverse kout) '(simple-array double-float (*)))
             :knot-in  (coerce (nreverse kin)  '(simple-array double-float (*)))
             :seg-zone (coerce (nreverse sz) 'vector)
             :num-zones nz)))))))

(defun %pv-time-map-max-slope-ratio (tmap)
  "Returns the maximum local stretch ratio (dout / din) across all non-zone gap segments."
  (let* ((ko (%pv-time-map-knot-out tmap))
         (ki (%pv-time-map-knot-in tmap))
         (sz (%pv-time-map-seg-zone tmap))
         (best (%pv-time-map-ratio tmap)))
    (dotimes (i (length sz) best)
      (unless (aref sz i)
        (let ((dout (- (aref ko (1+ i)) (aref ko i)))
              (din  (- (aref ki (1+ i)) (aref ki i))))
          (when (plusp din)
            (let ((r (/ dout din)))
              (when (> r best) (setf best r)))))))))

(defun %pv-time-map-lookup (tmap out-center)
  "Maps OUT-CENTER (double-float sample position) to (VALUES IN-CENTER ZONE-IDX),
where IN-CENTER is an exact integer and ZONE-IDX is an integer when inside a 1:1
transient zone (including left-extrapolated frames for a sample-0 zone) or NIL."
  (declare (type double-float out-center))
  (let* ((ko (%pv-time-map-knot-out tmap))
         (ki (%pv-time-map-knot-in tmap))
         (sz (%pv-time-map-seg-zone tmap))
         (nseg (length sz))
         (ratio (%pv-time-map-ratio tmap)))
    (cond
      ((<= out-center 0.0d0)
       ;; If segment 0 is a 1:1 zone at out=0, extrapolate at 1:1 from knot-in[0]
       (if (and (plusp nseg) (aref sz 0))
           (values (round (+ (aref ki 0) out-center)) (aref sz 0))
           (values (round (/ out-center ratio)) nil)))
      ((>= out-center (aref ko nseg))
       (let ((last-in (aref ki nseg))
             (last-out (aref ko nseg)))
         (cond
           ((and (plusp nseg) (aref sz (1- nseg)))
            (values (round (+ last-in (- out-center last-out))) (aref sz (1- nseg))))
           ;; If the strictly-preceding segment was a 1:1 zone ending close to out-frames,
           ;; extrapolate out-of-bounds right-padding frames at 1:1 from that zone
           ;; while leaving map(out-frames) == in-frames exact.
           ((and (> out-center last-out) (>= nseg 2) (aref sz (- nseg 2)))
            (let ((z-out (aref ko (1- nseg)))
                  (z-in  (aref ki (1- nseg))))
              (values (round (+ z-in (- out-center z-out))) (aref sz (- nseg 2)))))
           (t
            (values (round (+ last-in (/ (- out-center last-out) ratio))) nil)))))
      (t
       ;; Binary search for segment i with ko[i] <= out-center <= ko[i+1]
       (let ((lo 0) (hi (1- nseg)))
         (loop while (< lo hi)
               do (let ((mid (ash (+ lo hi 1) -1)))
                    (if (<= (aref ko mid) out-center)
                        (setf lo mid)
                        (setf hi (1- mid)))))
         (let* ((o0 (aref ko lo))
                (o1 (aref ko (1+ lo)))
                (i0 (aref ki lo))
                (i1 (aref ki (1+ lo)))
                (zone (aref sz lo)))
           (if zone
               ;; Exact 1:1 inside zone: in = i0 + (out - o0)
               (values (round (+ i0 (- out-center o0))) zone)
               (let ((u (if (> o1 o0) (/ (- out-center o0) (- o1 o0)) 0.0d0)))
                 (values (round (+ i0 (* u (- i1 i0)))) nil)))))))))

;;; Sticky per-zone rising-bin update (100% level-relative)

(defun %pv-update-zone-reset-mask (prev-mag cur-mag reset-mask nbins)
  "Updates sticky RESET-MASK for a frame inside a 1:1 transient zone.
Any bin K not yet reset whose magnitude jumps > 1.5x above PREV-MAG[K] and
above 1e-4 * frame-max-mag is marked 1 and stays 1 for the rest of the zone."
  (declare (type (simple-array double-float (*)) prev-mag cur-mag)
           (type simple-bit-vector reset-mask)
           (type fixnum nbins)
           (optimize (speed 3) (safety 1)))
  (let ((last (1- nbins))
        (max-m 0.0d0))
    (declare (type fixnum last) (type double-float max-m))
    (loop for k from 1 below last
          do (let ((m (aref cur-mag k)))
               (when (> m max-m) (setf max-m m))))
    (let ((floor-m (* 1.0d-4 max-m)))
      (declare (type double-float floor-m))
      (when (plusp max-m)
        (loop for k from 1 below last
              do (when (zerop (sbit reset-mask k))
                   (let ((c (aref cur-mag k))
                         (p (aref prev-mag k)))
                     (when (and (> c floor-m) (> c (* 1.5d0 p)))
                       (setf (sbit reset-mask k) 1)))))))))

;;; Phase update helpers (B1 twin-frame advance + DC skirt exclusion + sticky reset)

(defun %pv-step-phases-linked (nch nbins phase-locking
                               mags-cur ph-prev ph-cur prev-syn-ph out-syn-ph
                               joint-mag dom-ch peaks reset-mask in-zone-p)
  "Advances synthesis phases across all NCH channels jointly using B1 twin-frame
phase differences (PH-CUR - PH-PREV, no unwrapping), excluding the DC skirt from
the first peak's locking region and honouring sticky RESET-MASK inside 1:1 zones."
  (declare (type fixnum nch nbins)
           (type (simple-array double-float (*)) joint-mag)
           (type (simple-array fixnum (*)) dom-ch peaks)
           (type simple-bit-vector reset-mask))
  (let ((last (1- nbins)))
    ;; DC & Nyquist: preserve analysis sign
    (dotimes (c nch)
      (let ((src (aref ph-cur c))
            (dst (aref out-syn-ph c)))
        (declare (type (simple-array double-float (*)) src dst))
        (setf (aref dst 0) (aref src 0)
              (aref dst last) (aref src last))))
    ;; Joint magnitude (including bin 0 for DC skirt detection) & dominant channel per bin
    (dotimes (k nbins)
      (let ((sum-sq 0.0d0)
            (best-c 0)
            (best-m -1.0d0))
        (dotimes (c nch)
          (let ((m (aref (the (simple-array double-float (*)) (aref mags-cur c)) k)))
            (incf sum-sq (* m m))
            (when (> m best-m)
              (setf best-m m best-c c))))
        (setf (aref joint-mag k) (sqrt sum-sq)
              (aref dom-ch k) best-c)))
    (flet ((advance-bin-linked (k)
             (if (and in-zone-p (= 1 (sbit reset-mask k)))
                 (dotimes (c nch)
                   (setf (aref (the (simple-array double-float (*)) (aref out-syn-ph c)) k)
                         (aref (the (simple-array double-float (*)) (aref ph-cur c)) k)))
                 (let* ((dc (aref dom-ch k))
                        (p-cur-dc (aref (the (simple-array double-float (*)) (aref ph-cur dc)) k))
                        (p-prv-dc (aref (the (simple-array double-float (*)) (aref ph-prev dc)) k))
                        (psi-ref (+ (aref (the (simple-array double-float (*)) (aref prev-syn-ph dc)) k)
                                    (%princarg (- p-cur-dc p-prv-dc))))
                        (rot (- psi-ref p-cur-dc)))
                   (dotimes (c nch)
                     (let ((src (aref ph-cur c))
                           (dst (aref out-syn-ph c)))
                       (declare (type (simple-array double-float (*)) src dst))
                       (setf (aref dst k) (%princarg (+ (aref src k) rot)))))))))
      (if (eq phase-locking :identity)
          (let* ((dc-end (%dc-skirt-end joint-mag nbins))
                 (npeaks (%find-spectral-peaks joint-mag peaks nbins dc-end)))
            ;; DC main-lobe skirt [1, dc-end): lock to peak 0 (DC, rotation = 0)
            ;; so DC offset keeps exact level and never gets pulled into peak 1's wobble.
            (loop for k from 1 below dc-end
                  do (dotimes (c nch)
                       (setf (aref (the (simple-array double-float (*)) (aref out-syn-ph c)) k)
                             (aref (the (simple-array double-float (*)) (aref ph-cur c)) k))))
            (if (zerop npeaks)
                (loop for k from dc-end below last
                      do (advance-bin-linked k))
                (dotimes (pi-idx npeaks)
                  (let* ((p (aref peaks pi-idx))
                         (lo (if (zerop pi-idx)
                                 dc-end
                                 (floor (+ (aref peaks (1- pi-idx)) p) 2)))
                         (hi (if (= pi-idx (1- npeaks))
                                 last
                                 (floor (+ p (aref peaks (1+ pi-idx))) 2)))
                         (dc (aref dom-ch p))
                         (p-cur-dc (aref (the (simple-array double-float (*)) (aref ph-cur dc)) p))
                         (p-prv-dc (aref (the (simple-array double-float (*)) (aref ph-prev dc)) p))
                         (psi-peak (+ (aref (the (simple-array double-float (*)) (aref prev-syn-ph dc)) p)
                                      (%princarg (- p-cur-dc p-prv-dc))))
                         (rot (- psi-peak p-cur-dc)))
                    (loop for k from lo below hi
                          do (if (and in-zone-p (= 1 (sbit reset-mask k)))
                                 ;; Sticky reset: bin keeps its own 1:1 analysis phase,
                                 ;; never tied back to an un-reset peak!
                                 (dotimes (c nch)
                                   (setf (aref (the (simple-array double-float (*)) (aref out-syn-ph c)) k)
                                         (aref (the (simple-array double-float (*)) (aref ph-cur c)) k)))
                                 (dotimes (c nch)
                                   (let ((src (aref ph-cur c))
                                         (dst (aref out-syn-ph c)))
                                     (declare (type (simple-array double-float (*)) src dst))
                                     (setf (aref dst k) (%princarg (+ (aref src k) rot)))))))))))
          ;; :phase-locking :none — per-bin linked twin-frame advance
          (loop for k from 1 below last
                do (advance-bin-linked k))))))

(defun %pv-step-phases-single-channel (nbins phase-locking
                                       mag-cur ph-prev ph-cur prev-syn-ph out-syn-ph
                                       peaks reset-mask in-zone-p)
  "Advances synthesis phases for one independent channel using B1 twin-frame
phase differences, DC-skirt exclusion, and sticky per-zone reset."
  (declare (type fixnum nbins)
           (type (simple-array double-float (*)) mag-cur ph-prev ph-cur prev-syn-ph out-syn-ph)
           (type (simple-array fixnum (*)) peaks)
           (type simple-bit-vector reset-mask))
  (let ((last (1- nbins)))
    (setf (aref out-syn-ph 0) (aref ph-cur 0)
          (aref out-syn-ph last) (aref ph-cur last))
    (flet ((advance-bin (k)
             (setf (aref out-syn-ph k)
                   (if (and in-zone-p (= 1 (sbit reset-mask k)))
                       (aref ph-cur k)
                       (%princarg (+ (aref prev-syn-ph k)
                                     (%princarg (- (aref ph-cur k) (aref ph-prev k)))))))))
      (if (eq phase-locking :identity)
          (let* ((dc-end (%dc-skirt-end mag-cur nbins))
                 (npeaks (%find-spectral-peaks mag-cur peaks nbins dc-end)))
            ;; DC main-lobe skirt [1, dc-end): lock to peak 0 (DC, rotation = 0)
            (loop for k from 1 below dc-end
                  do (setf (aref out-syn-ph k) (aref ph-cur k)))
            (if (zerop npeaks)
                (loop for k from dc-end below last
                      do (advance-bin k))
                (dotimes (pi-idx npeaks)
                  (let* ((p (aref peaks pi-idx))
                         (lo (if (zerop pi-idx)
                                 dc-end
                                 (floor (+ (aref peaks (1- pi-idx)) p) 2)))
                         (hi (if (= pi-idx (1- npeaks))
                                 last
                                 (floor (+ p (aref peaks (1+ pi-idx))) 2)))
                         (psi-peak (+ (aref prev-syn-ph p)
                                      (%princarg (- (aref ph-cur p) (aref ph-prev p)))))
                         (rot (- psi-peak (aref ph-cur p))))
                    (loop for k from lo below hi
                          do (setf (aref out-syn-ph k)
                                   (if (and in-zone-p (= 1 (sbit reset-mask k)))
                                       (aref ph-cur k)
                                       (%princarg (+ (aref ph-cur k) rot)))))))))
          (loop for k from 1 below last
                do (advance-bin k))))))

;;; Streaming Phase Vocoder Time-Stretcher (B1 twin-frame + B2 local 1:1 zones)

(defun %pv-stretch-sound (sound out-frames fft-size hop window
                          phase-locking transient-reset channel-link
                          &optional cancel-check)
  "Streams SOUND through the B1 twin-frame + B2 local-1:1-zone phase vocoder,
returning a vector of NCH f64 channel arrays of length OUT-FRAMES. Working
memory is O(fft-size + chunk)."
  (let* ((nch (sound-channels sound))
         (in-frames (sound-frames sound))
         (out (allocate-f64-channels nch out-frames)))
    (when (or (zerop nch) (zerop in-frames) (zerop out-frames))
      (%report-progress 1.0d0)
      (return-from %pv-stretch-sound out))
    (%ensure-harness-loaded :if-missing :error)
    (multiple-value-bind (win-vec denom-period)
        (%validate-wola-window-and-hop window fft-size hop)
      (let* ((nbins (1+ (floor fft-size 2)))
             (m-out (%stft-frame-count out-frames fft-size hop))
             ;; Transient hit positions: NIL (straight), T (SuperFlux detector), or explicit list of frames
             (hits (cond
                     ((or (null transient-reset) (= in-frames out-frames)) nil)
                     ((eq transient-reset t)
                      (%pv-detect-transient-positions sound fft-size hop cancel-check))
                     (t transient-reset)))
             (tmap (%pv-build-time-map in-frames out-frames hits fft-size hop))
             (cache (%new-pv-exact-cache sound win-vec fft-size))
             (prev-syn-ph (allocate-f64-channels nch nbins))
             (cur-syn-ph (allocate-f64-channels nch nbins))
             (re (make-array nbins :element-type 'double-float :initial-element 0.0d0))
             (im (make-array nbins :element-type 'double-float :initial-element 0.0d0))
             (syn (make-array fft-size :element-type 'double-float :initial-element 0.0d0))
             (joint-mag (make-array nbins :element-type 'double-float :initial-element 0.0d0))
             (prev-j-arr (make-array nbins :element-type 'double-float :initial-element 0.0d0))
             (cur-j-arr (make-array nbins :element-type 'double-float :initial-element 0.0d0))
             (dom-ch (make-array nbins :element-type 'fixnum :initial-element 0))
             (peaks (make-array nbins :element-type 'fixnum :initial-element 0))
             (linked-p (and channel-link (> nch 1)))
             (reset-masks (let ((v (make-array (if linked-p 1 nch))))
                            (dotimes (i (length v) v)
                              (setf (aref v i) (make-array nbins :element-type 'bit :initial-element 0)))))
             (active-zone nil)
             (has-prev-audio nil)
             (m-out-f (float (max 1 m-out) 1.0d0))
             (half-n (floor fft-size 2))
             (init-r (mod (- fft-size hop) hop)))
        (declare (type (simple-array double-float (*)) win-vec denom-period re im syn
                       joint-mag prev-j-arr cur-j-arr)
                 (type double-float m-out-f)
                 (type fixnum nbins m-out half-n init-r))
        (dotimes (m m-out)
          (%check-cancel cancel-check)
          (when (zerop (logand m 3))
            (%report-progress (* 0.95d0 (/ (float m 1.0d0) m-out-f))))
          (let* ((out-start (%stft-frame-start m fft-size hop))
                 (out-center (float (+ out-start half-n) 1.0d0)))
            (multiple-value-bind (in-center zone-idx) (%pv-time-map-lookup tmap out-center)
              ;; Clear sticky reset mask whenever we enter a new 1:1 zone or exit to a gap
              (unless (eql zone-idx active-zone)
                (dotimes (i (length reset-masks))
                  (fill (aref reset-masks i) 0))
                (setf active-zone zone-idx))
              (let* ((in-start (- in-center half-n))
                     (cur-overlaps-p (and (< in-start in-frames) (> (+ in-start fft-size) 0))))
                (multiple-value-bind (m-cur p-cur) (%pv-get-frame-at cache in-start cancel-check)
                  (if (not has-prev-audio)
                      ;; First frame overlapping real audio: initialise synthesis phases directly
                      (progn
                        (dotimes (c nch)
                          (replace (aref cur-syn-ph c) (aref p-cur c))
                          (%sanitize-dc-nyquist-polar (aref m-cur c) (aref cur-syn-ph c) nbins))
                        (when cur-overlaps-p (setf has-prev-audio t)))
                      ;; Subsequent frames: B1 twin-frame at exact (in-start - hop, in-start)
                      (multiple-value-bind (m-prev p-prev)
                          (%pv-get-frame-at cache (- in-start hop) cancel-check)
                        (let ((in-zone-p (not (null zone-idx))))
                          (if linked-p
                              (progn
                                (when in-zone-p
                                  (dotimes (k nbins)
                                    (let ((sp 0.0d0) (sc 0.0d0))
                                      (dotimes (c nch)
                                        (let ((vp (aref (the (simple-array double-float (*)) (aref m-prev c)) k))
                                              (vc (aref (the (simple-array double-float (*)) (aref m-cur c)) k)))
                                          (incf sp (* vp vp))
                                          (incf sc (* vc vc))))
                                      (setf (aref prev-j-arr k) (sqrt sp)
                                            (aref cur-j-arr k) (sqrt sc))))
                                  (%pv-update-zone-reset-mask prev-j-arr cur-j-arr (aref reset-masks 0) nbins))
                                (%pv-step-phases-linked nch nbins phase-locking
                                                        m-cur p-prev p-cur prev-syn-ph cur-syn-ph
                                                        joint-mag dom-ch peaks (aref reset-masks 0) in-zone-p))
                              (dotimes (c nch)
                                (let ((rm (aref reset-masks c)))
                                  (when in-zone-p
                                    (%pv-update-zone-reset-mask (aref m-prev c) (aref m-cur c) rm nbins))
                                  (%pv-step-phases-single-channel nbins phase-locking
                                                                  (aref m-cur c) (aref p-prev c) (aref p-cur c)
                                                                  (aref prev-syn-ph c) (aref cur-syn-ph c)
                                                                  peaks rm in-zone-p)))))))
                  (dotimes (c nch)
                    (replace (aref prev-syn-ph c) (aref cur-syn-ph c)))
                  ;; IFFT + symmetric WOLA synthesis into OUT (DC/Nyquist im=0)
                  (let ((lo (max 0 (- out-start)))
                        (hi (min fft-size (- out-frames out-start))))
                    (when (< lo hi)
                      (dotimes (c nch)
                        (%polar->cartesian (aref m-cur c) (aref cur-syn-ph c) re im nbins)
                        (nami-engine/measure:ifft-real re im syn)
                        (let ((dst (aref out c)))
                          (declare (type (simple-array double-float (*)) dst))
                          (loop for k from lo below hi
                                for idx = (+ out-start k)
                                do (incf (aref dst idx) (* (aref syn k) (aref win-vec k)))))))))))))
        ;; Exact periodic WOLA denominator normalisation
        (dotimes (c nch)
          (%check-cancel cancel-check)
          (let ((dst (aref out c))
                (r init-r))
            (declare (type (simple-array double-float (*)) dst)
                     (type fixnum r))
            (dotimes (n out-frames)
              (setf (aref dst n) (/ (aref dst n) (aref denom-period r)))
              (incf r)
              (when (= r hop) (setf r 0)))))
        (%report-progress 1.0d0)
        out))))
