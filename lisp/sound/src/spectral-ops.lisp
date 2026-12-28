(in-package #:nami-sound)

;;;; Spectral transforms (S2a Task 3): BLUR-SPECTRUM and FREEZE-SPECTRUM.
;;;;
;;;; Both operations are polymorphic (SOUND -> lazy SOUND, SPECTRAL -> lazy
;;;; SPECTRAL), support :REGION on SOUND via APPLY-TO-REGION, preserve
;;;; immutability, enforce DC/Nyquist zero-imaginary invariants, and keep
;;;; working memory bounded while streaming.
;;;;
;;;; - BLUR-SPECTRUM: causal sliding window of W STFT frames. Averages RMS
;;;;   magnitudes sqrt(mean(M^2)), power-weighted instantaneous frequencies
;;;;   sum(M^2 * omega) / sum(M^2), and cross-bin coherence phasors
;;;;   sum(sqrt(M_k * M_{k-1}) * exp(i*(phi_k - phi_{k-1}))), carrying peak
;;;;   phases forward and locking each peak's region outward so steady tones
;;;;   keep 0 dB level and decaying tails preserve exact off-bin pitch.
;;;;   SPECTRAL-FRAME uses 64-frame checkpoints in *AUDIO-CACHE* matching
;;;;   sequential streaming bit-for-bit.
;;;; - FREEZE-SPECTRUM: holds the frozen slice's magnitudes and tracked
;;;;   instantaneous frequencies with closed-form O(1) SPECTRAL-FRAME:
;;;;   :PHASE :COHERENT (default) carries phases forward analytically with
;;;;   exact IPD preservation when :CHANNEL-LINK T; :PHASE :RANDOM uses
;;;;   stateless SplitMix64 keyed by (seed, channel, frame, bin). Transitions
;;;;   internal map-kind to :SYNTHETIC so RESYNTHESISE drops annotations and
;;;;   warns once on dropped loops.

;;; Shared helpers

(defun %resolve-spectral-input (input who fft-size fft-size-p hop hop-p window window-p region)
  "Validates polymorphic INPUT (SOUND or SPECTRAL) for WHO.
When INPUT is SPECTRAL, signals SOUND-ERROR if SOUND-only options (:REGION,
:FFT-SIZE, :HOP, :WINDOW) were supplied.
Returns (VALUES PARENT-SPECTRAL RETURN-SOUND-P)."
  (cond
    ((spectralp input)
     (when region
       (error 'sound-error
              :message (format nil "~A: :REGION applies only when input is a SOUND, not a SPECTRAL." who)))
     (when (or fft-size-p hop-p window-p)
       (error 'sound-error
              :message (format nil "~A: :FFT-SIZE, :HOP, and :WINDOW apply only when input is a SOUND; SPECTRAL input already carries its STFT parameters."
                               who)))
     (values input nil))
    ((soundp input)
     (let ((eff-hop (or hop (if (and (integerp fft-size) (>= fft-size 4))
                                (floor fft-size 4)
                                (max 1 (if (integerp fft-size) (floor fft-size 2) 1))))))
       (values (analyse input :size fft-size :hop eff-hop :window window) t)))
    (t
     (error 'sound-error
            :message (format nil "~A: expected a SOUND or SPECTRAL, got ~S." who input)))))

(defun %blur-seed-phase-u64 (seed channel frame-idx bin)
  "Stateless SplitMix64 uniform phase in [-pi, pi) keyed by (SEED, CHANNEL, FRAME-IDX, BIN)."
  (declare (type (unsigned-byte 64) seed)
           (type fixnum channel frame-idx bin))
  (let* ((h seed)
         (h (%splitmix64 (logand (logxor h (logand (* (+ channel 1) #x9E3779B97F4A7C15)
                                                   #xFFFFFFFFFFFFFFFF))
                                 #xFFFFFFFFFFFFFFFF)))
         (h (%splitmix64 (logand (logxor h (logand (* (+ frame-idx 1) #xBF58476D1CE4E5B9)
                                                   #xFFFFFFFFFFFFFFFF))
                                 #xFFFFFFFFFFFFFFFF)))
         (h (%splitmix64 (logand (logxor h (logand (* (+ bin 1) #x94D049BB133111EB)
                                                   #xFFFFFFFFFFFFFFFF))
                                 #xFFFFFFFFFFFFFFFF)))
         (u (%u64->unit-double h)))
    (- (* 2.0d0 pi u) pi)))

;;; ============================================================================
;;; BLUR-SPECTRUM
;;; ============================================================================

(defstruct (%blur-state (:constructor %make-blur-state))
  (nch 1 :type fixnum :read-only t)
  (nbins 1025 :type fixnum :read-only t)
  (fft-size 2048 :type fixnum :read-only t)
  (hop 512 :type fixnum :read-only t)
  (w-frames 1 :type fixnum :read-only t)
  (channel-link t :read-only t)
  (prev-ph #() :type simple-vector :read-only t)
  (syn-ph  #() :type simple-vector :read-only t)
  ;; Per-channel 2D ring buffers: vector of (simple-array double-float (w-frames nbins))
  (ring-m2 #() :type simple-vector :read-only t)
  (ring-w  #() :type simple-vector :read-only t)
  (ring-cr #() :type simple-vector :read-only t)
  (ring-ci #() :type simple-vector :read-only t)
  ;; Per-channel running sums: vector of (simple-array double-float (nbins))
  (sum-m2  #() :type simple-vector :read-only t)
  (sum-m2w #() :type simple-vector :read-only t)
  (sum-cr  #() :type simple-vector :read-only t)
  (sum-ci  #() :type simple-vector :read-only t)
  ;; Per-frame scratch
  (avg-m   #() :type simple-vector :read-only t)
  (avg-om  #() :type simple-vector :read-only t)
  (joint-p #() :type (simple-array double-float (*)) :read-only t)
  (peaks   #() :type (simple-array fixnum (*)) :read-only t))

(defun %new-blur-state (nch nbins fft-size hop w-frames channel-link)
  (flet ((mk-2d ()
           (let ((v (make-array nch)))
             (dotimes (c nch v)
               (setf (aref v c)
                     (make-array (list w-frames nbins)
                                 :element-type 'double-float
                                 :initial-element 0.0d0))))))
    (%make-blur-state
     :nch nch :nbins nbins :fft-size fft-size :hop hop
     :w-frames w-frames :channel-link (and channel-link (> nch 1))
     :prev-ph (allocate-f64-channels nch nbins)
     :syn-ph  (allocate-f64-channels nch nbins)
     :ring-m2 (mk-2d)
     :ring-w  (mk-2d)
     :ring-cr (mk-2d)
     :ring-ci (mk-2d)
     :sum-m2  (allocate-f64-channels nch nbins)
     :sum-m2w (allocate-f64-channels nch nbins)
     :sum-cr  (allocate-f64-channels nch nbins)
     :sum-ci  (allocate-f64-channels nch nbins)
     :avg-m   (allocate-f64-channels nch nbins)
     :avg-om  (allocate-f64-channels nch nbins)
     :joint-p (make-array nbins :element-type 'double-float :initial-element 0.0d0)
     :peaks   (make-array nbins :element-type 'fixnum :initial-element 0))))

(defun %blur-refresh-sums (st m)
  "Recomputes running sums directly from the ring buffer in canonical oldest-to-newest
order so incremental floating-point drift never accumulates and checkpoint restarts
match continuous streaming bit-for-bit."
  (let* ((nch (%blur-state-nch st))
         (nbins (%blur-state-nbins st))
         (w (%blur-state-w-frames st))
         (cnt (min (1+ m) w))
         (start-f (max 0 (1+ (- m w)))))
    (dotimes (c nch)
      (let ((rm2 (aref (%blur-state-ring-m2 st) c))
            (rw  (aref (%blur-state-ring-w st) c))
            (rcr (aref (%blur-state-ring-cr st) c))
            (rci (aref (%blur-state-ring-ci st) c))
            (sm2 (aref (%blur-state-sum-m2 st) c))
            (smw (aref (%blur-state-sum-m2w st) c))
            (scr (aref (%blur-state-sum-cr st) c))
            (sci (aref (%blur-state-sum-ci st) c)))
        (declare (type (simple-array double-float (* *)) rm2 rw rcr rci)
                 (type (simple-array double-float (*)) sm2 smw scr sci))
        (dotimes (k nbins)
          (setf (aref sm2 k) 0.0d0
                (aref smw k) 0.0d0
                (aref scr k) 0.0d0
                (aref sci k) 0.0d0))
        (dotimes (j cnt)
          (let ((slot (mod (+ start-f j) w)))
            (dotimes (k nbins)
              (let ((m2 (aref rm2 slot k)))
                (incf (aref sm2 k) m2)
                (incf (aref smw k) (* m2 (aref rw slot k)))
                (incf (aref scr k) (aref rcr slot k))
                (incf (aref sci k) (aref rci slot k))))))))))

(defun %blur-push-input-frame (st m in-mags in-phases &key refresh-sums-p)
  "Pushes raw upstream frame M (IN-MAGS, IN-PHASES) into ST's ring buffer and updates
PREV-PH and running sums without advancing synthesis phase."
  (let* ((nch (%blur-state-nch st))
         (nbins (%blur-state-nbins st))
         (fft-size (%blur-state-fft-size st))
         (hop (%blur-state-hop st))
         (w (%blur-state-w-frames st))
         (slot (mod m w))
         (two-pi-n (/ (* 2.0d0 pi) (float fft-size 1.0d0)))
         (inv-hop (/ 1.0d0 (float hop 1.0d0)))
         (evict-p (and (not refresh-sums-p) (>= m w))))
    (dotimes (c nch)
      (let ((cm  (aref in-mags c))
            (cp  (aref in-phases c))
            (pph (aref (%blur-state-prev-ph st) c))
            (rm2 (aref (%blur-state-ring-m2 st) c))
            (rw  (aref (%blur-state-ring-w st) c))
            (rcr (aref (%blur-state-ring-cr st) c))
            (rci (aref (%blur-state-ring-ci st) c))
            (sm2 (aref (%blur-state-sum-m2 st) c))
            (smw (aref (%blur-state-sum-m2w st) c))
            (scr (aref (%blur-state-sum-cr st) c))
            (sci (aref (%blur-state-sum-ci st) c)))
        (declare (type (simple-array double-float (*)) cm cp pph sm2 smw scr sci)
                 (type (simple-array double-float (* *)) rm2 rw rcr rci))
        (dotimes (k nbins)
          (let* ((mk (aref cm k))
                 (m2 (* mk mk))
                 (pk (aref cp k))
                 (om-bin (* two-pi-n (float k 1.0d0)))
                 (om (cond
                       ((zerop k) 0.0d0)
                       ((= k (1- nbins)) (if (oddp hop) (* pi inv-hop) 0.0d0))
                       ((zerop m) om-bin)
                       (t (+ om-bin (* inv-hop (%princarg (- pk (aref pph k) (* om-bin hop))))))))
                 (cr 0.0d0)
                 (ci 0.0d0))
            (when (and (> k 0) (< k (1- nbins)))
              (let ((wcoh (sqrt (* mk (aref cm (1- k)))))
                    (dph (- pk (aref cp (1- k)))))
                (setf cr (* wcoh (cos dph))
                      ci (* wcoh (sin dph)))))
            (when evict-p
              (let ((om2 (aref rm2 slot k)))
                (decf (aref sm2 k) om2)
                (decf (aref smw k) (* om2 (aref rw slot k)))
                (decf (aref scr k) (aref rcr slot k))
                (decf (aref sci k) (aref rci slot k))))
            (setf (aref rm2 slot k) m2
                  (aref rw  slot k) om
                  (aref rcr slot k) cr
                  (aref rci slot k) ci)
            (unless refresh-sums-p
              (incf (aref sm2 k) m2)
              (incf (aref smw k) (* m2 om))
              (incf (aref scr k) cr)
              (incf (aref sci k) ci))))
        (replace pph cp)))
    (when refresh-sums-p
      (%blur-refresh-sums st m))))

(defun %blur-find-peaks (mag-arr nbins peaks-out)
  "Finds local maxima in MAG-ARR[2..NBINS-2], leaving DC and bin 1 outside peak regions."
  (declare (type (simple-array double-float (*)) mag-arr)
           (type (simple-array fixnum (*)) peaks-out)
           (type fixnum nbins))
  (let ((np 0))
    (loop for k from 2 below (1- nbins)
          do (let ((v (aref mag-arr k)))
               (when (and (> v 0.0d0)
                          (>= v (aref mag-arr (1- k)))
                          (>= v (aref mag-arr (1+ k)))
                          (or (<= k 2) (>= v (aref mag-arr (- k 2))))
                          (or (>= k (- nbins 3)) (>= v (aref mag-arr (+ k 2)))))
                 (setf (aref peaks-out np) k)
                 (incf np))))
    np))

(defun %blur-step-frame (st m in-mags in-phases out-mags out-phases)
  "Advances BLUR state ST by one frame M, writing blurred magnitudes and carried
phases into OUT-MAGS and OUT-PHASES."
  (let* ((nch (%blur-state-nch st))
         (nbins (%blur-state-nbins st))
         (fft-size (%blur-state-fft-size st))
         (hop (%blur-state-hop st))
         (w (%blur-state-w-frames st))
         (cnt (float (min (1+ m) w) 1.0d0))
         (two-pi-n (/ (* 2.0d0 pi) (float fft-size 1.0d0)))
         (link-p (%blur-state-channel-link st))
         (peaks (%blur-state-peaks st))
         (refresh-p (zerop (mod m +spectral-cache-block-frames+))))
    ;; Push upstream frame into ring buffer (refreshing sums on every 64-frame boundary
    ;; so checkpoint resumes match continuous streaming bit-for-bit).
    (%blur-push-input-frame st m in-mags in-phases :refresh-sums-p refresh-p)
    ;; Compute blurred RMS magnitudes & power-weighted tracked frequencies per channel
    (dotimes (c nch)
      (let ((sm2 (aref (%blur-state-sum-m2 st) c))
            (smw (aref (%blur-state-sum-m2w st) c))
            (am  (aref (%blur-state-avg-m st) c))
            (aom (aref (%blur-state-avg-om st) c)))
        (declare (type (simple-array double-float (*)) sm2 smw am aom))
        (dotimes (k nbins)
          (let ((s2 (max 0.0d0 (aref sm2 k))))
            (setf (aref am k) (sqrt (/ s2 cnt))
                  (aref aom k) (cond
                                 ((zerop k) 0.0d0)
                                 ((= k (1- nbins)) (if (oddp hop) (/ pi (float hop 1.0d0)) 0.0d0))
                                 ((> s2 1.0d-30) (/ (aref smw k) s2))
                                 (t (* two-pi-n (float k 1.0d0)))))))))
    ;; Advance synthesis phases with cross-bin coherence locking
    (cond
      ((zerop m)
       (dotimes (c nch)
         (replace (aref (%blur-state-syn-ph st) c) (aref in-phases c))))
      (link-p
       ;; Joint-power peak detection & shared peak frequency carry -> preserves IPD
       (let ((jp (%blur-state-joint-p st)))
         (declare (type (simple-array double-float (*)) jp))
         (dotimes (k nbins)
           (let ((p 0.0d0))
             (dotimes (c nch)
               (let ((mk (aref (the (simple-array double-float (*)) (aref (%blur-state-avg-m st) c)) k)))
                 (incf p (* mk mk))))
             (setf (aref jp k) p)))
         (let ((np (%blur-find-peaks jp nbins peaks)))
           ;; Base advance per bin using joint-power-weighted omega so IPD stays locked
           (dotimes (k nbins)
             (let ((ptot (aref jp k))
                   (om-eff 0.0d0))
               (if (> ptot 1.0d-30)
                   (let ((acc 0.0d0))
                     (dotimes (c nch)
                       (let* ((mk (aref (the (simple-array double-float (*)) (aref (%blur-state-avg-m st) c)) k))
                              (omc (aref (the (simple-array double-float (*)) (aref (%blur-state-avg-om st) c)) k)))
                         (incf acc (* mk mk omc))))
                     (setf om-eff (/ acc ptot)))
                   (setf om-eff (aref (the (simple-array double-float (*)) (aref (%blur-state-avg-om st) 0)) k)))
               (dotimes (c nch)
                 (let ((sph (aref (%blur-state-syn-ph st) c)))
                   (declare (type (simple-array double-float (*)) sph))
                   (setf (aref sph k) (%princarg (+ (aref sph k) (* hop om-eff))))))))
           ;; Lock each channel's bins outward from shared peaks using each channel's cross-bin phasor
           (dotimes (c nch)
             (let ((sph (aref (%blur-state-syn-ph st) c))
                   (scr (aref (%blur-state-sum-cr st) c))
                   (sci (aref (%blur-state-sum-ci st) c)))
               (declare (type (simple-array double-float (*)) sph scr sci))
               (dotimes (pi-idx np)
                 (let* ((p (aref peaks pi-idx))
                        (lo (if (zerop pi-idx) 2 (1+ (floor (+ (aref peaks (1- pi-idx)) p) 2))))
                        (hi (if (= pi-idx (1- np)) (- nbins 2) (floor (+ p (aref peaks (1+ pi-idx))) 2))))
                   (loop for k from (1- p) downto lo
                         do (let ((cr (aref scr (1+ k))) (ci (aref sci (1+ k))))
                              (when (> (+ (* cr cr) (* ci ci)) 1.0d-24)
                                (setf (aref sph k) (%princarg (- (aref sph (1+ k)) (atan ci cr)))))))
                   (loop for k from (1+ p) to hi
                         do (let ((cr (aref scr k)) (ci (aref sci k)))
                              (when (> (+ (* cr cr) (* ci ci)) 1.0d-24)
                                (setf (aref sph k) (%princarg (+ (aref sph (1- k)) (atan ci cr))))))))))))))
      (t
       ;; Independent per-channel phase carry & cross-bin coherence locking
       (dotimes (c nch)
         (let* ((am  (aref (%blur-state-avg-m st) c))
                (aom (aref (%blur-state-avg-om st) c))
                (sph (aref (%blur-state-syn-ph st) c))
                (scr (aref (%blur-state-sum-cr st) c))
                (sci (aref (%blur-state-sum-ci st) c))
                (np  (%blur-find-peaks am nbins peaks)))
           (declare (type (simple-array double-float (*)) am aom sph scr sci))
           (dotimes (k nbins)
             (setf (aref sph k) (%princarg (+ (aref sph k) (* hop (aref aom k))))))
           (dotimes (pi-idx np)
             (let* ((p (aref peaks pi-idx))
                    (lo (if (zerop pi-idx) 2 (1+ (floor (+ (aref peaks (1- pi-idx)) p) 2))))
                    (hi (if (= pi-idx (1- np)) (- nbins 2) (floor (+ p (aref peaks (1+ pi-idx))) 2))))
               (loop for k from (1- p) downto lo
                     do (let ((cr (aref scr (1+ k))) (ci (aref sci (1+ k))))
                          (when (> (+ (* cr cr) (* ci ci)) 1.0d-24)
                            (setf (aref sph k) (%princarg (- (aref sph (1+ k)) (atan ci cr)))))))
               (loop for k from (1+ p) to hi
                     do (let ((cr (aref scr k)) (ci (aref sci k)))
                          (when (> (+ (* cr cr) (* ci ci)) 1.0d-24)
                            (setf (aref sph k) (%princarg (+ (aref sph (1- k)) (atan ci cr)))))))))))))
    ;; Copy outputs & enforce strict DC/Nyquist zero-imaginary invariant
    (dotimes (c nch)
      (let ((om (aref out-mags c))
            (op (aref out-phases c)))
        (replace om (aref (%blur-state-avg-m st) c))
        (replace op (aref (%blur-state-syn-ph st) c))
        (%sanitize-dc-nyquist-polar om op nbins)))))

(defun %blur-fetch-upstream-frame (parent reader win-vec buf re im frame-idx dst-mags dst-phases)
  "Fetches single upstream frame FRAME-IDX of PARENT into DST-MAGS and DST-PHASES.
Fast path when PARENT is :ANALYSE (direct random-access window read); general path
uses SPECTRAL-FRAME on PARENT."
  (let ((nch (spectral-channels parent))
        (fft-size (spectral-fft-size parent))
        (hop (spectral-hop parent))
        (nbins (spectral-bin-count parent)))
    (if (eq (spectral-stream-kind parent) :analyse)
        (let ((start (%stft-frame-start frame-idx fft-size hop)))
          (%reader-ensure-range reader start (+ start fft-size) nil)
          (dotimes (c nch)
            (%reader-fill-windowed-frame reader start fft-size win-vec c buf nil)
            (nami-engine/measure:fft-real buf re im)
            (%cartesian->polar re im (aref dst-mags c) (aref dst-phases c) nbins)))
        (dotimes (c nch)
          (multiple-value-bind (m p) (spectral-frame parent c frame-idx)
            (replace (aref dst-mags c) m)
            (replace (aref dst-phases c) p))))))

(defun %copy-f64-channels (ch-vec)
  (let* ((nch (length ch-vec))
         (out (make-array nch)))
    (dotimes (c nch out)
      (let* ((src (aref ch-vec c))
             (dst (make-array (length src) :element-type 'double-float)))
        (replace dst src)
        (setf (aref out c) dst)))))

(defun %blur-compute-checkpointed-block (spec channel block-idx parent w-frames channel-link)
  "Computes block BLOCK-IDX of a BLUR-SPECTRUM object using cached 64-frame phase
checkpoints in *AUDIO-CACHE*. Populates checkpoints and block entries for every
traversed block so repeated or forward queries do not replay from frame 0."
  (let* ((spec-id (spectral-id spec))
         (nch (spectral-channels spec))
         (nbins (spectral-bin-count spec))
         (fft-size (spectral-fft-size spec))
         (hop (spectral-hop spec))
         (mcount (spectral-frame-count spec))
         (fmt (spectral-format spec))
         (bps (if (eq fmt :f64) 8 4))
         (st (%new-blur-state nch nbins fft-size hop w-frames channel-link))
         ;; Find nearest cached prior checkpoint < block-idx
         (ckpt-block -1)
         (ckpt-data nil))
    (loop for b from (1- block-idx) downto 0
          do (multiple-value-bind (hit found-p)
                 (cache-get (list :spectral-blur-ckpt spec-id b))
               (when found-p
                 (setf ckpt-block b ckpt-data hit)
                 (return))))
    (let* ((start-block (1+ ckpt-block))
           (resume-frame (* start-block +spectral-cache-block-frames+))
           (in-mags (allocate-f64-channels nch nbins))
           (in-phases (allocate-f64-channels nch nbins))
           (out-mags (allocate-f64-channels nch nbins))
           (out-phases (allocate-f64-channels nch nbins))
           (analyse-p (eq (spectral-stream-kind parent) :analyse))
           (win-vec (when analyse-p (nth-value 0 (%ensure-spectral-window parent))))
           (reader (when analyse-p (%new-audio-window-reader (spectral-source-sound parent) fft-size)))
           (buf (when analyse-p (make-array fft-size :element-type 'double-float :initial-element 0.0d0)))
           (re (when analyse-p (make-array nbins :element-type 'double-float :initial-element 0.0d0)))
           (im (when analyse-p (make-array nbins :element-type 'double-float :initial-element 0.0d0)))
           (result-block nil))
      ;; If resuming from a checkpoint > 0, warm up ring buffer with the W-1 prior frames
      ;; (plus 1 earlier frame for prev-ph) and restore saved syn-ph & prev-ph.
      (when (>= ckpt-block 0)
        (let ((warm-start (max 0 (- resume-frame w-frames))))
          (when (> warm-start 0)
            (%blur-fetch-upstream-frame parent reader win-vec buf re im
                                        (1- warm-start) in-mags in-phases)
            (dotimes (c nch)
              (replace (aref (%blur-state-prev-ph st) c) (aref in-phases c))))
          (loop for f from warm-start below resume-frame
                do (%blur-fetch-upstream-frame parent reader win-vec buf re im
                                               f in-mags in-phases)
                   (%blur-push-input-frame st f in-mags in-phases :refresh-sums-p nil)))
        ;; Restore exact end-of-checkpoint syn-ph & prev-ph
        (let ((saved-syn (car ckpt-data))
              (saved-prev (cdr ckpt-data)))
          (dotimes (c nch)
            (replace (aref (%blur-state-syn-ph st) c) (aref saved-syn c))
            (replace (aref (%blur-state-prev-ph st) c) (aref saved-prev c)))))
      ;; Step forward block by block from start-block through block-idx
      (loop for b from start-block to block-idx
            for bf-start = (* b +spectral-cache-block-frames+)
            for bf-end = (min mcount (+ bf-start +spectral-cache-block-frames+))
            for blen = (- bf-end bf-start)
            do (let ((ch-mags (make-array nch))
                     (ch-phases (make-array nch)))
                 (dotimes (c nch)
                   (setf (aref ch-mags c) (make-array blen)
                         (aref ch-phases c) (make-array blen)))
                 (loop for f from bf-start below bf-end
                       for idx from 0
                       do (%blur-fetch-upstream-frame parent reader win-vec buf re im
                                                      f in-mags in-phases)
                          (%blur-step-frame st f in-mags in-phases out-mags out-phases)
                          (dotimes (c nch)
                            (setf (aref (aref ch-mags c) idx)
                                  (%store-polar-array (aref out-mags c) fmt)
                                  (aref (aref ch-phases c) idx)
                                  (%store-polar-array (aref out-phases c) fmt))))
                 ;; Store checkpoint at end of block b
                 (let ((ckpt (cons (%copy-f64-channels (%blur-state-syn-ph st))
                                   (%copy-f64-channels (%blur-state-prev-ph st))))
                       (ckpt-bytes (* nch nbins 2 8)))
                   (cache-put (list :spectral-blur-ckpt spec-id b) ckpt ckpt-bytes))
                 ;; Cache intermediate blocks for all channels (and capture target block)
                 (let ((blk-bytes (* blen nbins 2 bps)))
                   (dotimes (c nch)
                     (let ((pair (cons (aref ch-mags c) (aref ch-phases c))))
                       (if (and (= b block-idx) (= c channel))
                           (setf result-block pair)
                           (cache-put (list :spectral-block spec-id c b) pair blk-bytes)))))))
      result-block)))

(defun %make-blurred-spectral (parent w-frames duration channel-link)
  (let* ((nch (spectral-channels parent))
         (nbins (spectral-bin-count parent))
         (fft-size (spectral-fft-size parent))
         (hop (spectral-hop parent))
         (win-vec (spectral-window-vec parent))
         (denom (spectral-wola-denom-period parent)))
    (%make-spectral
     :source-sound (spectral-source-sound parent)
     :parent parent
     :operation (list :blur-spectrum (float duration 1.0d0) :frames w-frames
                      :channel-link (and channel-link t))
     :rate (spectral-rate parent)
     :channels nch
     :audio-frames (spectral-audio-frames parent)
     :fft-size fft-size
     :hop hop
     :window (spectral-window parent)
     :frame-count (spectral-frame-count parent)
     :bin-count nbins
     :format (spectral-format parent)
     ;; In-place op: preserves upstream map-kind (:identity, :scaled, or :synthetic)
     :map-kind (spectral-map-kind parent)
     :stream-kind :blur
     :stream-maker
     (lambda (cancel-check)
       (let ((up-stepper (%make-spectral-stream parent cancel-check))
             (st (%new-blur-state nch nbins fft-size hop w-frames channel-link))
             (in-mags (allocate-f64-channels nch nbins))
             (in-phases (allocate-f64-channels nch nbins)))
         (lambda (frame-idx out-mags out-phases)
           (funcall up-stepper frame-idx in-mags in-phases)
           (%blur-step-frame st frame-idx in-mags in-phases out-mags out-phases))))
     :block-fn
     (lambda (spec channel block-idx)
       (%blur-compute-checkpointed-block spec channel block-idx parent w-frames channel-link))
     :window-vec win-vec
     :wola-denom-period denom)))

(defun blur-spectrum (input duration &key (channel-link t)
                                          (fft-size 2048 fft-size-p)
                                          (hop nil hop-p)
                                          (window :hann window-p)
                                          region (crossfade *default-crossfade*))
  "Blurs INPUT in time over DURATION (any time spec accepted by TIME->FRAMES)
by averaging RMS magnitudes and power-weighted instantaneous frequencies across
a causal sliding window of STFT frames while carrying synthesis phases forward
with cross-bin peak locking. Decaying tails after the source goes silent keep
their exact pitch, and steady tones preserve their level.

Polymorphic: accepts a SOUND (returning a lazy SOUND, optionally scoped by
:REGION with :CROSSFADE) or a SPECTRAL (returning a lazy SPECTRAL; :REGION,
:FFT-SIZE, :HOP, and :WINDOW signal SOUND-ERROR on SPECTRAL input).
:CHANNEL-LINK T (default) shares peak detection and frequency advance across
channels so stereo inter-channel phase differences stay coherent.

Regions, marks, labels, and loops stay in place (or remain dropped if upstream
was frozen). PCM exactness is dropped.

Examples (engine):
(let* ((s (make-sound-from-arrays #(0.5d0 -0.5d0 0.25d0 -0.25d0) :sample-rate 48000 :format :f64))
       (b (blur-spectrum s 0.05d0 :fft-size 64 :hop 16)))
  (list (soundp b) (sound-frames b)))
=> (T 4)"
  (when (and (soundp input) region)
    (return-from blur-spectrum
      (apply-to-region
       input region
       (lambda (sub)
         (blur-spectrum sub duration
                        :channel-link channel-link
                        :fft-size fft-size
                        :hop (or hop (floor fft-size 4))
                        :window window))
       :crossfade crossfade)))
  (multiple-value-bind (parent return-sound-p)
      (%resolve-spectral-input input "blur-spectrum"
                               fft-size fft-size-p hop hop-p window window-p region)
    (let* ((sr (spectral-rate parent))
           (dur-frames (handler-case (time->frames duration sr)
                         (error (e)
                           (error 'sound-error
                                  :message (format nil "blur-spectrum: invalid DURATION ~S: ~A" duration e))))))
      (when (< dur-frames 0)
        (error 'sound-error
               :message (format nil "blur-spectrum: DURATION must be non-negative, got ~S." duration)))
      (let* ((hop-eff (spectral-hop parent))
             (w-frames (max 1 (1+ (round dur-frames hop-eff))))
             (dur-sec (/ (float dur-frames 1.0d0) (float sr 1.0d0)))
             (blurred (%make-blurred-spectral parent w-frames dur-sec channel-link)))
        (if return-sound-p
            (resynthesise blurred)
            blurred)))))

;;; ============================================================================
;;; FREEZE-SPECTRUM
;;; ============================================================================

(defstruct (%freeze-snapshot (:constructor %make-freeze-snapshot))
  (mags  #() :type simple-vector :read-only t)
  (phi0  #() :type simple-vector :read-only t)
  (omega #() :type simple-vector :read-only t)
  (ipd   #() :type simple-vector :read-only t))

(defun %compute-freeze-snapshot (parent at-samples span-samples channel-link cancel-check)
  "Extracts frozen RMS magnitudes, tracked instantaneous frequencies, initial phases,
and channel IPDs around AT-SAMPLES (averaging over SPAN-SAMPLES if > 0)."
  (let* ((nch (spectral-channels parent))
         (nbins (spectral-bin-count parent))
         (fft-size (spectral-fft-size parent))
         (hop (spectral-hop parent))
         (in-frames (spectral-audio-frames parent))
         (pmcount (spectral-frame-count parent))
         (mags (allocate-f64-channels nch nbins))
         (phi0 (allocate-f64-channels nch nbins))
         (omega (allocate-f64-channels nch nbins))
         (ipd (allocate-f64-channels nch nbins))
         (two-pi-n (/ (* 2.0d0 pi) (float fft-size 1.0d0)))
         (inv-hop (/ 1.0d0 (float hop 1.0d0))))
    (when (or (zerop in-frames) (zerop pmcount))
      (return-from %compute-freeze-snapshot
        (%make-freeze-snapshot :mags mags :phi0 phi0 :omega omega :ipd ipd)))
    ;; Choose center frame f0 inside fully-filled interior when sound is long enough
    (let* ((f-ideal (round (+ at-samples (- (floor fft-size 2) hop)) hop))
           (f-min-full (1+ (ceiling (- fft-size hop) hop)))
           (f-max-full (floor (- in-frames hop) hop))
           (f0 (if (<= f-min-full f-max-full)
                   (max f-min-full (min f-max-full f-ideal))
                   (max 0 (min (1- pmcount) f-ideal))))
           (half-span (if (plusp span-samples)
                          (max 0 (floor (round span-samples hop) 2))
                          0))
           (f-lo (max (if (<= f-min-full f-max-full) f-min-full 0) (- f0 half-span)))
           (f-hi (min (if (<= f-min-full f-max-full) f-max-full (1- pmcount)) (+ f0 half-span)))
           (span-cnt (max 1 (1+ (- f-hi f-lo))))
           (sum-m2 (allocate-f64-channels nch nbins))
           (sum-m2w (allocate-f64-channels nch nbins))
           (analyse-p (eq (spectral-stream-kind parent) :analyse))
           (win-vec (when analyse-p (nth-value 0 (%ensure-spectral-window parent))))
           (reader (when analyse-p (%new-audio-window-reader (spectral-source-sound parent) fft-size)))
           (buf (when analyse-p (make-array fft-size :element-type 'double-float :initial-element 0.0d0)))
           (re (when analyse-p (make-array nbins :element-type 'double-float :initial-element 0.0d0)))
           (im (when analyse-p (make-array nbins :element-type 'double-float :initial-element 0.0d0)))
           (cur-m (allocate-f64-channels nch nbins))
           (cur-p (allocate-f64-channels nch nbins))
           (prev-m (allocate-f64-channels nch nbins))
           (prev-p (allocate-f64-channels nch nbins)))
      (flet ((grab (f dm dp)
               (%check-cancel cancel-check)
               (if analyse-p
                   (let ((start (%stft-frame-start f fft-size hop)))
                     (%reader-ensure-range reader start (+ start fft-size) cancel-check)
                     (dotimes (c nch)
                       (%reader-fill-windowed-frame reader start fft-size win-vec c buf cancel-check)
                       (nami-engine/measure:fft-real buf re im)
                       (%cartesian->polar re im (aref dm c) (aref dp c) nbins)))
                   (dotimes (c nch)
                     (multiple-value-bind (m p) (spectral-frame parent c f)
                       (replace (aref dm c) m)
                       (replace (aref dp c) p))))))
        ;; Seed prev frame before f-lo when available
        (let ((has-prev (> f-lo 0)))
          (when has-prev
            (grab (1- f-lo) prev-m prev-p))
          (loop for f from f-lo to f-hi
                do (grab f cur-m cur-p)
                   (when (= f f0)
                     (dotimes (c nch)
                       (replace (aref phi0 c) (aref cur-p c))))
                   ;; If f=0 and pmcount>=2 with no prev, peek at frame 1 for omega
                   (let ((next-p nil))
                     (when (and (not has-prev) (< (1+ f) pmcount))
                       (setf next-p (allocate-f64-channels nch nbins))
                       (grab (1+ f) prev-m next-p))
                     (dotimes (c nch)
                       (let ((cm  (aref cur-m c))
                             (cp  (aref cur-p c))
                             (pp  (aref prev-p c))
                             (sm2 (aref sum-m2 c))
                             (smw (aref sum-m2w c)))
                         (declare (type (simple-array double-float (*)) cm cp pp sm2 smw))
                         (dotimes (k nbins)
                           (let* ((mk (aref cm k))
                                  (m2 (* mk mk))
                                  (om-bin (* two-pi-n (float k 1.0d0)))
                                  (om (cond
                                        ((zerop k) 0.0d0)
                                        ((= k (1- nbins)) (if (oddp hop) (* pi inv-hop) 0.0d0))
                                        (has-prev
                                         (+ om-bin (* inv-hop (%princarg (- (aref cp k) (aref pp k) (* om-bin hop))))))
                                        (next-p
                                         (+ om-bin (* inv-hop (%princarg (- (aref (the (simple-array double-float (*)) (aref next-p c)) k)
                                                                            (aref cp k)
                                                                            (* om-bin hop))))))
                                        (t om-bin))))
                             (incf (aref sm2 k) m2)
                             (incf (aref smw k) (* m2 om)))))))
                   (dotimes (c nch)
                     (replace (aref prev-p c) (aref cur-p c)))
                   (setf has-prev t))))
      ;; Finalize magnitudes and frequencies
      (let ((f-cnt (float span-cnt 1.0d0)))
        (dotimes (c nch)
          (let ((mg  (aref mags c))
                (om  (aref omega c))
                (p0  (aref phi0 c))
                (sm2 (aref sum-m2 c))
                (smw (aref sum-m2w c)))
            (declare (type (simple-array double-float (*)) mg om p0 sm2 smw))
            (dotimes (k nbins)
              (let ((s2 (max 0.0d0 (aref sm2 k))))
                (setf (aref mg k) (sqrt (/ s2 f-cnt))
                      (aref om k) (cond
                                    ((zerop k) 0.0d0)
                                    ((= k (1- nbins)) (if (oddp hop) (* pi inv-hop) 0.0d0))
                                    ((> s2 1.0d-30) (/ (aref smw k) s2))
                                    (t (* two-pi-n (float k 1.0d0)))))))
            (%sanitize-dc-nyquist-polar mg p0 nbins))))
      ;; Channel linking: shared joint-power omega & stored IPD relative to channel 0
      (when (and channel-link (> nch 1))
        (dotimes (k nbins)
          (when (and (> k 0) (< k (1- nbins)))
            (let ((ptot 0.0d0)
                  (acc 0.0d0))
              (dotimes (c nch)
                (let* ((mk (aref (the (simple-array double-float (*)) (aref mags c)) k))
                       (p (* mk mk)))
                  (incf ptot p)
                  (incf acc (* p (aref (the (simple-array double-float (*)) (aref omega c)) k)))))
              (when (> ptot 1.0d-30)
                (let ((om-joint (/ acc ptot)))
                  (dotimes (c nch)
                    (setf (aref (the (simple-array double-float (*)) (aref omega c)) k)
                          om-joint)))))))
        (let ((p0-ref (aref phi0 0)))
          (declare (type (simple-array double-float (*)) p0-ref))
          (dotimes (c nch)
            (let ((p0c (aref phi0 c))
                  (ic  (aref ipd c)))
              (declare (type (simple-array double-float (*)) p0c ic))
              (dotimes (k nbins)
                (setf (aref ic k) (%princarg (- (aref p0c k) (aref p0-ref k)))))))))
      (%make-freeze-snapshot :mags mags :phi0 phi0 :omega omega :ipd ipd))))

(defun %freeze-fill-frame (snap channel frame-idx hop phase-mode seed64 link-p dst-mag dst-phase)
  "Closed-form O(N) single-frame generator for FREEZE-SPECTRUM (zero replay)."
  (declare (type (simple-array double-float (*)) dst-mag dst-phase)
           (type fixnum channel frame-idx hop)
           (type (unsigned-byte 64) seed64))
  (let* ((mg  (aref (%freeze-snapshot-mags snap) channel))
         (p0  (aref (%freeze-snapshot-phi0 snap) channel))
         (om  (aref (%freeze-snapshot-omega snap) channel))
         (ic  (aref (%freeze-snapshot-ipd snap) channel))
         (nbins (length mg))
         (last (1- nbins))
         (fh (float (* frame-idx hop) 1.0d0)))
    (declare (type (simple-array double-float (*)) mg p0 om ic))
    (replace dst-mag mg)
    (setf (aref dst-phase 0) (aref p0 0)
          (aref dst-phase last) (aref p0 last))
    (if (eq phase-mode :coherent)
        (loop for k from 1 below last
              do (setf (aref dst-phase k)
                       (%princarg (+ (aref p0 k) (* fh (aref om k))))))
        (let ((ch-key (if link-p 0 channel)))
          (loop for k from 1 below last
                do (let ((rp (%blur-seed-phase-u64 seed64 ch-key frame-idx k)))
                     (setf (aref dst-phase k)
                           (if link-p
                               (%princarg (+ rp (aref ic k)))
                               rp))))))
    (%sanitize-dc-nyquist-polar dst-mag dst-phase nbins)))

(defun %make-frozen-spectral (parent at-samples out-frames span-samples phase-mode seed channel-link)
  (let* ((nch (spectral-channels parent))
         (nbins (spectral-bin-count parent))
         (fft-size (spectral-fft-size parent))
         (hop (spectral-hop parent))
         (mcount (%stft-frame-count out-frames fft-size hop))
         (seed64 (logand seed #xFFFFFFFFFFFFFFFF))
         (link-p (and channel-link (> nch 1)))
         (snap-lock (bt2:make-lock :name "freeze-spectrum snapshot"))
         (snap-cache nil))
    (flet ((ensure-snap (cancel-check)
             (or snap-cache
                 (bt2:with-lock-held (snap-lock)
                   (or snap-cache
                       (setf snap-cache
                             (%compute-freeze-snapshot parent at-samples span-samples
                                                       channel-link cancel-check)))))))
      (%make-spectral
       :source-sound (spectral-source-sound parent)
       :parent parent
       :operation (list :freeze-spectrum
                        :at at-samples :frames out-frames :span span-samples
                        :phase phase-mode :seed seed :channel-link (and channel-link t))
       :rate (spectral-rate parent)
       :channels nch
       :audio-frames out-frames
       :fft-size fft-size
       :hop hop
       :window (spectral-window parent)
       :frame-count mcount
       :bin-count nbins
       :format (spectral-format parent)
       ;; Freeze ALWAYS transitions map-kind to :SYNTHETIC (drops annotations & warns on loops)
       :map-kind :synthetic
       :stream-kind :freeze
       :stream-maker
       (lambda (cancel-check)
         (let ((snap (ensure-snap cancel-check)))
           (lambda (frame-idx out-mags out-phases)
             (dotimes (c nch)
               (%freeze-fill-frame snap c frame-idx hop phase-mode seed64 link-p
                                   (aref out-mags c) (aref out-phases c))))))
       :frame-fn
       (lambda (channel frame-idx dst-mag dst-phase)
         (let ((snap (ensure-snap nil)))
           (%freeze-fill-frame snap channel frame-idx hop phase-mode seed64 link-p
                               dst-mag dst-phase)))
       :window-vec (spectral-window-vec parent)
       :wola-denom-period (spectral-wola-denom-period parent)))))

(defun freeze-spectrum (input &key (at 0)
                                   (duration nil)
                                   (span 0)
                                   (phase :coherent)
                                   (seed 20261220)
                                   (channel-link t)
                                   (fft-size 2048 fft-size-p)
                                   (hop nil hop-p)
                                   (window :hann window-p)
                                   region (crossfade *default-crossfade*))
  "Freezes the spectrum of INPUT at time AT (any time spec accepted by
TIME->FRAMES, default 0) for DURATION (defaults to INPUT's duration).
:SPAN (default 0) optionally averages RMS magnitudes and tracked frequencies
over a small time span around AT.

:PHASE selects how synthesis phases evolve:
- :COHERENT (default) — holds each partial's tracked instantaneous frequency
  and carries phases forward analytically (exact pitch and steady level);
- :RANDOM — assigns deterministic uniform random phases from :SEED (SplitMix64)
  for a diffuse texture.
:CHANNEL-LINK T (default) preserves inter-channel phase differences across
channels in both :COHERENT and :RANDOM modes.

Polymorphic: accepts a SOUND (returning a lazy SOUND, optionally scoped by
:REGION with :CROSSFADE) or a SPECTRAL (returning a lazy SPECTRAL with
O(1) closed-form SPECTRAL-FRAME; :REGION, :FFT-SIZE, :HOP, and :WINDOW signal
SOUND-ERROR on SPECTRAL input).

Whole-sound freeze drops regions, marks, labels, exactness, and emits one
warning for dropped loops. Inside :REGION, prefix annotations stay in place,
suffix annotations shift by the length change, interior annotations are dropped,
straddling regions/labels split at the frozen region, and any loop touching the
frozen region drops with one warning.

Examples (engine):
(let* ((s (make-silence 0.1d0 :sample-rate 48000 :format :f64))
       (f (freeze-spectrum s :at 0.02d0 :duration 0.25d0 :fft-size 64 :hop 16)))
  (list (soundp f) (sound-frames f)))
=> (T 12000)"
  (unless (member phase '(:coherent :random))
    (error 'sound-error
           :message (format nil "freeze-spectrum: :PHASE must be :COHERENT or :RANDOM, got ~S." phase)))
  (unless (integerp seed)
    (error 'sound-error
           :message (format nil "freeze-spectrum: :SEED must be an integer, got ~S." seed)))
  (when (and (soundp input) region)
    (return-from freeze-spectrum
      (apply-to-region
       input region
       (lambda (sub)
         (freeze-spectrum sub
                          :at at
                          :duration duration
                          :span span
                          :phase phase
                          :seed seed
                          :channel-link channel-link
                          :fft-size fft-size
                          :hop (or hop (floor fft-size 4))
                          :window window))
       :crossfade crossfade)))
  (multiple-value-bind (parent return-sound-p)
      (%resolve-spectral-input input "freeze-spectrum"
                               fft-size fft-size-p hop hop-p window window-p region)
    (let* ((sr (spectral-rate parent))
           (in-frames (spectral-audio-frames parent))
           (at-frames (handler-case (time->frames at sr)
                        (error (e)
                          (error 'sound-error
                                 :message (format nil "freeze-spectrum: invalid :AT ~S: ~A" at e)))))
           (span-frames (handler-case (time->frames span sr)
                          (error (e)
                            (error 'sound-error
                                   :message (format nil "freeze-spectrum: invalid :SPAN ~S: ~A" span e)))))
           (out-frames (if (null duration)
                           in-frames
                           (handler-case (time->frames duration sr)
                             (error (e)
                               (error 'sound-error
                                      :message (format nil "freeze-spectrum: invalid :DURATION ~S: ~A"
                                                       duration e)))))))
      (when (or (< at-frames 0) (> at-frames in-frames))
        (error 'sound-error
               :message (format nil "freeze-spectrum: :AT (~D frames) out of range [0, ~D]."
                                at-frames in-frames)))
      (when (< span-frames 0)
        (error 'sound-error
               :message (format nil "freeze-spectrum: :SPAN must be non-negative, got ~S." span)))
      (when (< out-frames 0)
        (error 'sound-error
               :message (format nil "freeze-spectrum: :DURATION must be non-negative, got ~S." duration)))
      (let ((frozen (%make-frozen-spectral parent at-frames out-frames span-frames
                                           phase seed channel-link)))
        (if return-sound-p
            (resynthesise frozen)
            frozen)))))
