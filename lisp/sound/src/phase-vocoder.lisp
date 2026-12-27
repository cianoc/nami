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

;;; Scale-invariant, conservative transient detector (zero extra FFTs, O(1) memory)
;;; Runs per channel across 3 time-domain bands (full, high-pass, low-pass) and
;;; merges hit positions across all channels so stereo channels always share one map.

(defun %pv-detect-transient-positions (sound fft-size hop cancel-check)
  "Streams SOUND in 128-sample sub-blocks (zero FFTs) and returns a sorted list
of detected sharp transient onset sample positions across all channels.
Strictly conservative and 100% scale-invariant: stationary noise, glides,
vibrato, slow swells, and steady chords produce 0 hits."
  (declare (ignore fft-size))
  (let* ((n (sound-frames sound))
         (nch (sound-channels sound))
         (sub (max 32 (min 128 (max 32 (floor hop 4)))))
         (nblocks (floor n sub)))
    (when (< nblocks 2)
      (return-from %pv-detect-transient-positions '()))
    ;; Pass 1: find global peak RMS per channel and band (3 bands: full, hp, lp)
    (let* ((peak-full (make-array nch :element-type 'double-float :initial-element 0.0d0))
           (peak-hp   (make-array nch :element-type 'double-float :initial-element 0.0d0))
           (peak-lp   (make-array nch :element-type 'double-float :initial-element 0.0d0))
           (prev-x    (make-array nch :element-type 'double-float :initial-element 0.0d0))
           (lp-state  (make-array nch :element-type 'double-float :initial-element 0.0d0))
           (csize (max *chunk-frames* (* 16 sub))))
      (loop for start from 0 below n by csize
            do (%check-cancel cancel-check)
               (let* ((end (min n (+ start csize)))
                      (ch-vec (pull-frames sound start end :cancel-check-fn cancel-check))
                      (len (- end start)))
                 (dotimes (c nch)
                   (let ((v (aref ch-vec c))
                         (px (aref prev-x c))
                         (lp (aref lp-state c))
                         (pf (aref peak-full c))
                         (ph (aref peak-hp c))
                         (pl (aref peak-lp c)))
                     (declare (type (simple-array double-float (*)) v)
                              (type double-float px lp pf ph pl))
                     (loop for boff from 0 below (- len (1- sub)) by sub
                           do (let ((sf 0.0d0) (sh 0.0d0) (sl 0.0d0))
                                (declare (type double-float sf sh sl))
                                (dotimes (k sub)
                                  (let* ((x (aref v (+ boff k)))
                                         (d (- x px)))
                                    (setf px x
                                          lp (+ (* 0.95d0 lp) (* 0.05d0 x)))
                                    (incf sf (* x x))
                                    (incf sh (* d d))
                                    (incf sl (* lp lp))))
                                (let ((rf (sqrt (/ sf (float sub 1.0d0))))
                                      (rh (sqrt (/ sh (float sub 1.0d0))))
                                      (rl (sqrt (/ sl (float sub 1.0d0)))))
                                  (when (> rf pf) (setf pf rf))
                                  (when (> rh ph) (setf ph rh))
                                  (when (> rl pl) (setf pl rl)))))
                     (setf (aref prev-x c) px
                           (aref lp-state c) lp
                           (aref peak-full c) pf
                           (aref peak-hp c) ph
                           (aref peak-lp c) pl)))))
      ;; Pass 2: streaming detection with 16-block sliding history per channel & band
      (let* ((hist-len 16)
             (h-full (allocate-f64-channels nch hist-len))
             (h-hp   (allocate-f64-channels nch hist-len))
             (h-lp   (allocate-f64-channels nch hist-len))
             (h-pk   (allocate-f64-channels nch hist-len))
             (h-dpk  (allocate-f64-channels nch hist-len))
             (h-ppos (let ((v (make-array nch)))
                       (dotimes (c nch v)
                         (setf (aref v c) (make-array hist-len :element-type 'fixnum :initial-element 0)))))
             (h-dppos (let ((v (make-array nch)))
                        (dotimes (c nch v)
                          (setf (aref v c) (make-array hist-len :element-type 'fixnum :initial-element 0)))))
             (min-gap (max (* 8 sub) 1152)) ; ~24 ms at 48 kHz (resolves 40 ms rolls cleanly)
             (last-hit (make-array nch :element-type 'fixnum :initial-element (- min-gap)))
             (ch-hits (make-array nch :initial-element nil))
             (checked-start (make-array nch :initial-element nil))
             (bidx 0))
        (fill prev-x 0.0d0)
        (fill lp-state 0.0d0)
        (flet ((record-hit (c sample-pos)
                 (when (>= (- sample-pos (aref last-hit c)) min-gap)
                   (push (max 0 (min (1- n) sample-pos)) (aref ch-hits c))
                   (setf (aref last-hit c) sample-pos))))
          (loop for start from 0 below n by csize
                do (%check-cancel cancel-check)
                   (let* ((end (min n (+ start csize)))
                          (ch-vec (pull-frames sound start end :cancel-check-fn cancel-check))
                          (len (- end start)))
                     (loop for boff from 0 below (- len (1- sub)) by sub
                           for abs-off = (+ start boff)
                           do (let ((slot (mod bidx hist-len)))
                                (dotimes (c nch)
                                  (let ((v (aref ch-vec c))
                                        (px (aref prev-x c))
                                        (lp (aref lp-state c))
                                        (sf 0.0d0) (sh 0.0d0) (sl 0.0d0)
                                        (bpk 0.0d0) (bpidx abs-off)
                                        (bdpk 0.0d0) (bdpidx abs-off))
                                    (declare (type (simple-array double-float (*)) v)
                                             (type double-float px lp sf sh sl bpk bdpk)
                                             (type fixnum bpidx bdpidx))
                                    (dotimes (k sub)
                                      (let* ((x (aref v (+ boff k)))
                                             (ax (abs x))
                                             (d (- x px))
                                             (ad (abs d)))
                                        (when (> ax bpk)
                                          (setf bpk ax bpidx (+ abs-off k)))
                                        (when (> ad bdpk)
                                          (setf bdpk ad bdpidx (+ abs-off k)))
                                        (setf px x
                                              lp (+ (* 0.95d0 lp) (* 0.05d0 x)))
                                        (incf sf (* x x))
                                        (incf sh (* d d))
                                        (incf sl (* lp lp))))
                                    (setf (aref prev-x c) px
                                          (aref lp-state c) lp)
                                    (let ((rf (sqrt (/ sf (float sub 1.0d0))))
                                          (rh (sqrt (/ sh (float sub 1.0d0))))
                                          (rl (sqrt (/ sl (float sub 1.0d0)))))
                                      (setf (aref (aref h-full c) slot) rf
                                            (aref (aref h-hp c) slot) rh
                                            (aref (aref h-lp c) slot) rl
                                            (aref (aref h-pk c) slot) bpk
                                            (aref (aref h-dpk c) slot) bdpk
                                            (aref (aref h-ppos c) slot) bpidx
                                            (aref (aref h-dppos c) slot) bdpidx)
                                      ;; Check sample-0 transient once we have 16 blocks (~42 ms)
                                      (when (and (not (aref checked-start c))
                                                 (or (= bidx 15) (= bidx (1- nblocks))))
                                        (setf (aref checked-start c) t)
                                        (let* ((pf (aref peak-full c))
                                               (ph (aref peak-hp c))
                                               (hf (aref h-full c))
                                               (hh (aref h-hp c))
                                               (e-f (max (aref hf 0) (aref hf 1) (aref hf 2)))
                                               (e-h (max (aref hh 0) (aref hh 1) (aref hh 2)))
                                               (l-f (if (>= bidx 15)
                                                        (/ (loop for j from 8 to 15 sum (aref hf j)) 8.0d0)
                                                        0.0d0))
                                               (l-h (if (>= bidx 15)
                                                        (/ (loop for j from 8 to 15 sum (aref hh j)) 8.0d0)
                                                        0.0d0))
                                               (crest0 (if (plusp (aref hf 0))
                                                           (/ (aref (aref h-pk c) 0) (aref hf 0))
                                                           0.0d0)))
                                          (when (or (and (plusp pf)
                                                         (> e-f (* 0.15d0 pf))
                                                         (or (> e-f (* 2.5d0 (max l-f 1.0d-30)))
                                                             (> crest0 5.0d0)))
                                                    (and (plusp ph)
                                                         (> e-h (* 0.15d0 ph))
                                                         (> e-h (* 2.5d0 (max l-h 1.0d-30)))))
                                            (record-hit c 0))))
                                      ;; Interior transient check (bidx >= 4): compare current block
                                      ;; against preceding baseline [bidx-6 .. bidx-2] (unpolluted by straddling)
                                      (when (>= bidx 4)
                                        (let* ((look (min 5 (- bidx 1)))
                                               (b-start (max 0 (- bidx 1 look)))
                                               (b-end (- bidx 1))
                                               (cnt (float (max 1 (- b-end b-start)) 1.0d0)))
                                          (flet ((band-base (hist)
                                                   (/ (loop for j from b-start below b-end
                                                            sum (aref hist (mod j hist-len)))
                                                      cnt))
                                                 (band-trig-p (base cur gpeak)
                                                   (and (plusp gpeak)
                                                        (> cur (* 0.08d0 gpeak))
                                                        (> cur (* 2.8d0 (max base 1.0d-30)))
                                                        (> (- cur base) (* 0.06d0 gpeak)))))
                                            (let* ((base-f (band-base (aref h-full c)))
                                                   (base-h (band-base (aref h-hp c)))
                                                   (base-l (band-base (aref h-lp c)))
                                                   (trig-f (band-trig-p base-f rf (aref peak-full c)))
                                                   (trig-h (band-trig-p base-h rh (aref peak-hp c)))
                                                   (trig-l (band-trig-p base-l rl (aref peak-lp c))))
                                              (when (or trig-f trig-h trig-l)
                                                ;; Localize onset accurately: prefer HP delta peak when HP
                                                ;; triggered (immune to held low/mid tones), and only walk
                                                ;; back into prev-slot if prev-slot itself rose > 2x baseline.
                                                (let* ((prev-slot (mod (1- bidx) hist-len))
                                                       (onset-pos
                                                         (if trig-h
                                                             (if (and (> (aref (aref h-hp c) prev-slot)
                                                                         (* 2.0d0 (max base-h 1.0d-30)))
                                                                      (> (aref (aref h-dpk c) prev-slot)
                                                                         (* 0.5d0 bdpk)))
                                                                 (aref (aref h-dppos c) prev-slot)
                                                                 bdpidx)
                                                             (if (and (> (aref (aref h-full c) prev-slot)
                                                                         (* 2.0d0 (max base-f 1.0d-30)))
                                                                      (> (aref (aref h-pk c) prev-slot)
                                                                         (* 0.5d0 bpk)))
                                                                 (aref (aref h-ppos c) prev-slot)
                                                                 bpidx))))
                                                  (record-hit c onset-pos))))))))))
                                (incf bidx))))))
        ;; Union & merge hits across all channels (shared time map for both linked and unlinked stereo)
        (let ((all (sort (loop for c below nch append (aref ch-hits c)) #'<))
              (merged '()))
          (dolist (pos all (nreverse merged))
            (when (or (null merged)
                      (>= (- pos (first merged)) min-gap))
              (push pos merged))))))))

;;; Piecewise-linear monotonic time map with local 1:1 transient zones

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

(defun %pv-build-time-map (in-frames out-frames hit-positions fft-size hop &key (pre-fraction 0.5d0) (post-fraction 0.5d0))
  "Builds a strictly monotonic piecewise-linear time map OUT-CENTER -> IN-CENTER
with local 1:1 zones anchored on each detected hit position T_i -> R*T_i.
Zone half-widths default to N/2 before and N/2 after each hit, automatically
shrinking when hits are close together or R < 1 so the map never reverses."
  (declare (ignore hop))
  (let ((ratio (if (plusp in-frames) (/ (float out-frames 1.0d0) (float in-frames 1.0d0)) 1.0d0)))
    (when (or (null hit-positions) (zerop in-frames) (zerop out-frames) (= in-frames out-frames))
      (return-from %pv-build-time-map
        (%make-pv-time-map
         :in-frames in-frames :out-frames out-frames :ratio ratio
         :knot-out (coerce (list 0.0d0 (float out-frames 1.0d0)) '(simple-array double-float (*)))
         :knot-in  (coerce (list 0.0d0 (float in-frames 1.0d0))  '(simple-array double-float (*)))
         :seg-zone (vector nil)
         :num-zones 0)))
    (let* ((k (length hit-positions))
           (t-vec (coerce hit-positions 'vector))
           (o-vec (map 'vector (lambda (ti) (round (* ratio ti))) t-vec))
           (w-pre-des (round (* pre-fraction fft-size)))
           (w-post-des (round (* post-fraction fft-size)))
           (in-s (make-array k :element-type 'fixnum))
           (in-e (make-array k :element-type 'fixnum))
           (out-s (make-array k :element-type 'fixnum))
           (out-e (make-array k :element-type 'fixnum)))
      ;; Compute safe non-overlapping 1:1 zone bounds for each hit
      (dotimes (i k)
        (let* ((ti (aref t-vec i))
               (oi (aref o-vec i))
               (prev-in-gap  (if (zerop i) ti (- ti (aref t-vec (1- i)))))
               (prev-out-gap (if (zerop i) oi (- oi (aref o-vec (1- i)))))
               (next-in-gap  (if (= i (1- k)) (- in-frames ti) (- (aref t-vec (1+ i)) ti)))
               (next-out-gap (if (= i (1- k)) (- out-frames oi) (- (aref o-vec (1+ i)) oi)))
               ;; Cap each side at 35% of min(in-gap, out-gap) between adjacent hits,
               ;; or 80% at sound boundaries so sample-0 / end hits still get full protection.
               (pre-cap  (if (zerop i)
                             (min ti oi)
                             (floor (* 35 (min prev-in-gap prev-out-gap)) 100)))
               (post-cap (if (= i (1- k))
                             (min (- in-frames ti) (- out-frames oi))
                             (floor (* 35 (min next-in-gap next-out-gap)) 100)))
               (wp (min w-pre-des pre-cap))
               (wq (min w-post-des post-cap)))
          (setf (aref in-s i)  (- ti wp)
                (aref in-e i)  (+ ti wq)
                (aref out-s i) (- oi wp)
                (aref out-e i) (+ oi wq))))
      ;; Emit strictly increasing knot sequence (out, in) + segment zone tags
      (let ((kout (list 0.0d0))
            (kin  (list 0.0d0))
            (sz   '())
            (nz   0))
        (dotimes (i k)
          (let ((os (float (aref out-s i) 1.0d0))
                (oe (float (aref out-e i) 1.0d0))
                (is (float (aref in-s i) 1.0d0))
                (ie (float (aref in-e i) 1.0d0)))
            (when (> oe os)
              ;; Gap segment from previous knot to zone start (if non-empty)
              (when (and (> os (first kout)) (>= is (first kin)))
                (push nil sz)
                (push os kout)
                (push is kin))
              ;; 1:1 zone segment
              (when (> oe (first kout))
                (push nz sz)
                (push oe kout)
                (push ie kin)
                (incf nz)))))
        ;; Final gap to (out-frames, in-frames)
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
         :num-zones nz)))))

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
       ;; If segment 0 is a sample-0 1:1 zone, extrapolate at 1:1 so sample 0 stays exact!
       (if (and (plusp nseg) (aref sz 0))
           (values (round out-center) (aref sz 0))
           (values (round (/ out-center ratio)) nil)))
      ((>= out-center (aref ko nseg))
       (let ((last-in (aref ki nseg))
             (last-out (aref ko nseg)))
         (if (and (plusp nseg) (aref sz (1- nseg)))
             (values (round (+ last-in (- out-center last-out))) (aref sz (1- nseg)))
             (values (round (+ last-in (/ (- out-center last-out) ratio))) nil))))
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
             ;; Lightweight streaming transient detection (shared time map across all channels)
             (hits (when (and transient-reset (/= in-frames out-frames))
                     (%pv-detect-transient-positions sound fft-size hop cancel-check)))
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
              (let ((in-start (- in-center half-n)))
                (multiple-value-bind (m-cur p-cur) (%pv-get-frame-at cache in-start cancel-check)
                  (if (zerop m)
                      ;; First frame: initialise synthesis phases directly from analysis
                      (dotimes (c nch)
                        (replace (aref cur-syn-ph c) (aref p-cur c))
                        (%sanitize-dc-nyquist-polar (aref m-cur c) (aref cur-syn-ph c) nbins))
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
