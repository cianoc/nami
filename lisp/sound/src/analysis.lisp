(in-package #:nami-sound)

;;;; Sound analysis: SoX-style statistics (STAT), multi-zoom waveform peak
;;;; overviews (PEAK-OVERVIEW), and spectral-flux onset detection (ONSET-DETECT,
;;;; REGIONS-FROM-ONSETS) using the engine's FFT and windows through the harness.

(defun stat (sound &key region (clip-threshold 1.0d0) (max-clip-positions 1000))
  "Computes SoX-style statistics for SOUND (or REGION) in a chunked pass.
Returns a property list containing:
:FRAMES, :DURATION, :RATE, :CHANNELS, :PEAK, :PEAK-DB, :MIN, :MAX, :RMS,
:RMS-DB, :DC-OFFSET, :CREST-FACTOR, :CREST-DB, :CLIPPING-COUNT,
:CLIPPING-POSITIONS, and :PER-CHANNEL.

Examples:
(let* ((s (make-sound-from-arrays #(0.5d0 -0.5d0 0.5d0 -0.5d0) :format :f64))
       (st (stat s)))
  (list (getf st :peak) (getf st :rms) (getf st :dc-offset) (getf st :clipping-count)))
=> (0.5d0 0.5d0 0.0d0 0)"
  (check-type sound sound)
  (multiple-value-bind (r-start r-end r-channels) (resolve-region sound region)
    (let* ((n (- r-end r-start))
           (sr (sound-rate sound))
           (nch (sound-channels sound))
           (target-ch (or r-channels (loop for c below nch collect c)))
           (ntarget (length target-ch))
           (csize (max 1 *chunk-frames*))
           (cthresh (float clip-threshold 1.0d0))
           (ch-peak (make-array nch :element-type 'double-float :initial-element 0.0d0))
           (ch-min (make-array nch :element-type 'double-float :initial-element most-positive-double-float))
           (ch-max (make-array nch :element-type 'double-float :initial-element most-negative-double-float))
           (ch-sum (make-array nch :element-type 'double-float :initial-element 0.0d0))
           (ch-sum-sq (make-array nch :element-type 'double-float :initial-element 0.0d0))
           (ch-clips (make-array nch :element-type 'fixnum :initial-element 0))
           (clip-pos '())
           (clip-pos-count 0))
      (when (zerop n)
        (return-from stat
          (list :frames 0 :duration 0 :rate sr :channels ntarget
                :peak 0.0d0 :peak-db most-negative-double-float
                :min 0.0d0 :max 0.0d0 :rms 0.0d0 :rms-db most-negative-double-float
                :dc-offset 0.0d0 :crest-factor 0.0d0 :crest-db 0.0d0
                :clipping-count 0 :clipping-positions nil :per-channel nil)))
      (loop for start from r-start below r-end by csize
            do (let* ((end (min r-end (+ start csize)))
                      (len (- end start))
                      (ch (pull-frames sound start end)))
                 (dolist (c target-ch)
                   (let ((v (aref ch c))
                         (pk (aref ch-peak c))
                         (mn (aref ch-min c))
                         (mx (aref ch-max c))
                         (sm (aref ch-sum c))
                         (sq (aref ch-sum-sq c))
                         (cl (aref ch-clips c)))
                     (declare (type (simple-array double-float (*)) v))
                     (dotimes (i len)
                       (let* ((x (aref v i))
                              (a (abs x)))
                         (when (> a pk) (setf pk a))
                         (when (< x mn) (setf mn x))
                         (when (> x mx) (setf mx x))
                         (incf sm x)
                         (incf sq (* x x))
                         (when (> a cthresh)
                           (incf cl)
                           (when (< clip-pos-count max-clip-positions)
                             (push (list c (+ start i)) clip-pos)
                             (incf clip-pos-count)))))
                     (setf (aref ch-peak c) pk
                           (aref ch-min c) mn
                           (aref ch-max c) mx
                           (aref ch-sum c) sm
                           (aref ch-sum-sq c) sq
                           (aref ch-clips c) cl)))))
      (let ((g-peak 0.0d0)
            (g-min most-positive-double-float)
            (g-max most-negative-double-float)
            (g-sum 0.0d0)
            (g-sum-sq 0.0d0)
            (g-clips 0)
            (per-ch '()))
        (dolist (c target-ch)
          (let* ((pk (aref ch-peak c))
                 (mn (aref ch-min c))
                 (mx (aref ch-max c))
                 (sm (aref ch-sum c))
                 (sq (aref ch-sum-sq c))
                 (cl (aref ch-clips c))
                 (c-rms (sqrt (/ sq (float n 1.0d0))))
                 (c-dc (/ sm (float n 1.0d0))))
            (when (> pk g-peak) (setf g-peak pk))
            (when (< mn g-min) (setf g-min mn))
            (when (> mx g-max) (setf g-max mx))
            (incf g-sum sm)
            (incf g-sum-sq sq)
            (incf g-clips cl)
            (push (list :channel c :peak pk :peak-db (%linear->db pk)
                        :min mn :max mx :rms c-rms :rms-db (%linear->db c-rms)
                        :dc-offset c-dc :clipping-count cl)
                  per-ch)))
        (let* ((total-samples (float (* n ntarget) 1.0d0))
               (rms (sqrt (/ g-sum-sq total-samples)))
               (dc (/ g-sum total-samples))
               (peak-db (%linear->db g-peak))
               (rms-db (%linear->db rms))
               (crest (if (zerop rms) 0.0d0 (/ g-peak rms)))
               (crest-db (if (zerop rms) 0.0d0 (- peak-db rms-db))))
          (list :frames n
                :duration (/ n sr)
                :rate sr
                :channels ntarget
                :peak g-peak
                :peak-db peak-db
                :min g-min
                :max g-max
                :rms rms
                :rms-db rms-db
                :dc-offset dc
                :crest-factor crest
                :crest-db crest-db
                :clipping-count g-clips
                :clipping-positions (nreverse clip-pos)
                :per-channel (nreverse per-ch)))))))

(defun %compute-peak-overview-one (sound r-start r-end bins)
  (check-type bins (integer 1))
  (let* ((n (- r-end r-start))
         (nch (sound-channels sound))
         (eff-bins (min bins (max 1 n)))
         (min-vecs (make-array nch))
         (max-vecs (make-array nch)))
    (dotimes (c nch)
      (setf (aref min-vecs c) (make-array eff-bins :element-type 'double-float :initial-element 0.0d0)
            (aref max-vecs c) (make-array eff-bins :element-type 'double-float :initial-element 0.0d0)))
    (when (plusp n)
      (let ((csize (max 1 *chunk-frames*))
            (bin-init (make-array eff-bins :element-type 'bit :initial-element 0)))
        (loop for start from r-start below r-end by csize
              do (let* ((end (min r-end (+ start csize)))
                        (len (- end start))
                        (ch (pull-frames sound start end)))
                   (dotimes (i len)
                     (let* ((rel (+ (- start r-start) i))
                            (b (min (1- eff-bins) (floor (* rel eff-bins) n)))
                            (first-p (zerop (sbit bin-init b))))
                       (dotimes (c nch)
                         (let ((x (aref (aref ch c) i)))
                           (if first-p
                               (setf (aref (aref min-vecs c) b) x
                                     (aref (aref max-vecs c) b) x)
                               (progn
                                 (when (< x (aref (aref min-vecs c) b))
                                   (setf (aref (aref min-vecs c) b) x))
                                 (when (> x (aref (aref max-vecs c) b))
                                   (setf (aref (aref max-vecs c) b) x))))))
                       (when first-p (setf (sbit bin-init b) 1))))))))
    (list :bins eff-bins
          :frames n
          :frames-per-bin (if (zerop n) 0.0d0 (/ (float n 1.0d0) (float eff-bins 1.0d0)))
          :min min-vecs
          :max max-vecs)))

(defun peak-overview (sound &key (bins 512) levels region)
  "Computes min/max peak overviews of SOUND (or REGION) for waveform display.
When LEVELS is NIL, returns a single overview plist (:BINS :FRAMES :FRAMES-PER-BIN
:MIN :MAX) with BINS buckets. When LEVELS is a list of bin counts (e.g. '(64 256 1024)),
returns a list of overviews at each zoom level.

Examples:
(let* ((s (make-sound-from-arrays #(0.0d0 1.0d0 -0.5d0 0.25d0) :format :f64))
       (ov (peak-overview s :bins 2)))
  (list (getf ov :bins) (aref (aref (getf ov :max) 0) 0) (aref (aref (getf ov :min) 0) 1)))
=> (2 1.0d0 -0.5d0)"
  (check-type sound sound)
  (multiple-value-bind (r-start r-end r-ch) (resolve-region sound region)
    (declare (ignore r-ch))
    (if levels
        (mapcar (lambda (b) (%compute-peak-overview-one sound r-start r-end b)) levels)
        (%compute-peak-overview-one sound r-start r-end bins))))

;;; Spectral-flux onset detection using the engine's FFT & windows via the harness

(defun detect-onsets (sound &key (fft-size 1024) (hop 256) (window :hann)
                             (threshold 1.5d0) (min-gap 0.05d0) (flux-floor 0.01d0)
                             (min-relative 0.05d0) (local-window 8) region)
  "Detects note/transient onsets in SOUND (or REGION) using half-wave rectified
spectral flux computed with the engine's own FFT and window functions through
the harness (NAMI-ENGINE/MEASURE:FFT-REAL and WINDOW). Returns a list of exact
integer onset frame positions.

Examples (engine):
(let* ((sr 48000)
       (arr (make-array 24000 :element-type 'double-float :initial-element 0.0d0)))
  (loop for i from 4800 below 6000 do (setf (aref arr i) (* 0.8d0 (sin (* 0.1d0 i)))))
  (plusp (length (detect-onsets (make-sound-from-arrays arr :sample-rate sr :format :f64)))))
=> T"
  (check-type sound sound)
  (unless (and (>= fft-size 16) (zerop (logand fft-size (1- fft-size))))
    (error 'sound-error :message (format nil "detect-onsets: FFT-SIZE ~S must be a power of two >= 16." fft-size)))
  (check-type hop (integer 1))
  (multiple-value-bind (r-start r-end r-ch) (resolve-region sound region)
    (declare (ignore r-ch))
    (let* ((sr (sound-rate sound))
           (n (- r-end r-start))
           (min-gap-frames (max 1 (time->frames min-gap sr))))
      (when (< n fft-size)
        (return-from detect-onsets '()))
      (let* ((mono (if (= (sound-channels sound) 1)
                       (aref (pull-frames sound r-start r-end) 0)
                       (aref (pull-frames (to-mono sound) r-start r-end) 0)))
             (win (nami-engine/measure:window window fft-size))
             (n-frames (1+ (floor (- n fft-size) hop)))
             (nbins (1+ (floor fft-size 2)))
             (buf (make-array fft-size :element-type 'double-float :initial-element 0.0d0))
             (prev-mag (make-array nbins :element-type 'double-float :initial-element 0.0d0))
             (flux (make-array n-frames :element-type 'double-float :initial-element 0.0d0))
             (inv-fft (/ 1.0d0 (float fft-size 1.0d0)))
             (max-flux 0.0d0))
        ;; Compute half-wave rectified spectral flux per hop frame
        (dotimes (f n-frames)
          (let ((off (* f hop)))
            (dotimes (k fft-size)
              (setf (aref buf k) (* (aref mono (+ off k)) (aref win k))))
            (multiple-value-bind (re im) (nami-engine/measure:fft-real buf)
              (let ((fl 0.0d0))
                (dotimes (b nbins)
                  (let* ((rv (aref re b))
                         (iv (aref im b))
                         (mag (* (sqrt (+ (* rv rv) (* iv iv))) inv-fft))
                         (diff (- mag (aref prev-mag b))))
                    (when (> diff 0.0d0) (incf fl diff))
                    (setf (aref prev-mag b) mag)))
                (setf (aref flux f) fl)
                (when (> fl max-flux) (setf max-flux fl))))))
        ;; Adaptive peak-picking with local mean + flux-floor + min-relative + min-gap
        (let ((onsets '())
              (last-onset (- min-gap-frames))
              (thresh (float threshold 1.0d0))
              (eff-floor (max (float flux-floor 1.0d0) (* (float min-relative 1.0d0) max-flux))))
          (dotimes (f n-frames)
            (let* ((val (aref flux f))
                   (prev-v (if (> f 0) (aref flux (1- f)) 0.0d0))
                   (next-v (if (< f (1- n-frames)) (aref flux (1+ f)) 0.0d0)))
              (when (and (>= val eff-floor)
                         (>= val prev-v)
                         (> val next-v))
                (let* ((lo (max 0 (- f local-window)))
                       (hi (min (1- n-frames) (+ f local-window)))
                       (sum 0.0d0))
                  (loop for j from lo to hi do (incf sum (aref flux j)))
                  (let ((local-mean (/ sum (float (1+ (- hi lo)) 1.0d0))))
                    (when (>= val (* thresh local-mean))
                      ;; Align onset position to window centre (* f hop) + fft-size/2
                      (let ((pos (+ r-start (* f hop) (floor fft-size 2))))
                        (when (>= (- pos last-onset) min-gap-frames)
                          (push (min r-end pos) onsets)
                          (setf last-onset pos)))))))))
          (nreverse onsets))))))

(defun regions-from-onsets (sound &key (fft-size 1024) (hop 256) (window :hann)
                                    (threshold 1.5d0) (min-gap 0.05d0) (flux-floor 0.01d0)
                                    (min-relative 0.05d0) (prefix "onset-"))
  "Runs DETECT-ONSETS on SOUND and returns a new SOUND version with a mark at
each detected onset and regions spanning consecutive onsets.

Examples (engine):
(let* ((sr 48000)
       (arr (make-array 24000 :element-type 'double-float :initial-element 0.0d0)))
  (loop for i from 4800 below 6000 do (setf (aref arr i) (* 0.8d0 (sin (* 0.1d0 i)))))
  (plusp (length (sound-regions (regions-from-onsets (make-sound-from-arrays arr :sample-rate sr :format :f64))))))
=> T"
  (check-type sound sound)
  (let* ((onsets (detect-onsets sound :fft-size fft-size :hop hop :window window
                                      :threshold threshold :min-gap min-gap
                                      :flux-floor flux-floor :min-relative min-relative))
         (n (sound-frames sound))
         (new-marks (copy-list (sound-marks sound)))
         (new-regs (copy-list (sound-regions sound))))
    (loop for idx from 1
          for (a b) on onsets
          for end = (or b n)
          for name = (format nil "~A~D" prefix idx)
          do (setf new-marks (append new-marks (list (make-mark name a)))
                   new-regs (append new-regs (list (make-region name a end)))))
    (%with-annotations sound (list :regions-from-onsets (length onsets))
                       :regions new-regs :marks new-marks)))
