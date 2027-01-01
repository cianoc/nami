(in-package #:nami-sound)

;;;; Spectral core (S2a Task 1): immutable lazy SPECTRAL objects, STFT analysis
;;;; (ANALYSE), symmetric WOLA resynthesis (RESYNTHESISE), on-demand cached frame
;;;; access (SPECTRAL-FRAME), full-overlap zero-padded boundaries, stricter NOLA
;;;; window/hop validation, DC/Nyquist zero-imaginary invariant, and streaming
;;;; chunked audio reading so working memory stays O(fft-size + chunk).
;;;;
;;;; Uses the engine's FFT, IFFT, and windows exclusively through
;;;; NAMI-ENGINE/MEASURE: FFT-REAL, IFFT-REAL, and WINDOW.

(defconstant +spectral-min-fft-size+ 2)
(defconstant +spectral-max-fft-size+ (ash 1 24))

(defconstant +wola-min-overlap-ratio+ 0.15d0
  "Minimum allowed min(D)/max(D) ratio for the symmetric WOLA denominator
D[n] = sum_m w[n - m*hop]^2. Keeps worst-case modified-frame sample error
amplification bounded (<= 4.0x across all 12 engine windows).")

(defconstant +spectral-cache-block-frames+ 64
  "Number of STFT frames cached per block in *AUDIO-CACHE* for SPECTRAL-FRAME.")

(defvar *next-spectral-id* 0)
(defvar *spectral-id-lock* (bt2:make-lock :name "nami-sound spectral-id"))

(defun next-spectral-id ()
  (bt2:with-lock-held (*spectral-id-lock*)
    (incf *next-spectral-id*)))

;;; Thread-safe harness library pre-loading

(defvar *harness-load-lock* (bt2:make-lock :name "nami-sound harness-load"))

(defun %ensure-harness-loaded (&key (if-missing :error))
  "Ensures NAMI-ENGINE/MEASURE's harness library is loaded safely under a lock.
Always calls LOAD-HARNESS-LIBRARY under the lock (no cached Lisp boolean flag),
so saving/restoring an image or unloading the library reloads safely.
When IF-MISSING is :IGNORE, returns NIL instead of signalling if the harness
shared library is not yet built."
  (bt2:with-lock-held (*harness-load-lock*)
    (handler-case
        (progn
          (nami-engine/measure:load-harness-library)
          t)
      (error (e)
        (if (eq if-missing :ignore)
            nil
            (error e))))))

(defun %sound-uses-harness-p (sound)
  "Returns T if SOUND or any reachable ancestor in its graph is a spectral or
harness-backed operation."
  (let ((seen (make-hash-table :test #'eql)))
    (labels ((op-needs-harness-p (op)
               (and (consp op)
                    (or (member (first op) '(:resynthesise :apply-synth))
                        (and (member (first op) '(:time-stretch :pitch-shift))
                             (let ((tail (member :method (rest op))))
                               (and tail
                                    (member (second tail)
                                            '(:phase-vocoder :paulstretch :nessstretch))))))))
             (walk (s)
               (when (and s (not (gethash (sound-id s) seen)))
                 (setf (gethash (sound-id s) seen) t)
                 (when (op-needs-harness-p (sound-operation s))
                   (return-from %sound-uses-harness-p t))
                 (walk (sound-parent s))
                 (when (sound-progress-deps s)
                   (dolist (dep (cdr (sound-progress-deps s)))
                     (walk (first dep))))
                 (dolist (layer (sound-segment-map s))
                   (dolist (seg layer)
                     (walk (pos-segment-source seg)))))))
      (walk sound)
      nil)))

(defun %prepare-spectral-eval-async (sound)
  "Called synchronously by EVAL-ASYNC before starting a worker thread."
  (when (%sound-uses-harness-p sound)
    (%ensure-harness-loaded :if-missing :error)))

(setf *pre-eval-async-hook* #'%prepare-spectral-eval-async)

;;; Window validation & WOLA NOLA checks

(defparameter *spectral-window-specs*
  '((:rect             . nil)
    (:hann             . nil)
    (:blackman-harris  . nil)
    (:bartlett         . nil)
    (:hamming          . nil)
    (:blackman         . nil)
    (:blackman-nuttall . nil)
    (:sine             . nil)
    (:gaussian         . (:gt 0.0d0 nil))
    (:kaiser           . (:ge 0.0d0 700.0d0))
    (:sinc             . (:gt 0.0d0 nil))
    (:tukey            . (:ge 0.0d0 1.0d0)))
  "Allowed window kinds and parameter bounds matching NAMI-ENGINE/MEASURE:WINDOW.")

(defun %validate-window-spec (window)
  "Validates WINDOW syntax and parameter bounds, signalling SOUND-ERROR on invalid input."
  (let* ((is-list (consp window))
         (proper (and is-list (listp (cdr window)) (null (cdr (last window)))))
         (name (if is-list (first window) window)))
    (when (and is-list (not proper))
      (error 'sound-error
             :message (format nil "Invalid spectral window ~S: expected keyword or (keyword parameter)." window)))
    (let ((entry (assoc name *spectral-window-specs*)))
      (unless entry
        (error 'sound-error
               :message (format nil "Unknown spectral window ~S; known: ~{~S~^, ~}."
                                name (mapcar #'car *spectral-window-specs*))))
      (let ((bounds (cdr entry)))
        (when is-list
          (unless (= (length window) 2)
            (error 'sound-error
                   :message (format nil "Spectral window ~S must have the form (keyword parameter)." window)))
          (unless bounds
            (error 'sound-error
                   :message (format nil "Spectral window ~S takes no parameter, got ~S." name window)))
          (let ((param (second window)))
            (unless (realp param)
              (error 'sound-error
                     :message (format nil "Parameter for spectral window ~S must be a real number, got ~S."
                                      name param)))
            (let ((p (float param 1.0d0))
                  (lo-mode (first bounds))
                  (lo (second bounds))
                  (hi (third bounds)))
              (when (or (and (eq lo-mode :gt) (<= p lo))
                        (and (eq lo-mode :ge) (< p lo))
                        (and hi (> p hi)))
                (error 'sound-error
                       :message (format nil "Parameter ~S out of range for spectral window ~S."
                                        param name)))))))))
  window)

(defun %validate-fft-size-and-hop (fft-size hop who)
  (unless (and (integerp fft-size)
               (<= +spectral-min-fft-size+ fft-size +spectral-max-fft-size+)
               (zerop (logand fft-size (1- fft-size))))
    (error 'sound-error
           :message (format nil "~A: FFT size must be a power of two in [~D, ~D], got ~S."
                            who +spectral-min-fft-size+ +spectral-max-fft-size+ fft-size)))
  (unless (and (integerp hop) (<= 1 hop fft-size))
    (error 'sound-error
           :message (format nil "~A: HOP must be an integer in [1, ~D], got ~S."
                            who fft-size hop))))

(defun %compute-wola-denom-period (win-vec hop)
  "Computes one period D[0..HOP-1] of sum_m w[n - m*HOP]^2.
Returns (VALUES DENOM-PERIOD MIN-D MAX-D RATIO)."
  (declare (type (simple-array double-float (*)) win-vec)
           (type fixnum hop))
  (let* ((n (length win-vec))
         (d (make-array hop :element-type 'double-float :initial-element 0.0d0)))
    (dotimes (i n)
      (let ((wi (aref win-vec i)))
        (incf (aref d (mod i hop)) (* wi wi))))
    (let ((dmin most-positive-double-float)
          (dmax 0.0d0))
      (dotimes (r hop)
        (let ((v (aref d r)))
          (when (< v dmin) (setf dmin v))
          (when (> v dmax) (setf dmax v))))
      (values d dmin dmax (if (plusp dmax) (/ dmin dmax) 0.0d0)))))

(defun %suggest-valid-hop (win-vec fft-size)
  "Finds the largest power-of-two hop <= FFT-SIZE meeting +WOLA-MIN-OVERLAP-RATIO+."
  (loop for h = fft-size then (ash h -1)
        while (>= h 1)
        do (multiple-value-bind (d dmin dmax ratio) (%compute-wola-denom-period win-vec h)
             (declare (ignore d dmin dmax))
             (when (>= ratio +wola-min-overlap-ratio+)
               (return h)))
        finally (return 1)))

(defun %validate-wola-window-and-hop (window fft-size hop)
  "Fetches the engine window vector and validates symmetric WOLA overlap.
Returns (VALUES WIN-VEC DENOM-PERIOD)."
  (let ((win-vec (handler-case (nami-engine/measure:window window fft-size)
                   (error (e)
                     (error 'sound-error
                            :message (format nil "Invalid spectral window ~S (size ~D): ~A"
                                             window fft-size e))))))
    (multiple-value-bind (denom dmin dmax ratio) (%compute-wola-denom-period win-vec hop)
      (declare (ignore dmin dmax))
      (when (< ratio +wola-min-overlap-ratio+)
        (let ((suggested (%suggest-valid-hop win-vec fft-size)))
          (error 'sound-error
                 :message (format nil "Window ~S with size ~D and hop ~D has weak WOLA overlap (min(D)/max(D) = ~,5F < ~,2F); use hop <= ~D."
                                  window fft-size hop ratio +wola-min-overlap-ratio+ suggested))))
      (values win-vec denom))))

;;; Spectral object definition

(defun %stft-frame-count (audio-frames fft-size hop)
  "Exact STFT frame count for full-overlap zero-padded framing:
0 when AUDIO-FRAMES = 0, else floor((AUDIO-FRAMES - 1 + FFT-SIZE) / HOP)."
  (if (zerop audio-frames)
      0
      (floor (+ (1- audio-frames) fft-size) hop)))

(declaim (inline %stft-frame-start))
(defun %stft-frame-start (frame-idx fft-size hop)
  "Input sample index where STFT frame FRAME-IDX begins: m*H - (N - H)."
  (- (* frame-idx hop) (- fft-size hop)))

(defstruct (spectral (:constructor %make-spectral)
                     (:predicate spectralp))
  "An immutable, lazy spectral (STFT) representation of a SOUND.
Frames are streamed on demand through the engine's FFT/IFFT and windows rather
than materialising the entire spectrogram in memory.

Examples:
(let* ((s (make-sound-from-arrays #(0.0d0 0.5d0 -0.5d0 0.25d0) :format :f64))
       (sp (analyse s :size 64 :hop 16)))
  (list (spectralp sp) (spectral-fft-size sp) (spectral-bin-count sp)))
=> (T 64 33)"
  (id (next-spectral-id) :type (integer 1) :read-only t)
  (source-sound nil :read-only t)
  (parent nil :read-only t)
  (progress-deps nil :read-only t)
  (precompute-fn nil :read-only t)
  (operation nil :read-only t)
  (rate 48000 :type (integer 1) :read-only t)
  (channels 1 :type (integer 1) :read-only t)
  (audio-frames 0 :type (integer 0) :read-only t)
  (fft-size 2048 :type (integer 2) :read-only t)
  (hop 512 :type (integer 1) :read-only t)
  (window :hann :read-only t)
  (frame-count 0 :type (integer 0) :read-only t)
  (bin-count 1025 :type (integer 2) :read-only t)
  (format :f32 :type (member :f32 :f64) :read-only t)
  ;; Cumulative provenance relative to upstream sounds:
  ;; :IDENTITY  -> single unmodified source-sound (identity-map source-sound)
  ;; :SYNTHETIC -> no live source layers (drops annotations & warns on loops)
  ;; :MULTI     -> multi-layer or clipped provenance in PROVENANCE: ((sound frames) ...)
  ;; DROPPED-SOURCES lists any upstream sounds whose annotations were dropped by
  ;; an upstream synthetic op (e.g. freeze-spectrum / average-spectrum) so
  ;; RESYNTHESISE still warns once for their lost loops.
  (map-kind :identity :type (member :identity :synthetic :multi) :read-only t)
  (provenance nil :read-only t)
  (dropped-sources nil :read-only t)
  ;; Internal streaming & caching fields
  (stream-kind :analyse :type keyword :read-only t)
  (stream-maker nil :read-only t)
  (frame-fn nil :read-only t)
  (block-fn nil :read-only t)
  (window-lock (bt2:make-lock :name "spectral window") :read-only t)
  (window-vec nil)
  (wola-denom-period nil))

(defmethod print-object ((sp spectral) stream)
  (print-unreadable-object (sp stream :type t :identity nil)
    (format stream "#~D ~Dch ~DHz ~D frames (size ~D hop ~D ~S ~S)"
            (spectral-id sp)
            (spectral-channels sp)
            (spectral-rate sp)
            (spectral-frame-count sp)
            (spectral-fft-size sp)
            (spectral-hop sp)
            (spectral-window sp)
            (spectral-format sp))))

(setf (documentation 'spectralp 'function)
      "Returns T if OBJECT is a SPECTRAL object, else NIL.

Examples:
(list (spectralp (analyse (make-sound-from-arrays #(0 1)) :size 64 :hop 16)) (spectralp 42))
=> (T NIL)"
      (documentation 'spectral-rate 'function)
      "Returns the sample rate in Hz of SPECTRAL.

Examples:
(spectral-rate (analyse (make-sound-from-arrays #(0 1) :sample-rate 44100) :size 64 :hop 16))
=> 44100"
      (documentation 'spectral-channels 'function)
      "Returns the number of audio channels of SPECTRAL.

Examples:
(spectral-channels (analyse (make-sound-from-arrays (list #(0 1) #(1 0))) :size 64 :hop 16))
=> 2"
      (documentation 'spectral-fft-size 'function)
      "Returns the FFT size (power of two) of SPECTRAL.

Examples:
(spectral-fft-size (analyse (make-sound-from-arrays #(0 1)) :size 512 :hop 128))
=> 512"
      (documentation 'spectral-hop 'function)
      "Returns the analysis/synthesis hop size in samples of SPECTRAL.

Examples:
(spectral-hop (analyse (make-sound-from-arrays #(0 1)) :size 512 :hop 128))
=> 128"
      (documentation 'spectral-window 'function)
      "Returns the window specification of SPECTRAL (keyword or (keyword parameter)).

Examples:
(spectral-window (analyse (make-sound-from-arrays #(0 1)) :size 64 :hop 16 :window :hamming))
=> :HAMMING"
      (documentation 'spectral-frame-count 'function)
      "Returns the number of STFT frames in SPECTRAL.

Examples:
(spectral-frame-count (analyse (make-sound-from-arrays #(0 1 2 3)) :size 64 :hop 16))
=> 4"
      (documentation 'spectral-bin-count 'function)
      "Returns the number of frequency bins (1 + FFT-SIZE / 2) in each frame of SPECTRAL.

Examples:
(spectral-bin-count (analyse (make-sound-from-arrays #(0 1)) :size 256 :hop 64))
=> 129"
      (documentation 'spectral-audio-frames 'function)
      "Returns the audio length in sample frames that RESYNTHESISE produces for SPECTRAL.

Examples:
(spectral-audio-frames (analyse (make-sound-from-arrays #(0 1 2 3)) :size 64 :hop 16))
=> 4"
      (documentation 'spectral-format 'function)
      "Returns the storage format (:F32 or :F64) of SPECTRAL.

Examples:
(spectral-format (analyse (make-sound-from-arrays #(0 1) :format :f64) :size 64 :hop 16))
=> :F64"
      (documentation 'spectral-parent 'function)
      "Returns the parent SPECTRAL object that produced SPECTRAL, or NIL for ANALYSE.

Examples:
(spectral-parent (analyse (make-sound-from-arrays #(0 1)) :size 64 :hop 16))
=> NIL"
      (documentation 'spectral-operation 'function)
      "Returns the operation descriptor list that produced SPECTRAL.

Examples:
(first (spectral-operation (analyse (make-sound-from-arrays #(0 1)) :size 64 :hop 16)))
=> :ANALYSE")

(defun spectral-duration (spec)
  "Returns the exact duration in seconds (a rational) that RESYNTHESISE produces for SPEC.

Examples:
(spectral-duration (analyse (make-silence (nami:samples 24000) :sample-rate 48000) :size 64 :hop 16))
=> 1/2"
  (check-type spec spectral)
  (/ (spectral-audio-frames spec) (spectral-rate spec)))

(defun %ensure-spectral-window (spec)
  "Returns (VALUES WIN-VEC DENOM-PERIOD) for SPEC, loading the harness and
validating WOLA overlap lazily if not yet cached."
  (when (and (spectral-window-vec spec) (spectral-wola-denom-period spec))
    (return-from %ensure-spectral-window
      (values (spectral-window-vec spec) (spectral-wola-denom-period spec))))
  (%ensure-harness-loaded :if-missing :error)
  (bt2:with-lock-held ((spectral-window-lock spec))
    (unless (and (spectral-window-vec spec) (spectral-wola-denom-period spec))
      (multiple-value-bind (win denom)
          (%validate-wola-window-and-hop (spectral-window spec)
                                         (spectral-fft-size spec)
                                         (spectral-hop spec))
        (setf (spectral-window-vec spec) win
              (spectral-wola-denom-period spec) denom)))
    (values (spectral-window-vec spec) (spectral-wola-denom-period spec))))

;;; Polar / Cartesian conversion with strict DC & Nyquist zero-imaginary invariant

(defun %cartesian->polar (re im mag phase nbins)
  "Converts RE/IM (length NBINS) into MAG/PHASE in place.
Bins 0 (DC) and NBINS-1 (Nyquist) are treated as strictly real (phase 0 or pi)."
  (declare (type (simple-array double-float (*)) re im mag phase)
           (type fixnum nbins)
           (optimize (speed 3) (safety 1)))
  (let* ((r0 (aref re 0))
         (last (1- nbins))
         (rn (aref re last)))
    (setf (aref mag 0) (abs r0)
          (aref phase 0) (if (< r0 0.0d0) pi 0.0d0)
          (aref mag last) (abs rn)
          (aref phase last) (if (< rn 0.0d0) pi 0.0d0))
    (loop for k from 1 below last
          do (let* ((rv (aref re k))
                    (iv (aref im k))
                    (m (sqrt (+ (* rv rv) (* iv iv)))))
               (setf (aref mag k) m
                     (aref phase k) (if (and (= rv 0.0d0) (= iv 0.0d0))
                                        0.0d0
                                        (atan iv rv))))))
  (values mag phase))

(defun %sanitize-dc-nyquist-polar (mag phase nbins)
  "Ensures bins 0 and NBINS-1 have non-negative magnitudes and real phases (0 or pi)."
  (declare (type (simple-array double-float (*)) mag phase)
           (type fixnum nbins))
  (let ((last (1- nbins)))
    (setf (aref mag 0) (abs (aref mag 0))
          (aref phase 0) (if (< (cos (aref phase 0)) 0.0d0) pi 0.0d0)
          (aref mag last) (abs (aref mag last))
          (aref phase last) (if (< (cos (aref phase last)) 0.0d0) pi 0.0d0)))
  (values mag phase))

(defun %polar->cartesian (mag phase re im nbins)
  "Converts MAG/PHASE (length NBINS) into RE/IM in place, explicitly clearing
IM[0] and IM[NBINS-1] so real-signal spectra always remain valid."
  (declare (type (simple-array double-float (*)) mag phase re im)
           (type fixnum nbins)
           (optimize (speed 3) (safety 1)))
  (let ((last (1- nbins)))
    (setf (aref re 0) (* (aref mag 0) (if (< (cos (aref phase 0)) 0.0d0) -1.0d0 1.0d0))
          (aref im 0) 0.0d0
          (aref re last) (* (aref mag last) (if (< (cos (aref phase last)) 0.0d0) -1.0d0 1.0d0))
          (aref im last) 0.0d0)
    (loop for k from 1 below last
          do (let ((m (aref mag k))
                   (p (aref phase k)))
               (setf (aref re k) (* m (cos p))
                     (aref im k) (* m (sin p))))))
  (values re im))

;;; Streaming audio window reader (constant memory O(nch * (chunk + fft-size)))

(defstruct (%audio-window-reader (:constructor %make-audio-window-reader))
  (sound nil :read-only t)
  (total-frames 0 :type fixnum :read-only t)
  (channels 1 :type fixnum :read-only t)
  (chunk-span 16384 :type fixnum :read-only t)
  (buf-start 0 :type fixnum)
  (buf-end 0 :type fixnum)
  (buf nil))

(defun %new-audio-window-reader (sound fft-size)
  (%make-audio-window-reader
   :sound sound
   :total-frames (sound-frames sound)
   :channels (sound-channels sound)
   :chunk-span (max *chunk-frames* (* 2 fft-size))
   :buf-start 0
   :buf-end 0
   :buf nil))

(defun %reader-ensure-range (reader req-start req-end cancel-check)
  "Ensures READER's cached window covers [CLAMP(REQ-START), CLAMP(REQ-END))
by pulling at most one chunk at a time."
  (let* ((total (%audio-window-reader-total-frames reader))
         (a (max 0 req-start))
         (b (min total req-end)))
    (when (< a b)
      (unless (and (%audio-window-reader-buf reader)
                   (<= (%audio-window-reader-buf-start reader) a)
                   (<= b (%audio-window-reader-buf-end reader)))
        (let* ((span (max (%audio-window-reader-chunk-span reader) (- b a)))
               (new-end (min total (+ a span))))
          (setf (%audio-window-reader-buf reader)
                (pull-frames (%audio-window-reader-sound reader) a new-end
                             :cancel-check-fn cancel-check)
                (%audio-window-reader-buf-start reader) a
                (%audio-window-reader-buf-end reader) new-end))))))

(defun %reader-fill-windowed-frame (reader start-sample fft-size win-vec channel dst cancel-check)
  "Fills DST[0..FFT-SIZE-1] with windowed samples of CHANNEL starting at START-SAMPLE,
zero-padding outside [0, TOTAL-FRAMES)."
  (declare (type (simple-array double-float (*)) win-vec dst)
           (type fixnum start-sample fft-size channel))
  (let ((total (%audio-window-reader-total-frames reader))
        (end-sample (+ start-sample fft-size)))
    (%reader-ensure-range reader start-sample end-sample cancel-check)
    (let* ((buf (%audio-window-reader-buf reader))
           (bstart (%audio-window-reader-buf-start reader))
           (src (when buf (aref buf channel)))
           (lo (max 0 (- start-sample)))
           (hi (min fft-size (- total start-sample))))
      (let ((z-lo (min lo fft-size))
            (z-hi (max 0 (min fft-size (max lo hi)))))
        (declare (type fixnum z-lo z-hi))
        (dotimes (k z-lo)
          (setf (aref dst k) 0.0d0))
        (when (and src (< lo hi))
          (let ((src-base (- (+ start-sample lo) bstart)))
            (declare (type (simple-array double-float (*)) src)
                     (type fixnum src-base))
            (loop for k from lo below hi
                  for si from src-base
                  do (setf (aref dst k) (* (aref src si) (aref win-vec k))))))
        (loop for k from z-hi below fft-size
              do (setf (aref dst k) 0.0d0))))))

;;; Frame streaming protocol

(defun %make-analyse-stream (spec cancel-check)
  "Returns a stepper (LAMBDA (FRAME-IDX MAGS-VEC PHASES-VEC)) streaming STFT
frames of an :ANALYSE SPECTRAL object with zero per-frame allocations."
  (multiple-value-bind (win-vec denom) (%ensure-spectral-window spec)
    (declare (ignore denom))
    (let* ((sound (spectral-source-sound spec))
           (nch (spectral-channels spec))
           (fft-size (spectral-fft-size spec))
           (hop (spectral-hop spec))
           (nbins (spectral-bin-count spec))
           (reader (%new-audio-window-reader sound fft-size))
           (buf (make-array fft-size :element-type 'double-float :initial-element 0.0d0))
           (re (make-array nbins :element-type 'double-float :initial-element 0.0d0))
           (im (make-array nbins :element-type 'double-float :initial-element 0.0d0)))
      (lambda (frame-idx mags-vec phases-vec)
        (let ((start (%stft-frame-start frame-idx fft-size hop)))
          (%reader-ensure-range reader start (+ start fft-size) cancel-check)
          (dotimes (c nch)
            (%reader-fill-windowed-frame reader start fft-size win-vec c buf cancel-check)
            (nami-engine/measure:fft-real buf re im)
            (%cartesian->polar re im (aref mags-vec c) (aref phases-vec c) nbins)))))))

(defun %make-spectral-stream (spec cancel-check)
  "Returns a stepper (LAMBDA (FRAME-IDX MAGS-VEC PHASES-VEC)) for SPEC."
  (if (spectral-stream-maker spec)
      (funcall (spectral-stream-maker spec) cancel-check)
      (%make-analyse-stream spec cancel-check)))

;;; Cached block access for SPECTRAL-FRAME

(defun %store-polar-array (src format)
  (let* ((n (length src))
         (dst (make-array n :element-type (if (eq format :f32) 'single-float 'double-float))))
    (if (eq format :f32)
        (dotimes (i n dst) (setf (aref dst i) (float (aref src i) 1.0f0)))
        (progn (replace dst src) dst))))

(defun %load-polar-array (src)
  (let* ((n (length src))
         (dst (make-array n :element-type 'double-float)))
    (if (typep src '(simple-array single-float (*)))
        (dotimes (i n dst) (setf (aref dst i) (float (aref src i) 1.0d0)))
        (progn (replace dst src) dst))))

(defun %compute-analyse-block (spec channel block-idx)
  (multiple-value-bind (win-vec denom) (%ensure-spectral-window spec)
    (declare (ignore denom))
    (let* ((sound (spectral-source-sound spec))
           (fft-size (spectral-fft-size spec))
           (hop (spectral-hop spec))
           (nbins (spectral-bin-count spec))
           (mcount (spectral-frame-count spec))
           (fmt (spectral-format spec))
           (f-start (* block-idx +spectral-cache-block-frames+))
           (f-end (min mcount (+ f-start +spectral-cache-block-frames+)))
           (len (- f-end f-start))
           (mags (make-array len))
           (phases (make-array len))
           (reader (%new-audio-window-reader sound fft-size))
           (buf (make-array fft-size :element-type 'double-float :initial-element 0.0d0))
           (re (make-array nbins :element-type 'double-float :initial-element 0.0d0))
           (im (make-array nbins :element-type 'double-float :initial-element 0.0d0))
           (mag-tmp (make-array nbins :element-type 'double-float :initial-element 0.0d0))
           (ph-tmp (make-array nbins :element-type 'double-float :initial-element 0.0d0)))
      (dotimes (i len)
        (let ((start (%stft-frame-start (+ f-start i) fft-size hop)))
          (%reader-fill-windowed-frame reader start fft-size win-vec channel buf nil)
          (nami-engine/measure:fft-real buf re im)
          (%cartesian->polar re im mag-tmp ph-tmp nbins)
          (setf (aref mags i) (%store-polar-array mag-tmp fmt)
                (aref phases i) (%store-polar-array ph-tmp fmt))))
      (cons mags phases))))

(defun %compute-spectral-block (spec channel block-idx)
  (cond
    ((spectral-block-fn spec)
     (funcall (spectral-block-fn spec) spec channel block-idx))
    ((spectral-frame-fn spec)
     (let* ((nbins (spectral-bin-count spec))
            (mcount (spectral-frame-count spec))
            (fmt (spectral-format spec))
            (f-start (* block-idx +spectral-cache-block-frames+))
            (f-end (min mcount (+ f-start +spectral-cache-block-frames+)))
            (len (- f-end f-start))
            (mags (make-array len))
            (phases (make-array len))
            (mag-tmp (make-array nbins :element-type 'double-float :initial-element 0.0d0))
            (ph-tmp (make-array nbins :element-type 'double-float :initial-element 0.0d0)))
       (dotimes (i len (cons mags phases))
         (funcall (spectral-frame-fn spec) channel (+ f-start i) mag-tmp ph-tmp)
         (%sanitize-dc-nyquist-polar mag-tmp ph-tmp nbins)
         (setf (aref mags i) (%store-polar-array mag-tmp fmt)
               (aref phases i) (%store-polar-array ph-tmp fmt)))))
    ((eq (spectral-stream-kind spec) :analyse)
     (%compute-analyse-block spec channel block-idx))
    (t
     ;; Fallback sequential replay for stateful spectral ops without dedicated block fn
     (let* ((nch (spectral-channels spec))
            (nbins (spectral-bin-count spec))
            (mcount (spectral-frame-count spec))
            (fmt (spectral-format spec))
            (f-start (* block-idx +spectral-cache-block-frames+))
            (f-end (min mcount (+ f-start +spectral-cache-block-frames+)))
            (len (- f-end f-start))
            (mags (make-array len))
            (phases (make-array len))
            (stepper (%make-spectral-stream spec nil))
            (m-vec (allocate-f64-channels nch nbins))
            (p-vec (allocate-f64-channels nch nbins)))
       (dotimes (f f-end (cons mags phases))
         (funcall stepper f m-vec p-vec)
         (when (>= f f-start)
           (let ((idx (- f f-start)))
             (%sanitize-dc-nyquist-polar (aref m-vec channel) (aref p-vec channel) nbins)
             (setf (aref mags idx) (%store-polar-array (aref m-vec channel) fmt)
                   (aref phases idx) (%store-polar-array (aref p-vec channel) fmt)))))))))

(defun spectral-frame (spec channel frame-index)
  "Returns (VALUES MAGNITUDES PHASES) for CHANNEL and STFT FRAME-INDEX of SPEC.
Each returned array is a fresh (SIMPLE-ARRAY DOUBLE-FLOAT (BIN-COUNT)) with
strictly real DC and Nyquist phases (0 or pi). Computed frame blocks are cached
in *AUDIO-CACHE* under *CACHE-BUDGET-MB*.

Examples (engine):
(let* ((s (make-sound-from-arrays #(1.0d0 0.0d0 0.0d0 0.0d0) :format :f64))
       (sp (analyse s :size 64 :hop 16)))
  (multiple-value-bind (mags phases) (spectral-frame sp 0 0)
    (list (length mags) (length phases))))
=> (33 33)"
  (check-type spec spectral)
  (unless (and (integerp channel) (<= 0 channel) (< channel (spectral-channels spec)))
    (error 'sound-error
           :message (format nil "spectral-frame: channel ~S out of range [0, ~D)."
                            channel (spectral-channels spec))))
  (unless (and (integerp frame-index) (<= 0 frame-index) (< frame-index (spectral-frame-count spec)))
    (error 'sound-error
           :message (format nil "spectral-frame: frame ~S out of range [0, ~D)."
                            frame-index (spectral-frame-count spec))))
  (%ensure-harness-loaded :if-missing :error)
  (let* ((block-idx (floor frame-index +spectral-cache-block-frames+))
         (offset (- frame-index (* block-idx +spectral-cache-block-frames+)))
         (key (list :spectral-block (spectral-id spec) channel block-idx))
         (block (multiple-value-bind (hit found-p) (cache-get key)
                  (if found-p
                      hit
                      (let* ((computed (%compute-spectral-block spec channel block-idx))
                             (nframes (length (car computed)))
                             (nbins (spectral-bin-count spec))
                             (bps (if (eq (spectral-format spec) :f64) 8 4))
                             (bytes (* nframes nbins 2 bps)))
                        (cache-put key computed bytes))))))
    (values (%load-polar-array (aref (car block) offset))
            (%load-polar-array (aref (cdr block) offset)))))

;;; Public ANALYSE and RESYNTHESISE

(defun analyse (sound &key (size 2048) (hop nil hop-p) (window :hann)
                           (format (sound-format sound)))
  "Creates an immutable, lazy SPECTRAL (STFT) analysis of SOUND using FFT size
SIZE (power of two, default 2048), hop size HOP (default SIZE/4), analysis
window WINDOW (default :HANN, any window accepted by NAMI-ENGINE/MEASURE:WINDOW),
and storage FORMAT (:F32 or :F64, defaulting to SOUND's format).

Frames use full-overlap zero-padded boundaries so every sample in [0, FRAMES)
receives the complete WOLA overlap, including sounds shorter than SIZE. Signals
SOUND-ERROR if SIZE, HOP, WINDOW, or WOLA overlap is invalid.

Examples:
(let* ((s (make-sound-from-arrays #(0.0d0 0.5d0 -0.5d0 0.25d0) :format :f64))
       (sp (analyse s :size 64 :hop 16 :window :hann)))
  (list (spectral-fft-size sp) (spectral-hop sp) (spectral-bin-count sp)))
=> (64 16 33)"
  (check-type sound sound)
  (let ((eff-hop (if hop-p
                     hop
                     (if (and (integerp size) (>= size 4))
                         (floor size 4)
                         (max 1 (if (integerp size) (floor size 2) 1))))))
    (%validate-fft-size-and-hop size eff-hop "analyse")
    (%validate-window-spec window)
    (unless (member format '(:f32 :f64))
      (error 'sound-error
             :message (format nil "analyse: FORMAT must be :F32 or :F64, got ~S." format)))
    (let ((win-vec nil)
          (denom nil))
      (when (%ensure-harness-loaded :if-missing :ignore)
        (multiple-value-setq (win-vec denom)
          (%validate-wola-window-and-hop window size eff-hop)))
      (let* ((nframes (sound-frames sound))
             (mcount (%stft-frame-count nframes size eff-hop)))
        (%make-spectral
         :source-sound sound
         :parent nil
         :operation (list :analyse :size size :hop eff-hop :window window)
         :rate (sound-rate sound)
         :channels (sound-channels sound)
         :audio-frames nframes
         :fft-size size
         :hop eff-hop
         :window window
         :frame-count mcount
         :bin-count (1+ (floor size 2))
         :format format
         :map-kind :identity
         :provenance (list (list sound nframes))
         :dropped-sources nil
         :stream-kind :analyse
         :window-vec win-vec
         :wola-denom-period denom)))))

(defun %spectral-provenance-layers (spec)
  "Returns SPEC's live provenance layers as a list of (SOUND FRAMES) pairs."
  (ecase (spectral-map-kind spec)
    (:identity
     (or (spectral-provenance spec)
         (let ((src (spectral-source-sound spec)))
           (when src (list (list src (sound-frames src)))))))
    (:synthetic nil)
    (:multi (spectral-provenance spec))))

(defun %spectral-all-ancestor-sources (spec)
  "Returns the distinct SOUNDs referenced in SPEC's live provenance or
DROPPED-SOURCES (preserving order)."
  (let ((seen (make-hash-table :test #'eq))
        (out nil))
    (flet ((add (s)
             (when (and s (not (gethash s seen)))
               (setf (gethash s seen) t)
               (push s out))))
      (dolist (entry (%spectral-provenance-layers spec))
        (add (first entry)))
      (dolist (s (spectral-dropped-sources spec))
        (add s))
      (add (spectral-source-sound spec)))
    (nreverse out)))

(defun %spectral-dropped-sources-for-synthetic (specs)
  "Collects all distinct ancestor SOUNDs from SPECS for a synthetic op that
drops all live provenance layers."
  (let ((seen (make-hash-table :test #'eq))
        (out nil))
    (dolist (sp specs (nreverse out))
      (dolist (s (%spectral-all-ancestor-sources sp))
        (unless (gethash s seen)
          (setf (gethash s seen) t)
          (push s out))))))

(defun %combine-spectral-provenance (sp1 sp2 out-frames)
  "Combines provenance from two SPECTRAL inputs SP1 and SP2 over OUT-FRAMES.
Returns (VALUES MAP-KIND PROVENANCE DROPPED-SOURCES)."
  (let ((layers nil)
        (dropped nil)
        (seen-drop (make-hash-table :test #'eq)))
    (flet ((add-layers (sp)
             (dolist (entry (%spectral-provenance-layers sp))
               (push (list (first entry) (min (second entry) out-frames)) layers)))
           (add-drops (sp)
             (dolist (s (spectral-dropped-sources sp))
               (unless (gethash s seen-drop)
                 (setf (gethash s seen-drop) t)
                 (push s dropped)))))
      (add-layers sp1)
      (add-layers sp2)
      (add-drops sp1)
      (add-drops sp2))
    (setf layers (nreverse layers)
          dropped (nreverse dropped))
    (values (if layers :multi :synthetic)
            layers
            dropped)))

(defun %spectral->segment-map (spec)
  "Builds the segment map for RESYNTHESISE from SPEC's provenance,
using existing SEGMENTS.LISP constructors only (KEPT is always NIL)."
  (let ((src (spectral-source-sound spec))
        (out-frames (spectral-audio-frames spec)))
    (ecase (spectral-map-kind spec)
      (:identity  (identity-map src))
      (:synthetic (list (%segment nil 0 out-frames 0)))
      (:multi
       (let ((layers (%spectral-provenance-layers spec)))
         (if layers
             (mapcar (lambda (entry)
                       (%segment (first entry) 0 (second entry) 0))
                     layers)
             (list (%segment nil 0 out-frames 0))))))))

(defun %warn-untracked-spectral-loops (spec map)
  "Emits one loop-loss warning per whole loop of any ancestor SOUND in SPEC
whose provenance was dropped or clipped to empty and is therefore absent from
(ADJOIN (SPECTRAL-SOURCE-SOUND SPEC) (%MAP-SOURCES MAP))."
  (let ((covered (make-hash-table :test #'eq)))
    (when (spectral-source-sound spec)
      (setf (gethash (spectral-source-sound spec) covered) t))
    (dolist (s (%map-sources map))
      (setf (gethash s covered) t))
    (dolist (s (%spectral-all-ancestor-sources spec))
      (unless (gethash s covered)
        (setf (gethash s covered) t)
        (dolist (tr (%version-loops s))
          (%lose-loop tr))))))

(defun %spectral-collect-deps-and-precomputes (spec)
  "Walks SPEC's spectral DAG in post-order (parents before children), returning
(VALUES PROGRESS-DEPS PRECOMPUTE-FNS).
PROGRESS-DEPS is either NIL (meaning follow default segment-map/sound-parent)
or (:DEPS (SOUND START END) ...) listing the exact source ranges read.
Each entry in SPECTRAL-PROGRESS-DEPS may be:
- a SPECTRAL (full span);
- a 2-element list (SPECTRAL MAX-FRAMES) clipping upstream reads to MAX-FRAMES;
- a 3-element list (SOUND START END)."
  (let ((seen-spec (make-hash-table :test #'equal))
        (seen-pre (make-hash-table :test #'eql))
        (seen-dep (make-hash-table :test #'equal))
        (deps '())
        (has-explicit-deps nil)
        (precomputes '()))
    (labels ((combine-limit (a b)
               (cond ((null a) b)
                     ((null b) a)
                     (t (min a b))))
             (add-dep (s a b)
               (when (and s (< a b))
                 (let ((key (list (sound-id s) a b)))
                   (unless (gethash key seen-dep)
                     (setf (gethash key seen-dep) t)
                     (push (list s a b) deps)))))
             (walk (sp limit)
               (when sp
                 ;; Synthetic ops (freeze-spectrum, average-spectrum) do not map
                 ;; output time to source time, so any downstream length limit
                 ;; must stop here instead of clipping their source range.
                 (let* ((eff-limit (if (eq (spectral-map-kind sp) :synthetic) nil limit))
                        (skey (cons (spectral-id sp) eff-limit)))
                   (unless (gethash skey seen-spec)
                     (setf (gethash skey seen-spec) t)
                     (let ((pdeps (spectral-progress-deps sp))
                           (win-pad (spectral-fft-size sp)))
                       (cond
                         (pdeps
                          (setf has-explicit-deps t)
                          (dolist (item (cdr pdeps))
                            (cond
                              ((spectralp item)
                               (walk item eff-limit))
                              ((and (consp item) (spectralp (first item)))
                               (walk (first item) (combine-limit eff-limit (second item))))
                              (t
                               (let* ((a (second item))
                                      (b (third item))
                                      (clipped-b (cond
                                                   ((null eff-limit) b)
                                                   ((zerop eff-limit) 0)
                                                   (t (min b (+ eff-limit win-pad))))))
                                 (add-dep (first item) a clipped-b))))))
                         ((spectral-parent sp)
                          (walk (spectral-parent sp) eff-limit))
                         (t
                          (let ((s (spectral-source-sound sp)))
                            (when s
                              (let ((clipped-end (cond
                                                   ((null eff-limit) (sound-frames s))
                                                   ((zerop eff-limit) 0)
                                                   (t (min (sound-frames s) (+ eff-limit win-pad))))))
                                (add-dep s 0 clipped-end)))))))
                     (when (and (spectral-precompute-fn sp)
                                (not (gethash (spectral-id sp) seen-pre)))
                       (setf (gethash (spectral-id sp) seen-pre) t)
                       (push (spectral-precompute-fn sp) precomputes)))))))
      (walk spec nil)
      (values (when has-explicit-deps (cons :deps (nreverse deps)))
              (nreverse precomputes)))))

(defun %run-spectral-precomputes (precomputes cancel-check)
  "Runs each precompute closure in PRECOMPUTES, dividing *CURRENT-PROGRESS-FN*
evenly across them."
  (let ((k (length precomputes))
        (outer-pf *current-progress-fn*))
    (loop for fn in precomputes
          for idx from 0
          for lo = (/ (float idx 1.0d0) (float k 1.0d0))
          for hi = (/ (float (1+ idx) 1.0d0) (float k 1.0d0))
          do (%check-cancel cancel-check)
             (let ((*current-progress-fn* (%scale-progress-fn outer-pf lo hi)))
               (funcall fn cancel-check))
             (when outer-pf (funcall outer-pf hi)))))

(defun resynthesise (spec)
  "Rebuilds a lazy SOUND from SPECTRAL object SPEC by symmetric weighted
overlap-add (WOLA) using the engine's IFFT and windows. Unmodified spectra
reconstruct the original sound within floating-point precision (including empty
and short sounds).

Regions, marks, labels, and loops follow SPEC's segment map (in place for
ANALYSE and in-place transforms; dropped with one loop warning after
FREEZE-SPECTRUM). PCM exactness is dropped.

Examples (engine):
(let* ((s (make-sound-from-arrays #(0.25d0 -0.5d0 0.75d0 -0.25d0) :format :f64))
       (r (resynthesise (analyse s :size 64 :hop 16 :window :hann))))
  (< (getf (compare-sounds s r) :max-abs-diff) 1.0d-12))
=> T"
  (check-type spec spectral)
  (%ensure-harness-loaded :if-missing :ignore)
  (let* ((src (spectral-source-sound spec))
         (out-frames (spectral-audio-frames spec))
         (rate (spectral-rate spec))
         (nch (spectral-channels spec))
         (fmt (spectral-format spec))
         (map (%spectral->segment-map spec))
         (frame-fn (spectral-frame-fn spec)))
    (multiple-value-bind (progress-deps precomputes)
        (%spectral-collect-deps-and-precomputes spec)
      (if frame-fn
          ;; Closed-form random-access spectral op (e.g. FREEZE-SPECTRUM, AVERAGE-SPECTRUM):
          ;; resynthesise piece-by-piece via :LOCAL (or :ANALYSE-LOCAL when a one-time
          ;; snapshot precompute pass is present) so long outputs hold only the normal
          ;; LRU *AUDIO-CACHE* chunks and never the full buffer.
          (flet ((chunk-op (c-start c-end)
                   (%check-cancel nil)
                   (let* ((clen (- c-end c-start))
                          (out (allocate-f64-channels nch clen))
                          (mcount (spectral-frame-count spec)))
                     (if (or (zerop clen) (zerop out-frames) (zerop mcount))
                         (progn
                           (%report-progress 1.0d0)
                           out)
                         (multiple-value-bind (win-vec denom-period) (%ensure-spectral-window spec)
                           (let* ((fft-size (spectral-fft-size spec))
                                  (hop (spectral-hop spec))
                                  (nbins (spectral-bin-count spec))
                                  (mag-tmp (make-array nbins :element-type 'double-float :initial-element 0.0d0))
                                  (ph-tmp (make-array nbins :element-type 'double-float :initial-element 0.0d0))
                                  (re (make-array nbins :element-type 'double-float :initial-element 0.0d0))
                                  (im (make-array nbins :element-type 'double-float :initial-element 0.0d0))
                                  (syn (make-array fft-size :element-type 'double-float :initial-element 0.0d0))
                                  (m-lo (max 0 (floor c-start hop)))
                                  (m-hi (min (1- mcount) (floor (+ (1- c-end) (- fft-size hop)) hop)))
                                  (m-total (float (max 1 (1+ (- m-hi m-lo))) 1.0d0))
                                  (init-r (mod (- fft-size hop) hop)))
                             (declare (type (simple-array double-float (*)) win-vec denom-period mag-tmp ph-tmp re im syn)
                                      (type fixnum fft-size hop nbins m-lo m-hi init-r))
                             (when (<= m-lo m-hi)
                               (loop for m from m-lo to m-hi
                                     for step-idx from 0
                                     do (%check-cancel nil)
                                        (when (zerop (logand step-idx 3))
                                          (%report-progress (* 0.95d0 (/ (float step-idx 1.0d0) m-total))))
                                        (let* ((start (%stft-frame-start m fft-size hop))
                                               (lo (max 0 (- c-start start)))
                                               (hi (min fft-size (- c-end start))))
                                          (when (< lo hi)
                                            (let ((dst-base (- (+ start lo) c-start)))
                                              (declare (type fixnum dst-base))
                                              (dotimes (c nch)
                                                (funcall frame-fn c m mag-tmp ph-tmp)
                                                (%polar->cartesian mag-tmp ph-tmp re im nbins)
                                                (nami-engine/measure:ifft-real re im syn)
                                                (let ((dst (aref out c)))
                                                  (declare (type (simple-array double-float (*)) dst))
                                                  (loop for k from lo below hi
                                                        for dst-idx from dst-base
                                                        do (incf (aref dst dst-idx) (* (aref syn k) (aref win-vec k)))))))))))
                             ;; Normalise by the exact periodic WOLA denominator D[(idx + N - H) mod H]
                             (dotimes (c nch)
                               (%check-cancel nil)
                               (let ((dst (aref out c))
                                     (r (mod (+ init-r c-start) hop)))
                                 (declare (type (simple-array double-float (*)) dst)
                                          (type fixnum r))
                                 (dotimes (i clen)
                                   (setf (aref dst i) (/ (aref dst i) (aref denom-period r)))
                                   (incf r)
                                   (when (= r hop) (setf r 0)))))
                             (%report-progress 1.0d0)
                             out))))))
          (let ((res
                  (make-local-sound
                   src
                   (list :resynthesise (spectral-operation spec))
                   map
                   (lambda (in-ignored c-start c-end)
                     (declare (ignore in-ignored))
                     (chunk-op c-start c-end))
                   :frames out-frames
                   :rate rate
                   :channels nch
                   :format fmt
                   :pull-parent-p nil
                   :progress-deps progress-deps
                   :analysis-fn (when precomputes
                                  (lambda (parent-ignored)
                                    (declare (ignore parent-ignored))
                                    (%run-spectral-precomputes precomputes *current-cancel-check-fn*)
                                    t)))))
            (%warn-untracked-spectral-loops spec map)
            res))
          (let ((res
                  (make-whole-buffer-sound
                   src
                   (list :resynthesise (spectral-operation spec))
                   map
                   (lambda (parent cancel-check)
                     (declare (ignore parent))
                     (%check-cancel cancel-check)
                     (let ((outer-pf *current-progress-fn*))
                       (when precomputes
                         (let ((*current-progress-fn* (%scale-progress-fn outer-pf 0.0d0 0.5d0)))
                           (%run-spectral-precomputes precomputes cancel-check)))
                       (let ((*current-progress-fn* (if precomputes
                                                        (%scale-progress-fn outer-pf 0.5d0 1.0d0)
                                                        outer-pf))
                             (out (allocate-f64-channels nch out-frames))
                             (mcount (spectral-frame-count spec)))
                         (if (or (zerop out-frames) (zerop mcount))
                             (progn
                               (%report-progress 1.0d0)
                               out)
                             (multiple-value-bind (win-vec denom-period) (%ensure-spectral-window spec)
                               (let* ((fft-size (spectral-fft-size spec))
                                      (hop (spectral-hop spec))
                                      (nbins (spectral-bin-count spec))
                                      (stepper (%make-spectral-stream spec cancel-check))
                                      (mags-vec (allocate-f64-channels nch nbins))
                                      (phases-vec (allocate-f64-channels nch nbins))
                                      (re (make-array nbins :element-type 'double-float :initial-element 0.0d0))
                                      (im (make-array nbins :element-type 'double-float :initial-element 0.0d0))
                                      (syn (make-array fft-size :element-type 'double-float :initial-element 0.0d0))
                                      (m-total (float mcount 1.0d0))
                                      (init-r (mod (- fft-size hop) hop)))
                                 (declare (type (simple-array double-float (*)) win-vec denom-period re im syn)
                                          (type fixnum fft-size hop nbins init-r))
                                 (dotimes (m mcount)
                                   (%check-cancel cancel-check)
                                   (when (zerop (logand m 3))
                                     (%report-progress (* 0.95d0 (/ (float m 1.0d0) m-total))))
                                   (funcall stepper m mags-vec phases-vec)
                                   (let* ((start (%stft-frame-start m fft-size hop))
                                          (lo (max 0 (- start)))
                                          (hi (min fft-size (- out-frames start))))
                                     (when (< lo hi)
                                       (dotimes (c nch)
                                         (%polar->cartesian (aref mags-vec c) (aref phases-vec c) re im nbins)
                                         (nami-engine/measure:ifft-real re im syn)
                                         (let ((dst (aref out c)))
                                           (declare (type (simple-array double-float (*)) dst))
                                           (loop for k from lo below hi
                                                 for idx = (+ start k)
                                                 do (incf (aref dst idx) (* (aref syn k) (aref win-vec k)))))))))
                                 ;; Normalise by the exact periodic WOLA denominator D[(n + N - H) mod H]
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
                                 out))))))
                   :frames out-frames
                   :rate rate
                   :channels nch
                   :format fmt
                   :progress-deps progress-deps)))
            (%warn-untracked-spectral-loops spec map)
            res)))))
