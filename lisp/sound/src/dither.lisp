(in-package #:nami-sound)

;;;; Dithering (TPDF in S1a; noise-shaped added in S1b).
;;;; Uses a stateless per-sample 64-bit SplitMix hash keyed by (seed, channel,
;;;; frame-index) so piecewise pulls produce bit-identical dither regardless of
;;;; chunk size or cache eviction.

(declaim (inline %splitmix64 %u64->unit-double))

(defun %splitmix64 (x)
  (declare (type (unsigned-byte 64) x))
  (let* ((z (logand (+ x #x9E3779B97F4A7C15) #xFFFFFFFFFFFFFFFF))
         (z (logand (* (logxor z (ash z -30)) #xBF58476D1CE4E5B9) #xFFFFFFFFFFFFFFFF))
         (z (logand (* (logxor z (ash z -27)) #x94D049BB133111EB) #xFFFFFFFFFFFFFFFF)))
    (logxor z (ash z -31))))

(defun %u64->unit-double (u)
  "Maps a 64-bit unsigned integer uniformly to [0.0d0, 1.0d0)."
  (declare (type (unsigned-byte 64) u))
  (* (float (ash u -11) 1.0d0) #.(expt 2.0d0 -53)))

(defun %tpdf-sample (seed channel frame-index)
  "Deterministic TPDF noise sample in (-1.0d0, 1.0d0) with variance 1/6."
  (declare (type (unsigned-byte 64) seed)
           (type fixnum channel frame-index))
  (let* ((h0 (logand (logxor seed
                             (logand (* (logand channel #xFFFFFFFF) #xD1B54A32D192ED03)
                                     #xFFFFFFFFFFFFFFFF)
                             (logand (* (logand frame-index #xFFFFFFFFFFFFFFFF) #x9E3779B97F4A7C15)
                                     #xFFFFFFFFFFFFFFFF))
                     #xFFFFFFFFFFFFFFFF))
         (u1 (%splitmix64 h0))
         (u2 (%splitmix64 (logand (+ h0 #x517CC1B727220A95) #xFFFFFFFFFFFFFFFF))))
    (- (%u64->unit-double u1) (%u64->unit-double u2))))

(defun %quantise-step (bits)
  (unless (member bits '(8 16 24 32))
    (error 'sound-error
           :message (format nil "Dither bit depth must be 8, 16, 24, or 32, got ~S." bits)))
  (expt 2.0d0 (- (1- bits))))

(defun %apply-tpdf-channel (src bits channel start-frame seed)
  "Applies TPDF dither and quantises SRC to signed BITS-bit PCM levels in [-1, 1]."
  (declare (type (simple-array double-float (*)) src))
  (let* ((n (length src))
         (dst (make-array n :element-type 'double-float))
         (step (%quantise-step bits))
         (inv-step (/ 1.0d0 step))
         (min-int (- (ash 1 (1- bits))))
         (max-int (1- (ash 1 (1- bits))))
         (seed64 (logand (if (integerp seed) seed 20261220) #xFFFFFFFFFFFFFFFF)))
    (dotimes (i n dst)
      (let* ((x (aref src i))
             (noise (* step (%tpdf-sample seed64 channel (+ start-frame i))))
             (q (round (* (+ x noise) inv-step)))
             (clamped (max min-int (min max-int q))))
        (setf (aref dst i) (* (float clamped 1.0d0) step))))))

(defun dither-tpdf (sound &key (bits 16) (seed 20261220))
  "Returns a new SOUND version with deterministic TPDF dither applied for
quantisation to BITS-bit signed PCM (8, 16, 24, or 32). Evaluated lazily
piece by piece; results are identical regardless of chunk size.

Examples:
(let* ((s (make-sound-from-arrays #(0.0d0 0.25d0 -0.25d0) :format :f64))
       (d (dither-tpdf s :bits 16)))
  (list (sound-frames d) (first (sound-operation d))))
=> (3 :DITHER)"
  (check-type sound sound)
  (%quantise-step bits)
  (make-local-sound
   sound
   (list :dither :method :tpdf :bits bits :seed seed)
   (identity-map sound)
   (lambda (in start end)
     (declare (ignore end))
     (let* ((nch (length in))
            (out (make-array nch)))
       (dotimes (c nch out)
         (setf (aref out c) (%apply-tpdf-channel (aref in c) bits c start seed)))))
   :exact-bits bits))

(defun %apply-noise-shaped-channel (src bits channel seed &optional cancel-check progress-lo progress-hi)
  "Applies deterministic 5th-order F-weighted (Lipshitz-Vanderkooy-Wannamaker)
psychoacoustic error-feedback noise-shaped dither and quantises SRC to signed
BITS-bit PCM levels in [-1, 1]."
  (declare (type (simple-array double-float (*)) src))
  (let* ((n (length src))
         (dst (make-array n :element-type 'double-float))
         (step (%quantise-step bits))
         (inv-step (/ 1.0d0 step))
         (min-int (- (ash 1 (1- bits))))
         (max-int (1- (ash 1 (1- bits))))
         (seed64 (logand (if (integerp seed) seed 20261220) #xFFFFFFFFFFFFFFFF))
         (err-cap (* 2.0d0 step))
         ;; 5-tap F-weighted error-feedback coefficients (Wannamaker 1992):
         ;; N(z) = 1 - 2.033 z^-1 + 2.165 z^-2 - 1.959 z^-3 + 1.590 z^-4 - 0.614 z^-5
         (c1 2.033d0) (c2 -2.165d0) (c3 1.959d0) (c4 -1.590d0) (c5 0.614d0)
         (e1 0.0d0) (e2 0.0d0) (e3 0.0d0) (e4 0.0d0) (e5 0.0d0)
         (plo (if progress-lo (float progress-lo 1.0d0) 0.0d0))
         (pspan (if progress-hi (- (float progress-hi 1.0d0) plo) 1.0d0))
         (inv-n (/ 1.0d0 (float (max 1 n) 1.0d0))))
    (declare (type double-float step inv-step err-cap c1 c2 c3 c4 c5 e1 e2 e3 e4 e5 plo pspan inv-n))
    (dotimes (i n dst)
      (when (zerop (logand i 8191))
        (%check-cancel cancel-check)
        (%report-progress (+ plo (* pspan (* (float i 1.0d0) inv-n)))))
      (let* ((x (aref src i))
             (fb (+ (* c1 e1) (* c2 e2) (* c3 e3) (* c4 e4) (* c5 e5)))
             (shaped (+ x fb))
             (noise (* step (%tpdf-sample seed64 channel i)))
             (q (round (* (+ shaped noise) inv-step)))
             (clamped (max min-int (min max-int q)))
             (y (* (float clamped 1.0d0) step))
             (err (max (- err-cap) (min err-cap (- shaped y)))))
        (declare (type double-float x fb shaped noise y err))
        (setf (aref dst i) y
              e5 e4 e4 e3 e3 e2 e2 e1 e1 err)))))

(defun dither-noise-shaped (sound &key (bits 16) (seed 20261220))
  "Returns a new SOUND version with deterministic 5th-order F-weighted
psychoacoustic noise-shaped dither applied for quantisation to BITS-bit signed
PCM (8, 16, 24, or 32). Pushes quantisation noise energy out of the sensitive
midband toward high frequencies, and marks the version as exact at BITS so
WRITE-SOUND at that depth skips re-dithering.

Examples:
(let* ((s (make-sound-from-arrays #(0.0d0 0.25d0 -0.25d0) :format :f64))
       (d (dither-noise-shaped s :bits 16)))
  (list (sound-frames d) (second (member :method (sound-operation d)))))
=> (3 :NOISE-SHAPED)"
  (check-type sound sound)
  (%quantise-step bits)
  (make-whole-buffer-sound
   sound
   (list :dither :method :noise-shaped :bits bits :seed seed)
   (identity-map sound)
   (lambda (parent cancel-check)
     (let* ((n (sound-frames parent))
            (nch (sound-channels parent))
            (in (pull-frames parent 0 n))
            (out (make-array nch)))
       (dotimes (c nch out)
         (%check-cancel cancel-check)
         (let ((plo (/ (float c 1.0d0) (float (max 1 nch) 1.0d0)))
               (phi (/ (float (1+ c) 1.0d0) (float (max 1 nch) 1.0d0))))
           (setf (aref out c)
                 (%apply-noise-shaped-channel (aref in c) bits c seed cancel-check plo phi))
           (%report-progress phi)))))
   :exact-bits bits))

(defun dither (sound &key (method :tpdf) (bits 16) (seed 20261220))
  "Applies dithering to SOUND for target bit depth BITS (default 16).
METHOD must be :TPDF (default), :NOISE-SHAPED (5th-order F-weighted error
feedback), or :NONE (explicitly opts out of dithering for BITS-bit writes and
records :DITHER :NONE in the version history and SOUND-METADATA). :TPDF and
:NOISE-SHAPED mark the version as exact at BITS; :NONE records a depth-specific
opt-out at BITS (so writing at a higher depth still dithers unless already
exact). Exactness and the opt-out both survive any edit that doesn't change
sample values, such as TRIM, REVERSE-SOUND, JOIN-SOUNDS with another exact
sound, annotation edits, and TO-STEREO of a mono sound. Silence is exact at
every depth.

Examples:
(let ((s (make-sound-from-arrays #(0.0d0 0.5d0) :format :f64)))
  (sound-frames (dither s :method :tpdf :bits 16)))
=> 2"
  (check-type sound sound)
  (%quantise-step bits)
  (ecase method
    (:tpdf (dither-tpdf sound :bits bits :seed seed))
    (:noise-shaped (dither-noise-shaped sound :bits bits :seed seed))
    (:none
     (make-local-sound
      sound
      (list :dither :method :none :bits bits)
      (identity-map sound :kept t)
      (lambda (in start end)
        (declare (ignore start end))
        in)
      :none-bits bits))))
