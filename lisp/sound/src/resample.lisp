(in-package #:nami-sound)

;;;; Sample-rate conversion (RESAMPLE): libsamplerate (:best, :medium, :fastest)
;;;; and pure-Lisp deliberately crude methods (:linear, :drop / :zero-order).

(defun %resample-method-info (method)
  "Validates METHOD and returns (VALUES KIND CONVERTER-TYPE ALGORITHM-NAME)."
  (case method
    (:best       (values :src +src-sinc-best-quality+   "libsamplerate:sinc-best"))
    (:medium     (values :src +src-sinc-medium-quality+ "libsamplerate:sinc-medium"))
    (:fastest    (values :src +src-sinc-fastest+        "libsamplerate:sinc-fastest"))
    (:linear     (values :linear nil                    "nami:linear"))
    ((:drop :zero-order)
                 (values :drop nil                      "nami:zero-order"))
    (otherwise
     (error 'sound-error
            :message (format nil "Unknown resample method ~S; expected :BEST, :MEDIUM, :FASTEST, :LINEAR, :DROP, or :ZERO-ORDER."
                             method)))))

(defun %resample-linear-channels (in-channels in-rate target-rate out-frames &optional cancel-check)
  "Pure-Lisp linear interpolation resampling (deliberately simple, no anti-aliasing)."
  (let* ((nch (length in-channels))
         (in-frames (if (plusp nch) (length (aref in-channels 0)) 0))
         (out (allocate-f64-channels nch out-frames)))
    (when (or (zerop in-frames) (zerop out-frames))
      (return-from %resample-linear-channels out))
    (let ((step (/ (float in-rate 1.0d0) (float target-rate 1.0d0)))
          (last-in (1- in-frames))
          (total (float (max 1 (* nch out-frames)) 1.0d0)))
      (declare (type double-float step total))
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
            (let* ((pos (* (float i 1.0d0) step))
                   (i0 (min last-in (floor pos)))
                   (i1 (min last-in (1+ i0)))
                   (frac (- pos (float i0 1.0d0)))
                   (s0 (aref src i0))
                   (s1 (aref src i1)))
              (setf (aref dst i) (+ s0 (* frac (- s1 s0)))))))
        (%report-progress (/ (float (* (1+ c) out-frames) 1.0d0) total))))
    out))

(defun %resample-drop-channels (in-channels in-rate target-rate out-frames &optional cancel-check)
  "Pure-Lisp zero-order hold / nearest-drop resampling (no interpolation, aliased)."
  (let* ((nch (length in-channels))
         (in-frames (if (plusp nch) (length (aref in-channels 0)) 0))
         (out (allocate-f64-channels nch out-frames)))
    (when (or (zerop in-frames) (zerop out-frames))
      (return-from %resample-drop-channels out))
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
            (let ((idx (min last-in (floor (* i in-rate) target-rate))))
              (setf (aref dst i) (aref src idx)))))
        (%report-progress (/ (float (* (1+ c) out-frames) 1.0d0) total))))
    out))

(defun resample (sound target-rate &key (method :best))
  "Converts SOUND to TARGET-RATE Hz, returning a new lazy SOUND version.
METHOD chooses the algorithm:
- :BEST (default), :MEDIUM, :FASTEST — libsamplerate sinc converters;
- :LINEAR — pure-Lisp linear interpolation (no anti-aliasing);
- :DROP or :ZERO-ORDER — pure-Lisp zero-order hold / sample dropping (aliased).

Regions, marks, labels, loops, and BWF :TIME-REFERENCE scale with the rate
change. The algorithm used is recorded under :RESAMPLE-ALGORITHM in
SOUND-METADATA and in SOUND-OPERATION. Exactness is dropped.

Examples:
(let* ((s (make-silence 0.1d0 :sample-rate 48000 :format :f64))
       (r (resample s 44100 :method :linear)))
  (list (sound-rate r) (sound-frames r)))
=> (44100 4410)"
  (check-type sound sound)
  (unless (and (integerp target-rate) (plusp target-rate))
    (error 'sound-error
           :message (format nil "resample: TARGET-RATE must be a positive integer, got ~S." target-rate)))
  (multiple-value-bind (kind converter-type alg-name) (%resample-method-info method)
    (let* ((in-rate (sound-rate sound))
           (in-frames (sound-frames sound))
           (ratio-r (/ target-rate in-rate)))
      (when (and (eq kind :src)
                 (or (< ratio-r 1/256) (> ratio-r 256)))
        (error 'sound-error
               :message (format nil "resample: ratio ~D/~D (~,6F) is outside libsamplerate's supported range [1/256, 256]."
                                target-rate in-rate (float ratio-r 1.0d0))))
      (let* ((out-frames (if (zerop in-frames)
                             0
                             (max 1 (round (* in-frames target-rate) in-rate))))
             (ratio (float ratio-r 1.0d0))
             (map (scaled-map sound out-frames)))
        (make-whole-buffer-sound
         sound
         (list :resample target-rate :method method :algorithm alg-name)
         map
         (lambda (parent cancel-check)
           (let ((in (pull-frames parent 0 (sound-frames parent))))
             (ecase kind
               (:src (%src-resample-channels in ratio out-frames converter-type cancel-check))
               (:linear (%resample-linear-channels in in-rate target-rate out-frames cancel-check))
               (:drop (%resample-drop-channels in in-rate target-rate out-frames cancel-check)))))
         :frames out-frames
         :rate target-rate
         :extra-metadata (list :resample-algorithm alg-name))))))

;;; Varispeed (linked pitch + length change, like tape speed)

(defun %varispeed-method-info (method)
  "Validates varispeed METHOD and returns (VALUES KIND ALGORITHM-NAME)."
  (case method
    (:resample   (values :src        "libsamplerate:sinc-best"))
    (:tape       (values :linear     "nami:tape-linear"))
    (:zero-order (values :zero-order "nami:zero-order"))
    (otherwise
     (error 'sound-error
            :message (format nil "Unknown varispeed method ~S; expected :RESAMPLE, :TAPE, or :ZERO-ORDER."
                             method)))))

(defun %varispeed-linear-channels (in-channels ratio out-frames &optional cancel-check)
  "Cheap linear-interpolation varispeed (characterful :TAPE method, no anti-aliasing)."
  (let* ((nch (length in-channels))
         (in-frames (if (plusp nch) (length (aref in-channels 0)) 0))
         (out (allocate-f64-channels nch out-frames)))
    (when (or (zerop in-frames) (zerop out-frames))
      (return-from %varispeed-linear-channels out))
    (let ((step (float ratio 1.0d0))
          (last-in (1- in-frames))
          (total (float (max 1 (* nch out-frames)) 1.0d0)))
      (declare (type double-float step total))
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
            (let* ((pos (* (float i 1.0d0) step))
                   (i0 (min last-in (floor pos)))
                   (i1 (min last-in (1+ i0)))
                   (frac (- pos (float i0 1.0d0)))
                   (s0 (aref src i0))
                   (s1 (aref src i1)))
              (setf (aref dst i) (+ s0 (* frac (- s1 s0)))))))
        (%report-progress (/ (float (* (1+ c) out-frames) 1.0d0) total))))
    out))

(defun %varispeed-zero-order-channels (in-channels ratio out-frames &optional cancel-check)
  "Zero-order hold varispeed (no interpolation at all, gritty and aliased)."
  (let* ((nch (length in-channels))
         (in-frames (if (plusp nch) (length (aref in-channels 0)) 0))
         (out (allocate-f64-channels nch out-frames)))
    (when (or (zerop in-frames) (zerop out-frames))
      (return-from %varispeed-zero-order-channels out))
    (let ((step (float ratio 1.0d0))
          (last-in (1- in-frames))
          (total (float (max 1 (* nch out-frames)) 1.0d0)))
      (declare (type double-float step total))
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
            (let ((idx (min last-in (floor (* (float i 1.0d0) step)))))
              (setf (aref dst i) (aref src idx)))))
        (%report-progress (/ (float (* (1+ c) out-frames) 1.0d0) total))))
    out))

(defun varispeed (sound ratio &key (method :resample) region (crossfade *default-crossfade*))
  "Changes both playback speed and pitch of SOUND (or REGION) together by RATIO
(like tape speed), keeping SOUND-RATE unchanged. RATIO > 1 speeds up and raises
pitch (length scales by 1/RATIO); 0 < RATIO < 1 slows down and lowers pitch.
METHOD selects the algorithm:
- :RESAMPLE (default) — libsamplerate best-quality sinc (clean, anti-aliased);
- :TAPE — cheap linear interpolation with aliasing;
- :ZERO-ORDER — zero-order hold with no interpolation at all.

Regions, marks, labels, and loops scale with the length change; regions
straddling a :REGION-scoped varispeed continue across its boundaries. Exactness
is dropped.

Examples:
(let* ((s (make-silence 0.1d0 :sample-rate 48000 :format :f64))
       (v (varispeed s 2.0d0 :method :tape)))
  (list (sound-rate v) (sound-frames v)))
=> (48000 2400)"
  (check-type sound sound)
  (unless (and (realp ratio) (plusp ratio))
    (error 'sound-error
           :message (format nil "varispeed: RATIO must be a positive real number, got ~S." ratio)))
  (multiple-value-bind (kind alg-name) (%varispeed-method-info method)
    (let ((ratio-r (rational ratio)))
      (when (and (eq kind :src)
                 (or (< ratio-r 1/256) (> ratio-r 256)))
        (error 'sound-error
               :message (format nil "varispeed: RATIO ~S is outside libsamplerate's supported range [1/256, 256]."
                                ratio)))
      (if region
          (apply-to-region sound region
                           (lambda (sub) (varispeed sub ratio :method method))
                           :crossfade crossfade)
          (let* ((in-frames (sound-frames sound))
                 (out-frames (if (zerop in-frames)
                                 0
                                 (max 1 (round (/ in-frames ratio-r)))))
                 (src-ratio (/ 1.0d0 (float ratio 1.0d0)))
                 (map (scaled-map sound out-frames)))
            (make-whole-buffer-sound
             sound
             (list :varispeed (float ratio 1.0d0) :method method :algorithm alg-name)
             map
             (lambda (parent cancel-check)
               (let ((in (pull-frames parent 0 (sound-frames parent))))
                 (ecase kind
                   (:src (%src-resample-channels in src-ratio out-frames +src-sinc-best-quality+ cancel-check))
                   (:linear (%varispeed-linear-channels in ratio out-frames cancel-check))
                   (:zero-order (%varispeed-zero-order-channels in ratio out-frames cancel-check)))))
             :frames out-frames
             :extra-metadata (list :varispeed-algorithm alg-name)))))))
