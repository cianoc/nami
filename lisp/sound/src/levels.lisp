(in-package #:nami-sound)

;;;; Basic levels, fades, and silence operations.
;;;; Loudness (EBU R128) and true-peak limiting arrive in S1b.

(declaim (inline %db->linear %linear->db %fade-curve))

(defun %db->linear (db)
  (expt 10.0d0 (/ (float db 1.0d0) 20.0d0)))

(defun %linear->db (lin)
  (if (<= lin 0.0d0)
      most-negative-double-float
      (* 20.0d0 (log (float lin 1.0d0) 10.0d0))))

(defun %fade-curve (u curve)
  "Maps normalised fade progress U in [0, 1] to gain in [0, 1] for CURVE:
:LINEAR, :COSINE, :EXP, :LOG, :EQUAL-POWER, or a real curvature value."
  (declare (type double-float u))
  (let ((x (max 0.0d0 (min 1.0d0 u))))
    (cond
      ((eq curve :linear) x)
      ((eq curve :cosine) (* 0.5d0 (- 1.0d0 (cos (* pi x)))))
      ((eq curve :exp) (* x x))
      ((eq curve :log) (sqrt x))
      ((eq curve :equal-power) (sin (* 0.5d0 pi x)))
      ((realp curve)
       (let ((c (float curve 1.0d0)))
         (if (< (abs c) 1d-9)
             x
             (/ (- (exp (* c x)) 1.0d0) (- (exp c) 1.0d0)))))
      (t (error 'sound-error :message (format nil "Unknown fade curve ~S." curve))))))

(defun gain (sound amount &key (unit :db) region (crossfade *default-crossfade*))
  "Scales SOUND (or REGION) by AMOUNT. UNIT is :DB (default) or :LINEAR.

Examples:
(let ((s (make-sound-from-arrays #(0.5d0 -0.5d0) :format :f64)))
  (aref (sound-samples (gain s 2.0d0 :unit :linear)) 0))
=> #(1.0d0 -1.0d0)"
  (check-type sound sound)
  (check-type amount real)
  (if region
      (apply-to-region sound region (lambda (sub) (gain sub amount :unit unit)) :crossfade crossfade)
      (let ((scale (ecase unit
                     (:db (%db->linear amount))
                     (:linear (float amount 1.0d0)))))
        (make-local-sound
         sound (list :gain amount :unit unit)
         (lambda (in start end)
           (let* ((nch (length in))
                  (n (- end start))
                  (out (make-array nch)))
             (dotimes (c nch out)
               (let ((src (aref in c))
                     (dst (make-array n :element-type 'double-float)))
                 (declare (type (simple-array double-float (*)) src dst))
                 (dotimes (i n)
                   (setf (aref dst i) (* (aref src i) scale)))
                 (setf (aref out c) dst)))))))))

(defun normalize-peak (sound &key (target-db 0.0d0) region (crossfade *default-crossfade*))
  "Peak-normalises SOUND (or REGION) so its maximum absolute sample equals
TARGET-DB (default 0.0 dBFS). Silent sounds are left unchanged. Evaluated as
:ANALYSE-LOCAL (one cached scan, then piecewise pull).

Examples:
(let ((s (make-sound-from-arrays #(0.25d0 -0.5d0) :format :f64)))
  (aref (sound-samples (normalize-peak s :target-db 0.0d0)) 0))
=> #(0.5d0 -1.0d0)"
  (check-type sound sound)
  (check-type target-db real)
  (if region
      (apply-to-region sound region
                       (lambda (sub) (normalize-peak sub :target-db target-db))
                       :crossfade crossfade)
      (let ((target-lin (%db->linear target-db)))
        (make-analyse-local-sound
         sound (list :normalize-peak target-db)
         (lambda (parent)
           (let ((n (sound-frames parent))
                 (nch (sound-channels parent))
                 (csize (max 1 *chunk-frames*))
                 (peak 0.0d0))
             (loop for start from 0 below n by csize
                   do (let* ((end (min n (+ start csize)))
                             (ch (pull-frames parent start end)))
                        (dotimes (c nch)
                          (let ((v (aref ch c)))
                            (declare (type (simple-array double-float (*)) v))
                            (dotimes (i (- end start))
                              (let ((a (abs (aref v i))))
                                (when (> a peak) (setf peak a))))))))
             (if (zerop peak) 1.0d0 (/ target-lin peak))))
         (lambda (in start end scale)
           (let* ((nch (length in))
                  (n (- end start))
                  (out (make-array nch)))
             (dotimes (c nch out)
               (let ((src (aref in c))
                     (dst (make-array n :element-type 'double-float)))
                 (declare (type (simple-array double-float (*)) src dst))
                 (dotimes (i n)
                   (setf (aref dst i) (* (aref src i) scale)))
                 (setf (aref out c) dst)))))))))

(defun normalize-rms (sound &key (target-db -18.0d0) region (crossfade *default-crossfade*))
  "RMS-normalises SOUND (or REGION) so its overall RMS (relative to 1.0)
equals TARGET-DB (default -18.0 dBFS). Silent sounds are left unchanged.
Evaluated as :ANALYSE-LOCAL.

Examples:
(let* ((s (make-sound-from-arrays #(0.5d0 0.5d0 0.5d0 0.5d0) :format :f64))
       (n (normalize-rms s :target-db 0.0d0)))
  (aref (sound-samples n) 0))
=> #(1.0d0 1.0d0 1.0d0 1.0d0)"
  (check-type sound sound)
  (check-type target-db real)
  (if region
      (apply-to-region sound region
                       (lambda (sub) (normalize-rms sub :target-db target-db))
                       :crossfade crossfade)
      (let ((target-lin (%db->linear target-db)))
        (make-analyse-local-sound
         sound (list :normalize-rms target-db)
         (lambda (parent)
           (let ((n (sound-frames parent))
                 (nch (sound-channels parent))
                 (csize (max 1 *chunk-frames*))
                 (sum-sq 0.0d0))
             (if (zerop n)
                 1.0d0
                 (progn
                   (loop for start from 0 below n by csize
                         do (let* ((end (min n (+ start csize)))
                                   (ch (pull-frames parent start end)))
                              (dotimes (c nch)
                                (let ((v (aref ch c)))
                                  (declare (type (simple-array double-float (*)) v))
                                  (dotimes (i (- end start))
                                    (let ((x (aref v i)))
                                      (incf sum-sq (* x x))))))))
                   (let ((rms (sqrt (/ sum-sq (float (* n nch) 1.0d0)))))
                     (if (zerop rms) 1.0d0 (/ target-lin rms)))))))
         (lambda (in start end scale)
           (let* ((nch (length in))
                  (n (- end start))
                  (out (make-array nch)))
             (dotimes (c nch out)
               (let ((src (aref in c))
                     (dst (make-array n :element-type 'double-float)))
                 (declare (type (simple-array double-float (*)) src dst))
                 (dotimes (i n)
                   (setf (aref dst i) (* (aref src i) scale)))
                 (setf (aref out c) dst)))))))))

(defun fade (sound &key (in 0) (out 0) (curve :cosine) region (crossfade 0))
  "Applies a fade-in of IN and/or fade-out of OUT (seconds or NAMI:SAMPLES)
to SOUND (or REGION) using CURVE (:LINEAR, :COSINE, :EXP, :LOG, :EQUAL-POWER,
or a numeric curvature).

Examples:
(let* ((s (make-sound-from-arrays #(1.0d0 1.0d0 1.0d0 1.0d0) :format :f64))
       (f (fade s :in (nami:samples 2) :curve :linear)))
  (aref (aref (sound-samples f) 0) 0))
=> 0.0d0"
  (check-type sound sound)
  (if region
      (apply-to-region sound region
                       (lambda (sub) (fade sub :in in :out out :curve curve))
                       :crossfade crossfade)
      (let* ((sr (sound-rate sound))
             (total (sound-frames sound))
             (in-f (min total (time->frames in sr)))
             (out-f (min total (time->frames out sr)))
             (out-start (- total out-f)))
        ;; Validate curve early
        (%fade-curve 0.5d0 curve)
        (make-local-sound
         sound (list :fade :in in-f :out out-f :curve curve)
         (lambda (ch-in start end)
           (let* ((nch (length ch-in))
                  (n (- end start))
                  (res (make-array nch)))
             (dotimes (c nch res)
               (let ((src (aref ch-in c))
                     (dst (make-array n :element-type 'double-float)))
                 (declare (type (simple-array double-float (*)) src dst))
                 (dotimes (i n)
                   (let* ((pos (+ start i))
                          (g 1.0d0))
                     (when (and (> in-f 0) (< pos in-f))
                       (let ((u (if (= in-f 1) 0.0d0 (/ (float pos 1.0d0) (float (1- in-f) 1.0d0)))))
                         (setf g (* g (%fade-curve u curve)))))
                     (when (and (> out-f 0) (>= pos out-start))
                       (let ((u (if (= out-f 1) 0.0d0 (/ (float (- total 1 pos) 1.0d0) (float (1- out-f) 1.0d0)))))
                         (setf g (* g (%fade-curve u curve)))))
                     (setf (aref dst i) (* (aref src i) g))))
                 (setf (aref res c) dst)))))))))

(defun fade-in (sound duration &key (curve :cosine) region (crossfade 0))
  "Applies a fade-in of DURATION (seconds or NAMI:SAMPLES) to SOUND (or REGION).

Examples:
(let* ((s (make-sound-from-arrays #(1.0d0 1.0d0 1.0d0 1.0d0) :format :f64))
       (f (fade-in s (nami:samples 4) :curve :linear)))
  (aref (aref (sound-samples f) 0) 0))
=> 0.0d0"
  (fade sound :in duration :out 0 :curve curve :region region :crossfade crossfade))

(defun fade-out (sound duration &key (curve :cosine) region (crossfade 0))
  "Applies a fade-out of DURATION (seconds or NAMI:SAMPLES) to SOUND (or REGION).

Examples:
(let* ((s (make-sound-from-arrays #(1.0d0 1.0d0 1.0d0 1.0d0) :format :f64))
       (f (fade-out s (nami:samples 4) :curve :linear)))
  (aref (aref (sound-samples f) 0) 3))
=> 0.0d0"
  (fade sound :in 0 :out duration :curve curve :region region :crossfade crossfade))

;;; Silence generation, detection, trimming, and truncation

(defun make-silence (duration &key (sample-rate 48000) (channels 1) (format :f32))
  "Creates a lazy root SOUND of silence lasting DURATION (seconds or NAMI:SAMPLES).

Examples:
(let ((s (make-silence (nami:samples 4) :sample-rate 48000 :format :f64)))
  (aref (sound-samples s) 0))
=> #(0.0d0 0.0d0 0.0d0 0.0d0)"
  (check-type sample-rate (integer 1))
  (check-type channels (integer 1))
  (unless (member format '(:f32 :f64))
    (error 'sound-error :message (format nil "Storage format must be :F32 or :F64, got ~S." format)))
  (let* ((frames (time->frames duration sample-rate))
         (gen (lambda (start end)
                (allocate-f64-channels channels (- end start))))
         (s (%make-sound :frames frames
                         :rate sample-rate
                         :channels channels
                         :format format
                         :parent nil
                         :operation (list :silence frames)
                         :op-kind :root
                         :source (list :generator gen))))
    (notify-change :created s :detail (list :silence frames))
    s))

(defun detect-silence (sound &key (threshold-db -50.0d0) (min-duration 0.1d0))
  "Detects spans of silence in SOUND where all channels stay below
THRESHOLD-DB (default -50 dBFS) for at least MIN-DURATION (seconds or
NAMI:SAMPLES). Returns a list of (START-FRAME END-FRAME) pairs.

Examples:
(let ((arr (make-array 100 :element-type 'double-float :initial-element 0.0d0)))
  (loop for i from 30 below 60 do (setf (aref arr i) 0.5d0))
  (detect-silence (make-sound-from-arrays arr :sample-rate 1000 :format :f64)
                  :min-duration (nami:samples 10)))
=> ((0 30) (60 100))"
  (check-type sound sound)
  (let* ((sr (sound-rate sound))
         (n (sound-frames sound))
         (nch (sound-channels sound))
         (thresh (%db->linear threshold-db))
         (min-f (max 1 (time->frames min-duration sr)))
         (ch (pull-frames sound 0 n))
         (spans '())
         (in-sil nil)
         (sil-start 0))
    (dotimes (i n)
      (let ((amp 0.0d0))
        (dotimes (c nch)
          (let ((a (abs (aref (aref ch c) i))))
            (when (> a amp) (setf amp a))))
        (if (< amp thresh)
            (unless in-sil
              (setf in-sil t sil-start i))
            (when in-sil
              (when (>= (- i sil-start) min-f)
                (push (list sil-start i) spans))
              (setf in-sil nil)))))
    (when (and in-sil (>= (- n sil-start) min-f))
      (push (list sil-start n) spans))
    (nreverse spans)))

(defun trim-silence (sound &key (threshold-db -50.0d0) (start t) (end t))
  "Trims leading (when START is true) and/or trailing (when END is true)
silence below THRESHOLD-DB from SOUND. Regions follow via TRIM.

Examples:
(let ((arr (make-array 10 :element-type 'double-float :initial-element 0.0d0)))
  (setf (aref arr 3) 0.5d0 (aref arr 6) 0.5d0)
  (sound-frames (trim-silence (make-sound-from-arrays arr :format :f64))))
=> 4"
  (check-type sound sound)
  (let* ((n (sound-frames sound))
         (nch (sound-channels sound))
         (thresh (%db->linear threshold-db))
         (ch (pull-frames sound 0 n))
         (first-nz nil)
         (last-nz nil))
    (dotimes (i n)
      (let ((amp 0.0d0))
        (dotimes (c nch)
          (let ((a (abs (aref (aref ch c) i))))
            (when (> a amp) (setf amp a))))
        (when (>= amp thresh)
          (unless first-nz (setf first-nz i))
          (setf last-nz i))))
    (cond
      ((null first-nz)
       (trim sound (engine:samples 0) (engine:samples 0)))
      (t
       (let ((a (if start first-nz 0))
             (b (if end (1+ last-nz) n)))
         (trim sound (engine:samples a) (engine:samples b)))))))

(defun truncate-silence (sound &key (threshold-db -50.0d0) (min-duration 0.2d0) (keep 0.05d0))
  "Shortens any silent span below THRESHOLD-DB lasting longer than MIN-DURATION
down to KEEP (seconds or NAMI:SAMPLES). Regions follow through the position map.

Examples:
(let ((arr (make-array 100 :element-type 'double-float :initial-element 0.0d0)))
  (loop for i from 0 below 20 do (setf (aref arr i) 0.5d0))
  (loop for i from 80 below 100 do (setf (aref arr i) 0.5d0))
  (sound-frames (truncate-silence (make-sound-from-arrays arr :sample-rate 1000 :format :f64)
                                  :min-duration (nami:samples 20)
                                  :keep (nami:samples 10))))
=> 50"
  (check-type sound sound)
  (let* ((sr (sound-rate sound))
         (n (sound-frames sound))
         (keep-f (time->frames keep sr))
         (silences (detect-silence sound :threshold-db threshold-db :min-duration min-duration))
         (segs '())
         (in-cursor 0)
         (out-cursor 0))
    (dolist (sp silences)
      (let* ((sa (first sp))
             (sb (second sp))
             (slen (- sb sa)))
        (when (> slen keep-f)
          ;; Keep audio from in-cursor up to (+ sa keep-f)
          (let ((keep-end (+ sa keep-f)))
            (when (> keep-end in-cursor)
              (let ((len (- keep-end in-cursor)))
                (push (make-pos-segment :out-start out-cursor :out-end (+ out-cursor len)
                                        :source sound :in-start in-cursor :in-end keep-end)
                      segs)
                (incf out-cursor len)))
            (setf in-cursor sb)))))
    (when (< in-cursor n)
      (let ((len (- n in-cursor)))
        (push (make-pos-segment :out-start out-cursor :out-end (+ out-cursor len)
                                :source sound :in-start in-cursor :in-end n)
              segs)
        (incf out-cursor len)))
    (make-remap-sound sound (list :truncate-silence threshold-db min-duration keep)
                      (nreverse segs) out-cursor)))
