(in-package #:nami-sound)

;;;; Time-stretching (TIME-STRETCH) and pitch-shifting (PITCH-SHIFT).
;;;; Task 7 provides :RUBBERBAND (offline R3 with R2 fallback); Task 8 adds
;;;; characterful bad methods (:GRANULAR, :OLA, :DROP-REPEAT, :ZERO-ORDER).

(defun %pitch-amount->ratio (amount unit)
  "Converts pitch AMOUNT in UNIT (:SEMITONES, :CENTS, or :RATIO) to a positive
double-float frequency ratio."
  (check-type amount real)
  (ecase unit
    (:semitones (expt 2.0d0 (/ (float amount 1.0d0) 12.0d0)))
    (:cents     (expt 2.0d0 (/ (float amount 1.0d0) 1200.0d0)))
    (:ratio
     (unless (plusp amount)
       (error 'sound-error
              :message (format nil "pitch-shift: :RATIO amount must be positive, got ~S." amount)))
     (float amount 1.0d0))))

(defun time-stretch (sound ratio &key (method :rubberband) region (crossfade *default-crossfade*))
  "Changes the duration of SOUND (or REGION) by RATIO without changing pitch,
returning a new lazy SOUND version. RATIO > 1 lengthens; 0 < RATIO < 1 shortens.
METHOD defaults to :RUBBERBAND (offline two-pass R3 Finer with R2 Faster
fallback; engine recorded in SOUND-METADATA under :RUBBERBAND-ENGINE).

Regions, marks, labels, and loops scale with the length change; regions
straddling a :REGION-scoped stretch continue across its boundaries. Exactness
is dropped.

Examples:
(let* ((s (make-silence 0.1d0 :sample-rate 48000 :format :f64))
       (st (time-stretch s 1.5d0)))
  (sound-frames st))
=> 7200"
  (check-type sound sound)
  (unless (and (realp ratio) (plusp ratio))
    (error 'sound-error
           :message (format nil "time-stretch: RATIO must be a positive real number, got ~S." ratio)))
  (unless (eq method :rubberband)
    (error 'sound-error
           :message (format nil "Unknown time-stretch method ~S; expected :RUBBERBAND." method)))
  (if region
      (apply-to-region sound region
                       (lambda (sub) (time-stretch sub ratio :method method))
                       :crossfade crossfade)
      (let* ((in-frames (sound-frames sound))
             (sr (sound-rate sound))
             (ratio-r (rational ratio))
             (out-frames (if (zerop in-frames)
                             0
                             (max 1 (round (* in-frames ratio-r)))))
             (engine (rubberband-engine-version))
             (alg-name (if (eq engine :r3) "rubberband:r3" "rubberband:r2"))
             (map (scaled-map sound out-frames)))
        (make-whole-buffer-sound
         sound
         (list :time-stretch (float ratio 1.0d0) :method method :engine engine)
         map
         (lambda (parent cancel-check)
           (let ((in (pull-frames parent 0 (sound-frames parent))))
             (%rubberband-process-channels in sr ratio 1.0d0 out-frames
                                           :formants :shift
                                           :cancel-check cancel-check)))
         :frames out-frames
         :extra-metadata (list :stretch-algorithm alg-name :rubberband-engine engine)))))

(defun pitch-shift (sound amount &key (unit :semitones) (method :rubberband)
                                      (formants :shift) region (crossfade *default-crossfade*))
  "Shifts the pitch of SOUND (or REGION) by AMOUNT in UNIT (:SEMITONES default,
:CENTS, or :RATIO) without changing duration, returning a new lazy SOUND
version. METHOD defaults to :RUBBERBAND (offline two-pass R3 Finer with R2
Faster fallback). FORMANTS is :SHIFT (default) or :KEEP (preserves vocal/timbral
formants).

Duration, regions, marks, labels, and loops stay in place. Exactness is dropped.

Examples:
(let* ((s (make-silence 0.1d0 :sample-rate 48000 :format :f64))
       (ps (pitch-shift s 7 :unit :semitones)))
  (sound-frames ps))
=> 4800"
  (check-type sound sound)
  (unless (member unit '(:semitones :cents :ratio))
    (error 'sound-error
           :message (format nil "pitch-shift: UNIT must be :SEMITONES, :CENTS, or :RATIO, got ~S." unit)))
  (unless (member formants '(:shift :keep))
    (error 'sound-error
           :message (format nil "pitch-shift: FORMANTS must be :SHIFT or :KEEP, got ~S." formants)))
  (unless (eq method :rubberband)
    (error 'sound-error
           :message (format nil "Unknown pitch-shift method ~S; expected :RUBBERBAND." method)))
  (let ((pitch-scale (%pitch-amount->ratio amount unit)))
    (if region
        (apply-to-region sound region
                         (lambda (sub)
                           (pitch-shift sub amount :unit unit :method method :formants formants))
                         :crossfade crossfade)
        (let* ((frames (sound-frames sound))
               (sr (sound-rate sound))
               (engine (rubberband-engine-version))
               (alg-name (if (eq engine :r3) "rubberband:r3" "rubberband:r2")))
          (make-whole-buffer-sound
           sound
           (list :pitch-shift (float amount 1.0d0) :unit unit :method method
                 :formants formants :engine engine)
           (identity-map sound)
           (lambda (parent cancel-check)
             (let ((in (pull-frames parent 0 (sound-frames parent))))
               (%rubberband-process-channels in sr 1.0d0 pitch-scale frames
                                             :formants formants
                                             :cancel-check cancel-check)))
           :frames frames
           :extra-metadata (list :pitch-algorithm alg-name
                                 :rubberband-engine engine
                                 :formants formants))))))
