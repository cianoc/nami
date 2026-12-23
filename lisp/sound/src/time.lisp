(in-package #:nami-sound)

;;;; Exact sample positions and time conversion.
;;;; Sample positions are integers. Times are given in seconds (real) or
;;;; (NAMI:SAMPLES n). (BEATS n) arrives with engine plan 5.

(defun time->frames (time sample-rate &key (allow-negative nil))
  "Converts TIME to an exact integer frame count at SAMPLE-RATE (Hz).
TIME may be a real number of seconds (rounded to the nearest frame using
rational arithmetic) or a NAMI:SAMPLES value. Signals SOUND-ERROR with a
USE-VALUE restart on invalid or disallowed negative values.

Examples:
(time->frames 1/2 48000)
=> 24000
(time->frames (nami:samples 123) 48000)
=> 123"
  (check-type sample-rate (integer 1))
  (loop
    (cond
      ((typep time 'nami::sample-time)
       (let ((n (nami::sample-time-n time)))
         (if (or allow-negative (>= n 0))
             (return n)
             (restart-case
                 (error 'sound-error
                        :message (format nil "Sample position ~D must be non-negative." n))
               (use-value (v)
                 :report "Supply a replacement time value."
                 (setf time v))))))
      ((realp time)
       (let ((n (round (* (rational time) (rational sample-rate)))))
         (if (or allow-negative (>= n 0))
             (return n)
             (restart-case
                 (error 'sound-error
                        :message (format nil "Time ~A s must be non-negative." time))
               (use-value (v)
                 :report "Supply a replacement time value."
                 (setf time v))))))
      (t
       (restart-case
           (error 'sound-error
                  :message (format nil "Expected seconds (real) or (NAMI:SAMPLES n), got ~S." time))
         (use-value (v)
           :report "Supply a replacement time value."
           (setf time v)))))))

(defun frames->seconds (frames sample-rate)
  "Converts integer FRAMES at SAMPLE-RATE (Hz) to exact rational seconds.

Examples:
(frames->seconds 24000 48000)
=> 1/2"
  (check-type frames integer)
  (check-type sample-rate (integer 1))
  (/ frames sample-rate))
