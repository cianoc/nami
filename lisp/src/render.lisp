(in-package #:nami)

;;;; Offline rendering: a score to a WAV file through a :NULL engine.

(defun duration-frames (duration sample-rate)
  "DURATION (seconds, or (SAMPLES n)) as a number of frames; seconds are
rounded to the nearest frame."
  (etypecase duration
    (sample-time (sample-time-n duration))
    (real (round (* (rational duration) (rational sample-rate))))))

(defun render-offline (thunk path &key (duration 1) (sample-rate 48000) (block-size 64) (format :f64))
  "Boots an engine with the offline :NULL driver, calls THUNK with *SERVER*
bound to it (THUNK schedules with absolute times, e.g. PLAY with :AT),
renders DURATION (seconds, or (SAMPLES n)) from time 0 to the WAV file PATH
in FORMAT (:F32 or :F64), awaits the render, quits the engine and returns
PATH. The global *SERVER* is left as it was. The WAV file has one channel
per engine output (2).

Examples (engine):
(defsynth doc-tone ((freq 440) (amp 1/4)) (out 0 (* amp (sin-osc freq))))
(let ((path (render-offline (lambda ()
                              (let ((n (play 'doc-tone :at 0)))
                                (free n :at 1/2)))
                            (merge-pathnames \"build/doc-render-offline.wav\" (repository-root))
                            :duration 1)))
  (with-open-file (s path :element-type '(unsigned-byte 8))
    (file-length s)))
=> 768056"
  (let* ((frames (duration-frames duration sample-rate))
         (file (merge-pathnames path)))
    (check-type frames (integer 0))
    (ensure-directories-exist file)
    (let ((*server* nil))
      (let ((server (boot :driver :null :sample-rate sample-rate :block-size block-size)))
        (unwind-protect
             (progn
               (funcall thunk)
               (await (send-command server :render frames (uiop:native-namestring file) format)
                      :timeout nil))
          (quit server))))
    path))
