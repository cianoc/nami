(in-package #:nami)

;;;; Offline rendering: a score to a WAV file through a :NULL engine.

(defun duration-frames (duration sample-rate)
  "DURATION (seconds, or (SAMPLES n)) as a number of frames; seconds are
rounded to the nearest frame."
  (etypecase duration
    (sample-time (sample-time-n duration))
    (real (round (* (rational duration) (rational sample-rate))))))

(defun render-offline (thunk path &key (duration 1) (sample-rate 48000) (block-size 64) (format :f64) (seed 0))
  "Boots an engine with the offline :NULL driver, calls THUNK with *SERVER*
bound to it (THUNK schedules with absolute times, e.g. PLAY with :AT),
renders DURATION (seconds, or (SAMPLES n)) from time 0 to the WAV file PATH
in FORMAT (:F32 or :F64), awaits the render, quits the engine and returns
PATH. The global *SERVER* is left as it was. The WAV file has one channel
per engine output (2). SEED, an (unsigned-byte 64), 0 by default, is the
global random seed of the engine it boots, whatever the seed of a live
server: give (SERVER-SEED) to use the live session's. Signals a TYPE-ERROR
naming SEED for anything else, before an engine starts.

Examples (engine):
(defsynth doc-tone ((freq 440) (amp 1/4)) (out 0 (* amp (sin-osc freq))))
(let ((path (render-offline (lambda ()
                              (let ((n (play 'doc-tone :at 0)))
                                (free n :at 1/2)))
                            (merge-pathnames \"build/doc-render-offline.wav\" (repository-root))
                            :duration 1)))
  (with-open-file (s path :element-type '(unsigned-byte 8))
    (file-length s)))
=> 768056

;; With the seed of the live session, for its random ugens:
(boot :driver :null :seed 42)
(defsynth doc-hiss () (out 0 (* 1/10 (white-noise))))
(let ((path (merge-pathnames \"build/doc-render-seed.wav\" (repository-root))))
  (equal path (render-offline (lambda () (play 'doc-hiss :at 0)) path
                              :duration 1/10 :seed (server-seed))))
=> T
(quit)"
  (check-type seed (unsigned-byte 64))
  (let* ((frames (duration-frames duration sample-rate))
         (file (merge-pathnames path)))
    (check-type frames (integer 0))
    (ensure-directories-exist file)
    (let ((*server* nil))
      (let ((server (boot :driver :null :sample-rate sample-rate :block-size block-size :seed seed)))
        (unwind-protect
             (progn
               (funcall thunk)
               (await (send-command server :render frames (uiop:native-namestring file) format)
                      :timeout nil))
          (quit server))))
    path))
