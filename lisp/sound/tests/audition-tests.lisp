(in-package #:nami-sound/tests)

;;;; Tests for Task 9: auditioning via stubbed afplay on macOS and
;;;; condition + write-wav restart on non-macOS. Never plays audio.

(define-test audition-stub-and-restart-tests
  :parent nami-sound/tests
  (let ((s (make-sound-from-arrays #(0.0d0 0.5d0 -0.5d0 0.0d0) :sample-rate 48000 :format :f64)))
    ;; 1. macOS path invokes /usr/bin/afplay on a valid temporary WAV, then cleans it up
    (let ((calls '())
          (saw-wav nil))
      (let ((*audition-platform* :darwin)
            (*audition-command-runner*
              (lambda (cmd)
                (push cmd calls)
                (when (probe-file (second cmd))
                  (setf saw-wav (getf (read-file-info (second cmd)) :frames))))))
        (is eq s (audition s))
        (is = 1 (length calls))
        (is string= "/usr/bin/afplay" (first (first calls)))
        ;; Two sessions auditioning at once must not share the file.
        (true (search (format nil "-~D-" (sb-posix:getpid)) (second (first calls))))
        (is = 4 saw-wav)
        ;; Temp WAV cleaned up after audition returns
        (false (probe-file (second (first calls))))))
    ;; 2. :region and :loop count
    (let ((calls '())
          (frames-seen nil))
      (let ((*audition-platform* :darwin)
            (*audition-command-runner*
              (lambda (cmd)
                (push cmd calls)
                (setf frames-seen (getf (read-file-info (second cmd)) :frames)))))
        (audition s :region (list (engine:samples 1) (engine:samples 3)) :loop 3)
        (is = 3 (length calls))
        (is = 2 frames-seen)))
    ;; 3. Non-macOS path signals sound-error and write-wav restart writes WAV & returns path
    (let ((out (make-temp-audio-path "audition-restart" "wav"))
          (*audition-platform* :other))
      (unwind-protect
           (progn
             (fail (audition s) sound-error)
             (let ((returned
                     (handler-bind ((sound-error (lambda (c) (write-wav out c))))
                       (audition s))))
               (is equal out returned)
               (true (probe-file out))
               (is = 4 (getf (read-file-info out) :frames))))
        (when (probe-file out) (delete-file out))))))
