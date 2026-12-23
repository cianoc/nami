(in-package #:nami-sound)

;;;; Auditioning: macOS built-in afplay until engine plan 3c's buffers exist;
;;;; on other platforms, signals SOUND-ERROR with a WRITE-WAV-FILE restart
;;;; that writes a WAV file and returns its path.

(defvar *audition-command-runner* nil
  "Optional hook (LAMBDA (COMMAND-LIST) ...) used by AUDITION instead of
UIOP:RUN-PROGRAM, so tests can verify the exact afplay invocation without
opening an audio device.

Examples:
(let ((ran nil))
  (let ((*audition-command-runner* (lambda (cmd) (setf ran cmd)))
        (*audition-platform* :darwin))
    (audition (make-sound-from-arrays #(0.0d0 0.5d0) :format :f64))
    (string= (first ran) \"/usr/bin/afplay\")))
=> T")

(defvar *audition-platform*
  #+darwin :darwin
  #-darwin :other
  "Current platform keyword for AUDITION (:DARWIN on macOS, :OTHER elsewhere).
Bindable in tests to exercise both macOS afplay and non-macOS restart paths.

Examples:
(and (member *audition-platform* '(:darwin :other)) t)
=> T")

(defun audition (sound &key region loop)
  "Plays SOUND (or REGION) for interactive auditioning.
On macOS (until engine plan 3c's buffers exist), renders to a temporary WAV
and plays it via /usr/bin/afplay. LOOP may be NIL (play once), a positive
integer (play that many times), or T (loop until interrupted).
On other platforms, signals SOUND-ERROR with a WRITE-WAV restart that writes
a WAV file to a supplied path and returns that path.

Examples:
(let* ((s (make-sound-from-arrays #(0.0d0 0.25d0) :format :f64))
       (tmp (merge-pathnames \"nami-sound-doc-audition.wav\" (uiop:temporary-directory))))
  (unwind-protect
       (let ((*audition-platform* :other))
         (handler-bind ((sound-error (lambda (c) (write-wav tmp c))))
           (and (probe-file (audition s)) t)))
    (when (probe-file tmp) (delete-file tmp))))
=> T"
  (check-type sound sound)
  (let ((target (if region (copy sound region) sound)))
    (if (eq *audition-platform* :darwin)
        ;; Every process starts with the same random state, so use its number.
        (let ((tmp (merge-pathnames (format nil "nami-sound-audition-~D-~D.wav"
                                            (sb-posix:getpid) (%next-annotation-id))
                                    (uiop:temporary-directory))))
          (unwind-protect
               (progn
                 (write-sound target tmp :format :wav :bit-depth :pcm24 :report-clipping nil)
                 (let ((cmd (list "/usr/bin/afplay" (uiop:native-namestring tmp)))
                       (runner (or *audition-command-runner*
                                   (lambda (c)
                                     (uiop:run-program c :output nil :error-output :interactive)))))
                   (cond
                     ((null loop)
                      (funcall runner cmd))
                     ((and (integerp loop) (plusp loop))
                      (loop repeat loop do (funcall runner cmd)))
                     ((eq loop t)
                      (loop (funcall runner cmd)))
                     (t
                      (error 'sound-error
                             :message (format nil "audition: LOOP must be NIL, T, or a positive integer, got ~S."
                                              loop))))))
            (when (probe-file tmp)
              (ignore-errors (delete-file tmp))))
          sound)
        (restart-case
            (error 'sound-error
                   :message "Direct auditioning before engine plan 3c is only available on macOS (via afplay). Invoke the WRITE-WAV restart to write a WAV file instead.")
          (write-wav (path)
            :report "Write the sound to a WAV file and return its path."
            :interactive (lambda ()
                           (format *query-io* "Output WAV path: ")
                           (list (read-line *query-io*)))
            (write-sound target path :format :wav :bit-depth :pcm24)
            path)))))
