(in-package #:nami-play/engine-tests)

(define-test engine-boots-null
  :parent nami-play/engine-tests
  (true (nami-play::null-engine-alive-p)))

;;; The test synth (nami-play::nami-test-sine, defined in engine-support.lisp)
;;; is a plain sine with a fixed amplitude and no envelope, so a note is
;;; silence, then a full-amplitude tone, then silence again after its free.

(defun note (&rest more)
  (apply #'nami-patterns:fields :instrument 'nami-play::nami-test-sine
         :freq 440 :amp 1/2 more))

(defun four-notes ()
  "Four notes on beats 0, 1, 2 and 3 of the first cycle, each half a beat."
  (let ((n (note :legato 1/2)))
    (nami-patterns:seq n n n n)))

(defmacro with-temp-wav ((path) &body body)
  "Binds PATH to a fresh WAV path in the temporary directory, deleted afterwards."
  `(let ((,path (merge-pathnames (format nil "nami-play-test-~36R.wav" (random (expt 36 8)
                                                                               (make-random-state t)))
                                 (uiop:temporary-directory))))
     (unwind-protect (progn ,@body)
       (uiop:delete-file-if-exists ,path))))

(defparameter *threshold* 0.05d0 "The absolute sample value that counts as sound.")
(defparameter *quiet-gap* 256 "Frames below the threshold that make a silence.")

(defun onset-frames (samples)
  "The frames at which SAMPLES (a vector of doubles) leave silence: the first
frame above *THRESHOLD* after at least *QUIET-GAP* frames at or below it (or
after the start). A sine is below the threshold twice a cycle, which is far
shorter than the gap."
  (let ((quiet *quiet-gap*) (out '()))
    (dotimes (i (length samples) (nreverse out))
      (if (> (abs (aref samples i)) *threshold*)
          (progn (when (>= quiet *quiet-gap*) (push i out))
                 (setf quiet 0))
          (incf quiet)))))

(defun frame-of (seconds rate)
  (round (* seconds rate)))

(defun silent-p (samples from to)
  "True when every frame of SAMPLES in [FROM, TO) is (nearly) zero."
  (loop for i from (max 0 from) below (min to (length samples))
        always (< (abs (aref samples i)) 1d-6)))

(defun check-four-notes (wav rate &optional (bpm 120))
  "The onsets of WAV are within 64 frames of beats 0 to 3 at BPM (exact
seconds, beat * 60/BPM), and the signal is silent from a margin after each
note's end (half a beat after its onset) to the next onset."
  (let* ((samples (first (wav-data wav)))
         (beat (/ 60 bpm))
         (starts (loop for k below 4 collect (* k beat)))
         (found (onset-frames samples)))
    (is = rate (wav-sample-rate wav))
    (is = (length starts) (length found))
    (loop for start in starts
          for frame in found
          for next in (append (rest starts) '(nil))
          do (true (<= (abs (- frame (frame-of start rate))) 64))
             (true (silent-p samples
                             (+ (frame-of (+ start (/ beat 2)) rate) 64)
                             (if next
                                 (- (frame-of next rate) 64)
                                 (length samples)))))))

(define-test render-onsets
  :parent nami-play/engine-tests
  (nami-play::build-test-sine)
  ;; At 120 bpm a beat is 22050 frames at 44100 Hz; at 130 bpm it is
  ;; 20353.84... frames, so the onsets fall between frames.
  (dolist (case '((48000 120) (44100 120) (44100 130)))
    (destructuring-bind (rate bpm) case
      (with-temp-wav (path)
        (is equal path (nami-play::render-pattern (four-notes) path :beats 4 :bpm bpm
                                                                    :tail 1/2 :sample-rate rate))
        (let ((wav (read-wav path)))
          (is = (frame-of (+ (* 4 (/ 60 bpm)) 1/2) rate) (wav-frames wav))
          (check-four-notes wav rate bpm))))))

(defun bad-then-good ()
  "A good note, an event without an instrument, then two good notes."
  (let ((n (note :legato 1/2)))
    (nami-patterns:seq n (nami-patterns:fields :freq 220) n n)))

(define-test render-bad-event
  :parent nami-play/engine-tests
  (nami-play::build-test-sine)
  ;; SKIP-EVENT drops the bad note; the other three are in the file.
  (with-temp-wav (path)
    (let ((errors 0))
      (handler-bind ((nami-play:bad-event (lambda (c)
                                            (declare (ignore c))
                                            (incf errors)
                                            (nami-play:skip-event))))
        (nami-play::render-pattern (bad-then-good) path :beats 4 :tail 1/2))
      (is = 1 errors)
      (is = 3 (length (onset-frames (first (wav-data (read-wav path))))))))
  ;; ABORT abandons the render: no file, and NIL.
  (with-temp-wav (path)
    (is eq nil (handler-bind ((nami-play:bad-event (lambda (c)
                                                     (declare (ignore c))
                                                     (abort))))
                 (nami-play::render-pattern (bad-then-good) path :beats 4 :tail 1/2)))
    (false (probe-file path)))
  ;; Leaving the render by a non-local exit writes nothing.
  (with-temp-wav (path)
    (is eq :left (handler-case (nami-play::render-pattern (bad-then-good) path
                                                          :beats 4 :tail 1/2)
                   (nami-play:bad-event () :left)))
    (false (probe-file path))))

(define-test render-pattern-float-times
  :parent nami-play/engine-tests
  (with-temp-wav (path)
    (flet ((outcome (&rest args)
             (handler-case (progn (apply #'nami-play::render-pattern (four-notes) path args)
                                  :rendered)
               (nami-patterns:time-not-rational () :time-not-rational))))
      (is eq :time-not-rational (outcome :beats 4 :bpm 120.0))
      (is eq :time-not-rational (outcome :beats 4.0))
      (is eq :time-not-rational (outcome :beats 4 :tail 0.5)))
    (false (probe-file path))))

(define-test render-pattern-validation
  :parent nami-play/engine-tests
  ;; Each is refused before any engine boots, and no file appears.
  (with-temp-wav (path)
    (flet ((refused (&rest args)
             (handler-case (progn (apply #'nami-play::render-pattern (four-notes) path args)
                                  :rendered)
               (nami-patterns:pattern-error () :refused))))
      (is eq :refused (refused))
      (is eq :refused (refused :beats 0))
      (is eq :refused (refused :beats -1))
      (is eq :refused (refused :beats 4 :tail -1))
      (is eq :refused (refused :beats 4 :bpm 0))
      (is eq :refused (refused :beats 4 :bpm -120))
      (is eq :refused (refused :beats 4 :timeline (nami-patterns:make-timeline) :bpm 120))
      (is eq :refused (refused :beats 4 :timeline :not-a-timeline)))
    (false (probe-file path))))

(define-test render-pattern-timeline-ramp-and-swing-wav
  :parent nami-play/engine-tests
  (nami-play::build-test-sine)
  (let ((tl (nami-patterns:make-timeline :tempo 60)))
    (nami-patterns:timeline-set tl :tempo 0 60 :kind :ramp :curve :linear)
    (nami-patterns:timeline-set tl :tempo 4 120)
    (with-temp-wav (path)
      (let* ((rate 48000)
             (tail 1/2)
             (expected-dur (+ (nami-patterns:beats->seconds tl 4) tail))
             (pat (nami-patterns:fast 8 (note :legato 1/4))))
        (is equal path (nami-play:render-pattern pat path :beats 4 :timeline tl
                                                          :swing 1/3 :tail tail
                                                          :sample-rate rate))
        (let* ((wav (read-wav path))
               (samples (first (wav-data wav)))
               (found (onset-frames samples)))
          (is = rate (wav-sample-rate wav))
          (is = (frame-of expected-dur rate) (wav-frames wav))
          ;; 8 swung notes in 4 beats, non-empty audio, onsets match swung + ramped seconds.
          (is = 8 (length found))
          (let ((expected-beats '(0 2/3 1 5/3 2 8/3 3 11/3)))
            (loop for b in expected-beats
                  for frame in found
                  do (true (<= (abs (- frame (frame-of (nami-patterns:beats->seconds tl b) rate)))
                               64)))))))))

(define-test render-pattern-seed-and-salt
  :parent nami-play/engine-tests
  (nami-play::build-test-sine)
  (let ((old-seed nami-play::*session-seed*))
    (unwind-protect
         (with-temp-wav (p1)
           (with-temp-wav (p2)
             (with-temp-wav (p3)
               (setf nami-play::*session-seed* 42)
               (let ((pat (nami-patterns:pmap
                           (lambda (r) (nami-patterns:fields :instrument 'nami-play::nami-test-sine
                                                             :freq (+ 220 (floor (* 440 r)))
                                                             :amp 0.2))
                           (nami-patterns:segment 4 (nami-patterns:rand)))))
                 (nami-play::render-pattern pat p1 :beats 4 :tail 1/4)
                 (nami-play::render-pattern pat p2 :beats 4 :tail 1/4 :seed 42 :salt 0)
                 (nami-play::render-pattern pat p3 :beats 4 :tail 1/4 :salt 1)
                 (is equalp (first (wav-data (read-wav p1))) (first (wav-data (read-wav p2))))
                 (false (equalp (first (wav-data (read-wav p1))) (first (wav-data (read-wav p3)))))))))
      (setf nami-play::*session-seed* old-seed))))

(define-test session-seed-with-null-server
  :parent nami-play/engine-tests
  (let ((old-seed nami-play::*session-seed*))
    (unwind-protect
         (nami-play::call-with-null-engine
          (lambda (server)
            (declare (ignore server))
            (is = 12345 (nami-play:session-seed))
            (is = 12345 (nami:server-seed))
            (let* ((out (make-string-output-stream))
                   (n (let ((*standard-output* out))
                        (nami-play:new-session-seed))))
              (true (typep n '(unsigned-byte 64)))
              (is = n (nami-play:session-seed))
              (is = n (nami:server-seed))
              (true (search (format nil "session seed: ~D" n)
                            (get-output-stream-string out)))))
          :seed 12345)
      (setf nami-play::*session-seed* old-seed))))

(define-test render-pattern-uses-session-seed
  :parent nami-play/engine-tests
  (nami-play::build-test-noise)
  (let ((old-seed nami-play::*session-seed*))
    (unwind-protect
         (with-temp-wav (p1)
           (with-temp-wav (p2)
             (with-temp-wav (p3)
               (with-temp-wav (p4)
                 (let ((pat (nami-patterns:per-cycle
                             (nami-patterns:fields :instrument 'nami-play::nami-test-noise
                                                   :amp 1/4))))
                   (setf nami-play::*session-seed* 42)
                   (nami-play:render-pattern pat p1 :beats 1 :tail 0)
                   (setf nami-play::*session-seed* 99)
                   (nami-play:render-pattern pat p2 :beats 1 :tail 0)
                   (nami-play::call-with-null-engine
                    (lambda (server)
                      (declare (ignore server))
                      (nami-play:render-pattern pat p3 :beats 1 :tail 0)
                      ;; Explicit :seed wins over the session seed.
                      (nami-play:render-pattern pat p4 :beats 1 :tail 0 :seed 99))
                    :seed 42)
                   (let ((s1 (first (wav-data (read-wav p1))))
                         (s2 (first (wav-data (read-wav p2))))
                         (s3 (first (wav-data (read-wav p3))))
                         (s4 (first (wav-data (read-wav p4)))))
                     (false (equalp s1 s2))
                     (is equalp s1 s3)
                     (is equalp s4 s2)
                     (false (equalp s4 s1))))))))
      (setf nami-play::*session-seed* old-seed))))

(define-test live-on-null-driver
  :parent nami-play/engine-tests
  (nami-play::build-test-sine)
  (with-temp-wav (path)
    (multiple-value-bind (sent notifications)
        (nami-play::call-capturing-notifications
         (lambda ()
           (nami-play::call-with-null-engine
            (lambda (server)
              (let* ((backend (make-instance 'nami-play::stepped-backend :server server))
                     (scheduler (nami-play::make-scheduler backend :log (nami-play:make-rate-limited-log
                                                                         :stream (make-broadcast-stream))))
                     (nami-play::*scheduler* scheduler)
                     (sent 0))
                ;; The engine's own clock, read through ENGINE-BACKEND's method.
                (true (realp (nami-play::backend-now backend)))
                ;; The note path does not compile again: the build the backend
                ;; made is the one PLAY uses (the same hash), whatever the
                ;; global server.
                (is equal (nami-play::synthdef-hash-for 'nami-play::nami-test-sine 64)
                    (nth-value 1 (nami-play::call-without-global-server
                                  (lambda ()
                                    (nami-play::backend-build backend
                                                              'nami-play::nami-test-sine)))))
                (is eq :scheduled (nami-play:play-pattern 'lead (four-notes)))
                ;; A :null engine's clock stands still, so move the backend's by
                ;; hand: 0 beats is at 1/5 s, the notes are sent as the horizon
                ;; (the clock plus 1/5 s) passes their onsets.
                (loop for tenth from 0 to 20
                      do (setf (nami-play::backend-offset backend) (/ tenth 10))
                         (incf sent (nami-play::scheduler-step scheduler)))
                (nami-play:stop-all-patterns)
                ;; A positive control for the capture: a note whose onset is
                ;; already past when the engine reads it must be reported late.
                (nami-play::backend-note backend 'nami-play::nami-test-sine '(:freq 440) -1/10 0)
                ;; Let the engine process what it has been sent.
                (nami-play::render-server server path 5/2)
                (sleep 0.2)
                sent))))
         :chain nil)
      (is = 4 sent)
      (false (find :error notifications :key #'first))
      (true (find :late notifications :key #'first))
      ;; The engine has the notes: four, at 1/5 s plus a beat each.
      (let* ((rate 48000)
             (samples (first (wav-data (read-wav path))))
             (found (onset-frames samples)))
        (is = 4 (length found))
        (loop for k below 4 for frame in found
              do (true (<= (abs (- frame (frame-of (+ 1/5 (/ k 2)) rate))) 64)))))))

(define-test backend-builds-for-the-servers-block-size
  :parent nami-play/engine-tests
  ;; A server with another block size than the default: ENGINE-BACKEND's build
  ;; must be for that size, so PLAY does not build again.
  (nami-play::build-test-sine)
  (nami-play::call-with-null-engine
   (lambda (server)
     (let ((backend (nami-play::make-engine-backend server)))
       (is equal (nami-play::synthdef-hash-for 'nami-play::nami-test-sine 128)
           (nth-value 1 (nami-play::call-without-global-server
                         (lambda ()
                           (nami-play::backend-build backend 'nami-play::nami-test-sine)))))
       ;; Not the 64 build: without the server's block size, this would be it.
       (isnt equal (nami-play::synthdef-hash-for 'nami-play::nami-test-sine 64)
             (nth-value 1 (nami-play::call-without-global-server
                           (lambda ()
                             (nami-play::backend-build backend 'nami-play::nami-test-sine)))))))
   :block-size 128))

(define-test engine-backend-lead-and-note-id
  :parent nami-play/engine-tests
  (nami-play::build-test-sine)
  (nami-play::call-with-null-engine
   (lambda (server)
     (flet ((engine (name &rest args)
              (apply (find-symbol name (nami-play::engine-package)) args)))
       (let ((backend (nami-play::make-engine-backend server))
             (rate (engine "SERVER-SAMPLE-RATE" server)))
         ;; The lead is the required lead, D plus one callback period (here
         ;; the :null driver's reported 512 + 256 frames), in seconds, exact
         ;; (the sample rate is a double).
         (is = 768 (engine "SERVER-REQUIRED-LEAD" server))
         (is = (/ 768 (rational rate)) (nami-play:backend-lead backend))
         (true (rationalp (nami-play:backend-lead backend)))
         ;; A note's id is the node id PLAY returns.
         (let ((now (nami-play:backend-now backend)))
           (true (integerp (nami-play::call-without-global-server
                            (lambda ()
                              (nami-play:backend-note backend 'nami-play::nami-test-sine
                                                      '(:freq 440) (+ now 1) (+ now 2))))))))))
   :report-latency 512 :report-period 256))

;;; A nested PLAY-PATTERN during the first trial: the player that starts the
;;; scheduler and the one its pattern function plays end up in one scheduler.
(define-test nested-play-pattern-one-scheduler
  :parent nami-play/engine-tests
  (nami-play::build-test-sine)
  (let ((nami-play::*scheduler* nil)
        (nami-play::*tempo* 120)
        (nami-play:*log* (nami-play:make-rate-limited-log :stream (make-broadcast-stream))))
    (nami-play::call-with-null-engine
     (lambda (server)
       (declare (ignore server))
       (unwind-protect
            (let ((inner-played nil))
              (is eq :scheduled
                  (nami-play:play-pattern
                   'outer
                   (nami-patterns:pmap (lambda (x)
                                         (unless inner-played
                                           (setf inner-played t)
                                           (nami-play:play-pattern 'inner (note)))
                                         x)
                                       (note))))
              (true inner-played)
              (is = 1 (length (scheduler-threads)))
              (is equal '(inner outer)
                  (sort (nami-play:pattern-players) #'string< :key #'symbol-name))
              (is eq nami-play::*scheduler* (nami-play::active-scheduler)))
         (nami-play:shutdown-scheduler))
       (false (scheduler-threads))))))

;;; A free that fails after the play succeeded frees the node at once, so it
;;; does not drone, and the free's error still reaches the caller.
(define-test failed-free-frees-now
  :parent nami-play/engine-tests
  (nami-play::build-test-sine)
  (with-temp-wav (path)
    (multiple-value-bind (outcome notifications)
        (nami-play::call-capturing-notifications
         (lambda ()
           (nami-play::call-with-null-engine
            (lambda (server)
              (let* ((backend (nami-play::make-engine-backend server))
                     (now (nami-play:backend-now backend))
                     (outcome
                       ;; An end that is not a time: the free signals before
                       ;; sending anything, after the play was sent.
                       (handler-case
                           (nami-play::call-without-global-server
                            (lambda ()
                              (nami-play:backend-note backend 'nami-play::nami-test-sine
                                                      '(:freq 440) now :not-a-time)))
                         (error () :signalled))))
                (nami-play::render-server server path 1/2)
                (sleep 0.2)
                outcome))))
         :chain nil)
      (is eq :signalled outcome)
      (false (find :error notifications :key #'first))
      ;; Freed at once: nothing is heard after the first few blocks.
      (let ((samples (first (wav-data (read-wav path)))))
        (true (plusp (length samples)))
        (true (silent-p samples 256 (length samples)))))))

;;; The same with the onset ahead, as the scheduler sends notes: the fallback
;;; free is scheduled for now, before the node starts. The engine marks the
;;; pending node freed at its start, and the client sends that free (the
;;; failed timed free recorded no free time), so nothing is heard at all.
(define-test failed-free-before-onset
  :parent nami-play/engine-tests
  (nami-play::build-test-sine)
  (with-temp-wav (path)
    (multiple-value-bind (outcome notifications)
        (nami-play::call-capturing-notifications
         (lambda ()
           (nami-play::call-with-null-engine
            (lambda (server)
              (let* ((backend (nami-play::make-engine-backend server))
                     (now (nami-play:backend-now backend))
                     (outcome
                       (handler-case
                           (nami-play::call-without-global-server
                            (lambda ()
                              (nami-play:backend-note backend 'nami-play::nami-test-sine
                                                      '(:freq 440) (+ now 1/10) :not-a-time)))
                         (error () :signalled))))
                (nami-play::render-server server path 1/2)
                (sleep 0.2)
                outcome))))
         :chain nil)
      (is eq :signalled outcome)
      (false (find :error notifications :key #'first))
      (let ((samples (first (wav-data (read-wav path)))))
        (true (plusp (length samples)))
        (true (silent-p samples 0 (length samples)))))))

;;; Every `Examples (engine):` block in nami-play's docstrings. The plain
;;; examples run too (they also run in nami-play/tests). The global scheduler
;;; is bound to NIL, as in doc-tests.lisp, so no example touches a live one.
(define-test doc-examples-engine
  :parent nami-play/engine-tests
  (is equal '()
      (let ((nami-play::*scheduler* nil) (nami-play::*tempo* 120))
        (uiop:symbol-call :nami-patterns/doc-tools :run-doc-examples "nami-play"
                          :engine t))))

;;; The getting-started guide and the README run as written, on a :null engine
;;; (the guide's own boot block is `lisp no-run`). The guide leaves a player
;;; running on the global scheduler and a WAV file in the temporary directory;
;;; both are cleaned up here.
(defun repository-file (relative)
  (merge-pathnames relative
                   (asdf:system-relative-pathname :nami-play "../../")))

(define-test guide-examples
  :parent nami-play/engine-tests
  (let ((guide (repository-file "docs/guides/getting-started.md"))
        (timelines-play-guide (repository-file "docs/guides/playing-with-timelines.md"))
        (readme (repository-file "lisp/patterns/README.md"))
        (wav-symbol nil)
        (tp-wav-symbol nil))
    ;; the guide reads under the nami-syntax readtable; the system is not a
    ;; dependency of anything, so load it here
    (asdf:load-system :nami-syntax)
    (nami-play::call-with-null-engine
     (lambda (server)
       (declare (ignore server))
       (unwind-protect
            (progn
              ;; The guide's failed trial is logged; keep that out of the output.
              (is equal '()
                  (let ((nami-play:*log* (nami-play:make-rate-limited-log
                                          :stream (make-broadcast-stream))))
                    (uiop:symbol-call :nami-patterns/doc-tools :run-guide-examples guide
                                      :engine t :system "nami-play")))
              (is equal '()
                  (let ((nami-play:*log* (nami-play:make-rate-limited-log
                                          :stream (make-broadcast-stream))))
                    (uiop:symbol-call :nami-patterns/doc-tools :run-guide-examples timelines-play-guide
                                      :engine t :system "nami-play")))
              (is equal '()
                  (uiop:symbol-call :nami-patterns/doc-tools :run-guide-examples readme
                                    :engine t)))
         (nami-play:shutdown-scheduler)
         (nami-play:unregister-cue-handler :start-drop)
         ;; The guides delete their own WAVs; this covers a run that failed first.
         (setf wav-symbol (and (find-package "TUTORIAL")
                               (find-symbol "*WAV*" "TUTORIAL")))
         (when (and wav-symbol (boundp wav-symbol))
           (uiop:delete-file-if-exists (symbol-value wav-symbol)))
         (setf tp-wav-symbol (and (find-package "TIMELINES-PLAY-GUIDE")
                                  (find-symbol "*WAV*" "TIMELINES-PLAY-GUIDE")))
         (when (and tp-wav-symbol (boundp tp-wav-symbol))
           (uiop:delete-file-if-exists (symbol-value tp-wav-symbol))))))))

;;; The measurement harness: it checks the keys of its results, and that it
;;; leaves nothing running. It asserts nothing on the numbers. The :null
;;; engine's clock does not advance, so the GC run may send few notes.

(defun scheduler-threads ()
  (remove-if-not (lambda (thread) (equal (sb-thread:thread-name thread) "nami-play scheduler"))
                 (sb-thread:list-all-threads)))

(defun keys-of (plist)
  (loop for (key) on plist by #'cddr collect key))

(define-test measure-smoke
  :parent nami-play/engine-tests
  (let ((hooks sb-ext:*after-gc-hooks*)
        (gc nil) (memory nil))
    (nami-play::call-without-global-server
     (lambda ()
       (let ((*standard-output* (make-broadcast-stream)))
         (setf gc (nami-play/measure:gc-pause-run :seconds 2 :driver :null)
               memory (nami-play/measure:memory-run :hours 1/60)))
       (false (nami-play::global-server))))
    (dolist (key (quote (:events :gcs :worst-pause :mean-pause :lookahead
                         :late :dropped :engine-late :min-margin :driver
                         :engine-late-events :late-notifications-dropped
                         :likely-underruns :late-callbacks
                         :seconds :events-per-second)))
      (true (member key (keys-of gc))))
    (is = 1/5 (getf gc :lookahead))
    (is eq :null (getf gc :driver))
    (is equal (quote (:hours :bpm :runs)) (keys-of memory))
    (is = 2 (length (getf memory :runs)))
    (dolist (run (getf memory :runs))
      (dolist (key (quote (:loop :notes :passes :elapsed :samples)))
        (true (member key (keys-of run))))
      (dolist (sample (getf run :samples))
        (is equal (quote (:minutes :heap :growth :cache)) (keys-of sample))))
    (false (scheduler-threads))
    (is eq hooks sb-ext:*after-gc-hooks*)))

;;; CHECK-GC-REPORT, which test.sh measure-gc applies to the run's report. It
;;; needs no engine; it lives here because only this system loads the
;;; measure package.
(defun gc-report (&rest fields)
  "A report that passes every check of CHECK-GC-REPORT, with FIELDS first (so
they override its values)."
  (append fields
          (list :events 10 :seconds 1 :events-per-second 10
                :worst-pause 0.01d0 :lookahead 1/5
                :late 0 :dropped 0 :engine-late 0 :engine-late-events 0 :min-margin 1/50)))

(defun gc-report-error (report)
  "CHECK-GC-REPORT's error message for REPORT, or NIL when it passes."
  (handler-case (progn (nami-play/measure:check-gc-report report) nil)
    (error (c) (princ-to-string c))))

(define-test check-gc-report
  :parent nami-play/engine-tests
  ;; The existing cases, with the fields the events and pause checks need
  ;; (:seconds, :events-per-second, :worst-pause, :lookahead) added.
  (let ((clean (list :events 10 :seconds 1 :events-per-second 10
                     :worst-pause 0.01d0 :lookahead 1/5
                     :late 0 :dropped 0 :engine-late 0 :engine-late-events 0 :min-margin 1/50)))
    (is eq clean (nami-play/measure:check-gc-report clean)))
  (dolist (key (quote (:late :dropped :engine-late :engine-late-events)))
    (let ((report (list :events 10 :seconds 1 :events-per-second 10
                        :worst-pause 0.01d0 :lookahead 1/5
                        :late 0 :dropped 0 :engine-late 0 :engine-late-events 0)))
      (setf (getf report key) 1)
      (fail (nami-play/measure:check-gc-report report) 'error)
      (is equal (format nil "the GC pause run failed: late (~(~A~) 1)" key)
          (gc-report-error report))))
  ;; A run that sent nothing measured nothing, except on the :null driver,
  ;; whose clock does not advance.
  (let ((silent (list :events 0 :seconds 1 :events-per-second 10
                      :worst-pause 0.01d0 :lookahead 1/5
                      :late 0 :dropped 0 :engine-late 0 :engine-late-events 0)))
    (fail (nami-play/measure:check-gc-report (list* :driver :miniaudio silent)) 'error)
    (let ((null-run (list* :driver :null silent)))
      (is eq null-run (nami-play/measure:check-gc-report null-run))))
  (let ((five (list :events 5 :seconds 1 :events-per-second 5
                    :worst-pause 0.01d0 :lookahead 1/5
                    :late 0 :dropped 0 :engine-late 0 :engine-late-events 0)))
    (is eq five (nami-play/measure:check-gc-report five)))
  ;; Events floor: at least 9/10 of seconds x events-per-second.
  (let ((r899 (gc-report :events 899 :seconds 1 :events-per-second 1000 :driver :miniaudio))
        (r900 (gc-report :events 900 :seconds 1 :events-per-second 1000 :driver :miniaudio))
        (null899 (gc-report :events 899 :seconds 1 :events-per-second 1000 :driver :null)))
    (fail (nami-play/measure:check-gc-report r899) 'error)
    (is equal "the GC pause run failed: events (899 notes sent on the :MINIAUDIO driver, below 900, 9/10 of the 1000 expected)"
        (gc-report-error r899))
    (is eq r900 (nami-play/measure:check-gc-report r900))
    (is eq null899 (nami-play/measure:check-gc-report null899)))
  ;; The same floor over a longer run: 60 s at 1000 a second needs 54000.
  (fail (nami-play/measure:check-gc-report
         (gc-report :events 53999 :seconds 60 :events-per-second 1000))
        'error)
  (true (nami-play/measure:check-gc-report
         (gc-report :events 54000 :seconds 60 :events-per-second 1000)))
  ;; GC pause: below half the lookahead, on every driver.
  (let ((at-limit (gc-report :worst-pause 0.1 :lookahead 1/5))
        (at-limit-double (gc-report :worst-pause 0.1d0 :lookahead 1/5))
        (below (gc-report :worst-pause 0.099 :lookahead 1/5))
        (null-at-limit (gc-report :worst-pause 0.1 :lookahead 1/5 :driver :null)))
    (fail (nami-play/measure:check-gc-report at-limit) 'error)
    (fail (nami-play/measure:check-gc-report at-limit-double) 'error)
    (fail (nami-play/measure:check-gc-report null-at-limit) 'error)
    (is equal "the GC pause run failed: pause (worst pause 100.00 ms is not below 100.00 ms, half the lookahead)"
        (gc-report-error at-limit-double))
    (is eq below (nami-play/measure:check-gc-report below)))
  ;; Every failed check is named.
  (let ((message (gc-report-error (gc-report :events 1 :seconds 1 :events-per-second 1000
                                             :driver :miniaudio :worst-pause 1
                                             :dropped 3))))
    (true (search "late (dropped 3)" message))
    (true (search "events (1 notes sent" message))
    (true (search "pause (worst pause 1000.00 ms" message)))
  ;; A check whose fields are missing fails, the engine's own late count too.
  (let ((report (gc-report)))
    (remf report :engine-late-events)
    (is equal "the GC pause run failed: late (engine-late-events NIL)"
        (gc-report-error report)))
  (fail (nami-play/measure:check-gc-report (list :events 10 :late 0 :dropped 0 :engine-late 0 :engine-late-events 0))
        'error))

;;; CHECK-NOTE-COST-REPORT, which test.sh measure-note-cost applies: below
;;; 0.05 ms mean and below 16384 bytes a note, both strict.
(define-test check-note-cost-report
  :parent nami-play/engine-tests
  (flet ((check (&rest report) (nami-play/measure:check-note-cost-report report))
         (message (&rest report)
           (handler-case (progn (nami-play/measure:check-note-cost-report report) nil)
             (error (c) (princ-to-string c)))))
    (true (check :mean-ms 0.049d0 :bytes-per-note 16383))
    (true (check :mean-ms 0.0091d0 :bytes-per-note 1467))
    (fail (check :mean-ms 0.05d0 :bytes-per-note 1000) 'error)
    (fail (check :mean-ms 1/20 :bytes-per-note 1000) 'error)
    (fail (check :mean-ms 0.01d0 :bytes-per-note 16384) 'error)
    (is equal "the note cost run failed: mean (0.0600 ms is not below 0.05 ms)"
        (message :mean-ms 0.06d0 :bytes-per-note 1000))
    (is equal "the note cost run failed: bytes (20000 a note is not below 16384)"
        (message :mean-ms 0.01d0 :bytes-per-note 20000))
    (is equal "the note cost run failed: mean (the report has no :MEAN-MS); bytes (the report has no :BYTES-PER-NOTE)"
        (message))))

;;; A short note cost run on the :null engine: every field is there, and as
;;; many notes as asked were measured.
(define-test note-cost-smoke
  :parent nami-play/engine-tests
  (let ((report (nami-play::call-without-global-server
                 (lambda ()
                   (let ((*standard-output* (make-broadcast-stream)))
                     (nami-play/measure:note-cost-run :notes 200 :segment 50 :warm-up 50))))))
    (is equal '(:notes :mean-ms :median-ms :p99-ms :worst-ms :bytes-per-note) (keys-of report))
    (is = 200 (getf report :notes))
    (true (<= 0 (getf report :median-ms) (getf report :p99-ms) (getf report :worst-ms)))
    (true (plusp (getf report :bytes-per-note)))
    (false (nami-play::global-server))))

;;; The measure package's own doc examples, which boot the engine for
;;; GC-PAUSE-RUN (a one-second :null run).
(define-test measure-doc-examples
  :parent nami-play/engine-tests
  (is equal (quote ())
      (let ((*standard-output* (make-broadcast-stream)))
        (nami-play::call-without-global-server
         (lambda ()
           (uiop:symbol-call :nami-patterns/doc-tools :run-doc-examples "nami-play/measure"
                             :engine t))))))

(define-test measure-exports-documented
  :parent nami-play/engine-tests
  (is equal (quote ())
      (uiop:symbol-call :nami-patterns/doc-tools :undocumented-exports "NAMI-PLAY/MEASURE")))
