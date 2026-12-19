;;;; Measurement harness for the player: GC pauses during dense live playback
;;;; (GC-PAUSE-RUN) and heap growth over a simulated long run (MEMORY-RUN).
;;;; Both report their numbers. CHECK-GC-REPORT fails a GC-pause run with any
;;;; late, dropped or engine-late note (by the player's count or the engine's
;;;; own, from ENGINE-STATUS), with fewer than 90% of the expected
;;;; notes sent (except on the :null driver), or with a worst GC pause of half
;;;; the lookahead or more (approved by the user, 2026-12-06). NOTE-COST-RUN
;;;; measures what one note costs the engine backend to send, and
;;;; CHECK-NOTE-COST-REPORT fails it at a mean of 0.05 ms or 16 KB a note or
;;;; more (approved by the user, 2026-12-09; outside CI). STALL-RUN measures
;;;; the first scheduler step after an hour's stall, with no engine; it only
;;;; reports.

(defpackage #:nami-play/measure
  (:use #:cl #:nami-patterns)
  ;; The engine client's package, by way of nami-play, so that this is not a
  ;; second file naming the client.
  (:local-nicknames (#:engine #.(package-name (nami-play::engine-package))))
  (:import-from #:nami-play #:backend-now #:backend-build #:backend-note
                #:engine-backend #:make-engine-backend)
  (:export #:gc-pause-run #:check-gc-report #:note-cost-run #:check-note-cost-report
           #:memory-run #:stall-run))
(in-package #:nami-play/measure)

(engine:defsynth nami-measure-tone ((freq 440) (amp 1/10))
  (out 0 (* amp (sin-osc freq))))

(defconstant +bpm+ 120 "The tempo of the GC run, in beats per minute.")

;;; A backend that counts the notes it is given. The count is atomic: the
;;; scheduler's thread sends and the caller's thread reads.
;;;
;;; It also times them, to find where lateness comes from: how long each
;;; note's send takes (the engine client's PLAY and FREE), the gap between one
;;; send's end and the next one's start (the scheduler's sleep and its own
;;; work), and when the notes sent late were sent. Times are monotonic seconds
;;; since START-TIMING; the timing state sits behind a mutex (uncontended
;;; except while START-TIMING or TIMING-REPORT run).

(defconstant +kept+ 5 "How many of the slowest sends and longest gaps are kept.")

(defun real-seconds ()
  (multiple-value-bind (sec nsec) (sb-unix:clock-gettime sb-unix:clock-monotonic)
    (+ sec (* nsec 1d-9))))

(defclass counting-backend (engine-backend)
  ((count :initform (make-array 1 :element-type 'sb-ext:word :initial-element 0)
          :reader backend-count-cell)
   (timing-lock :initform (sb-thread:make-mutex :name "send timing") :reader timing-lock)
   (origin :initform nil :accessor timing-origin)        ; NIL: not timing yet
   (last-end :initform nil :accessor timing-last-end)
   (slowest :initform '() :accessor timing-slowest)      ; ((seconds-into-run duration) ...)
   (gaps :initform '() :accessor timing-gaps)            ; ((seconds-into-run gap) ...)
   (late-first :initform nil :accessor timing-late-first)
   (late-last :initform nil :accessor timing-late-last)))

(defun notes-counted (backend)
  (aref (backend-count-cell backend) 0))

(defun keep-largest (entries entry)
  "ENTRIES, a list of (time value) longest first, with ENTRY added if it is
among the +KEPT+ largest values."
  (if (and (= (length entries) +kept+)
           (<= (second entry) (second (car (last entries)))))
      entries
      (let ((merged (merge 'list (list entry) (copy-list entries) #'> :key #'second)))
        (subseq merged 0 (min +kept+ (length merged))))))

(defun start-timing (backend)
  "Starts timing BACKEND's sends afresh, from now."
  (sb-thread:with-mutex ((timing-lock backend))
    (setf (timing-origin backend) (real-seconds)
          (timing-last-end backend) nil
          (timing-slowest backend) '()
          (timing-gaps backend) '()
          (timing-late-first backend) nil
          (timing-late-last backend) nil)))

(defun timing-report (backend)
  "A plist of BACKEND's send timing since START-TIMING: :SLOWEST-SENDS and
:LONGEST-GAPS, lists of (seconds-into-the-run seconds), largest first, and
:LATE-SPAN, (first last) seconds into the run at which notes were sent late
(margin below 0), or NIL."
  (sb-thread:with-mutex ((timing-lock backend))
    (list :slowest-sends (timing-slowest backend)
          :longest-gaps (timing-gaps backend)
          :late-span (and (timing-late-first backend)
                          (list (timing-late-first backend) (timing-late-last backend))))))

(defmethod backend-note ((b counting-backend) instrument args onset end)
  (declare (ignore instrument args end))
  (sb-ext:atomic-incf (aref (backend-count-cell b) 0))
  (let* ((late (minusp (- onset (nami-play:backend-lead b) (backend-now b))))
         (start (real-seconds)))
    (multiple-value-prog1 (call-next-method)
      (let ((end-time (real-seconds)))
        (sb-thread:with-mutex ((timing-lock b))
          (let ((origin (timing-origin b)))
            (when origin
              (let ((at (- start origin)))
                (setf (timing-slowest b) (keep-largest (timing-slowest b)
                                                       (list at (- end-time start))))
                (let ((previous (timing-last-end b)))
                  (when previous
                    (setf (timing-gaps b) (keep-largest (timing-gaps b)
                                                        (list at (- start previous))))))
                (when late
                  (unless (timing-late-first b) (setf (timing-late-first b) at))
                  (setf (timing-late-last b) at))
                (setf (timing-last-end b) end-time)))))))))

;;; The same, with no engine: it drops every note.

(defclass discarding-backend ()
  ((count :initform 0 :accessor discarded-count)))

(defmethod backend-now ((b discarding-backend)) 0)
(defmethod backend-build ((b discarding-backend) instrument)
  (declare (ignore instrument))
  nil)
(defmethod backend-note ((b discarding-backend) instrument args onset end)
  (declare (ignore instrument args onset end))
  (incf (discarded-count b))
  nil)

;;; GC pauses
;;;
;;; SB-EXT:*AFTER-GC-HOOKS* run after a collection, in whichever thread the
;;; implementation picks (possibly the finalizer thread, possibly later than
;;; the collection). So a pause is the change of SB-EXT:*GC-REAL-TIME* (total
;;; GC time, in INTERNAL-TIME-UNITS-PER-SECOND units) since the previous hook
;;; call, which is right in any thread; collections that merge into one hook
;;; call show as one pause. Shared state sits behind a mutex.

(defstruct (gc-recorder (:constructor make-gc-recorder ()))
  (lock (sb-thread:make-mutex :name "gc recorder") :read-only t)
  (previous sb-ext:*gc-real-time*)
  (start (get-internal-real-time))
  (pauses '()))   ; (seconds-since-start pause-seconds), newest first

(defun units->seconds (units)
  (/ units (float internal-time-units-per-second 1d0)))

(defun record-gc (recorder)
  (sb-thread:with-recursive-lock ((gc-recorder-lock recorder))
    (let* ((total sb-ext:*gc-real-time*)
           (delta (- total (gc-recorder-previous recorder)))
           (now (get-internal-real-time)))
      (setf (gc-recorder-previous recorder) total)
      (push (list (units->seconds (- now (gc-recorder-start recorder)))
                  (units->seconds delta))
            (gc-recorder-pauses recorder)))))

(defun recorded-pauses (recorder)
  "The recorder's (time pause) pairs, oldest first."
  (sb-thread:with-recursive-lock ((gc-recorder-lock recorder))
    (reverse (gc-recorder-pauses recorder))))

(defun expected-events (report)
  "The notes REPORT's run should have sent: :SECONDS x :EVENTS-PER-SECOND, or
NIL when either is missing."
  (let ((seconds (getf report :seconds))
        (rate (getf report :events-per-second)))
    (and (realp seconds) (realp rate) (* seconds rate))))

(defun pause-limit (report)
  "The worst GC pause REPORT's run may have, in seconds (below, not equal):
half its :LOOKAHEAD, or NIL when that is missing."
  (let ((lookahead (getf report :lookahead)))
    (and (realp lookahead) (/ lookahead 2))))

(defun status-delta (before after key)
  "The change of KEY between two ENGINE-STATUS plists, or NIL when either
lacks it (so CHECK-GC-REPORT fails rather than reading a missing count as 0)."
  (let ((old (getf before key)) (new (getf after key)))
    (and (integerp old) (integerp new) (- new old))))

(defun print-gc-report (report)
  (let ((expected (expected-events report)))
    (format t "~&GC pause run: ~D notes sent of ~D expected (at least ~D needed~@[, ~A~]), ~D collections.~%"
            (getf report :events) (round expected) (ceiling (* 9/10 expected))
            (when (eq (getf report :driver) :null) "not checked on the :null driver")
            (getf report :gcs)))
  (format t "  worst pause ~,2F ms (limit: below ~,2F ms, half the lookahead), mean ~,2F ms, lookahead ~D ms.~%"
          (* 1000 (getf report :worst-pause)) (* 1000 (pause-limit report))
          (* 1000 (getf report :mean-pause))
          (round (* 1000 (getf report :lookahead))))
  (format t "  late ~D, dropped ~D, engine-late ~D, smallest send margin ~A.~%"
          (getf report :late) (getf report :dropped) (getf report :engine-late)
          (let ((margin (getf report :min-margin)))
            (if margin (format nil "~,2F ms" (* 1000 margin)) "none")))
  (format t "  engine status: late events ~D (notifications dropped ~D), likely underruns ~D, late callbacks ~D.~%"
          (getf report :engine-late-events) (getf report :late-notifications-dropped)
          (getf report :likely-underruns) (getf report :late-callbacks))
  (format t "  command ring full retries ~A; notes sent late from ~A.~%"
          (getf report :ring-full-retries)
          (let ((span (getf report :late-span)))
            (if span (format nil "~,2F s to ~,2F s into the run" (first span) (second span)) "none")))
  (flet ((show (title entries)
           (when entries
             (format t "  ~A (seconds into the run, milliseconds):~%" title)
             (dolist (e entries)
               (format t "    ~7,2F s  ~7,2F ms~%" (first e) (* 1000 (second e)))))))
    (show "slowest note sends" (getf report :slowest-sends))
    (show "longest gaps between note sends" (getf report :longest-gaps)))
  (let* ((pauses (getf report :pauses))
         (worst (subseq (sort (copy-list pauses) #'> :key #'second)
                        0 (min 5 (length pauses)))))
    (when worst
      (format t "  longest pauses (seconds into the run, milliseconds):~%")
      (dolist (p worst)
        (format t "    ~7,2F s  ~7,2F ms~%" (first p) (* 1000 (second p)))))))

(defun gc-pause-run (&key (seconds 60) (events-per-second 1000) (lookahead 1/5)
                       (driver :miniaudio))
  "Plays a dense pattern live for SECONDS on a freshly booted engine with
DRIVER (:MINIAUDIO or :NULL), through PLAY-PATTERN and the real scheduler
thread, and measures the garbage collector. The pattern is a sine note
repeated EVENTS-PER-SECOND times a second at 120 bpm, each note as long as its
slot (so notes do not pile up, as the synth has no envelope of its own). Every
collection is recorded with an after-GC hook, as the change in the total GC
time since the previous hook call; the hook, the scheduler and the engine are
shut down afterwards, however the run ends. LOOKAHEAD is the scheduler's
lookahead in seconds.

The measured window starts at the swap PLAY-PATTERN returns, when the
dense pattern begins (up to a cycle after the call): the run waits until the
engine's clock reaches that point (for at most 10 real seconds; the :NULL
clock never does), then resets the late counts and the note count, starts
recording GCs, and runs for SECONDS. If a scheduler is already running,
GC-PAUSE-RUN refuses with PLAY-ERROR rather than stopping it. The engine it
boots becomes the engine client's *SERVER*, and quitting it at the end leaves
*SERVER* NIL, even if another server was running before.

Returns, and prints, a plist: :EVENTS notes sent in the window, :GCS
collections seen, :WORST-PAUSE and :MEAN-PAUSE in seconds, :LOOKAHEAD in
seconds (to compare the worst pause with), :LATE, :DROPPED, :ENGINE-LATE and
:MIN-MARGIN (the values of LATE-COUNT; the margin in seconds, or NIL),
:ENGINE-LATE-EVENTS, :LATE-NOTIFICATIONS-DROPPED, :LIKELY-UNDERRUNS and
:LATE-CALLBACKS (the change of the engine's own ENGINE-STATUS counts over the
window: its exact late count, the late notifications it could not send, and
its device health estimates; on the :NULL driver the last two are 0; each
read right after the player's count is reset and read, so the two windows
agree to within one STATUS round trip),
:SECONDS and :EVENTS-PER-SECOND, as given (the notes expected are their
product), :DENSE-SECONDS, the real seconds the window lasted, :DRIVER, the DRIVER
given, :PAUSES, a list of (seconds-into-the-run pause-seconds), oldest
first, :RING-FULL-RETRIES, the times a send found the engine's command ring
full, and the send timing of the measured notes (for finding where lateness
comes from): :SLOWEST-SENDS and :LONGEST-GAPS, the five slowest note sends
(the engine client's play and free) and the five longest gaps between one
send's end and the next one's start, each (seconds-into-the-run seconds),
largest first, and :LATE-SPAN, (first last) seconds into the run at which
notes were sent late, or NIL. On the :NULL driver the engine's clock does not advance, so few notes
are sent.

Examples (engine):
  (getf (gc-pause-run :seconds 1 :driver :null) :lookahead)
  => 1/5"
  (when (nami-play::active-scheduler)
    (error 'nami-play:play-error
           :detail "gc-pause-run needs no scheduler running: call shutdown-scheduler first"))
  (let* ((recorder (make-gc-recorder))
         (hook (lambda () (record-gc recorder)))
         (server nil)
         (report nil))
    (unwind-protect
         (unwind-protect
              (progn
                (setf server (engine:boot :driver driver))
                (engine:build-synthdef 'nami-measure-tone
                                       :block-size (engine:server-block-size server))
                (let* ((backend (make-instance 'counting-backend :server server))
                       (pattern (fast (* events-per-second (/ (* 4 60) +bpm+))
                                      (per-cycle (fields :instrument 'nami-measure-tone
                                                    :freq 440 :amp 1/10)))))
                  ;; Started here, with our counting backend, so that PLAY-PATTERN
                  ;; finds the scheduler running.
                  (nami-play::start-scheduler backend :lookahead lookahead :bpm +bpm+)
                  (multiple-value-bind (status swap) (nami-play:play-pattern 'measure pattern)
                    (when (eq status :scheduled)
                      (let ((due (nami-play:beats->seconds
                                  (nami-play::scheduler-transport nami-play::*scheduler*) swap))
                            (give-up (+ (get-internal-real-time)
                                        (* 10 internal-time-units-per-second))))
                        (loop while (and (< (nami-play::clock-seconds (backend-now backend)) due)
                                         (< (get-internal-real-time) give-up))
                              do (sleep 0.005)))))
                  (nami-play:reset-late-count)
                  (let ((status-before (engine:engine-status server))
                        (retries-before (engine::server-ring-full-retries server))
                        (events-before (notes-counted backend))
                        (started (get-internal-real-time)))
                    (setf (gc-recorder-start recorder) started
                          (gc-recorder-previous recorder) sb-ext:*gc-real-time*)
                    (push hook sb-ext:*after-gc-hooks*)
                    (start-timing backend)
                    (sleep seconds)
                    (multiple-value-bind (late dropped engine-late min-margin)
                        (nami-play:late-count)
                      ;; Read at once, so the engine's window ends where the
                      ;; player's does, give or take one round trip.
                      (let ((status (engine:engine-status server)))
                        (setf sb-ext:*after-gc-hooks* (remove hook sb-ext:*after-gc-hooks*))
                        (let* ((elapsed (units->seconds (- (get-internal-real-time) started)))
                               (events (- (notes-counted backend) events-before))
                               (pauses (recorded-pauses recorder))
                               (times (mapcar #'second pauses)))
                          (nami-play:shutdown-scheduler)
                          (setf report
                                (append
                                 (list :events events
                                       :gcs (length pauses)
                                       :worst-pause (if times (reduce #'max times) 0d0)
                                       :mean-pause (if times (/ (reduce #'+ times) (length times)) 0d0)
                                       :lookahead lookahead
                                       :late late :dropped dropped :engine-late engine-late
                                       :min-margin min-margin
                                       :engine-late-events
                                       (status-delta status-before status :late-events)
                                       :late-notifications-dropped
                                       (status-delta status-before status
                                                     :late-notifications-dropped)
                                       :likely-underruns
                                       (status-delta status-before status :likely-underruns)
                                       :late-callbacks
                                       (status-delta status-before status :late-callbacks)
                                       :ring-full-retries
                                       (- (engine::server-ring-full-retries server)
                                          retries-before)
                                       :seconds seconds
                                       :events-per-second events-per-second
                                       :dense-seconds elapsed
                                       :driver driver
                                       :pauses pauses)
                                 (timing-report backend)))))))))
           (setf sb-ext:*after-gc-hooks* (remove hook sb-ext:*after-gc-hooks*))
           (unwind-protect (nami-play:shutdown-scheduler)
             (when server (engine:quit server)))))
    (print-gc-report report)
    report))

(defun check-gc-report (report)
  "Returns REPORT, a plist from GC-PAUSE-RUN, when it passes every check;
otherwise signals an ERROR whose message names every check that failed:

- late: :LATE, :DROPPED, :ENGINE-LATE (the player's count of the engine's
  :LATE notifications) and :ENGINE-LATE-EVENTS (the engine's own exact count)
  must all be 0;
- events: unless :DRIVER is :NULL (whose clock does not advance), :EVENTS must
  be at least 9/10 of :SECONDS x :EVENTS-PER-SECOND, the notes expected;
- pause: :WORST-PAUSE must be below half the :LOOKAHEAD, on every driver.

A check whose fields are missing fails. lisp/patterns/test.sh measure-gc calls
it, so the run fails on any lateness, on too few notes sent, or on a GC pause
of half the lookahead or more.

Examples:
  (getf (check-gc-report '(:events 900 :seconds 1 :events-per-second 1000
                           :worst-pause 0.05 :lookahead 1/5
                           :late 0 :dropped 0 :engine-late 0 :engine-late-events 0))
        :events)
  => 900
  (handler-case (check-gc-report '(:events 1000 :seconds 1 :events-per-second 1000
                                   :worst-pause 0.05 :lookahead 1/5
                                   :late 0 :dropped 2 :engine-late 1 :engine-late-events 1))
    (error (c) (princ-to-string c)))
  => \"the GC pause run failed: late (dropped 2, engine-late 1, engine-late-events 1)\"
  (handler-case (check-gc-report '(:events 0 :seconds 1 :events-per-second 1000
                                   :driver :miniaudio :worst-pause 0.1d0 :lookahead 1/5
                                   :late 0 :dropped 0 :engine-late 0 :engine-late-events 0))
    (error (c) (princ-to-string c)))
  => \"the GC pause run failed: events (0 notes sent on the :MINIAUDIO driver, below 900, 9/10 of the 1000 expected); pause (worst pause 100.00 ms is not below 100.00 ms, half the lookahead)\"
  (getf (check-gc-report '(:events 0 :seconds 1 :events-per-second 1000
                           :driver :null :worst-pause 0.01 :lookahead 1/5
                           :late 0 :dropped 0 :engine-late 0 :engine-late-events 0))
        :driver)
  => :NULL"
  (let ((failures '()))
    (let ((bad (loop for key in '(:late :dropped :engine-late :engine-late-events)
                     for n = (getf report key)
                     unless (eql n 0)
                       collect (format nil "~(~A~) ~A" key n))))
      (when bad
        (push (format nil "late (~{~A~^, ~})" bad) failures)))
    (unless (eq (getf report :driver) :null)
      (let ((expected (expected-events report))
            (events (getf report :events)))
        (cond ((null expected)
               (push "events (the report has no :SECONDS or :EVENTS-PER-SECOND)" failures))
              ((not (realp events))
               (push "events (the report has no :EVENTS)" failures))
              ((< events (* 9/10 expected))
               (push (format nil "events (~D notes sent on the ~S driver, below ~D, 9/10 of the ~D expected)"
                             events (getf report :driver)
                             (ceiling (* 9/10 expected)) (round expected))
                     failures)))))
    (let ((limit (pause-limit report))
          (worst (getf report :worst-pause)))
      (cond ((null limit)
             (push "pause (the report has no :LOOKAHEAD)" failures))
            ((not (realp worst))
             (push "pause (the report has no :WORST-PAUSE)" failures))
            ((not (< worst limit))
             (push (format nil "pause (worst pause ~,2F ms is not below ~,2F ms, half the lookahead)"
                           (* 1000 worst) (* 1000 limit))
                   failures))))
    (when failures
      (error "the GC pause run failed: ~{~A~^; ~}" (nreverse failures)))
    report))

;;; Note cost

(defconstant +note-cost-limit-seconds+ 1/20000
  "The mean time a note's send may take: below 0.05 ms.")
(defconstant +note-cost-limit-bytes+ 16384
  "The bytes a note's send may cons: below 16 KB.")

(defun note-cost-run (&key (notes 5000) (segment 500) (warm-up 500))
  "Measures what one note costs to send through the engine backend's
BACKEND-NOTE (the engine client's PLAY at the onset and FREE at the end; not
the scheduler's own checks around it), on a freshly booted :NULL engine (no
audio device). That engine becomes the engine client's *SERVER*, and quitting
it at the end leaves *SERVER* NIL, even if another server was running before.
Notes go out in segments of SEGMENT, one a millisecond, onsets as exact
rationals starting a little ahead of the engine's clock, each freed half a
millisecond after its onset; after each segment the engine renders past it
(outside the measurement), so the client forgets the freed nodes, as in live
playback. WARM-UP notes are sent first and not measured. Each note's send is
timed on its own; the bytes are those consed by the whole process during each
segment's sends, including about 100 to 150 bytes a note of the measurement's
own (the timing and the onsets).

Returns, and prints, a plist: :NOTES, :MEAN-MS, :MEDIAN-MS, :P99-MS and
:WORST-MS (per note, in milliseconds), and :BYTES-PER-NOTE.

Examples (engine):
  (getf (note-cost-run :notes 10 :segment 5 :warm-up 0) :notes)
  => 10"
  (check-type notes (integer 1))
  (check-type segment (integer 1))
  (check-type warm-up (integer 0))
  (let ((server nil) (wav nil))
    (unwind-protect
         (let* ((server (setf server (engine:boot :driver :null)))
                (wav (setf wav (uiop:tmpize-pathname
                                (merge-pathnames "nami-note-cost.wav"
                                                 (uiop:temporary-directory)))))
                (rate (rational (engine:server-sample-rate server)))
                (block-size (engine:server-block-size server))
                (backend (make-engine-backend server))
                (times (make-array notes :element-type 'double-float))
                (args (list :freq 440 :amp 1/10))
                (bytes 0)
                (measured 0))
           (engine:build-synthdef 'nami-measure-tone :block-size block-size)
           (flet ((send-segment (n measure)
                    (let* ((base (+ (rational (backend-now backend)) 1/100))
                           (before (sb-ext:get-bytes-consed)))
                      (dotimes (k n)
                        (let* ((onset (+ base (/ k 1000)))
                               (start (real-seconds)))
                          (backend-note backend 'nami-measure-tone args onset (+ onset 1/2000))
                          (when measure
                            (setf (aref times measured) (- (real-seconds) start))
                            (incf measured))))
                      (when measure
                        (incf bytes (- (sb-ext:get-bytes-consed) before)))
                      (engine:await (engine:send-command
                                     server :render
                                     (+ (ceiling (* (+ base (/ n 1000) 1/100) rate))
                                        (* 2 block-size))
                                     (uiop:native-namestring wav) :f64)
                                    :timeout 30))))
             (loop for left = warm-up then (- left n)
                   for n = (min segment left)
                   while (plusp n) do (send-segment n nil))
             (loop for left = notes then (- left n)
                   for n = (min segment left)
                   while (plusp n) do (send-segment n t)))
           (let* ((sorted (sort (copy-seq times) #'<))
                  (ms (lambda (seconds) (* 1000 seconds)))
                  (report
                    (list :notes notes
                          :mean-ms (funcall ms (/ (reduce #'+ times) notes))
                          :median-ms (funcall ms (aref sorted (floor notes 2)))
                          :p99-ms (funcall ms (aref sorted (min (1- notes) (floor (* 99 notes) 100))))
                          :worst-ms (funcall ms (aref sorted (1- notes)))
                          :bytes-per-note (round bytes notes))))
             (format t "~&Note cost: ~D notes, mean ~,4F ms (limit: below ~,2F ms), median ~,4F ms, ~
p99 ~,4F ms, worst ~,2F ms, ~:D bytes a note (limit: below ~:D).~%"
                     notes (getf report :mean-ms) (* 1000 +note-cost-limit-seconds+)
                     (getf report :median-ms) (getf report :p99-ms) (getf report :worst-ms)
                     (getf report :bytes-per-note) +note-cost-limit-bytes+)
             report))
      (when server (engine:quit server))
      (when wav (uiop:delete-file-if-exists wav)))))

(defun check-note-cost-report (report)
  "Returns REPORT, a plist from NOTE-COST-RUN, when its :MEAN-MS is below
0.05 ms and its :BYTES-PER-NOTE below 16384 (16 KB); otherwise signals an
ERROR naming each limit missed. A missing field fails. lisp/patterns/test.sh
measure-note-cost calls it.

Examples:
  (getf (check-note-cost-report '(:mean-ms 0.01 :bytes-per-note 4000)) :mean-ms)
  => 0.01
  (handler-case (check-note-cost-report '(:mean-ms 0.05 :bytes-per-note 16384))
    (error (c) (princ-to-string c)))
  => \"the note cost run failed: mean (0.0500 ms is not below 0.05 ms); bytes (16384 a note is not below 16384)\"
  (handler-case (check-note-cost-report '(:mean-ms 0.01))
    (error (c) (princ-to-string c)))
  => \"the note cost run failed: bytes (the report has no :BYTES-PER-NOTE)\""
  (let ((failures '())
        (mean (getf report :mean-ms))
        (bytes (getf report :bytes-per-note)))
    (cond ((not (realp mean))
           (push "mean (the report has no :MEAN-MS)" failures))
          ((not (< (rational mean) (* 1000 +note-cost-limit-seconds+)))
           (push (format nil "mean (~,4F ms is not below ~,2F ms)"
                         mean (* 1000 +note-cost-limit-seconds+))
                 failures)))
    (cond ((not (realp bytes))
           (push "bytes (the report has no :BYTES-PER-NOTE)" failures))
          ((not (< bytes +note-cost-limit-bytes+))
           (push (format nil "bytes (~D a note is not below ~D)" bytes +note-cost-limit-bytes+)
                 failures)))
    (when failures
      (error "the note cost run failed: ~{~A~^; ~}" (nreverse failures)))
    report))

;;; Memory over a simulated long run

(defparameter *parts* 8)

(defun generator-pattern ()
  "Walk, markov and counter generators, one per part, 8 parts stacked, each
over eight onsets a cycle."
  (apply #'stack
         (loop for i below *parts*
               for structure = (fast 8 (per-cycle :x))
               for gen = (ecase (mod i 3)
                           (0 (walk structure :start 12 :max-step 2 :low 0 :high 24 :salt i))
                           (1 (markov structure '((0 1 2) (1 0 2 3) (2 0 1) (3 1)) :salt i))
                           (2 (counter structure :salt i)))
               collect (pmap (lambda (v) (fields :instrument 'nami-measure-tone
                                                 :freq (+ 200 (* 10 (mod v 24)))
                                                 :part i))
                             gen))))

(defun heap-now ()
  (sb-ext:gc :full t)
  (sb-kernel:dynamic-usage))

(defun render-beats (player table from to transport backend loop)
  "Renders the beats [FROM, TO) of PLAYER's table as one window. With LOOP
(start . end) the beats run round the loop: the window is cut at each pass
end, and each piece is rendered at its position inside the loop with that
pass's context."
  (if (null loop)
      (nami-play::render-window table from to transport backend nami-play:*log*)
      (let* ((ls (car loop)) (len (- (cdr loop) ls)) (a from))
        (loop while (< a to)
              do (let* ((pass (floor (- a ls) len))
                        (origin (+ ls (* pass len)))
                        (stop (min to (+ origin len))))
                   (setf (nami-play::player-context player)
                         (make-context :loop loop :pass pass))
                   (nami-play::render-window table (+ ls (- a origin)) (+ ls (- stop origin))
                                             transport backend nami-play:*log*)
                   (setf a stop))))))

(defun one-memory-run (hours bpm loop)
  "One run of MEMORY-RUN; returns its plist."
  (let* ((window (/ bpm 300))                 ; beats in 1/5 s
         (windows (ceiling (* hours 3600 5)))
         (per-sample 3000)                    ; windows in 10 simulated minutes
         (table (nami-play::make-player-table))
         (backend (make-instance 'discarding-backend))
         (transport (nami-play:make-transport :bpm bpm :origin 0))
         (player (progn (nami-play::publish-player table 'memory (generator-pattern) 0
                                                   (make-context :loop loop))
                        (gethash 'memory table)))
         (base (heap-now))
         (started (get-internal-real-time))
         (samples (list (list :minutes 0 :heap base :growth 0
                              :cache (nami-patterns::%generator-cache-size)))))
    (flet ((sample (k)
             (let ((heap (heap-now)))
               (push (list :minutes (float (/ k 300) 1d0) :heap heap
                           :growth (- heap base)
                           :cache (nami-patterns::%generator-cache-size))
                     samples))))
      (dotimes (k windows)
        (render-beats player table (* k window) (min (* (1+ k) window) (* windows window))
                      transport backend loop)
        (when (zerop (mod (1+ k) per-sample))
          (sample (1+ k))))
      (unless (zerop (mod windows per-sample))
        (sample windows)))
    (list :loop loop
          :notes (discarded-count backend)
          :passes (when loop
                    (ceiling (* windows window) (- (cdr loop) (car loop))))
          :elapsed (units->seconds (- (get-internal-real-time) started))
          :samples (nreverse samples))))

(defun print-memory-report (report)
  (format t "~&Memory run: ~A hours at ~A bpm.~%" (getf report :hours) (getf report :bpm))
  (dolist (run (getf report :runs))
    (format t "~%  loop ~S: ~:D notes discarded~@[, ~D passes~], ~,1F s of real time.~%"
            (getf run :loop) (getf run :notes) (getf run :passes) (getf run :elapsed))
    (format t "  ~10@A ~14@A ~14@A ~12@A~%" "minutes" "heap (bytes)" "growth" "cache states")
    (dolist (s (getf run :samples))
      (format t "  ~10,1F ~14:D ~14:D ~12:D~%"
              (getf s :minutes) (getf s :heap) (getf s :growth) (getf s :cache)))))

(defun memory-run (&key (hours 1) (bpm 120) loop quiet)
  "Renders a generator-heavy pattern (WALK, MARKOV and COUNTER stacked over 8
parts, 64 notes a cycle) offline for HOURS of simulated time at BPM, without
the engine: the notes go to a backend that counts and drops them. It steps
RENDER-WINDOW over consecutive windows of a fifth of a second, single-threaded
and in exact beats. Unless LOOP is given, it runs twice: free-running, and
with the loop (0 . 16), where each pass of the loop is a new pass of the
generators. A given LOOP, a cons (start . end) of beats, is the only run; its
passes follow one another, each with its own context.

At the start and every simulated 10 minutes (and at the end) it takes a
sample: the heap in use after a full GC, its growth since the start, and the
generator checkpoint-cache size (the states stored, over every generator alive).

Returns, and unless QUIET prints as a table, a plist: :HOURS, :BPM and :RUNS,
a list with one plist per run: :LOOP, :NOTES (discarded), :PASSES (NIL when
free-running), :ELAPSED (real seconds) and :SAMPLES, a list of plists with
:MINUTES, :HEAP (bytes), :GROWTH and :CACHE.

Examples:
  (getf (memory-run :hours 1/3600 :quiet t) :hours)
  => 1/3600
  (length (getf (first (getf (memory-run :hours 1/3600 :quiet t) :runs)) :samples))
  => 2"
  (let ((report (list :hours hours :bpm bpm
                      :runs (mapcar (lambda (l) (one-memory-run hours bpm l))
                                    (if loop (list loop) (list nil '(0 . 16)))))))
    (unless quiet (print-memory-report report))
    report))

;;; The first step after a stall
;;;
;;; A stall skips the missed span without querying it (SCHEDULER-STEP), but a
;;; generator still steps through every onset it missed when it is next
;;; queried, so the first window after a long stall can cost far more than
;;; usual, more the denser the pattern.

(defclass manual-counting-backend (discarding-backend)
  ((now :initform 0 :accessor manual-now))
  (:documentation "A backend that counts and drops every note, with a manual
clock (MANUAL-NOW) and a lead of 0: no engine and no audio device."))

(defmethod backend-now ((b manual-counting-backend)) (manual-now b))
(defmethod nami-play:backend-lead ((b manual-counting-backend)) 0)

(defun stall-pattern (events-per-second)
  "A stepped generator, WALK, over EVENTS-PER-SECOND onsets a second at
+BPM+, as GC-PAUSE-RUN builds its density."
  (pmap (lambda (v) (fields :instrument 'nami-measure-tone :freq (+ 200 (* 10 v))))
        (walk (fast (* events-per-second (/ (* 4 60) +bpm+)) (per-cycle :x))
              :start 12 :max-step 2 :low 0 :high 24)))

(defun one-stall-run (events-per-second gap lookahead quiet)
  (let* ((log (nami-play:make-rate-limited-log
               :stream (if quiet (make-broadcast-stream) *standard-output*)))
         (backend (make-instance 'manual-counting-backend))
         (s (nami-play::make-scheduler backend :lookahead lookahead :bpm +bpm+ :log log))
         (tick 1/50))
    (let ((nami-play::*scheduler* s))
      (nami-play:play-pattern 'stall (stall-pattern events-per-second))
      ;; One second of ordinary steps first, so the walk and the scheduler are
      ;; warm and the generator's cache holds a recent state.
      (loop for now from 0 to 1 by tick
            do (setf (manual-now backend) now)
               (nami-play::scheduler-step s))
      (let ((warm-notes (discarded-count backend)))
        (incf (manual-now backend) gap)
        (sb-ext:gc :full t)
        (let* ((bytes-before (sb-ext:get-bytes-consed))
               (start (real-seconds))
               (sent (nami-play::scheduler-step s))
               (seconds (- (real-seconds) start))
               (bytes (- (sb-ext:get-bytes-consed) bytes-before)))
          (incf (manual-now backend) tick)
          (let* ((start2 (real-seconds))
                 (sent2 (nami-play::scheduler-step s))
                 (seconds2 (- (real-seconds) start2)))
            (multiple-value-bind (late dropped engine-late margin beats stalled-seconds)
                (nami-play:late-count)
              (declare (ignore engine-late margin))
              (list :events-per-second events-per-second :gap gap :lookahead lookahead
                    :first-step-seconds seconds :bytes-consed bytes :notes-sent sent
                    :next-step-seconds seconds2 :next-notes-sent sent2
                    :warm-up-notes warm-notes
                    :late late :dropped dropped
                    :stalled-beats beats :stalled-seconds stalled-seconds))))))))

(defun print-stall-report (reports)
  (format t "~&Stall run: the first scheduler step after a stall, on a counting backend with a manual clock (no engine).~%")
  (dolist (r reports)
    (format t "~%  ~D notes/s, a ~D s stall: first step ~,4F s (~:[within~;MORE than~] one lookahead, ~,2F s), ~:D bytes consed, ~D notes sent.~%"
            (getf r :events-per-second) (getf r :gap) (getf r :first-step-seconds)
            (> (getf r :first-step-seconds) (getf r :lookahead))
            (float (getf r :lookahead) 1d0)
            (getf r :bytes-consed) (getf r :notes-sent))
    (format t "    next step ~,4F s, ~D notes sent; skipped ~,1F beats (~,1F s); late ~D, dropped ~D.~%"
            (getf r :next-step-seconds) (getf r :next-notes-sent)
            (getf r :stalled-beats) (getf r :stalled-seconds)
            (getf r :late) (getf r :dropped))))

(defun stall-run (&key (densities '(16 1000)) (gap 3600) (lookahead 1/5) quiet)
  "Measures the first scheduler step after a stall of GAP seconds, for a
stepped generator (WALK) at each of DENSITIES, in notes a second at 120 bpm.
No engine and no audio device: a scheduler is made on a backend that counts
and drops the notes, with a manual clock. Its pattern is played, it is stepped
once a tick for one second, then its clock jumps GAP seconds and the next step
(a stall, which skips ahead) is timed, with the bytes it conses; the step after
it, one tick later, is timed too. The global scheduler is untouched.

Returns, and unless QUIET prints, a list with a plist per density:
:EVENTS-PER-SECOND, :GAP, :LOOKAHEAD, :FIRST-STEP-SECONDS (real seconds),
:BYTES-CONSED, :NOTES-SENT, :NEXT-STEP-SECONDS, :NEXT-NOTES-SENT,
:WARM-UP-NOTES, :LATE and :DROPPED (from LATE-COUNT), and :STALLED-BEATS and
:STALLED-SECONDS (its stall totals). Nothing is checked: the numbers are only
reported.

Examples:
  (getf (first (stall-run :densities '(16) :gap 10 :quiet t)) :gap)
  => 10"
  (let ((reports (mapcar (lambda (d) (one-stall-run d gap lookahead quiet)) densities)))
    (unless quiet (print-stall-report reports))
    reports))
