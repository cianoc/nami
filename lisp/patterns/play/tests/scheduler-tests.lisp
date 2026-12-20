(in-package #:nami-play/tests)

;;; The scheduler, driven step by step with the recording backend's manual
;;; clock (tests bind the global scheduler so the public API uses it), and
;;; once as a real thread on wall time.

(defmacro with-scheduler ((var backend &rest args) &body body)
  "Binds VAR to a manual scheduler on BACKEND, made the global one, with a
quiet log (unless ARGS give a :LOG) and the default tempo."
  `(let* ((nami-play::*tempo* 120)
          (,var (nami-play::make-scheduler ,backend ,@args :log (quiet-log)))
          (nami-play::*scheduler* ,var))
     ,@body))

(defun step-at (scheduler backend now)
  (setf (backend-now backend) now)
  (multiple-value-list (nami-play::scheduler-step scheduler)))

(defun dense (freq)
  "Four onsets a beat: one every 1/8 s at 120 bpm."
  (nami-patterns:fast 16 (tone freq)))

(define-test step-advances
  :parent nami-play/tests
  (let ((backend (make-recording-backend)))
    (with-scheduler (s backend :lookahead 1/5)
      (is eq :scheduled (play-pattern 'a (nami-patterns:fast 64 (tone 1))))
      ;; 0 beats is at 1/5 s (the start plus one lookahead). Each step renders
      ;; from the horizon to the beat at now + lookahead.
      (is equal '(0 0 0) (step-at s backend 0))
      ;; Onsets every 1/16 beat: k = 0..3 in [0, 1/5), k = 4..6 in [1/5, 2/5).
      (is equal '(4 0 1/5) (step-at s backend 1/10))
      (is equal '(3 1/5 2/5) (step-at s backend 1/5))
      ;; A clock that does not advance (or goes back) sends nothing.
      (is equal '(0 2/5 2/5) (step-at s backend 1/5))
      (is equal '(0 2/5 2/5) (step-at s backend 1/10))
      ;; Onsets every 1/16 beat in [0, 2/5): k = 0..6, each once, at 1/5 + k/32 s.
      (is equal (loop for k from 0 to 6 collect (+ 1/5 (/ k 32)))
          (onsets backend))
      ;; The smallest margin: onset 1/5 sent at 1/10 s, lead 0.
      (is equal '(0 0 0 1/10 0 0) (multiple-value-list (late-count))))))

(define-test stall-late-and-dropped
  :parent nami-play/tests
  (let ((backend (make-recording-backend)))
    (with-scheduler (s backend :lookahead 1/5)
      (play-pattern 'a (dense 1))
      (step-at s backend 0)
      (step-at s backend 1/10)
      (step-at s backend 1/5)
      (is equal '(1/5 13/40) (onsets backend))
      ;; A delay of 1 s after the last step. The horizon, 2/5 beats, is at
      ;; 2/5 s, exactly four lookaheads before now (6/5 s): not a stall, so
      ;; nothing is skipped (a longer gap skips ahead: see the stall tests).
      ;; The window is [2/5, 12/5) beats, onsets k/4 for k = 2..9 at
      ;; 1/5 + k/8 s. Onsets before 1 s (k = 2..6) are more than a lookahead
      ;; late and dropped; k = 7 (43/40 s) is late but sent; k = 8 (6/5 s,
      ;; exactly now) and k = 9 are on time.
      (is equal '(3 2/5 12/5) (step-at s backend 6/5))
      (is equal '(1/5 13/40 43/40 6/5 53/40) (onsets backend))
      ;; The late note's margin: 43/40 - 6/5 = -1/8.
      (is equal '(1 5 0 -1/8 0 0) (multiple-value-list (late-count)))
      (reset-late-count)
      (is equal '(0 0 0 nil 0 0) (multiple-value-list (late-count))))))

;;; Stalls: a step whose horizon is more than +STALL-LOOKAHEADS+ lookaheads
;;; before its clock reading skips ahead to the beat at that reading. With
;;; the default lookahead of 1/5 s that is 4/5 s. (SEQ A B C D) at 120 bpm
;;; has an onset every beat, every 1/2 s; 0 beats is at 1/5 s.

(defun four-tones (&optional (base 1))
  (nami-patterns:seq (tone base) (tone (+ base 1)) (tone (+ base 2)) (tone (+ base 3))))

(defun stall-count (scheduler)
  "The occurrences logged under the stall key."
  (or (cdr (assoc '(:scheduler :stall) (log-counts (nami-play::scheduler-log scheduler))
                  :test #'equal))
      0))

(defun stall-totals ()
  "LATE-COUNT's STALLED-BEATS and STALLED-SECONDS."
  (nthcdr 4 (multiple-value-list (late-count))))

(defun started-seq (s backend)
  "Plays FOUR-TONES as player A and steps at 0 and 1/10 s: 0 beats (1/5 s)
is sent and the horizon is 1/5 beats, at 3/10 s."
  (play-pattern 'a (four-tones))
  (step-at s backend 0)
  (step-at s backend 1/10)
  (assert (equal '(1/5) (onsets backend)))
  (assert (= 1/5 (nami-play::scheduler-horizon s))))

(define-test stall-below-threshold-renders-the-gap
  :parent nami-play/tests
  (let ((backend (make-recording-backend)))
    (with-scheduler (s backend :lookahead 1/5)
      (started-seq s backend)
      ;; A 0.5 s gap from the horizon (3/10 s) to now (4/5 s): the window
      ;; [1/5, 8/5) holds 1 beats, at 7/10 s, 1/10 s late: sent and late.
      (is equal '(1 1/5 8/5) (step-at s backend 4/5))
      ;; Another 0.5 s gap, from 1 s to 3/2 s: 2 beats, at 6/5 s, is 3/10 s
      ;; late, more than a lookahead: dropped. The window still covers it.
      (is equal '(0 8/5 3) (step-at s backend 3/2))
      (is equal '(1/5 7/10) (onsets backend))
      (is equal '(1 1 0 -1/10 0 0) (multiple-value-list (late-count)))
      (is = 0 (stall-count s)))))

(define-test stall-skips-ahead
  :parent nami-play/tests
  (let* ((out (make-string-output-stream))
         (backend (make-recording-backend)))
    (with-scheduler (s backend :lookahead 1/5
                       :log (make-rate-limited-log :stream out))
      (started-seq s backend)
      (is equal '(0 0 0 1/10 0 0) (multiple-value-list (late-count)))
      ;; 10 s later. The horizon (1/5 beats, 3/10 s) is 49/5 s behind now
      ;; (101/10 s): a stall. The horizon moves to the beat at now, 99/5, and
      ;; the window is [99/5, 101/5): 20 beats, at 51/5 s.
      (is equal '(1 99/5 101/5) (step-at s backend 101/10))
      (let* ((onset (car (last (onsets backend))))
             (beat (seconds->beats (nami-play::scheduler-transport s) onset)))
        ;; Nothing before now is sent; the first note is on the grid.
        (is = 2 (length (onsets backend)))
        (true (>= onset 101/10))
        (is = 20 beat)
        (true (integerp beat))
        (is = 1 (car (last (freqs backend)))))
      ;; Nothing counts as late or dropped; the skipped span is the stall
      ;; total: beats 1/5 to 99/5, 98/5 beats, 49/5 s.
      (is equal '(0 0 0 1/10 98/5 49/5) (multiple-value-list (late-count)))
      (is = 1 (stall-count s))
      (let ((text (get-output-stream-string out)))
        (true (search "stalled 9.8 s; skipped beats 1/5–99/5" text) "~S" text)
        (is = 1 (count #\Newline text)))
      ;; The next step goes on as usual.
      (is equal '(0 101/5 102/5) (step-at s backend 102/10))
      (is equal '(98/5 49/5) (stall-totals)))))

(defun spy-pattern (spans)
  "A pattern with no events that pushes each span it is queried over onto
the CAR of SPANS."
  (nami-patterns:make-pattern
   (lambda (start end ctx emit)
     (declare (ignore ctx emit))
     (push (list start end) (car spans)))))

(define-test stall-does-not-query-the-skipped-span
  :parent nami-play/tests
  (let ((backend (make-recording-backend))
        (spans (list '())))
    (with-scheduler (s backend :lookahead 1/5)
      (install (nami-play::scheduler-players s) 'spy (spy-pattern spans))
      (started-seq s backend)
      (setf (car spans) '())
      (step-at s backend 101/10)
      (true (car spans))
      (dolist (span (car spans))
        (true (>= (first span) 99/5) "queried ~S" span)))))

(define-test stalls-sum-and-reset
  :parent nami-play/tests
  (let ((backend (make-recording-backend)))
    (with-scheduler (s backend :lookahead 1/5)
      (started-seq s backend)
      (step-at s backend 101/10)
      (is equal '(98/5 49/5) (stall-totals))
      ;; The horizon is 101/5 beats, at 103/10 s; now 201/10 s: 199/5 beats.
      (is equal '(1 199/5 201/5) (step-at s backend 201/10))
      (is equal '(196/5 98/5) (stall-totals))
      (is = 2 (stall-count s))
      (reset-late-count)
      (is equal '(0 0 0 nil 0 0) (multiple-value-list (late-count))))))

(define-test stall-performs-pending-swap
  :parent nami-play/tests
  (let ((backend (make-recording-backend)))
    (with-scheduler (s backend :lookahead 1/5)
      (started-seq s backend)
      ;; The replacement swaps at 4 beats, inside the span the stall skips.
      (is equal '(:scheduled 4) (multiple-value-list (play-pattern 'a (four-tones 5))))
      (step-at s backend 101/10)
      (let ((player (gethash 'a (nami-play::scheduler-players s))))
        (is eq nil (nami-play::player-pending player))
        (is = 5 (car (last (freqs backend))))
        (step-at s backend 106/10)
        (is = 6 (car (last (freqs backend))))))))

(define-test stall-threshold
  :parent nami-play/tests
  ;; Exactly four lookaheads (4/5 s) from the horizon (3/10 s) is not a
  ;; stall: the window [1/5, 11/5) is rendered; 1 beats (7/10 s) is dropped
  ;; and 2 beats (6/5 s) sent.
  (let ((backend (make-recording-backend)))
    (with-scheduler (s backend :lookahead 1/5)
      (started-seq s backend)
      (is equal '(1 1/5 11/5) (step-at s backend 11/10))
      (is equal '(0 1 0 1/10 0 0) (multiple-value-list (late-count)))
      (is = 0 (stall-count s))))
  ;; A millisecond more is: the horizon moves to 901/500 beats (the beat at
  ;; 1101/1000 s), skipping 801/500 beats, 801/1000 s; nothing is dropped.
  (let ((backend (make-recording-backend)))
    (with-scheduler (s backend :lookahead 1/5)
      (started-seq s backend)
      (is equal '(1 901/500 1101/500) (step-at s backend 1101/1000))
      (is equal '(0 0 0 99/1000 801/500 801/1000) (multiple-value-list (late-count)))
      (is = 1 (stall-count s)))))

(defclass flaky-backend (recording-backend)
  ((calls :initform 0 :accessor flaky-calls))
  (:documentation "Signals on every third note."))

(defmethod backend-note ((b flaky-backend) instrument args onset end)
  (when (zerop (mod (incf (flaky-calls b)) 3))
    (error "flaky backend"))
  (call-next-method))

(define-test backend-errors-contained
  :parent nami-play/tests
  (let ((backend (make-instance 'flaky-backend)))
    (with-scheduler (s backend :lookahead 1/5)
      (play-pattern 'a (dense 1))
      (loop for now from 0 to 2 by 1/10
            do (step-at s backend now))
      ;; Up to 11/5 s: onsets 1/5 + k/8 < 11/5, k = 0..15.
      (is = 16 (flaky-calls backend))
      (is = 11 (length (recording-notes backend)))
      (let ((counts (log-counts (nami-play::scheduler-log s))))
        (is = 1 (length counts))
        (is = 5 (cdr (first counts)))))))

(define-test stop-and-stop-all
  :parent nami-play/tests
  (let ((backend (make-recording-backend)))
    (with-scheduler (s backend :lookahead 1/5)
      (is equal '(:scheduled 0) (multiple-value-list (play-pattern 'a (dense 1))))
      (play-pattern 'b (dense 2))
      (play-pattern 'c (dense 3))
      (is equal '(a b c) (sort (pattern-players) #'string< :key #'symbol-name))
      (step-at s backend 0)
      (step-at s backend 1)
      (is equal '(1 2 3) (sort (remove-duplicates (freqs backend)) #'<))
      (stop-pattern 'a)
      (is equal '(b c) (sort (pattern-players) #'string< :key #'symbol-name))
      (let ((before (length (recording-notes backend))))
        (step-at s backend 2)
        (let ((new (nthcdr before (freqs backend))))
          (true new)
          (is equal '(2 3) (sort (remove-duplicates new) #'<))))
      (stop-all-patterns)
      (is equal '() (pattern-players))
      (let ((before (length (recording-notes backend))))
        (step-at s backend 3)
        (is = before (length (recording-notes backend))))
      ;; A failing trial keeps the old state; the condition is the third value.
      (multiple-value-bind (status swap condition) (play-pattern 'q (boom))
        (is eq :kept status)
        (is eq nil swap)
        (true (typep condition 'error)))
      (is equal '() (pattern-players)))))

(define-test seed-reaches-player
  :parent nami-play/tests
  (let ((backend (make-recording-backend)))
    (with-scheduler (s backend :lookahead 1/5)
      (flet ((player () (gethash 'a (nami-play::scheduler-players s))))
        (play-pattern 'a (dense 1) :seed 7)
        (is = 7 (nami-patterns:context-seed (nami-play::player-pending-context (player))))
        (step-at s backend 1)
        (is = 7 (nami-patterns:context-seed (nami-play::player-context (player))))
        ;; A replacement's seed applies from its swap.
        (is equal '(:scheduled 4) (multiple-value-list (play-pattern 'a (dense 2) :seed 8)))
        (is = 7 (nami-patterns:context-seed (nami-play::player-context (player))))
        (is = 8 (nami-patterns:context-seed (nami-play::player-pending-context (player))))
        (step-at s backend 3)
        (is = 8 (nami-patterns:context-seed (nami-play::player-context (player))))))))

(define-test tempo-at-horizon
  :parent nami-play/tests
  (let ((backend (make-recording-backend)))
    (with-scheduler (s backend :lookahead 1/5)
      (play-pattern 'a (dense 1))
      (is = 120 (pattern-tempo))
      (step-at s backend 0)
      (step-at s backend 1/10)
      (step-at s backend 1/5)
      (let ((sent (recording-notes backend)))
        (is equal '(1/5 13/40) (onsets backend))
        ;; The horizon is 2/5 beats, at 2/5 s. From there a beat is 1 s.
        (is = 60 (setf (pattern-tempo) 60))
        (is = 60 (pattern-tempo))
        ;; Now 1/2: the window is [2/5, 7/10) beats; onset 1/2 beat at 1/2 s
        ;; (at 120 bpm it would have been 9/20 s).
        (is equal '(1 2/5 7/10) (step-at s backend 1/2))
        (is equal sent (subseq (recording-notes backend) 0 2))
        (is equal '(1/5 13/40 1/2) (onsets backend))
        ;; The note's end follows the new tempo too: 1/4 beat = 1/4 s.
        (is = 3/4 (fourth (third (recording-notes backend)))))
      (fail (setf (pattern-tempo) 60.0) 'nami-patterns:time-not-rational)
      (fail (setf (pattern-tempo) 0) 'nami-patterns:pattern-error)
      (is = 60 (pattern-tempo)))))

(define-test no-server
  :parent nami-play/tests
  (let ((nami-play::*scheduler* nil)
        (server (find-symbol "*SERVER*" (nami-play::engine-package))))
    (progv (list server) (list nil)
      (fail (play-pattern 'a (tone 1)) 'play-error))
    (is eq nil nami-play::*scheduler*)
    (is equal '() (pattern-players))
    (is equal '(0 0 0 nil 0 0) (multiple-value-list (late-count)))
    (is eq nil (shutdown-scheduler))))

(defclass wall-backend (recording-backend) ()
  (:documentation "A recording backend whose clock is wall time, exact."))

(defmethod backend-now ((b wall-backend))
  (/ (get-internal-real-time) internal-time-units-per-second))

(define-test thread-runs
  :parent nami-play/tests
  (let* ((hook-symbol (find-symbol "*NOTIFICATION-HOOK*" (nami-play::engine-package)))
         (original (symbol-value hook-symbol))
         (seen '())
         (previous (lambda (n) (push n seen)))
         (backend (make-instance 'wall-backend))
         (nami-play::*scheduler* nil)
         (nami-play::*tempo* 120))
    (setf (symbol-value hook-symbol) previous)
    (unwind-protect
         ;; As PLAY-PATTERN does when it starts the scheduler: the player
         ;; goes in at horizon 0, then the thread starts.
         (let ((s (nami-play::make-scheduler backend :log (quiet-log))))
           (setf nami-play::*scheduler* s)
           (is equal '(:scheduled 0)
               (multiple-value-list (play-pattern 'a (nami-patterns:fast 64 (tone 1)))))
           (is eq s (nami-play::launch-scheduler s))
           (true (sb-thread:thread-alive-p (nami-play::scheduler-thread s)))
           ;; The scheduler's hook counts :late and chains to the previous one,
           ;; a hook of the user's, not the client's default printer.
           (true (not (eq previous (symbol-value hook-symbol))))
           (funcall (symbol-value hook-symbol) '(:late :node-id 1 :late-by 10))
           (funcall (symbol-value hook-symbol) '(:error :kind 1 :node-id 2 :message "x"))
           (is = 2 (length seen))
           (is = 1 (nth-value 2 (late-count)))
           (sleep 1/2)
           (let ((thread (nami-play::scheduler-thread s)))
             (is eq nil (shutdown-scheduler))
             (false (sb-thread:thread-alive-p thread)))
           (is eq previous (symbol-value hook-symbol))
           ;; Idempotent.
           (is eq nil (shutdown-scheduler))
           (let ((n (length (recording-notes backend))))
             (true (plusp n))
             (is = n (length (remove-duplicates (onsets backend))))
             ;; Nothing more arrives after shutdown.
             (sleep 1/10)
             (is = n (length (recording-notes backend))))
           (is equal '() (pattern-players)))
      (shutdown-scheduler)
      (setf (symbol-value hook-symbol) original))))

(define-test thread-survives-errors
  :parent nami-play/tests
  (let* ((backend (make-instance 'wall-backend))
         (nami-play::*scheduler* nil)
         (nami-play::*tempo* 120))
    (unwind-protect
         (let ((s (nami-play::make-scheduler backend :log (quiet-log))))
           ;; A player whose query fails on every window, installed directly.
           (setf (gethash 'q (nami-play::scheduler-players s))
                 (nami-play::make-player 'q (boom) nil 0 (nami-patterns:make-context)))
           (setf nami-play::*scheduler* s)
           (play-pattern 'a (nami-patterns:fast 64 (tone 1)))
           (nami-play::launch-scheduler s)
           (sleep 3/10)
           (true (sb-thread:thread-alive-p (nami-play::scheduler-thread s)))
           (true (plusp (length (recording-notes backend))))
           (true (plusp (reduce #'+ (log-counts (nami-play::scheduler-log s)) :key #'cdr))))
      (shutdown-scheduler))))

(define-test launch-reanchors
  :parent nami-play/tests
  ;; Time spent before the thread starts (building instruments) moves 0 beats.
  (let* ((backend (make-recording-backend))
         (nami-play::*scheduler* nil)
         (nami-play::*tempo* 120)
         (s (nami-play::make-scheduler backend :log (quiet-log) :lookahead 1/5)))
    (is = 1/5 (beats->seconds (nami-play::scheduler-transport s) 0))
    (setf nami-play::*scheduler* s)
    (play-pattern 'a (dense 1))
    (setf (backend-now backend) 10)
    (unwind-protect
         (progn
           (nami-play::launch-scheduler s)
           (is = 51/5 (beats->seconds (nami-play::scheduler-transport s) 0))
           (setf (backend-now backend) 101/10)
           (sleep 1/5))
      (shutdown-scheduler))
    (is = 51/5 (third (first (recording-notes backend))))))

(defclass raising-backend (wall-backend)
  ((raise :initform nil :accessor raise-type)
   (stall :initform nil :accessor stall-seconds)
   (stalling :initform nil :accessor stalling-p))
  (:documentation "Once RAISE-TYPE is set, every note signals a condition of
that type with ERROR. Once STALL-SECONDS is set, every note first sleeps
that long, with STALLING-P true while it sleeps."))

(defmethod backend-note ((b raising-backend) instrument args onset end)
  (let ((stall (stall-seconds b)))
    (when stall
      (setf (stalling-p b) t)
      (unwind-protect (sleep stall)
        (setf (stalling-p b) nil))))
  (when (raise-type b)
    (error (raise-type b)))
  (call-next-method))

(define-condition test-serious (serious-condition) ()
  (:documentation "A serious condition that is not an error, as a
STORAGE-CONDITION or an interactive interrupt is."))

(defun thread-stops-on (type)
  "Runs a scheduler thread whose backend starts signalling TYPE, and checks
that the thread ends by itself, cleanly. Returns the log's keys."
  (let* ((hook-symbol (find-symbol "*NOTIFICATION-HOOK*" (nami-play::engine-package)))
         (original (symbol-value hook-symbol))
         (backend (make-instance 'raising-backend))
         (nami-play::*scheduler* nil)
         (nami-play::*tempo* 120)
         (log (quiet-log)))
    (unwind-protect
         (let ((s (nami-play::make-scheduler backend :log log)))
           (setf nami-play::*scheduler* s)
           (play-pattern 'a (dense 1))
           (nami-play::launch-scheduler s)
           (setf (raise-type backend) type)
           (sb-thread:join-thread (nami-play::scheduler-thread s) :default nil :timeout 5)
           (false (sb-thread:thread-alive-p (nami-play::scheduler-thread s)))
           (is eq original (symbol-value hook-symbol))
           (is eq nil (nami-play::active-scheduler))
           (is equal '() (pattern-players))
           (mapcar #'car (log-counts log)))
      (shutdown-scheduler)
      (setf (symbol-value hook-symbol) original))))

(define-test engine-gone-stops-thread
  :parent nami-play/tests
  (let ((gone (find-symbol "ENGINE-GONE" (nami-play::engine-package))))
    (true (find gone (thread-stops-on gone) :key #'second))))

(define-test serious-condition-stops-thread
  :parent nami-play/tests
  (true (find 'test-serious (thread-stops-on 'test-serious) :key #'second)))

(define-test active-scheduler-needs-live-thread
  :parent nami-play/tests
  (let* ((s (nami-play::make-scheduler (make-recording-backend) :log (quiet-log)))
         (nami-play::*scheduler* s))
    ;; A manual scheduler (no thread) is active; one whose thread has ended
    ;; without being marked stopped is not.
    (is eq s (nami-play::active-scheduler))
    (let ((thread (sb-thread:make-thread (lambda () nil))))
      (sb-thread:join-thread thread)
      (setf (nami-play::scheduler-thread s) thread))
    (is eq nil (nami-play::active-scheduler))))

;;; On macOS the scheduler thread runs at user-interactive quality of service;
;;; elsewhere nothing is set. A backend reads its thread's class from inside
;;; the scheduler thread (found by its name: the caller's thread reads the
;;; clock too).
(defclass qos-backend (recording-backend)
  ((seen :initform nil :accessor seen-qos)))

(defmethod backend-now ((b qos-backend))
  (when (equal (sb-thread:thread-name sb-thread:*current-thread*) "nami-play scheduler")
    (setf (seen-qos b) (list (nami-play::current-thread-qos-class))))
  (call-next-method))

(define-test scheduler-thread-qos
  :parent nami-play/tests
  (let ((backend (make-instance 'qos-backend))
        (nami-play::*scheduler* nil)
        (nami-play::*tempo* 120))
    (unwind-protect
         (progn
           (nami-play::start-scheduler backend :log (quiet-log))
           (let ((give-up (+ (get-internal-real-time) (* 5 internal-time-units-per-second))))
             (loop until (or (seen-qos backend) (> (get-internal-real-time) give-up))
                   do (sleep 1/1000))))
      (shutdown-scheduler))
    (true (seen-qos backend))
    #+darwin (is = #x21 (first (seen-qos backend)))
    #-darwin (is eq nil (first (seen-qos backend)))))

(define-test shutdown-join-timeout
  :parent nami-play/tests
  (let* ((hook-symbol (find-symbol "*NOTIFICATION-HOOK*" (nami-play::engine-package)))
         (original (symbol-value hook-symbol))
         (backend (make-instance 'raising-backend))
         (nami-play::*scheduler* nil)
         (nami-play::*tempo* 120)
         (nami-play::*join-timeout* 1/5)
         (log (quiet-log))
         (thread nil))
    (unwind-protect
         (let ((s (nami-play::make-scheduler backend :log log)))
           (setf nami-play::*scheduler* s)
           (play-pattern 'a (dense 1))
           (nami-play::launch-scheduler s)
           (setf thread (nami-play::scheduler-thread s))
           ;; A note that takes a second: the thread cannot be joined in 1/5 s.
           (setf (stall-seconds backend) 1)
           ;; Wait until the thread is inside a stalled note (a fixed sleep
           ;; raced the next note), for at most 5 s.
           (let ((give-up (+ (get-internal-real-time)
                             (* 5 internal-time-units-per-second))))
             (loop until (or (stalling-p backend)
                             (> (get-internal-real-time) give-up))
                   do (sleep 1/1000)))
           (true (stalling-p backend))
           (let ((start (get-internal-real-time)))
             (is eq nil (shutdown-scheduler))
             (true (< (- (get-internal-real-time) start)
                      (* 9/10 internal-time-units-per-second))))
           (is eq original (symbol-value hook-symbol))
           (is eq nil (nami-play::active-scheduler))
           (true (find :join-timeout (mapcar #'car (log-counts log)) :key #'second)))
      (setf (stall-seconds backend) nil)
      (when thread
        (sb-thread:join-thread thread :default nil :timeout 5))
      (setf (symbol-value hook-symbol) original))
    (false (sb-thread:thread-alive-p thread))))

(defun live-scheduler-threads ()
  (remove-if-not (lambda (thread)
                   (and (equal (sb-thread:thread-name thread) "nami-play scheduler")
                        (sb-thread:thread-alive-p thread)))
                 (sb-thread:list-all-threads)))

;;; A pattern function that calls PLAY-PATTERN in the scheduler thread, caught
;;; by a shutdown: the shutdown must not hold the API lock while it joins (the
;;; thread would wait for it until the join timed out), and the thread must
;;; not start a new scheduler once this one is stopped.
(define-test shutdown-with-play-pattern-in-thread
  :parent nami-play/tests
  (let* ((hook-symbol (find-symbol "*NOTIFICATION-HOOK*" (nami-play::engine-package)))
         (original (symbol-value hook-symbol))
         (backend (make-instance 'wall-backend))
         (log (quiet-log))
         (nami-play::*scheduler* nil)
         (nami-play::*tempo* 120)
         (inside nil)
         (results '())
         (thread nil))
    (unwind-protect
         (let ((s (nami-play::make-scheduler backend :log log)))
           (setf nami-play::*scheduler* s)
           (play-pattern 'a (dense 1))
           (nami-play::launch-scheduler s)
           (setf thread (nami-play::scheduler-thread s))
           ;; Installed directly, so only the scheduler thread queries it. The
           ;; thread does not see this test's bindings: it binds the global
           ;; scheduler to S itself, as a user's global would be.
           (setf (gethash 'conductor (nami-play::scheduler-players s))
                 (nami-play::make-player
                  'conductor
                  (nami-patterns:pmap
                   (lambda (x)
                     (let ((nami-play::*scheduler* s))
                       (setf inside t)
                       ;; Long enough for the shutdown to begin meanwhile.
                       (sleep 1/10)
                       (push (handler-case
                                 (nami-play:play-pattern 'inner (tone 2))
                               (error (c) (type-of c)))
                             results))
                     x)
                   (nami-patterns:fast 16 (tone 1)))
                  nil 0 (nami-patterns:make-context)))
           (let ((give-up (+ (get-internal-real-time)
                             (* 5 internal-time-units-per-second))))
             (loop until (or inside (> (get-internal-real-time) give-up))
                   do (sleep 1/1000)))
           (true inside)
           (let ((start (get-internal-real-time)))
             (is eq nil (shutdown-scheduler))
             ;; A bound on a timeout, for correctness: the join did not wait
             ;; for the thread to give up on the API lock.
             (true (< (/ (- (get-internal-real-time) start) internal-time-units-per-second)
                      (/ nami-play::*join-timeout* 2))))
           (sleep 3/10)
           (false (sb-thread:thread-alive-p thread))
           (is equal '() (live-scheduler-threads))
           (is eq nil (nami-play::active-scheduler))
           (is eq s nami-play::*scheduler*)
           (is eq original (symbol-value hook-symbol))
           ;; The call made after the stop was kept, not a new scheduler.
           (true results)
           (is eq :kept (first results))
           (true (find 'play-error (mapcar #'car (log-counts log)) :key #'second)))
      (shutdown-scheduler)
      (when thread
        (sb-thread:join-thread thread :default nil :timeout 10))
      (setf (symbol-value hook-symbol) original))))

(defclass slow-build-backend (recording-backend)
  ((delay :initarg :delay :reader build-delay))
  (:documentation "A recording backend whose build advances its manual clock
by DELAY seconds, as a compile in the scheduler thread takes time."))

(defmethod backend-build ((b slow-build-backend) instrument)
  (declare (ignore instrument))
  (incf (backend-now b) (build-delay b))
  nil)

(define-test late-after-in-thread-build
  :parent nami-play/tests
  (flet ((run (delay)
           ;; The player is installed directly, so its instrument is first
           ;; built in the step, at its first note.
           (let ((backend (make-instance 'slow-build-backend :delay delay)))
             (with-scheduler (s backend :lookahead 1/5)
               (install (nami-play::scheduler-players s) 'a (dense 1))
               (step-at s backend 0)
               ;; The window [0, 2/5) beats: onsets at 1/5 and 13/40 s, both
               ;; on time when the step starts at 1/5 s.
               (step-at s backend 1/5)
               (list (onsets backend) (multiple-value-list (late-count)))))))
    ;; The build ends at 9/20 s: the first onset is 1/4 s old, more than the
    ;; lookahead, and is dropped; the second is late (margin 13/40 - 9/20).
    (is equal '((13/40) (1 1 0 -1/8 0 0)) (run 1/4))
    ;; The build ends at 2/5 s: the first onset is exactly one lookahead old,
    ;; which is late, not dropped (margin 1/5 - 2/5).
    (is equal '((1/5 13/40) (2 0 0 -1/5 0 0)) (run 1/5))))

(defclass build-spy-backend (recording-backend)
  ((scheduler :initform nil :accessor spy-scheduler)
   (published :initform '() :accessor spy-published))
  (:documentation "Records, for each build, whether a player was already in
the scheduler's table."))

(defmethod backend-build ((b build-spy-backend) instrument)
  (declare (ignore instrument))
  (push (and (gethash 'a (nami-play::scheduler-players (spy-scheduler b))) t)
        (spy-published b))
  nil)

(define-test trial-outside-lock
  :parent nami-play/tests
  (let ((backend (make-instance 'build-spy-backend)))
    (with-scheduler (s backend :lookahead 1/5)
      (setf (spy-scheduler backend) s)
      ;; The instruments are built before the player is published, so the
      ;; scheduler thread never builds them at the same time.
      (is eq :scheduled (play-pattern 'a (dense 1)))
      (is equal '(nil) (spy-published backend))
      ;; A pattern function may call the public API during the trial.
      (let ((seen '()))
        (is eq :scheduled
            (play-pattern 'b (nami-patterns:pmap
                              (lambda (x)
                                (push (list (pattern-tempo) (length (pattern-players))) seen)
                                x)
                              (tone 2))))
        (true seen)
        (is equal '(120 1) (first seen)))
      ;; The horizon moves past the trial's beat while the trial runs: the
      ;; swap is recomputed when the player is published.
      (let ((stepped nil))
        (is equal '(:scheduled 4)
            (multiple-value-list
             (play-pattern 'c (nami-patterns:pmap
                               (lambda (x)
                                 (unless stepped
                                   (setf stepped t)
                                   (step-at s backend 1))
                                 x)
                               (tone 3)))))
        (is = 2 (nami-play::scheduler-horizon s))))))

(define-test kept-does-not-launch
  :parent nami-play/tests
  (let* ((nami-play::*scheduler* nil)
         (nami-play::*tempo* 120)
         (s (nami-play::make-scheduler (make-recording-backend) :log (quiet-log))))
    (multiple-value-bind (status swap condition)
        (nami-play::play-on s 'q (boom) :launch t)
      (is eq :kept status)
      (is eq nil swap)
      (true (typep condition 'error)))
    (is eq nil (nami-play::scheduler-thread s))
    (is eq nil nami-play::*scheduler*)))

(define-test clock-seconds-exact
  :parent nami-play/tests
  (is = 3/2 (nami-play::clock-seconds 1.5d0))
  (is = 1/10 (nami-play::clock-seconds 0.1d0))
  (is = 2000001/1000000 (nami-play::clock-seconds 2.0000006d0))
  (is = 1 (nami-play::clock-seconds 1.0000004d0))
  (is = 1/3 (nami-play::clock-seconds 1/3))
  (true (rationalp (nami-play::clock-seconds 0.25))))

;;; Lateness against the backend's lead, and the engine's :LATE replies.

(defun call-hook (scheduler id)
  "Delivers an engine :LATE notification for node ID to SCHEDULER's hook
function, as the engine client's receiver thread would."
  (nami-play::count-engine-late scheduler (list :late :node-id id :late-by 10)))

(defun note-at (scheduler backend now onset)
  "Sends one note with ONSET through SCHEDULER's checked backend with the
clock at NOW, as a step does, and adds the counts to SCHEDULER as the step
does; returns the note's id."
  (setf (backend-now backend) now)
  (let* ((checked (make-instance 'nami-play::checked-backend :scheduler scheduler))
         (id (backend-note checked 'sine '() onset (+ onset 1/10))))
    (nami-play::with-scheduler-lock (scheduler)
      (incf (nami-play::scheduler-late scheduler) (nami-play::checked-late checked))
      (incf (nami-play::scheduler-dropped scheduler) (nami-play::checked-dropped checked))
      (let ((m (nami-play::checked-min-margin checked))
            (min (nami-play::scheduler-min-margin scheduler)))
        (when (and m (or (null min) (< m min)))
          (setf (nami-play::scheduler-min-margin scheduler) m))))
    id))

(define-test late-within-lead
  :parent nami-play/tests
  (let ((backend (make-recording-backend :lead 3/100)))
    (with-scheduler (s backend :lookahead 1/10)
      (play-pattern 'a (dense 1))
      (step-at s backend 0)
      ;; 0 beats is at 1/10 s; onsets every 1/8 s. The step at 9/100 s sends
      ;; onset 1/10 s, 1/100 s ahead, inside the 3/100 s lead: sent and late,
      ;; margin -2/100. The step at 7/40 s sends onset 9/40 s, 5/100 s ahead:
      ;; on time, margin 2/100.
      (is equal '(1 0 9/50) (step-at s backend 9/100))
      (is equal '(1 9/50 7/20) (step-at s backend 7/40))
      (is equal '(1/10 9/40) (onsets backend))
      (is equal '(1 0 0 -1/50 0 0) (multiple-value-list (late-count))))))

(define-test late-before-onset-still-late
  :parent nami-play/tests
  (let ((backend (make-recording-backend)))
    (with-scheduler (s backend :lookahead 1/5)
      ;; Lead 0: an onset already past, within the lookahead, is late.
      (note-at s backend 1 9/10)
      (note-at s backend 1 11/10)
      (is equal '(9/10 11/10) (onsets backend))
      (is equal '(1 0 0 -1/10 0 0) (multiple-value-list (late-count))))))

(define-test engine-late-counts-once
  :parent nami-play/tests
  (let ((backend (make-recording-backend :lead 1/50)))
    (with-scheduler (s backend :lookahead 1/5)
      (let ((on-time (note-at s backend 1 11/10))
            (late (note-at s backend 1 101/100)))
        (is equal '(1 2) (list on-time late))
        (is equal '(1 0 0) (subseq (multiple-value-list (late-count)) 0 3))
        ;; The on-time note's first :LATE counts it late.
        (call-hook s on-time)
        (is equal '(2 0 1) (subseq (multiple-value-list (late-count)) 0 3))
        ;; A second :LATE for it (its free's) counts in ENGINE-LATE only.
        (call-hook s on-time)
        (is equal '(2 0 2) (subseq (multiple-value-list (late-count)) 0 3))
        ;; A note judged late at send is counted already.
        (call-hook s late)
        (is equal '(2 0 3) (subseq (multiple-value-list (late-count)) 0 3))
        ;; A node the scheduler did not send.
        (call-hook s 99)
        (is equal '(2 0 4) (subseq (multiple-value-list (late-count)) 0 3))))))

(define-test engine-late-through-installed-hook
  :parent nami-play/tests
  ;; The hook INSTALL-HOOK sets counts as COUNT-ENGINE-LATE does, and chains.
  (let* ((hook-symbol (find-symbol "*NOTIFICATION-HOOK*" (nami-play::engine-package)))
         (original (symbol-value hook-symbol))
         (seen '())
         (backend (make-recording-backend)))
    (setf (symbol-value hook-symbol) (lambda (n) (push n seen)))
    (unwind-protect
         (with-scheduler (s backend :lookahead 1/5)
           (nami-play::install-hook s)
           (let ((id (note-at s backend 0 1)))
             (funcall (symbol-value hook-symbol) (list :late :node-id id :late-by 10))
             (funcall (symbol-value hook-symbol) (list :late :node-id id :late-by 10))
             (is equal '(1 0 2) (subseq (multiple-value-list (late-count)) 0 3))
             (is = 2 (length seen)))
           (nami-play::uninstall-hook s))
      (setf (symbol-value hook-symbol) original))))

;;; The engine's :LATE and :ERROR notifications go to the scheduler's
;;; rate-limited log, and not to the client's default printing hook.

(defun call-with-installed-hook (scheduler previous function)
  "Installs SCHEDULER's hook over PREVIOUS (made the engine client's hook
first), calls FUNCTION with the installed hook, then uninstalls it and
restores the client's hook as it was."
  (let* ((hook-symbol (find-symbol "*NOTIFICATION-HOOK*" (nami-play::engine-package)))
         (original (symbol-value hook-symbol)))
    (setf (symbol-value hook-symbol) previous)
    (unwind-protect
         (progn (nami-play::install-hook scheduler)
                (funcall function (symbol-value hook-symbol)))
      (nami-play::uninstall-hook scheduler)
      (setf (symbol-value hook-symbol) original))))

(defun counting-hook ()
  "A hook that counts its calls, and a function returning the count."
  (let ((n 0))
    (values (lambda (notification) (declare (ignore notification)) (incf n))
            (lambda () n))))

(defmacro with-logged-scheduler ((var backend log) &body body)
  "As WITH-SCHEDULER, with LOG as the scheduler's log."
  `(let* ((nami-play::*tempo* 120)
          (,var (nami-play::make-scheduler ,backend :log ,log))
          (nami-play::*scheduler* ,var))
     ,@body))

(defun line-count (string)
  (count #\Newline string))

(define-test engine-late-logged-rate-limited
  :parent nami-play/tests
  (multiple-value-bind (default default-calls) (counting-hook)
    (let* ((now 0)
           (out (make-string-output-stream))
           (log (make-rate-limited-log :stream out :interval 10 :clock (lambda () now)))
           (backend (make-recording-backend))
           (nami-play::*client-default-hook* default))
      (with-logged-scheduler (s backend log)
        (let ((ids (loop repeat 100 collect (note-at s backend 0 1))))
          (is = 100 (length (remove-duplicates ids)))
          (call-with-installed-hook
           s default
           (lambda (hook)
             (dolist (id ids)
               (funcall hook (list :late :node-id id :late-by 10)))))
          ;; Exact counts: ENGINE-LATE 100, LATE 100 (each a remembered note).
          (is equal '(100 0 100) (subseq (multiple-value-list (late-count)) 0 3))
          ;; One key, all 100 under it.
          (is equal '(((nil nami-play:engine-late-note) . 100)) (log-counts log))
          ;; One line before the interval passes.
          (let ((text (get-output-stream-string out)))
            (is = 1 (line-count text))
            (true (search "ENGINE-LATE-NOTE" text))
            (true (search "samples late" text)))
          ;; After the interval, the next one prints the suppressed count.
          (setf now 11)
          (call-with-installed-hook
           s default
           (lambda (hook) (funcall hook (list :late :node-id 999 :late-by 10))))
          (let ((text (get-output-stream-string out)))
            (is = 1 (line-count text))
            (true (search "(repeated 99 times)" text)))
          (is = 0 (funcall default-calls)))))))

(define-test engine-error-logged
  :parent nami-play/tests
  (multiple-value-bind (default default-calls) (counting-hook)
    (let* ((out (make-string-output-stream))
           (log (make-rate-limited-log :stream out :clock (lambda () 0)))
           (backend (make-recording-backend))
           (nami-play::*client-default-hook* default))
      (with-logged-scheduler (s backend log)
        (call-with-installed-hook
         s default
         (lambda (hook)
           (funcall hook (list :error :kind :bad-node :node-id 7 :message "m"))))
        (is equal '(((nil nami-play:engine-notification-error :bad-node) . 1))
            (log-counts log))
        (let ((text (get-output-stream-string out)))
          (is = 1 (line-count text))
          (true (search ":BAD-NODE" text))
          (true (search "node 7" text))
          (true (search ": m" text)))
        (is = 0 (funcall default-calls))
        ;; Not counted as late.
        (is equal '(0 0 0) (subseq (multiple-value-list (late-count)) 0 3))))))

(define-test default-hook-not-chained
  :parent nami-play/tests
  (multiple-value-bind (default default-calls) (counting-hook)
    (let ((nami-play::*client-default-hook* default)
          (backend (make-recording-backend)))
      (with-scheduler (s backend)
        (call-with-installed-hook
         s default
         (lambda (hook)
           (funcall hook (list :late :node-id 1 :late-by 10))
           (is = 0 (funcall default-calls))
           (funcall hook (list :error :kind :bad-node :node-id 2 :message "m"))
           (is = 0 (funcall default-calls))
           ;; Other notification types still reach it.
           (funcall hook (list :something-else :x 1))
           (is = 1 (funcall default-calls))))
        (is = 1 (nth-value 2 (late-count)))))))

(define-test user-hook-still-chained
  :parent nami-play/tests
  (multiple-value-bind (default default-calls) (counting-hook)
    (let ((nami-play::*client-default-hook* default)
          (seen '())
          (backend (make-recording-backend)))
      (with-scheduler (s backend)
        (call-with-installed-hook
         s (lambda (n) (push n seen))
         (lambda (hook)
           (funcall hook (list :late :node-id 1 :late-by 10))
           (funcall hook (list :error :kind :bad-node :node-id 2 :message "m"))
           (funcall hook (list :something-else :x 1))))
        (is equal '(:late :error :something-else) (reverse (mapcar #'first seen)))
        (is = 0 (funcall default-calls))
        (is = 1 (nth-value 2 (late-count)))
        (is equal '(((nil nami-play:engine-late-note) . 1))
            (remove 'nami-play:engine-notification-error (log-counts (nami-play::scheduler-log s))
                    :key #'cadar))))))

(define-test pruned-after-a-second
  :parent nami-play/tests
  (let ((backend (make-recording-backend)))
    (with-scheduler (s backend :lookahead 1/5)
      (let ((kept (note-at s backend 0 1))
            (pruned (note-at s backend 0 1/2)))
        ;; A step whose now is 31/20 s: onset 1/2 s is more than 1 s before
        ;; it and is forgotten; onset 1 s is not.
        (step-at s backend 31/20)
        (call-hook s pruned)
        (is equal '(0 0 1) (subseq (multiple-value-list (late-count)) 0 3))
        (call-hook s kept)
        (is equal '(1 0 2) (subseq (multiple-value-list (late-count)) 0 3))))))

(define-test reset-clears-margin
  :parent nami-play/tests
  (let ((backend (make-recording-backend :lead 1/10)))
    (with-scheduler (s backend :lookahead 1/5)
      (let ((id (note-at s backend 1 11/10)))
        (note-at s backend 1 21/20)
        (call-hook s 99)
        (is equal '(1 0 1 -1/20 0 0) (multiple-value-list (late-count)))
        (reset-late-count)
        (is equal '(0 0 0 nil 0 0) (multiple-value-list (late-count)))
        ;; The remembered on-time note is still counted if the engine
        ;; reports it after the reset.
        (call-hook s id)
        (is equal '(1 0 1 nil 0 0) (multiple-value-list (late-count)))))))

;;; A failed build is not retried by the scheduler.

(defclass failing-build-backend (recording-backend)
  ((failing :initarg :failing :accessor failing-instruments)
   (builds :initform '() :accessor build-attempts)
   (notes :initform '() :accessor note-instruments))
  (:documentation "A recording backend whose build signals for the instruments
in FAILING. It records every build attempt and the instrument of every note
that reaches it."))

(defmethod backend-build ((b failing-build-backend) instrument)
  (push instrument (build-attempts b))
  (when (member instrument (failing-instruments b))
    (error "cannot build ~S" instrument))
  nil)

(defmethod backend-note ((b failing-build-backend) instrument args onset end)
  (push instrument (note-instruments b))
  (call-next-method))

(nami-play::define-test-synth inst-a (freq))
(nami-play::define-test-synth inst-b (freq))

(defun dense-on (instrument)
  "Four onsets a beat of INSTRUMENT."
  (nami-patterns:fast 16 (nami-patterns:fields :instrument instrument :freq 1)))

(define-test failed-build-not-retried
  :parent nami-play/tests
  (let ((backend (make-instance 'failing-build-backend :failing '(inst-a))))
    (with-scheduler (s backend :lookahead 1/5)
      ;; Installed directly, so each instrument is first built in the step.
      (install (nami-play::scheduler-players s) 'a (dense-on 'inst-a))
      (install (nami-play::scheduler-players s) 'b (dense-on 'inst-b))
      ;; Steps a tenth of a second apart, so no note of B is late.
      (loop for now from 0 to 1 by 1/10 do (step-at s backend now))
      ;; A's build was tried once; none of A's notes reached the backend,
      ;; while B's did.
      (is = 1 (count 'inst-a (build-attempts backend)))
      (is = 0 (count 'inst-a (note-instruments backend)))
      (true (plusp (count 'inst-b (note-instruments backend))))
      (is eq :failed (gethash 'inst-a (nami-play::scheduler-built s)))
      ;; The log has the build's error and the notes refused after it; nothing
      ;; was counted late or dropped.
      (let ((keys (mapcar #'car (log-counts (nami-play::scheduler-log s)))))
        (true (find-if (lambda (k) (and (eq 'a (first k)) (search "cannot build" (third k))))
                       keys))
        (true (find-if (lambda (k) (and (eq 'a (first k)) (eq 'play-error (second k))
                                        (search "INST-A" (third k))))
                       keys)))
      (is equal '(0 0 0) (subseq (multiple-value-list (late-count)) 0 3))
      ;; A second step does not try the build again.
      (loop for now from 11/10 to 2 by 1/10 do (step-at s backend now))
      (is = 1 (count 'inst-a (build-attempts backend)))
      (is = 0 (count 'inst-a (note-instruments backend)))
      ;; Once the build works, PLAY-PATTERN builds it again, in the caller's
      ;; thread, and A's notes arrive.
      (setf (failing-instruments backend) '())
      (is eq :scheduled (play-pattern 'a (dense-on 'inst-a)))
      (is = 2 (count 'inst-a (build-attempts backend)))
      (is eq t (gethash 'inst-a (nami-play::scheduler-built s)))
      (loop for now from 21/10 to 5 by 1/10 do (step-at s backend now))
      (true (plusp (count 'inst-a (note-instruments backend))))
      (is = 2 (count 'inst-a (build-attempts backend))))))

;;; PLAY-PATTERN :FROM-START. At 120 bpm with the lookahead 1/5 s, B beats is
;;; at 1/5 + B/2 s, and a step at now T renders up to 2T beats. Stepping every
;;; 1/10 s sends every note on time.

(defun step-through (s backend from to)
  "Steps S at every 1/10 s from FROM to TO seconds."
  (loop for now from from to to by 1/10
        do (step-at s backend now)))

(defun onset-beats (s backend)
  "The onsets sent, in beats."
  (mapcar (lambda (onset) (seconds->beats (nami-play::scheduler-transport s) onset))
          (onsets backend)))

(defun two-tones (&optional (base 1))
  "A phrase of four beats: tone BASE at 0 beats, tone BASE + 1 on 2 beats."
  (nami-patterns:phrase (nami-patterns:seq (tone base) (tone (+ base 1))) 4))

(defun alternating ()
  "A cyclic pattern that tells its cycles apart: in an even cycle tones 1
and 2, in an odd one tones 3 and 4, each on beats 0 and 2 of the cycle."
  (nami-patterns:cat (nami-patterns:seq (tone 1) (tone 2))
                     (nami-patterns:seq (tone 3) (tone 4))))

(define-test from-start-phrase
  :parent nami-play/tests
  (let ((backend (make-recording-backend)))
    (with-scheduler (s backend :lookahead 1/5)
      (step-through s backend 0 9/2)
      (is = 9 (nami-play::scheduler-horizon s))
      ;; A phrase plays from its start by default, at the swap.
      (is equal '(:scheduled 12) (multiple-value-list (play-pattern 'p (two-tones))))
      (step-through s backend 46/10 12)
      (is equal '(12 14) (onset-beats s backend))
      (is equal '(1 2) (freqs backend)))))

(define-test from-start-nil-phrase
  :parent nami-play/tests
  (let ((backend (make-recording-backend)))
    (with-scheduler (s backend :lookahead 1/5)
      (step-through s backend 0 9/2)
      ;; With absolute beats, the phrase lies in [0, 4), long sent.
      (is equal '(:scheduled 12)
          (multiple-value-list (play-pattern 'p (two-tones) :from-start nil)))
      (step-through s backend 46/10 12)
      (is equal '() (onsets backend)))))

(define-test from-start-cyclic
  :parent nami-play/tests
  (flet ((run (&rest args)
           (let ((backend (make-recording-backend)))
             (with-scheduler (s backend :lookahead 1/5)
               (step-through s backend 0 9/2)
               (is equal '(:scheduled 12)
                   (multiple-value-list (apply #'play-pattern 'p (alternating) args)))
               (step-through s backend 46/10 10)
               (is equal '(12 14 16 18) (onset-beats s backend))
               (freqs backend)))))
    ;; By default a cyclic pattern keeps absolute beats: 12 beats is its cycle
    ;; 3, an odd one, in phase with any other player.
    (is equal '(3 4 1 2) (run))
    (is equal '(3 4 1 2) (run :from-start nil))
    ;; From start, its cycle 0 is at the swap.
    (is equal '(1 2 3 4) (run :from-start t))))

(define-test from-start-replacement-after-the-boundary
  :parent nami-play/tests
  (let ((backend (make-recording-backend)))
    (with-scheduler (s backend :lookahead 1/5)
      (is equal '(:scheduled 0) (multiple-value-list (play-pattern 'p (two-tones))))
      (step-through s backend 0 1/2)
      (is = 1 (nami-play::scheduler-horizon s))
      ;; The trial assumes the boundary at 4 beats, but the scheduler sends up
      ;; to 5 beats while it runs: the swap is at 8 beats, and the new phrase's
      ;; 0 beats is there, not at 4.
      (let* ((stepped nil)
             (next (nami-patterns:phrase
                    (nami-patterns:pmap (lambda (x)
                                          (unless stepped
                                            (setf stepped t)
                                            (step-through s backend 6/10 5/2))
                                          x)
                                        (nami-patterns:seq (tone 3) (tone 4)))
                    4)))
        (is equal '(:scheduled 8) (multiple-value-list (play-pattern 'p next)))
        (true stepped)
        (is = 5 (nami-play::scheduler-horizon s)))
      (step-through s backend 26/10 8)
      (is equal '(0 2 8 10) (onset-beats s backend))
      (is equal '(1 2 3 4) (freqs backend)))))

(define-test from-start-seeded-replay
  :parent nami-play/tests
  (let ((backend (make-recording-backend))
        (r (nami-patterns:pmap #'tone (nami-patterns:segment 4 (nami-patterns:irand 1000)))))
    (with-scheduler (s backend :lookahead 1/5)
      ;; Played from start at 0 beats, then stopped after its first cycle.
      (is equal '(:scheduled 0)
          (multiple-value-list (play-pattern 'r r :seed 3 :from-start t)))
      (step-through s backend 0 2)
      (stop-pattern 'r)
      (step-through s backend 21/10 4)
      ;; Played again from start: the swap is at 8 beats, its cycle 0.
      (is equal '(:scheduled 8)
          (multiple-value-list (play-pattern 'r r :seed 3 :from-start t)))
      (step-through s backend 41/10 6)
      ;; Then with absolute beats, at 12 beats, its cycle 3.
      (is equal '(:scheduled 12)
          (multiple-value-list (play-pattern 'r r :seed 3 :from-start nil)))
      (step-through s backend 61/10 8)
      (is equal '(0 1 2 3 8 9 10 11 12 13 14 15) (onset-beats s backend))
      (let* ((f (freqs backend))
             (first-play (subseq f 0 4))
             (replay (subseq f 4 8))
             (absolute (subseq f 8 12)))
        ;; The same random values both times from start.
        (is equal first-play replay)
        ;; A control: at absolute beats the values differ.
        (isnt equal first-play absolute)))))

;;; A transformed phrase keeps its length, so it plays from its start by
;;; default; an empty trial logs one warning per call.

(defun euclid-phrase ()
  "A four-beat phrase with fields merged in: onsets on beats 0, 3/2 and 3."
  (nami-patterns:!> (nami-patterns:phrase (nami-patterns:euclid 3 8) 4) (tone 1)))

(defun empty-trial-count (s name)
  "How many empty-trial warnings S's log holds for player NAME."
  (or (cdr (assoc (list name :empty-trial) (log-counts (nami-play::scheduler-log s))
                  :test #'equal))
      0))

(define-test transformed-phrase-plays-from-start
  :parent nami-play/tests
  (let ((backend (make-recording-backend)))
    (with-scheduler (s backend :lookahead 1/5)
      (step-through s backend 0 9/2)
      (true (< 8 (nami-play::scheduler-horizon s)))
      (is equal '(:scheduled 12) (multiple-value-list (play-pattern 'x (euclid-phrase))))
      (step-through s backend 46/10 12)
      (is equal '(12 27/2 15) (onset-beats s backend))
      (is = 0 (empty-trial-count s 'x)))))

(define-test empty-trial-warns-once-per-call
  :parent nami-play/tests
  (let ((backend (make-recording-backend)))
    (with-scheduler (s backend :lookahead 1/5)
      (step-through s backend 0 9/2)
      ;; With absolute beats, the phrase's beats [0, 4) are long sent.
      (is equal '(:scheduled 12)
          (multiple-value-list (play-pattern 'x (euclid-phrase) :from-start nil)))
      (is = 1 (empty-trial-count s 'x))
      ;; Another call logs again, once.
      (play-pattern 'x (euclid-phrase) :from-start nil)
      (is = 2 (empty-trial-count s 'x))
      ;; A trial with notes logs nothing.
      (play-pattern 'y (euclid-phrase))
      (play-pattern 'z (tone 1))
      (is = 0 (empty-trial-count s 'y))
      (is = 0 (empty-trial-count s 'z))
      (is = 2 (empty-trial-count s 'x)))))
