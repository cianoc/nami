(in-package #:nami-play/tests)

(defun quiet-log ()
  (make-rate-limited-log :stream (make-broadcast-stream)))

(defun tone (freq)
  (nami-patterns:fields :instrument 'sine :freq freq))

(defun boom ()
  (nami-patterns:pmap (lambda (x) (declare (ignore x)) (error "boom")) (tone 1)))

(defun freqs (backend)
  (mapcar (lambda (n) (getf (second n) :freq)) (recording-notes backend)))

(defun render-in-windows (table from to step transport backend log &key live)
  "Renders [FROM, TO) in windows of STEP beats, the last one clipped."
  (loop for a = from then b
        for b = (min to (+ a step))
        while (< a to)
        sum (nami-play::render-window table a b transport backend log :live live)))

(defun test-scheduler (&optional (log (quiet-log)))
  "A manual scheduler on a recording backend, never launched, logging to LOG."
  (nami-play::make-scheduler (make-recording-backend) :log log :bpm 120))

(defun replace-at (scheduler name pattern horizon)
  "Plays PATTERN as player NAME on SCHEDULER through PLAY-PATTERN's own path
(PLAY-ON), with the horizon, the first beat not yet sent, at HORIZON. Returns
PLAY-ON's values."
  (setf (nami-play::scheduler-horizon scheduler) horizon)
  (nami-play::play-on scheduler name pattern))

(defun table-with (&rest names-and-patterns)
  (let ((s (test-scheduler)))
    (loop for (name pattern) on names-and-patterns by #'cddr
          do (replace-at s name pattern 0))
    (nami-play::scheduler-players s)))

(defun install (table name current)
  "Installs a player directly, for patterns that would fail their trial."
  (setf (gethash name table)
        (nami-play::make-player name current nil 0 (nami-patterns:make-context))))

(defun onsets (backend)
  (mapcar #'third (recording-notes backend)))

(define-test window-seams
  :parent nami-play/tests
  (flet ((seams (pattern expected)
           (let ((whole (make-recording-backend))
                 (split (make-recording-backend))
                 (tr (make-transport)))
             (is = expected
                 (nami-play::render-window (table-with 'a pattern) 0 8 tr whole (quiet-log)))
             (is = expected
                 (render-in-windows (table-with 'a pattern) 0 8 5/7 tr split (quiet-log)))
             (is = expected (length (recording-notes split)))
             (is equal (sort (copy-list (recording-notes whole)) #'< :key #'third)
                 (sort (copy-list (recording-notes split)) #'< :key #'third))
             (is = expected (length (remove-duplicates (onsets split)))))))
    (seams (nami-patterns:fast 3 (tone 1)) 6)
    (seams (nami-patterns:fast 12 (tone 1)) 24)))

(define-test crossing-note-once
  :parent nami-play/tests
  (let ((backend (make-recording-backend))
        (table (table-with 'a (tone 1))))
    ;; Whole [0, 4) at 120 bpm: one note, from 0 s to 2 s.
    (is = 1 (render-in-windows table 0 4 1/2 (make-transport) backend (quiet-log)))
    (is equal '((sine (:freq 1) 0 2)) (recording-notes backend))))

(define-test swap
  :parent nami-play/tests
  (let* ((log (quiet-log))
         (s (test-scheduler log))
         (table (nami-play::scheduler-players s))
         (tr (make-transport))
         (backend (make-recording-backend))
         (a (nami-patterns:fast 2 (tone 1)))
         (b (nami-patterns:fast 8 (tone 2))))
    (replace-at s 'p a 0)
    ;; Seven windows of 3/4 reach 21/4: the horizon is the first beat not sent.
    (render-in-windows table 0 21/4 3/4 tr backend log)
    (let ((sent (recording-notes backend)))
      (is equal '(0 1 2) (onsets backend))
      (multiple-value-bind (state at) (replace-at s 'p b 21/4)
        (is eq :scheduled state)
        (is = 8 at))
      (render-in-windows table 21/4 12 3/4 tr backend log)
      (let ((notes (recording-notes backend)))
        ;; Everything already sent remains.
        (is equal sent (subseq notes 0 (length sent)))
        ;; A plays at beats 0 2 4 6 (0 1 2 3 s); B, with onsets every half
        ;; beat, plays from 8 beats (4 s), though the window [15/2, 33/4) holds
        ;; both the seam and onsets of B at 15/2, which must not sound.
        (is equal '(0 1 2 3 4 17/4 9/2 19/4 5 21/4 11/2 23/4) (onsets backend))
        (is equal '(1 1 1 1 2 2 2 2 2 2 2 2) (freqs backend))
        (is = 0 (count-if (lambda (n) (and (>= (third n) 4) (= 1 (getf (second n) :freq))))
                          notes))))))

(define-test trial-fails
  :parent nami-play/tests
  (let* ((log (quiet-log))
         (s (test-scheduler log))
         (table (nami-play::scheduler-players s))
         (backend (make-recording-backend)))
    (replace-at s 'p (nami-patterns:fast 2 (tone 1)) 0)
    (multiple-value-bind (state swap condition)
        (replace-at s 'p (boom) 4)
      (is eq :kept state)
      (is eq nil swap)
      (true (typep condition 'error)))
    (is = 1 (length (log-counts log)))
    (is = 1 (cdr (first (log-counts log))))
    (is eq 'p (first (car (first (log-counts log)))))
    (is = 4 (render-in-windows table 0 8 1 (make-transport) backend log))
    (is equal '(1 1 1 1) (freqs backend))
    ;; A new name whose trial fails is not added.
    (replace-at s 'q (boom) 0)
    (is = 1 (hash-table-count table))))

(define-test tempo-seam
  :parent nami-play/tests
  (let* ((table (table-with 'a (nami-patterns:fast 2 (tone 1))))
         (tr (make-transport :bpm 120))
         (backend (make-recording-backend))
         (log (quiet-log)))
    (nami-play::render-window table 0 4 tr backend log)
    (set-transport-bpm tr 60 4)
    (nami-play::render-window table 4 8 tr backend log)
    ;; Beats 0-2, 2-4, 4-6, 6-8: contiguous in beats, in seconds at both tempos.
    (is equal '((sine (:freq 1) 0 1) (sine (:freq 1) 1 2)
                (sine (:freq 1) 2 4) (sine (:freq 1) 4 6))
        (recording-notes backend))))

(define-test live-errors-contained
  :parent nami-play/tests
  (let ((log (quiet-log))
        (table (nami-play::make-player-table))
        (backend (make-recording-backend)))
    (install table 'q (boom))
    (install table 'n (nami-patterns:seq (nami-patterns:fields :instrument 'sine :cutoff 1)
                                         (tone 2)))
    (install table 'g (tone 3))
    (is = 2 (nami-play::render-window table 0 4 (make-transport) backend log :live t))
    (is equal '(2 3) (sort (freqs backend) #'<))
    (let ((keys (mapcar #'car (log-counts log))))
      (is = 2 (length keys))
      (true (member 'q keys :key #'first))
      (true (member 'n keys :key #'first)))))

(define-test offline-restarts
  :parent nami-play/tests
  (let* ((log (quiet-log))
         (table (table-with 'p (nami-patterns:seq
                                (nami-patterns:fields :freq 5)
                                (nami-patterns:fields :instrument 'sine :cutoff 1)
                                (tone 2))))
         (backend (make-recording-backend))
         (seen '()))
    (fail (nami-play::render-window table 0 4 (make-transport) (make-recording-backend) log)
          'bad-event)
    ;; Parachute's IS catches errors itself, so the handler wraps a plain call.
    (is = 1 (handler-bind ((nami-play:play-error (lambda (c) (push c seen) (skip-event))))
              (nami-play::render-window table 0 4 (make-transport) backend log)))
    (is equal '(2) (freqs backend))
    (is = 2 (length seen))
    (true (typep (second seen) 'bad-event))
    (is eq 'p (bad-event-player (second seen)))
    (true (typep (first seen) 'nami-play:unknown-parameter))
    (is = 0 (length (log-counts log)))
    ;; ABORT abandons the window.
    (is = 0 (handler-bind ((nami-play:play-error (lambda (c) (declare (ignore c)) (abort))))
              (nami-play::render-window table 0 4 (make-transport)
                                        (make-recording-backend) log)))
    ;; A query error is signalled, not logged.
    (let ((bad (nami-play::make-player-table)))
      (install bad 'q (boom))
      (fail (nami-play::render-window bad 0 4 (make-transport) backend log)
            'nami-patterns:pattern-function-error))))

;;; final review I-2: a query error's key holds nothing that changes from one
;;; window to the next, so live windows share one key with the full count.
(define-test query-error-key-stable
  :parent nami-play/tests
  (flet ((one-key (pattern windows key)
           (let ((log (quiet-log))
                 (table (nami-play::make-player-table)))
             (install table 'p pattern)
             ;; Sixteen live windows of one beat each.
             (render-in-windows table 0 16 1 (make-transport) (make-recording-backend)
                                log :live t)
             (is = 1 (length (log-counts log)))
             (is equal key (car (first (log-counts log))))
             (is = windows (cdr (first (log-counts log)))))))
    ;; A pattern function that fails from cycle 1 on, with a different message
    ;; each cycle: twelve windows fail, each with its own span.
    (one-key (nami-patterns:pmap (lambda (n)
                                   (if (>= n 1) (error "boom in cycle ~D" n) (tone 1)))
                                 (nami-patterns:cycle-number))
             12
             '(p nami-patterns:pattern-function-error simple-error))
    ;; A merge with values that are not fields maps, different in each cycle.
    (one-key (nami-patterns:!> (tone 1) (nami-patterns:pmap #'1+ (nami-patterns:cycle-number)))
             16
             (list 'p 'nami-patterns:fields-error
                   (nami-patterns:pattern-error-detail
                    (handler-case (nami-patterns:query (nami-patterns:!> (tone 1) 5) 0 1)
                      (nami-patterns:fields-error (c) c)))))
    ;; Arithmetic on values that differ in each cycle.
    (one-key (nami-patterns:!+ (nami-patterns:per-cycle "x")
                               (nami-patterns:pmap #'1+ (nami-patterns:cycle-number)))
             16
             (list 'p 'nami-patterns:fields-error
                   (nami-patterns:pattern-error-detail
                    (handler-case (nami-patterns:query (nami-patterns:!+ "x" 5) 0 1)
                      (nami-patterns:fields-error (c) c))))))
  ;; The value stays in the condition and in its report.
  (let ((c (handler-case (nami-patterns:query (nami-patterns:!> (tone 1) 5) 0 1)
             (nami-patterns:fields-error (c) c))))
    (is eql 5 (nami-patterns:offending-value c))
    (true (search "5" (princ-to-string c)))
    (false (search "5" (nami-patterns:pattern-error-detail c)))))

(define-test bad-event-key-stable
  :parent nami-play/tests
  (let ((log (quiet-log))
        (table (nami-play::make-player-table)))
    (install table 'p (nami-patterns:fields :freq 5))
    (is = 0 (render-in-windows table 0 16 4 (make-transport) (make-recording-backend)
                               log :live t))
    (is = 1 (length (log-counts log)))
    (is = 4 (cdr (first (log-counts log)))))
  ;; Distinct bad values share one key, so the rate limit holds and the log's
  ;; table does not grow with them: values that are not fields maps,
  ;; non-numeric and non-positive fields, and instruments that are not
  ;; symbols. Four windows of one cycle each: every event is counted.
  (flet ((one-key (pattern events)
           (let ((log (quiet-log))
                 (table (nami-play::make-player-table)))
             (install table 'p pattern)
             (is = 0 (render-in-windows table 0 16 4 (make-transport)
                                        (make-recording-backend) log :live t))
             (is = 1 (length (log-counts log)))
             (is = events (cdr (first (log-counts log))))))
         (eight (make-value)
           ;; Eight events a cycle, each with a different bad value.
           (apply #'nami-patterns:seq (loop for i from 1 to 8 collect (funcall make-value i)))))
    (one-key (apply #'nami-patterns:seq (loop for i from 1 to 16 collect i)) 64)
    (one-key (eight (lambda (i) (nami-patterns:fields :instrument 'sine
                                                      :freq (format nil "~D" i))))
             32)
    (one-key (eight (lambda (i) (nami-patterns:fields :instrument 'sine
                                                      :legato (format nil "~D" i))))
             32)
    (one-key (eight (lambda (i) (nami-patterns:fields :instrument 'sine :legato (- i))))
             32)
    (one-key (eight (lambda (i) (nami-patterns:fields :instrument (format nil "~D" i))))
             32))
  ;; The value stays in the condition and in its report.
  (let ((c (handler-case (event-notes (nami-patterns:make-event
                                       :whole-start 0 :whole-end 1
                                       :part-start 0 :part-end 1
                                       :value (nami-patterns:fields :instrument 'sine :freq "x"))
                                      (make-transport))
             (bad-event (c) c))))
    (is equal "x" (nami-patterns:offending-value c))
    (true (search "\"x\"" (princ-to-string c)))))

(define-test empty-and-reversed-windows
  :parent nami-play/tests
  (let ((log (quiet-log))
        (backend (make-recording-backend))
        (table (table-with 'a (tone 1))))
    (is = 0 (nami-play::render-window table 2 2 (make-transport) backend log))
    (is = 0 (nami-play::render-window table 2 2 (make-transport) backend log :live t))
    (is = 0 (length (log-counts log)))
    (fail (nami-play::render-window table 3 2 (make-transport) backend log)
          'nami-patterns:bad-span)
    (fail (nami-play::render-window table 3 2 (make-transport) backend log :live t)
          'nami-patterns:bad-span)
    (is = 0 (length (log-counts log)))
    (is = 0 (length (recording-notes backend)))))

(define-test live-errors-survive-a-dead-log
  :parent nami-play/tests
  ;; A log whose stream fails must not abort the window: a query error and a
  ;; note error are each logged (the log fails) and the rest is sent.
  (let* ((stream (make-string-output-stream))
         (log (progn (close stream) (make-rate-limited-log :stream stream)))
         (table (nami-play::make-player-table))
         (backend (make-recording-backend)))
    (install table 'q (boom))
    (install table 'n (nami-patterns:seq (nami-patterns:fields :freq 5) (tone 2)))
    (install table 'g (tone 3))
    (is = 2 (nami-play::render-window table 0 4 (make-transport) backend log :live t))
    (is equal '(2 3) (sort (freqs backend) #'<))))

(defclass numbered-failure-backend (recording-backend)
  ((n :initform 0 :accessor failure-count))
  (:documentation "A backend whose every note fails with a report that holds
a fresh request number, as the engine client's send errors do."))

(defmethod backend-note ((b numbered-failure-backend) instrument args onset end)
  (declare (ignore instrument args onset end))
  (error "ac_send failed for request ~D" (incf (failure-count b))))

(define-test backend-error-key-stable
  :parent nami-play/tests
  ;; Backend errors that differ only in their report share one key.
  (let ((log (quiet-log))
        (table (nami-play::make-player-table))
        (backend (make-instance 'numbered-failure-backend)))
    (install table 'p (nami-patterns:fast 2 (tone 1)))
    (is = 0 (nami-play::render-window table 0 4 (make-transport) backend log :live t))
    (is = 2 (failure-count backend))
    (is equal '(((p simple-error) . 2)) (log-counts log))))

(define-test session-seed-and-player-salt
  :parent nami-play/tests
  (let ((old-seed nami-play::*session-seed*))
    (unwind-protect
         (progn
           (setf nami-play::*session-seed* 0)
           (is = 0 (session-seed))
           ;; new-session-seed picks u64, logs "session seed: N", updates session-seed.
           (let* ((out (make-string-output-stream))
                  (n (let ((*standard-output* out)) (new-session-seed)))
                  (logged (get-output-stream-string out)))
             (true (typep n '(unsigned-byte 64)))
             (is = n (session-seed))
             (true (search (format nil "session seed: ~D" n) logged)))
           ;; Same pattern under two players: equal salts match, different salts differ,
           ;; player names never affect randomness, fn :salt separates streams, explicit :seed wins.
           (flet ((play-freqs (name &key seed salt (pat-salt 0))
                    (let* ((backend (make-recording-backend))
                           (s (nami-play::make-scheduler backend :log (quiet-log)))
                           (pat (nami-patterns:pmap
                                 (lambda (r) (nami-patterns:fields :instrument 'sine :freq (floor (* 1000 r))))
                                 (nami-patterns:segment 8 (nami-patterns:rand :salt pat-salt)))))
                      (if seed
                          (nami-play::play-on s name pat :seed seed :salt (or salt 0))
                          (nami-play::play-on s name pat :salt (or salt 0)))
                      (loop for now from 0 to 2 by 1/10
                            do (setf (backend-now backend) now)
                               (nami-play::scheduler-step s))
                      (freqs backend))))
             (let ((a (play-freqs 'alpha :salt 2))
                   (b (play-freqs 'beta :salt 2))
                   (c (play-freqs 'alpha :salt 5))
                   (d (play-freqs 'alpha :salt 2 :pat-salt 1))
                   (e (play-freqs 'alpha :seed 12345 :salt 2)))
               (is equal a b)
               (false (equal a c))
               (false (equal a d))
               (false (equal a e)))))
      (setf nami-play::*session-seed* old-seed))))

(define-test session-seed-warns-once-when-server-lacks-seed-api
  :parent nami-play/tests
  (let ((old-seed nami-play::*session-seed*)
        (old-server nami:*server*)
        (old-warned nami-play::*warned-missing-server-seed*)
        (warnings 0))
    (unwind-protect
         (progn
           (setf nami-play::*session-seed* 0
                 nami:*server* :mock-server
                 nami-play::*warned-missing-server-seed* nil)
           (handler-bind ((warning (lambda (w)
                                     (declare (ignore w))
                                     (incf warnings)
                                     (muffle-warning))))
             (session-seed)
             (session-seed)
             (let ((*standard-output* (make-broadcast-stream)))
               (new-session-seed)))
           (is = 1 warnings))
      (setf nami-play::*session-seed* old-seed
            nami:*server* old-server
            nami-play::*warned-missing-server-seed* old-warned))))
