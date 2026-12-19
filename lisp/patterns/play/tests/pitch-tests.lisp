(in-package #:nami-play/tests)

;;; Pitch values in fields resolve to Hz against the player's pitch environment.

(defun approx= (a b &optional (tolerance 1d-9)) (<= (abs (- a b)) tolerance))

(defun cmajor-env ()
  (nami-scales:make-pitch-env :mode (nami-scales:mode :major :c4)))

(define-test note-pitches-resolve
  :parent nami-play/tests
  (is equal '((sine (:freq 440.0d0) 21/2 43/4))
      (event-notes (test-event (nami-patterns:fields :instrument 'sine :freq :a4))
                   (test-transport)))
  (let ((note (first (event-notes (test-event (nami-patterns:fields :instrument 'sine
                                                                    :freq (nami-scales:degree 2)))
                                  (test-transport) (cmajor-env)))))
    (true (approx= 329.6275569128699d0 (getf (note-args note) :freq))))
  ;; a chord of degrees expands into notes
  (is = 3 (length (event-notes (test-event (nami-patterns:fields
                                            :instrument 'sine
                                            :freq (list (nami-scales:degree 0)
                                                        (nami-scales:degree 2)
                                                        (nami-scales:degree 4))))
                               (test-transport) (cmajor-env)))))

(define-test unresolvable-pitch-live-and-offline
  :parent nami-play/tests
  (let* ((s (test-scheduler))
         (pattern (nami-patterns:seq (nami-patterns:fields :instrument 'sine :freq (nami-scales:degree 1))
                                     (tone 2))))
    ;; the trial does not resolve pitches, so the player is published
    (nami-play::play-on s 'p pattern)
    (let ((log (quiet-log)) (backend (make-recording-backend)))
      (is = 1 (nami-play::render-window (nami-play::scheduler-players s) 0 4 (make-transport)
                                        backend log :live t))
      (is equal '(2) (freqs backend))
      (is = 1 (length (log-counts log))))
    ;; offline: signalled, with USE-VALUE, SKIP-EVENT and ABORT
    (let ((table (table-with 'p pattern))
          (restarts '()))
      (fail (nami-play::render-window table 0 4 (make-transport) (make-recording-backend) (quiet-log))
            'bad-event)
      (let ((backend (make-recording-backend)))
        (handler-bind ((bad-event (lambda (c)
                                    (setf restarts (mapcar #'restart-name (compute-restarts c)))
                                    (use-value 123))))
          (nami-play::render-window table 0 4 (make-transport) backend (quiet-log)))
        (is equal '(123 2) (freqs backend))
        (true (member 'use-value restarts))
        (true (member 'skip-event restarts))
        (true (member 'abort restarts))))))

(define-test players-keep-their-timeline
  :parent nami-play/tests
  (let ((s (test-scheduler))
        (backend (make-recording-backend))
        (tl (nami-patterns:make-timeline)))
    (nami-patterns:timeline-set tl :mode (nami-patterns:bar 1)
                                (nami-scales:mode :minor :a3))
    (nami-play::play-on s 'p (nami-patterns:fields :instrument 'sine :freq (nami-scales:degree 0))
                        :timeline tl)
    (nami-play::render-window (nami-play::scheduler-players s) 0 4 (make-transport)
                              backend (quiet-log) :live t)
    (true (approx= 220d0 (first (freqs backend))))
    (fail (nami-play::play-on s 'q (tone 1) :timeline :c-major) 'play-error)
    ;; :pitch-env was removed from play-on.
    (fail (apply #'nami-play::play-on s 'r (tone 1)
                 (list :pitch-env (cmajor-env)))
          'program-error)))

(define-test event-notes-with-timeline-and-pass
  :parent nami-play/tests
  (let ((tl (nami-patterns:make-timeline)))
    (nami-patterns:timeline-set tl :mode (nami-patterns:bar 1)
                                (nami-scales:mode :major :c4))
    (nami-patterns:timeline-set tl :mode (nami-patterns:bar 2)
                                (nami-scales:mode :minor :a3))
    (nami-patterns:timeline-set tl :transpose 0
                                (lambda (snap beat pass)
                                  (declare (ignore snap beat))
                                  (* 12 pass))
                                :kind :computed)
    (let* ((snap (nami-patterns:timeline-snapshot tl))
           (tr (test-transport))
           (ev-bar1 (test-event (nami-patterns:fields :instrument 'sine
                                                      :freq (nami-scales:degree 0))
                                :start 0 :end 1))
           (ev-bar2 (test-event (nami-patterns:fields :instrument 'sine
                                                      :freq (nami-scales:degree 0))
                                :start 4 :end 5)))
      ;; Bar 1, pass 0 -> C4 (~261.6256 Hz)
      (true (approx= 261.6255653005986d0
                     (getf (note-args (first (event-notes ev-bar1 tr snap))) :freq)))
      ;; Bar 2, pass 0 -> A3 (220 Hz)
      (true (approx= 220d0
                     (getf (note-args (first (event-notes ev-bar2 tr tl))) :freq)))
      ;; Bar 2, pass 1 -> A4 (440 Hz, transposed +12 semitones by :computed lane)
      (true (approx= 440d0
                     (getf (note-args (first (event-notes ev-bar2 tr snap :pass 1))) :freq)))))
  ;; Unresolvable pitch against a timeline signals BAD-EVENT with USE-VALUE restart
  ;; and rate-limited reason (never embedding the pitch).
  (let* ((tl (nami-patterns:make-timeline))
         (ev (test-event (nami-patterns:fields :instrument 'sine
                                               :freq (nami-scales:degree 2))
                         :start 0 :end 1)))
    (let ((c (handler-case (event-notes ev (test-transport) tl)
               (bad-event (c) c))))
      (true (typep c 'bad-event))
      (is eq :freq (bad-event-field c))
      (false (search "2" (bad-event-reason c))))
    (let ((notes (handler-bind ((bad-event (lambda (c)
                                             (declare (ignore c))
                                             (use-value 333))))
                   (event-notes ev (test-transport) tl))))
      (is = 333 (getf (note-args (first notes)) :freq)))))

;;; Many distinct misspellings (and many distinct unresolvable degrees) each
;;; share one rate-limited log line: log keys never hold the offending value.
(define-test misspellings-share-one-log-key
  :parent nami-play/tests
  (let* ((names '(:c4 :d4 :e4 :f4 :g4 :a4 :b4 :c+4 :d-4 :e+4 :f+4 :g-4))
         (bp (nami-scales:make-scale :bohlen-pierce :reference-step 0
                                     :names '((:j . 0) (:k . 1))))
         (tl (nami-patterns:make-timeline))
         (table (nami-play::make-player-table))
         (log (quiet-log)))
    (nami-patterns:timeline-set tl :scale (nami-patterns:bar 1) bp)
    (setf (gethash 'p table)
          (let ((c (nami-patterns:make-context :timeline tl)))
            (nami-play::make-player 'p (apply #'nami-patterns:seq
                                              (mapcar (lambda (k) (nami-patterns:fields :instrument 'sine :freq k))
                                                      names))
                                    nil 0 c c)))
    (render-in-windows table 0 16 1 (make-transport) (make-recording-backend) log :live t)
    (is = 1 (length (log-counts log)))
    (is = (* 4 (length names)) (cdr (first (log-counts log))))
    (let ((bad (handler-case (event-notes (test-event (nami-patterns:fields :instrument 'sine :freq :d4))
                                          (test-transport) (nami-scales:make-pitch-env :scale bp))
                 (bad-event (c) c))))
      (is eq :d4 (nami-patterns:offending-value bad))
      (false (search "D" (bad-event-reason bad)))))
  (let ((table (nami-play::make-player-table))
        (log (quiet-log)))
    (install table 'q (nami-patterns:seq (nami-patterns:fields :instrument 'sine :freq (nami-scales:degree 1))
                                         (nami-patterns:fields :instrument 'sine :freq (nami-scales:degree 5/2))))
    (render-in-windows table 0 8 1 (make-transport) (make-recording-backend) log :live t)
    (is = 1 (length (log-counts log)))))
