(in-package #:nami-play/tests)

;;; A fixed transport: 120 bpm, 0 beats at 10 s, so a beat is 1/2 s.

(defun test-transport ()
  (make-transport :bpm 120 :origin 10))

(defun test-event (value &key (start 1) (end 3/2))
  (nami-patterns:make-event :whole-start start :whole-end end
                            :part-start start :part-end end :value value))

(defun note-args (note) (second note))

(nami-play::define-test-synth sine (freq amp))

(define-test beat-seconds
  :parent nami-play/tests
  (let ((tr (test-transport)))
    (is = 10 (beats->seconds tr 0))
    (is = 21/2 (beats->seconds tr 1))
    (is = 43/4 (beats->seconds tr 3/2))
    (is = 12 (beats->seconds (make-transport :bpm 60 :origin 10) 2))
    (is = 10 (beats->seconds (make-transport :bpm 120) 20))
    (fail (make-transport :bpm 120.0) 'nami-patterns:time-not-rational)
    (fail (make-transport :bpm 120 :origin 0.5) 'nami-patterns:time-not-rational)
    (fail (make-transport :bpm 0) 'nami-patterns:pattern-error)
    (fail (beats->seconds tr 0.5) 'nami-patterns:time-not-rational)))

(define-test simple-note
  :parent nami-play/tests
  (is equal '((sine (:freq 440 :amp 1/4) 21/2 43/4))
      (event-notes (test-event (nami-patterns:fields :instrument 'sine :freq 440 :amp 1/4))
                   (test-transport))))

(define-test reserved-not-sent
  :parent nami-play/tests
  (let ((notes (event-notes (test-event (nami-patterns:fields :instrument 'sine :part 1 :voice 2
                                                              :legato 1 :nudge 0 :rest nil
                                                              :freq 440))
                            (test-transport))))
    (is equal '(:freq 440) (note-args (first notes)))))

(define-test nudge-and-legato
  :parent nami-play/tests
  (let ((note (first (event-notes (test-event (nami-patterns:fields :instrument 'sine :nudge 1/8
                                                                    :legato 1/2 :freq 440)
                                              :start 1 :end 3/2)
                                  (test-transport)))))
    (is = (+ 10 (/ (+ 1 1/8) 2)) (third note))
    (is = (+ (third note) 1/8) (fourth note))))

(define-test tuples-expand
  :parent nami-play/tests
  (let ((notes (event-notes (test-event (nami-patterns:fields :instrument 'sine
                                                              :freq (nami-patterns:tuple 440 550)))
                            (test-transport))))
    (is = 2 (length notes))
    (is equal '((:freq 440) (:freq 550)) (mapcar #'note-args notes))))

(define-test rest-silent
  :parent nami-play/tests
  (is equal '() (event-notes (test-event (nami-patterns:fields :instrument 'sine :rest t :freq 440))
                             (test-transport))))

(defun signalled-field (value)
  (handler-case (progn (event-notes (test-event value) (test-transport)) :no-error)
    (bad-event (c) (list :bad-event (bad-event-field c)))))

(define-test bad-events
  :parent nami-play/tests
  (is equal '(:bad-event :instrument)
      (signalled-field (nami-patterns:fields :freq 440)))
  (is equal '(:bad-event :freq)
      (signalled-field (nami-patterns:fields :instrument 'sine :freq :loud)))
  (is equal '(:bad-event :legato)
      (signalled-field (nami-patterns:fields :instrument 'sine :legato 0)))
  (is equal '(:bad-event :legato)
      (signalled-field (nami-patterns:fields :instrument 'sine :legato -1)))
  (is equal '(:bad-event nil) (signalled-field 440))
  (is equal '(:bad-event :instrument)
      (signalled-field (nami-patterns:fields :instrument 'no-such-synth-anywhere)))
  (true (typep (make-condition 'bad-event :event nil :player nil :reason "x" :field nil)
               'play-error))
  (true (typep (make-condition 'play-error) 'nami-patterns:pattern-error)))

(define-test vector-field-is-rejected
  :parent nami-play/tests
  (let ((c (handler-case (event-notes (test-event (nami-patterns:fields :instrument 'sine
                                                                        :freqs #(400 800)))
                                      (test-transport))
             (bad-event (c) c))))
    (true (typep c 'bad-event))
    (is eq :freqs (bad-event-field c))
    (let ((reason (bad-event-reason c)))
      (true (search "FREQS" reason))
      (true (search "array" reason))
      (true (search "3b" reason))
      (false (search "400" reason)))
    (true (equalp #(400 800) (nami-patterns:offending-value c)))))

(define-test string-field-is-not-a-vector
  :parent nami-play/tests
  (let ((c (handler-case (event-notes (test-event (nami-patterns:fields :instrument 'sine
                                                                        :freq "400"))
                                      (test-transport))
             (bad-event (c) c))))
    (true (typep c 'bad-event))
    (is eq :freq (bad-event-field c))
    (let ((reason (bad-event-reason c)))
      (true (search "must be a number" reason))
      (false (search "array" reason))
      (false (search "3b" reason)))
    (is equal "400" (nami-patterns:offending-value c))))

(define-test unknown-parameter
  :parent nami-play/tests
  (let ((c (handler-case (event-notes (test-event (nami-patterns:fields :instrument 'sine
                                                                        :cutoff 1000))
                                      (test-transport))
             (unknown-parameter (c) c))))
    (true (typep c 'unknown-parameter))
    (true (typep c 'play-error))
    (is eq :cutoff (unknown-parameter-field c))
    (is eq 'sine (unknown-parameter-instrument c))
    (true (search "CUTOFF" (string-upcase (princ-to-string c))))))

(defun time-field-error (&rest more)
  (handler-case (progn (event-notes (test-event (apply #'nami-patterns:fields
                                                       :instrument 'sine more))
                                    (test-transport))
                       :no-error)
    (nami-patterns:time-not-rational () :time-not-rational)
    (bad-event (c) (list :bad-event (bad-event-field c)))))

(define-test time-field-errors
  :parent nami-play/tests
  (is eq :time-not-rational (time-field-error :nudge 0.5))
  (is eq :time-not-rational (time-field-error :legato 0.5))
  (is equal '(:bad-event :legato) (time-field-error :legato :long))
  (is equal '(:bad-event :nudge) (time-field-error :nudge :late)))

(define-test negative-nudge
  :parent nami-play/tests
  (let ((note (first (event-notes (test-event (nami-patterns:fields :instrument 'sine :nudge -1/4))
                                  (test-transport)))))
    ;; Whole [1, 3/2), nudged to 3/4 beats: 10 + 3/8 s; length 1/2 beat = 1/4 s.
    (is = 83/8 (third note))
    (is = 85/8 (fourth note))))
