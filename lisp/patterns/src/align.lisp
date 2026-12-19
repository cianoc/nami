;;;; Alignment operators: land-on, eduppu, tihai, and korvai.

(in-package #:nami-patterns)

(defun check-land-on-target (target)
  "Validate TARGET for LAND-ON: a BAR-POS or an exact rational beat count."
  (cond
    ((bar-pos-p target) target)
    ((eq target :sam)
     (error 'pattern-error
            :value target
            :detail ":sam target for land-on is deferred to P2d (needs player swap point); use (bar n [beat]) or (beats b)"))
    ((realp target) (check-time target))
    (t (error 'pattern-error
              :value target
              :detail (format nil "land-on target must be (bar n [beat]) or (beats b), got ~S" target)))))

(defun resolve-target-beats (target ctx)
  "Resolve TARGET (a BAR-POS or rational beats) to beats using CTX's timeline."
  (if (bar-pos-p target)
      (let ((snap (context-timeline ctx)))
        (unless snap
          (error 'pattern-error
                 :value target
                 :context ctx
                 :detail "a (bar ...) target requires a timeline in the query context"))
        (snap-bar->beats snap target))
      target))

(defun phrase-last-onset (phrase len ctx)
  "Return the latest discrete event onset (whole-start) in PHRASE over [0, LEN),
or signal PATTERN-ERROR if PHRASE has no discrete events there."
  (let ((last-ws nil))
    (%query phrase 0 len ctx
            (lambda (ws we ps pe v)
              (declare (ignore we ps pe v))
              (when (and ws (<= 0 ws) (< ws len))
                (when (or (null last-ws) (> ws last-ws))
                  (setf last-ws ws)))))
    (unless last-ws
      (error 'pattern-error
             :pattern phrase
             :context ctx
             :detail "land-on :align :last-onset requires a phrase with at least one discrete event"))
    last-ws))

(defun land-on (target phrase &key (align :end))
  "Place finite PHRASE so that it lands on fixed TARGET, a (bar n [beat])
position or exact rational (beats b). (bar ...) targets resolve at query time
against the context's timeline (signalling PATTERN-ERROR if no timeline is
present). :SAM is deferred to P2d.

ALIGN is :END (default), landing the phrase's end (PHRASE-LENGTH) on TARGET,
or :LAST-ONSET, landing the onset of the phrase's last discrete event on
TARGET. Drops phrase length on the returned pattern so live playback does not
re-shift a positioned phrase.

Examples:
(mapcar #'event-whole-start (query (land-on (beats 16) (then (phrase :a 1) (phrase :b 1) (phrase :c 1))) 12 18))
=> (13 14 15)
(mapcar #'event-whole-start (query (land-on (beats 16) (then (phrase :a 1) (phrase :b 1) (phrase :c 1)) :align :last-onset) 12 18))
=> (14 15 16)"
  (let ((target (check-land-on-target target))
        (len (phrase-length phrase)))
    (unless (member align '(:end :last-onset) :test #'eq)
      (error 'pattern-error
             :value align
             :detail (format nil "land-on :align must be :end or :last-onset, got ~S" align)))
    (%make-pattern
     (lambda (start end ctx emit)
       (let* ((target-beats (resolve-target-beats target ctx))
              (anchor (if (eq align :end)
                          len
                          (phrase-last-onset phrase len ctx)))
              (delta (- target-beats anchor)))
         (%query phrase (- start delta) (- end delta) ctx
                 (lambda (ws we ps pe v)
                   (funcall emit
                            (and ws (+ ws delta)) (and we (+ we delta))
                            (+ ps delta) (+ pe delta) v)))))
     (list :land-on-target target)
     (pattern-ordered phrase))))

(defun eduppu (offset pattern &key (unit :beats))
  "Offset PATTERN relative to sam by OFFSET, a signed exact rational (positive
is anagata, after sam; negative is atita, before sam). UNIT is :BEATS (default)
or :NADAI. With :UNIT :NADAI, OFFSET is measured in nadai subdivisions using
the nadai in force at the sam being offset from (bar 1 beat 1, or the target
bar's sam when applied to a LAND-ON pattern; defaults to 4 when no timeline is
in the query context). Negative offsets are never clipped at beat 0.

Examples:
(mapcar #'event-whole-start (query (eduppu 1/2 (then (phrase :a 1) (phrase :b 1))) 0 4))
=> (1/2 3/2)
(mapcar #'event-whole-start (query (eduppu -1/2 (then (phrase :a 1) (phrase :b 1))) -2 4))
=> (-1/2 1/2)"
  (check-time offset)
  (unless (member unit '(:beats :nadai) :test #'eq)
    (error 'pattern-error
           :value unit
           :detail (format nil "eduppu :unit must be :beats or :nadai, got ~S" unit)))
  (let* ((p (to-pattern pattern))
         (target (getf (pattern-meta p) :land-on-target))
         (len (pattern-length p))
         (new-meta (cond
                     ((and (eq unit :beats) len (>= offset 0))
                      (length-meta (+ len offset)))
                     (target (list :land-on-target target))
                     (t nil))))
    (if (and (eq unit :beats) (zerop offset))
        p
        (%make-pattern
         (lambda (start end ctx emit)
           (let ((delta
                   (if (eq unit :beats)
                       offset
                       (let* ((snap (context-timeline ctx))
                              (sam-pos (cond
                                         ((bar-pos-p target) (bar (bar-pos-bar target) 1))
                                         ((realp target) target)
                                         (t 0)))
                              (nadai (if snap
                                         (nadai-at snap sam-pos :pass (context-pass ctx))
                                         4)))
                         (/ offset nadai)))))
             (%query p (- start delta) (- end delta) ctx
                     (lambda (ws we ps pe v)
                       (funcall emit
                                (and ws (+ ws delta)) (and we (+ we delta))
                                (+ ps delta) (+ pe delta) v)))))
         new-meta
         (pattern-ordered p)))))
