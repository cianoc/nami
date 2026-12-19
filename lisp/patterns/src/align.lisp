;;;; Alignment operators: land-on, eduppu, tihai, and korvai.

(in-package #:nami-patterns)

(defun check-land-on-target (target)
  "Validate TARGET for LAND-ON: :SAM, a BAR-POS, or an exact rational beat count."
  (cond
    ((bar-pos-p target) target)
    ((eq target :sam) :sam)
    ((realp target) (check-time target))
    (t (error 'pattern-error
              :value target
              :detail (format nil "land-on target must be :sam, (bar n [beat]), or (beats b), got ~S" target)))))

(defun first-sam-at-or-after (snap min-beat)
  "Return the smallest sam (bar beat 1) on SNAP at or after MIN-BEAT."
  (multiple-value-bind (n cs ce) (cached-bar-for-beat snap min-beat)
    (declare (ignore n))
    (if (= min-beat cs) cs ce)))

(defun resolve-sam-target (phrase len align ctx)
  "Resolve :SAM target for PHRASE (length LEN, alignment ALIGN) in CTX.
Returns (values sam-beats anchor)."
  (let ((snap (context-timeline ctx)))
    (unless snap
      (error 'pattern-error
             :value :sam
             :context ctx
             :detail "land-on :sam requires a timeline in the query context"))
    (let* ((anchor (if (eq align :end)
                       len
                       (phrase-last-onset phrase len ctx)))
           (min-beat (+ (context-swap-beats ctx) anchor)))
      (values (first-sam-at-or-after snap min-beat) anchor))))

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
  "Place finite PHRASE so that it lands on TARGET: :SAM, a (bar n [beat])
position, or an exact rational (beats b). (bar ...) and :SAM targets resolve at
query time against the context's timeline (signalling PATTERN-ERROR if no
timeline is present). With :SAM, lands on the first sam (bar beat 1) at or
after (context-swap-beats ctx) + anchor.

ALIGN is :END (default), landing the phrase's end (PHRASE-LENGTH) on TARGET,
or :LAST-ONSET, landing the onset of the phrase's last discrete event on
TARGET. Drops phrase length on the returned pattern so live playback does not
re-shift a positioned phrase.

Examples:
(mapcar #'event-whole-start (query (land-on (beats 16) (then (phrase :a 1) (phrase :b 1) (phrase :c 1))) 12 18))
=> (13 14 15)
(mapcar #'event-whole-start (query (land-on (beats 16) (then (phrase :a 1) (phrase :b 1) (phrase :c 1)) :align :last-onset) 12 18))
=> (14 15 16)
(let ((ctx (make-context :timeline (make-timeline) :swap-beats 4)))
  (mapcar #'event-whole-start (query (land-on :sam (then (phrase :a 1) (phrase :b 1) (phrase :c 1))) 4 12 ctx)))
=> (5 6 7)"
  (let ((target (check-land-on-target target))
        (len (phrase-length phrase)))
    (unless (member align '(:end :last-onset) :test #'eq)
      (error 'pattern-error
             :value align
             :detail (format nil "land-on :align must be :end or :last-onset, got ~S" align)))
    (let ((meta (if (eq target :sam)
                    (list :land-on-target :sam
                          :land-on-sam-resolver
                          (lambda (ctx) (values (resolve-sam-target phrase len align ctx))))
                    (list :land-on-target target))))
      (%make-pattern
       (lambda (start end ctx emit)
         (multiple-value-bind (target-beats anchor)
             (if (eq target :sam)
                 (resolve-sam-target phrase len align ctx)
                 (values (resolve-target-beats target ctx)
                         (if (eq align :end)
                             len
                             (phrase-last-onset phrase len ctx))))
           (let ((delta (- target-beats anchor)))
             (%query phrase (- start delta) (- end delta)
                     (compose-swing-pending ctx 1 (- delta))
                     (lambda (ws we ps pe v)
                       (funcall emit
                                (and ws (+ ws delta)) (and we (+ we delta))
                                (+ ps delta) (+ pe delta) v))))))
       meta
       (pattern-ordered phrase)
       (pattern-swing-mode phrase)))))

(defun eduppu (offset pattern &key (unit :beats))
  "Offset PATTERN relative to sam by OFFSET, a signed exact rational (positive
is anagata, after sam; negative is atita, before sam). UNIT is :BEATS (default)
or :NADAI. With :UNIT :NADAI, OFFSET is measured in nadai subdivisions: on an
endless pattern each sam uses its own nadai, on a fixed LAND-ON target it uses
the nadai at that target, and on a phrase it uses the nadai at bar 1 beat 1
(defaulting to 4 when no timeline is in the query context).

Negative offsets are never clipped at beat 0 and drop phrase length; passing
the result to THEN (or PHRASE-LENGTH) signals PATTERN-ERROR stating that a
negative eduppu offset has no phrase length.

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
         (sam-resolver (getf (pattern-meta p) :land-on-sam-resolver))
         (len (pattern-length p))
         (endless-nadai-p (and (eq unit :nadai) (null target) (null len)))
         (target-meta (cond
                        ((and (eq target :sam) sam-resolver)
                         (list :land-on-target :sam :land-on-sam-resolver sam-resolver))
                        (target (list :land-on-target target))
                        (t nil)))
         (new-meta (cond
                     ((minusp offset)
                      (append target-meta (list :negative-eduppu t)))
                     ((and (eq unit :beats) len)
                      (length-meta (+ len offset)))
                     (target target-meta)
                     (t nil))))
    (if (and (eq unit :beats) (zerop offset))
        p
        (%make-pattern
         (lambda (start end ctx emit)
           (cond
             ((eq unit :beats)
              (%query p (- start offset) (- end offset)
                      (compose-swing-pending ctx 1 (- offset))
                      (lambda (ws we ps pe v)
                        (funcall emit
                                 (and ws (+ ws offset)) (and we (+ we offset))
                                 (+ ps offset) (+ pe offset) v))))
             ((and endless-nadai-p
                   (context-timeline ctx)
                   (not (eq (context-cycle ctx) :free)))
              (let* ((snap (context-timeline ctx))
                     (pass (context-pass ctx))
                     (max-shift (abs offset))
                     (c-lo (cycle-of ctx (- start max-shift)))
                     (c-hi (cycle-of ctx (+ end max-shift))))
                (loop for c from c-lo to c-hi
                      for cs = (cycle-start ctx c)
                      for ce = (cycle-end ctx c)
                      for delta = (/ offset (nadai-at snap cs :pass pass))
                      for sc-s = (+ cs delta)
                      for sc-e = (+ ce delta)
                      do (if (= start end)
                             (when (and (<= sc-s start) (< start sc-e))
                               (%query p (- start delta) (- start delta)
                                       (compose-swing-pending ctx 1 (- delta))
                                       (lambda (ws we ps pe v)
                                         (funcall emit
                                                  (and ws (+ ws delta)) (and we (+ we delta))
                                                  (+ ps delta) (+ pe delta) v))))
                             (let ((qs (max start sc-s))
                                   (qe (min end sc-e)))
                               (when (< qs qe)
                                 (%query p (- qs delta) (- qe delta)
                                         (compose-swing-pending ctx 1 (- delta))
                                         (lambda (ws we ps pe v)
                                           (funcall emit
                                                    (and ws (+ ws delta)) (and we (+ we delta))
                                                    (+ ps delta) (+ pe delta) v)))))))))
             (t
              (let* ((snap (context-timeline ctx))
                     (sam-pos (cond
                                ((and (eq target :sam) sam-resolver)
                                 (funcall sam-resolver ctx))
                                ((bar-pos-p target) (bar (bar-pos-bar target) 1))
                                ((realp target) target)
                                (t 0)))
                     (nadai (if snap
                                (nadai-at snap sam-pos :pass (context-pass ctx))
                                4))
                     (delta (/ offset nadai)))
                (%query p (- start delta) (- end delta)
                        (compose-swing-pending ctx 1 (- delta))
                        (lambda (ws we ps pe v)
                          (funcall emit
                                   (and ws (+ ws delta)) (and we (+ we delta))
                                   (+ ps delta) (+ pe delta) v)))))))
         new-meta
         (and (not endless-nadai-p) (pattern-ordered p))
         (pattern-swing-mode p)))))

(defun tihai (pala &key (gap 0 gap-p) (repeats 3) total-length target (align :last-onset))
  "Build a tihai by repeating finite phrase PALA REPEATS times (default 3) with
GAP beats of silence between repetitions (default 0, a bedam tihai).

If TOTAL-LENGTH (a positive exact rational) is given without GAP, GAP is solved
as (TOTAL-LENGTH - REPEATS * L) / (REPEATS - 1), signalling BAD-SPAN if
negative. Giving both GAP and TOTAL-LENGTH signals PATTERN-ERROR unless they
agree: REPEATS * L + (REPEATS - 1) * GAP = TOTAL-LENGTH.

Without TARGET, returns a finite phrase of length REPEATS * L + (REPEATS - 1) * GAP.
With TARGET, lands the tihai via LAND-ON using ALIGN (default :LAST-ONSET, so
the final stroke strikes on TARGET).

Examples:
(phrase-length (tihai (then (phrase :ta 1) (phrase :dha 1)) :gap 1/2))
=> 7
(mapcar #'event-whole-start
        (query (tihai (then (phrase :ta 1) (phrase :dha 1)) :total-length 8) 0 9))
=> (0 1 3 4 6 7)"
  (let ((len (phrase-length pala)))
    (unless (and (integerp repeats) (plusp repeats))
      (error 'pattern-error
             :value repeats
             :detail (format nil "tihai :repeats must be a positive integer, got ~S" repeats)))
    (when gap-p
      (check-time gap)
      (when (minusp gap)
        (error 'bad-span :value gap :detail "tihai :gap must not be negative")))
    (when total-length
      (check-time total-length)
      (unless (plusp total-length)
        (error 'bad-span :value total-length :detail "tihai :total-length must be positive")))
    (let ((resolved-gap
            (cond
              ((and gap-p total-length)
               (let ((expected (+ (* repeats len) (* (1- repeats) gap))))
                 (unless (= expected total-length)
                   (error 'pattern-error
                          :value (list gap total-length)
                          :detail (format nil "tihai :gap ~A and :total-length ~A disagree (repeats ~D * length ~A + ~D * gap = ~A)"
                                          gap total-length repeats len (1- repeats) expected)))
                 gap))
              (total-length
               (if (= repeats 1)
                   (progn
                     (unless (= len total-length)
                       (error 'pattern-error
                              :value total-length
                              :detail (format nil "tihai with :repeats 1 cannot match :total-length ~A to pala length ~A"
                                              total-length len)))
                     0)
                   (let ((g (/ (- total-length (* repeats len)) (1- repeats))))
                     (when (minusp g)
                       (error 'bad-span
                              :value total-length
                              :detail (format nil "tihai :total-length ~A is shorter than ~D * pala length ~A"
                                              total-length repeats len)))
                     g)))
              (t gap))))
      (let* ((parts (loop for i below repeats
                          collect pala
                          when (and (< i (1- repeats)) (plusp resolved-gap))
                            collect (phrase silence resolved-gap)))
             (result (apply #'then parts)))
        (if target
            (land-on target result :align align)
            result)))))

(defun korvai (purvanga uttaranga &key target (align :last-onset))
  "Concatenate finite phrases PURVANGA and UTTARANGA (typically a TIHAI) with
THEN. Without TARGET, returns a finite phrase of their combined length. With
TARGET, lands the korvai via LAND-ON using ALIGN (default :LAST-ONSET).

Examples:
(phrase-length (korvai (phrase :a 2) (tihai (phrase :dha 1) :gap 1/2)))
=> 6
(event-whole-start
 (car (last (query (korvai (phrase :a 2)
                           (tihai (then (phrase :ta 1/2) (phrase :dha 1/2)) :gap 1/2)
                           :target (beats 8))
                   0 10))))
=> 8"
  (phrase-length purvanga)
  (phrase-length uttaranga)
  (let ((result (then purvanga uttaranga)))
    (if target
        (land-on target result :align align)
        result)))
