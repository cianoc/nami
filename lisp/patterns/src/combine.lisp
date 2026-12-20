;;;; Combining values: structure operators, the ! operators and tuples.
;;;;
;;;; combine joins two patterns event by event with Tidal's appLeft, appRight
;;;; and appBoth. The results are unordered (a driving event's fragments are
;;;; emitted in the other side's order, and later driving events may start
;;;; earlier than those fragments' parts), so do-events sorts them.

(in-package #:nami-patterns)

(defun sect-start (a b) (max a b))
(defun sect-end (a b) (min a b))

(defun combine-driven (fn a b a-first)
  "Tidal's appLeft: the structure comes from A. For each event of A, B is
queried over A's whole (its part when A's event is continuous). Each
overlapping B event gives an event with A's whole, the intersection of the
parts, and the value (FN va vb) when A-FIRST is true. With A-FIRST false A's
value is passed second, (FN vb va), which is how :right calls it with the
roles swapped. The result keeps A's phrase length."
  (let ((mode (combine-swing-modes (list a b))))
    (%make-pattern
     (lambda (start end ctx emit)
       (cond
         ((and (eq mode :delegate) (eq *swing-pass* :unswung-only))
          nil)
         ((and (eq mode :delegate) (eq *swing-pass* :swung-only))
          (let ((*swing-pass* nil))
            (flet ((on-a (ws we ps pe va)
                     (flet ((on-b (bws bwe bps bpe vb)
                              (declare (ignore bws bwe))
                              (let ((s (sect-start ps bps))
                                    (e (sect-end pe bpe)))
                                (when (< s e)
                                  (let ((*in-with-swing* t))
                                    (funcall emit ws we s e
                                             (check-value
                                              (if a-first
                                                  (funcall fn va vb)
                                                  (funcall fn vb va)))))))))
                       (declare (dynamic-extent #'on-b))
                       (apply-context-swing b (or ws ps) (or we pe) ctx #'on-b))))
              (declare (dynamic-extent #'on-a))
              (apply-context-swing a start end ctx #'on-a))))
         (t
          (flet ((on-a (ws we ps pe va)
                   (flet ((on-b (bws bwe bps bpe vb)
                            (declare (ignore bws bwe))
                            (let ((s (sect-start ps bps))
                                  (e (sect-end pe bpe)))
                              (when (< s e)
                                (funcall emit ws we s e
                                         (check-value
                                          (if a-first
                                              (funcall fn va vb)
                                              (funcall fn vb va))))))))
                     (declare (dynamic-extent #'on-b))
                     (%query b (or ws ps) (or we pe) ctx #'on-b))))
            (declare (dynamic-extent #'on-a))
            (%query a start end ctx #'on-a)))))
     (preserve-meta a) nil mode
     (or (pattern-has-land-on-sam a) (pattern-has-land-on-sam b)))))

(defun combine-both (fn a b)
  "Tidal's appBoth: the whole is the intersection of the wholes (the other
side's whole when one is continuous), the part the intersection of the parts."
  (let ((mode (combine-swing-modes (list a b))))
    (%make-pattern
     (lambda (start end ctx emit)
       (cond
         ((and (eq mode :delegate) (eq *swing-pass* :unswung-only))
          nil)
         ((and (eq mode :delegate) (eq *swing-pass* :swung-only))
          (let ((others '())
                (*swing-pass* nil))
            (flet ((collect-b (ws we ps pe vb) (push (list ws we ps pe vb) others)))
              (apply-context-swing b start end ctx #'collect-b))
            (setf others (nreverse others))
            (flet ((on-a (aws awe aps ape va)
                     (dolist (o others)
                       (destructuring-bind (bws bwe bps bpe vb) o
                         (let ((ps (sect-start aps bps))
                               (pe (sect-end ape bpe)))
                           (when (< ps pe)
                             (let ((ws (cond ((and aws bws) (sect-start aws bws))
                                             (aws aws)
                                             (t bws)))
                                   (we (cond ((and awe bwe) (sect-end awe bwe))
                                             (awe awe)
                                             (t bwe))))
                               (when (or (null ws) (< ws we))
                                 (let ((*in-with-swing* t))
                                   (funcall emit ws we ps pe
                                            (check-value (funcall fn va vb))))))))))))
              (apply-context-swing a start end ctx #'on-a))))
         (t
          (let ((others '()))
            (flet ((collect-b (ws we ps pe vb) (push (list ws we ps pe vb) others)))
              (%query b start end ctx #'collect-b))
            (setf others (nreverse others))
            (flet ((on-a (aws awe aps ape va)
                     (dolist (o others)
                       (destructuring-bind (bws bwe bps bpe vb) o
                         (let ((ps (sect-start aps bps))
                               (pe (sect-end ape bpe)))
                           (when (< ps pe)
                             (let ((ws (cond ((and aws bws) (sect-start aws bws))
                                             (aws aws)
                                             (t bws)))
                                   (we (cond ((and awe bwe) (sect-end awe bwe))
                                             (awe awe)
                                             (t bwe))))
                               (when (or (null ws) (< ws we))
                                 (funcall emit ws we ps pe
                                          (check-value (funcall fn va vb)))))))))))
              (%query a start end ctx #'on-a))))))
     nil nil mode
     (or (pattern-has-land-on-sam a) (pattern-has-land-on-sam b)))))

(defun combine (fn a b &key (structure :both))
  "Return a pattern of the events of A and B joined by (FN va vb), the
values of an A event and a B event that overlap. A and B are made patterns by
TO-PATTERN. STRUCTURE says whose wholes the result has, as in Tidal: :left
(A's, one event per overlap with B, so an A event is fragmented where B
changes), :right (B's, likewise), or :both (the intersection of the two
wholes, and of the parts). FN returning a function signals FIELDS-ERROR.
A phrase's length is kept from the side whose structure is kept: with :both,
the shorter of two lengths, or the one there is.

Examples:
(mapcar #'event-value
        (query (combine #'+ (seq 1 2) (seq 10 20 30)) 0 4))
=> (11 21 22 32)
(query (combine #'+ (seq 1 2) (seq 10 20 30) :structure :left) 0 2)
=> (#<EVENT 11 whole [0, 2) part [0, 4/3)> #<EVENT 21 whole [0, 2) part [4/3, 2)>)
(query (combine #'+ (seq 1 2) (seq 10 20 30) :structure :right) 0 2)
=> (#<EVENT 11 whole [0, 4/3) part [0, 4/3)> #<EVENT 21 whole [4/3, 8/3) part [4/3, 2)>)
(phrase-length (combine #'+ (phrase (seq 1 2) 4) (phrase 10 2)))
=> 2"
  (let ((a (to-pattern a))
        (b (to-pattern b)))
    (ecase structure
      (:left (combine-driven fn a b t))
      (:right (combine-driven fn b a nil))
      (:both (let* ((la (pattern-length a))
                    (lb (pattern-length b))
                    (length (if (and la lb) (min la lb) (or la lb)))
                    (both (combine-both fn a b)))
               ;; Clipped, since a continuous event on one side takes the
               ;; other side's whole.
               (if length (clip-to-length both length) both))))))

;;; Merging fields

(defun merge-values (a b)
  "The union of two fields values, B winning. nil is an empty map."
  (flet ((check (v)
           (cond ((null v) (fields))
                 ((fields-p v) v)
                 (t (error 'fields-error :value v
                                         :detail "a fields map is needed here; use structure-only or as-field to make one")))))
    (merge-fields (check a) (check b))))

(defun merge-patterns (structure &rest ps)
  "Return the patterns PS merged as fields, left to right, with the given
STRUCTURE (:left, :right or :both, as in COMBINE) at each step. Later fields
win. A value of nil counts as an empty fields map; any other value that is
not a fields map signals FIELDS-ERROR when queried. No patterns give SILENCE.

Examples:
(query (merge-patterns :left (fields :a 1) (seq (fields :a 5) (fields :b 6)))
       0 4)
=> (#<EVENT #<FIELDS :A 5> whole [0, 4) part [0, 2)> #<EVENT #<FIELDS :A 1 :B 6> whole [0, 4) part [2, 4)>)
(query (merge-patterns :right (fields :a 1) (seq (fields :a 5) (fields :a 6)))
       0 4)
=> (#<EVENT #<FIELDS :A 5> whole [0, 2) part [0, 2)> #<EVENT #<FIELDS :A 6> whole [2, 4) part [2, 4)>)
(query (merge-patterns :left) 0 4)
=> NIL"
  (if (null ps)
      silence
      (reduce (lambda (a b) (combine #'merge-values a b :structure structure))
              (mapcar #'to-pattern ps))))

;;; Arithmetic

(defun value-op (fn va vb)
  "Apply the numeric function FN to the event values VA and VB and return
the result. Numbers: (FN va vb). Two tuples: elementwise, to the longer
length, the shorter wrapping. A tuple and a number: the number is broadcast.
Two fields maps: the union, with FN applied to the keys in both. Fields and a
number: FN applied to every numeric or tuple field, other fields kept. A
symbolic pitch (see NAMI-SCALES:PITCH+) plus or minus a number, or a number
plus a pitch, moves the pitch in its own unit: degrees, positions, steps or
cents. Anything else signals FIELDS-ERROR.

Examples:
(value-op #'+ 1 2)
=> 3
(value-op #'+ (tuple 1 2 3) 10)
=> #<TUPLE 11 12 13>
(value-op #'* (tuple 1 2 3) (tuple 10 20))
=> #<TUPLE 10 40 30>
(value-op #'+ (fields :a 1 :b 2) (fields :b 10 :c 5))
=> #<FIELDS :A 1 :B 12 :C 5>
(value-op #'* (fields :a 2 :s :x) 3)
=> #<FIELDS :A 6 :S :X>
(handler-case (value-op #'+ :a 1) (fields-error () :signalled))
=> :SIGNALLED
(value-op #'+ (nami-scales:degree 0) 2)
=> #<DEGREE 2>"
  (cond ((and (numberp va) (numberp vb)) (funcall fn va vb))
        ((and (realp vb) (pitch-struct-p va) (or (eq fn #'+) (eq fn #'-)))
         (pitch-move va (if (eq fn #'-) (- vb) vb)))
        ((and (realp va) (pitch-struct-p vb) (eq fn #'+))
         (pitch-move vb va))
        ((and (tuple-p va) (tuple-p vb))
         (let ((n (max (tuple-length va) (tuple-length vb))))
           (when (or (zerop (tuple-length va)) (zerop (tuple-length vb)))
             (value-op-error va vb))
           (apply #'tuple (loop for i below n
                                collect (value-op fn (tuple-ref va i) (tuple-ref vb i))))))
        ((and (tuple-p va) (numberp vb))
         (apply #'tuple (mapcar (lambda (x) (value-op fn x vb)) (tuple-values va))))
        ((and (numberp va) (tuple-p vb))
         (apply #'tuple (mapcar (lambda (x) (value-op fn va x)) (tuple-values vb))))
        ((and (fields-p va) (fields-p vb))
         (let ((result va))
           (loop for k across (%fields-keys vb)
                 for v across (%fields-vals vb)
                 do (let ((missing (list nil)))
                      (let ((old (field result k missing)))
                        (setf result
                              (merge-fields result
                                            (fields k (if (eq old missing)
                                                          v
                                                          (value-op fn old v))))))))
           result))
        ((and (fields-p va) (numberp vb))
         (map-fields (lambda (k x) (declare (ignore k))
                       (if (or (numberp x) (tuple-p x)) (value-op fn x vb) x))
                     va))
        ((and (numberp va) (fields-p vb))
         (map-fields (lambda (k x) (declare (ignore k))
                       (if (or (numberp x) (tuple-p x)) (value-op fn va x) x))
                     vb))
        (t (value-op-error va vb))))

(defun pitch-struct-p (x)
  "True when X is a symbolic pitch other than a note keyword."
  (and (typep x 'structure-object) (nami-scales:pitch-p x)))

(defun pitch-move (pitch n)
  "NAMI-SCALES:PITCH+, its error reported as FIELDS-ERROR."
  (handler-case (nami-scales:pitch+ pitch n)
    (nami-scales:scale-error (c)
      (error 'fields-error :value (list pitch n)
                           :detail (nami-scales:scale-error-detail c)))))

(defun value-op-error (va vb)
  (error 'fields-error :value (list va vb)
                       :detail "cannot do arithmetic on these values (see the condition's value)"))

(defmacro define-arithmetic (name fn doc)
  `(defun ,name (a b &key (structure :both))
     ,doc
     (combine (lambda (va vb) (value-op ,fn va vb)) a b :structure structure)))

(define-arithmetic pmin #'min
  "Return the smaller of A and B with VALUE-OP. Arguments and STRUCTURE are
as for COMBINE, with STRUCTURE defaulting to :both.

Examples:
(mapcar #'event-value (query (pmin (seq 1 5) 3) 0 4))
=> (1 3)")
(define-arithmetic pmax #'max
  "Return the larger of A and B with VALUE-OP. Arguments and STRUCTURE are as
for PMIN.

Examples:
(mapcar #'event-value (query (pmax (seq 1 5) 3) 0 4))
=> (3 5)")

;;; The ! operators
;;;
;;; Each operator joins two or more patterns, folding left to right: (!+ a b c)
;;; is (!+ (!+ a b) c). The ! sits on the side whose structure (rhythm) is
;;; kept: !+ keeps the left pattern's, +! the right's, !+! both. The families
;;; are > and < (merge fields, right or left winning) and + - * / % (VALUE-OP).
;;; Fewer than two patterns signal PATTERN-ERROR.

(defun merge-values-left (a b)
  "The union of two fields values, A winning. nil is an empty map."
  (merge-values b a))

(defun fold-patterns (name structure fn patterns)
  (when (or (null patterns) (null (rest patterns)))
    (error 'pattern-error
           :value patterns
           :detail (format nil "~A needs at least two patterns, got ~D"
                           name (length patterns))))
  (reduce (lambda (a b) (combine fn a b :structure structure))
          (mapcar #'to-pattern patterns)))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun bang-doc (doc structure)
    "DOC with a sentence on the phrase length for STRUCTURE put before its
Examples line."
    (let ((at (search (format nil "~%~%Examples:") doc))
          (sentence (ecase structure
                      (:left "The result keeps the length of a phrase on the left.")
                      (:right "The result keeps the length of a phrase on the right.")
                      (:both (format nil "The result has the shorter length of two phrases, or~%the length of the one phrase among them.")))))
      (concatenate 'string (subseq doc 0 at) (string #\Newline) sentence
                   (subseq doc at)))))

(defmacro define-bang (name structure fn doc)
  `(defun ,name (&rest patterns)
     ,(bang-doc doc structure)
     (fold-patterns ',name ,structure ,fn patterns)))

(define-bang !> :left #'merge-values
  "Merge the fields of PATTERNS, the right side winning where both have a
field, keeping the rhythm of the left pattern. The ! marks the side whose
structure is kept, and !>! keeps both. Takes two or more patterns, folded
left to right. See also >! and !>!. To build the values, see FIELDS and
AS-FIELD.

Examples:
(mapcar #'event-value
        (query (!> (fields :note 60 :amp 1)
                   (fields :amp 1/2 :instrument :bells))
               0 4))
=> (#<FIELDS :NOTE 60 :AMP 1/2 :INSTRUMENT :BELLS>)
(query (!> (seq (fields :note 60) (fields :note 64))
           (fields :instrument :bells :amp 1/2))
       0 4)
=> (#<EVENT #<FIELDS :NOTE 60 :INSTRUMENT :BELLS :AMP 1/2> whole [0, 2) part [0, 2)> #<EVENT #<FIELDS :NOTE 64 :INSTRUMENT :BELLS :AMP 1/2> whole [2, 4) part [2, 4)>)
(phrase-length (!> (phrase (euclid 3 8) 4) (fields :note 60)))
=> 4")

(define-bang >! :right #'merge-values
  "Merge the fields of PATTERNS, the right side winning where both have a
field, keeping the rhythm of the right pattern. The ! marks the side whose
structure is kept, and !>! keeps both. Takes two or more patterns, folded
left to right. See also !> and !>!.

Examples:
(mapcar #'event-value
        (query (>! (fields :note 60 :amp 1)
                   (fields :amp 1/2 :instrument :bells))
               0 4))
=> (#<FIELDS :NOTE 60 :AMP 1/2 :INSTRUMENT :BELLS>)
(query (>! (seq (fields :note 60) (fields :note 64))
           (fields :instrument :bells :amp 1/2))
       0 4)
=> (#<EVENT #<FIELDS :NOTE 60 :INSTRUMENT :BELLS :AMP 1/2> whole [0, 4) part [0, 2)> #<EVENT #<FIELDS :NOTE 64 :INSTRUMENT :BELLS :AMP 1/2> whole [0, 4) part [2, 4)>)
(phrase-length (>! (fields :amp 1/2) (phrase (euclid 3 8) 4)))
=> 4")

(define-bang !>! :both #'merge-values
  "Merge the fields of PATTERNS, the right side winning where both have a
field, keeping the rhythm of both patterns. The ! marks the side whose
structure is kept, and !>! keeps both. Takes two or more patterns, folded
left to right. See also !> and >!.

Examples:
(mapcar #'event-value
        (query (!>! (fields :note 60 :amp 1)
                    (fields :amp 1/2 :instrument :bells))
               0 4))
=> (#<FIELDS :NOTE 60 :AMP 1/2 :INSTRUMENT :BELLS>)
(query (!>! (seq (fields :note 60) (fields :note 64))
            (fields :instrument :bells :amp 1/2))
       0 4)
=> (#<EVENT #<FIELDS :NOTE 60 :INSTRUMENT :BELLS :AMP 1/2> whole [0, 2) part [0, 2)> #<EVENT #<FIELDS :NOTE 64 :INSTRUMENT :BELLS :AMP 1/2> whole [2, 4) part [2, 4)>)
(phrase-length (!>! (phrase (fields :a 1) 4) (phrase (fields :b 2) 2)))
=> 2")

(define-bang !< :left #'merge-values-left
  "Merge the fields of PATTERNS, the left side winning where both have a field,
keeping the rhythm of the left pattern. The ! marks the side whose structure
is kept, and !<! keeps both. Takes two or more patterns, folded left to
right. See also <! and !<!. To build the values, see FIELDS and AS-FIELD.

Examples:
(mapcar #'event-value
        (query (!< (fields :note 60 :amp 1)
                   (fields :amp 1/2 :instrument :bells))
               0 4))
=> (#<FIELDS :AMP 1 :INSTRUMENT :BELLS :NOTE 60>)
(query (!< (seq (fields :note 60) (fields :note 64))
           (fields :instrument :bells :amp 1/2))
       0 4)
=> (#<EVENT #<FIELDS :INSTRUMENT :BELLS :AMP 1/2 :NOTE 60> whole [0, 2) part [0, 2)> #<EVENT #<FIELDS :INSTRUMENT :BELLS :AMP 1/2 :NOTE 64> whole [2, 4) part [2, 4)>)")

(define-bang <! :right #'merge-values-left
  "Merge the fields of PATTERNS, the left side winning where both have a field,
keeping the rhythm of the right pattern. The ! marks the side whose
structure is kept, and !<! keeps both. Takes two or more patterns, folded
left to right. See also !< and !<!.

Examples:
(mapcar #'event-value
        (query (<! (fields :note 60 :amp 1)
                   (fields :amp 1/2 :instrument :bells))
               0 4))
=> (#<FIELDS :AMP 1 :INSTRUMENT :BELLS :NOTE 60>)
(query (<! (seq (fields :note 60) (fields :note 64))
           (fields :instrument :bells :amp 1/2))
       0 4)
=> (#<EVENT #<FIELDS :INSTRUMENT :BELLS :AMP 1/2 :NOTE 60> whole [0, 4) part [0, 2)> #<EVENT #<FIELDS :INSTRUMENT :BELLS :AMP 1/2 :NOTE 64> whole [0, 4) part [2, 4)>)")

(define-bang !<! :both #'merge-values-left
  "Merge the fields of PATTERNS, the left side winning where both have a field,
keeping the rhythm of both patterns. The ! marks the side whose structure is
kept, and !<! keeps both. Takes two or more patterns, folded left to right.
See also !< and <!.

Examples:
(mapcar #'event-value
        (query (!<! (fields :note 60 :amp 1)
                    (fields :amp 1/2 :instrument :bells))
               0 4))
=> (#<FIELDS :AMP 1 :INSTRUMENT :BELLS :NOTE 60>)
(query (!<! (seq (fields :note 60) (fields :note 64))
            (fields :instrument :bells :amp 1/2))
       0 4)
=> (#<EVENT #<FIELDS :INSTRUMENT :BELLS :AMP 1/2 :NOTE 60> whole [0, 2) part [0, 2)> #<EVENT #<FIELDS :INSTRUMENT :BELLS :AMP 1/2 :NOTE 64> whole [2, 4) part [2, 4)>)")

(define-bang !+ :left (lambda (va vb) (value-op #'+ va vb))
  "Add the values of PATTERNS (a melody and a transposition, say), keeping the
rhythm of the left pattern. The ! marks the side whose structure is kept,
and !+! keeps both. Takes two or more patterns, folded left to right. See
also +! and !+!.

Examples:
(mapcar #'event-value
        (query (!+ (seq 60 62 64) 12)
               0 4))
=> (72 74 76)
(query (!+ (seq 60 62) (seq 0 7 12))
       0 2)
=> (#<EVENT 60 whole [0, 2) part [0, 4/3)> #<EVENT 67 whole [0, 2) part [4/3, 2)>)")

(define-bang +! :right (lambda (va vb) (value-op #'+ va vb))
  "Add the values of PATTERNS (a melody and a transposition, say), keeping the
rhythm of the right pattern. The ! marks the side whose structure is kept,
and !+! keeps both. Takes two or more patterns, folded left to right. See
also !+ and !+!.

Examples:
(mapcar #'event-value
        (query (+! (seq 60 62 64) 12)
               0 4))
=> (72 74 76)
(query (+! (seq 60 62) (seq 0 7 12))
       0 2)
=> (#<EVENT 60 whole [0, 4/3) part [0, 4/3)> #<EVENT 67 whole [4/3, 8/3) part [4/3, 2)>)")

(define-bang !+! :both (lambda (va vb) (value-op #'+ va vb))
  "Add the values of PATTERNS (a melody and a transposition, say), keeping the
rhythm of both patterns. The ! marks the side whose structure is kept, and
!+! keeps both. Takes two or more patterns, folded left to right. See also
!+ and +!.

Examples:
(mapcar #'event-value
        (query (!+! (seq 60 62 64) 12)
               0 4))
=> (72 74 76)
(query (!+! (seq 60 62) (seq 0 7 12))
       0 2)
=> (#<EVENT 60 whole [0, 4/3) part [0, 4/3)> #<EVENT 67 whole [4/3, 2) part [4/3, 2)>)")

(define-bang !- :left (lambda (va vb) (value-op #'- va vb))
  "Subtract the later values of PATTERNS from the earlier, keeping the rhythm
of the left pattern. The ! marks the side whose structure is kept, and !-!
keeps both. Takes two or more patterns, folded left to right. See also -!
and !-!.

Examples:
(mapcar #'event-value
        (query (!- (seq 72 74 76) 12)
               0 4))
=> (60 62 64)")

(define-bang -! :right (lambda (va vb) (value-op #'- va vb))
  "Subtract the later values of PATTERNS from the earlier, keeping the rhythm
of the right pattern. The ! marks the side whose structure is kept, and !-!
keeps both. Takes two or more patterns, folded left to right. See also !-
and !-!.

Examples:
(mapcar #'event-value
        (query (-! (seq 72 74 76) 12)
               0 4))
=> (60 62 64)")

(define-bang !-! :both (lambda (va vb) (value-op #'- va vb))
  "Subtract the later values of PATTERNS from the earlier, keeping the rhythm
of both patterns. The ! marks the side whose structure is kept, and !-!
keeps both. Takes two or more patterns, folded left to right. See also !-
and -!.

Examples:
(mapcar #'event-value
        (query (!-! (seq 72 74 76) 12)
               0 4))
=> (60 62 64)")

(define-bang !* :left (lambda (va vb) (value-op #'* va vb))
  "Multiply the values of PATTERNS (to scale an amplitude, say), keeping the
rhythm of the left pattern. The ! marks the side whose structure is kept,
and !*! keeps both. Takes two or more patterns, folded left to right. See
also *! and !*!.

Examples:
(mapcar #'event-value
        (query (!* (seq (fields :s :bd :amp 1) (fields :s :sn :amp 3/4))
                   1/2)
               0 4))
=> (#<FIELDS :S :BD :AMP 1/2> #<FIELDS :S :SN :AMP 3/8>)")

(define-bang *! :right (lambda (va vb) (value-op #'* va vb))
  "Multiply the values of PATTERNS (to scale an amplitude, say), keeping the
rhythm of the right pattern. The ! marks the side whose structure is kept,
and !*! keeps both. Takes two or more patterns, folded left to right. See
also !* and !*!.

Examples:
(mapcar #'event-value
        (query (*! (seq (fields :s :bd :amp 1) (fields :s :sn :amp 3/4))
                   1/2)
               0 4))
=> (#<FIELDS :S :BD :AMP 1/2> #<FIELDS :S :SN :AMP 3/8>)")

(define-bang !*! :both (lambda (va vb) (value-op #'* va vb))
  "Multiply the values of PATTERNS (to scale an amplitude, say), keeping the
rhythm of both patterns. The ! marks the side whose structure is kept, and
!*! keeps both. Takes two or more patterns, folded left to right. See also
!* and *!.

Examples:
(mapcar #'event-value
        (query (!*! (seq (fields :s :bd :amp 1) (fields :s :sn :amp 3/4))
                    1/2)
               0 4))
=> (#<FIELDS :S :BD :AMP 1/2> #<FIELDS :S :SN :AMP 3/8>)")

(define-bang !/ :left (lambda (va vb) (value-op #'/ va vb))
  "Divide the earlier values of PATTERNS by the later (integers give exact
rationals), keeping the rhythm of the left pattern. The ! marks the side
whose structure is kept, and !/! keeps both. Takes two or more patterns,
folded left to right. See also /! and !/!.

Examples:
(mapcar #'event-value
        (query (!/ (seq 1 3) 2)
               0 4))
=> (1/2 3/2)")

(define-bang /! :right (lambda (va vb) (value-op #'/ va vb))
  "Divide the earlier values of PATTERNS by the later (integers give exact
rationals), keeping the rhythm of the right pattern. The ! marks the side
whose structure is kept, and !/! keeps both. Takes two or more patterns,
folded left to right. See also !/ and !/!.

Examples:
(mapcar #'event-value
        (query (/! (seq 1 3) 2)
               0 4))
=> (1/2 3/2)")

(define-bang !/! :both (lambda (va vb) (value-op #'/ va vb))
  "Divide the earlier values of PATTERNS by the later (integers give exact
rationals), keeping the rhythm of both patterns. The ! marks the side whose
structure is kept, and !/! keeps both. Takes two or more patterns, folded
left to right. See also !/ and /!.

Examples:
(mapcar #'event-value
        (query (!/! (seq 1 3) 2)
               0 4))
=> (1/2 3/2)")

(define-bang !% :left (lambda (va vb) (value-op #'mod va vb))
  "Take the earlier values of PATTERNS modulo the later (a pitch class, say),
keeping the rhythm of the left pattern. The ! marks the side whose structure
is kept, and !%! keeps both. Takes two or more patterns, folded left to
right. See also %! and !%!.

Examples:
(mapcar #'event-value
        (query (!% (seq 60 62 64) 12)
               0 4))
=> (0 2 4)")

(define-bang %! :right (lambda (va vb) (value-op #'mod va vb))
  "Take the earlier values of PATTERNS modulo the later (a pitch class, say),
keeping the rhythm of the right pattern. The ! marks the side whose
structure is kept, and !%! keeps both. Takes two or more patterns, folded
left to right. See also !% and !%!.

Examples:
(mapcar #'event-value
        (query (%! (seq 60 62 64) 12)
               0 4))
=> (0 2 4)")

(define-bang !%! :both (lambda (va vb) (value-op #'mod va vb))
  "Take the earlier values of PATTERNS modulo the later (a pitch class, say),
keeping the rhythm of both patterns. The ! marks the side whose structure is
kept, and !%! keeps both. Takes two or more patterns, folded left to right.
See also !% and %!.

Examples:
(mapcar #'event-value
        (query (!%! (seq 60 62 64) 12)
               0 4))
=> (0 2 4)")

;;; Tuples

(defun needs-expansion-p (v)
  (or (tuple-p v)
      (and (fields-p v) (some #'tuple-p (%fields-vals v)))))

(defun expand-value (v fn)
  "Call FN on each plain value V expands to, in order."
  (cond ((tuple-p v)
         (dolist (x (tuple-values v)) (expand-value x fn)))
        ((needs-expansion-p v)
         (let ((n (loop for x across (%fields-vals v)
                        when (tuple-p x) maximize (tuple-length x))))
           (dotimes (i n)
             (expand-value (map-fields (lambda (k x) (declare (ignore k))
                                         (if (tuple-p x) (tuple-ref x i) x))
                                       v)
                           fn))))
        (t (funcall fn v))))

(defun expand-tuples (p)
  "Return P with each tuple value turned into one event per element, with
the same whole and part. A fields value with tuple fields gives as many events
as its longest tuple, event i taking element i (wrapping) of each tuple field.
Other values pass through. P is made a pattern by TO-PATTERN. A phrase keeps
its length.

Examples:
(mapcar #'event-value (query (expand-tuples (per-cycle (tuple 60 64 67))) 0 4))
=> (60 64 67)
(mapcar #'event-value
        (query (expand-tuples (per-cycle (fields :note (tuple 60 64) :amp 1))) 0 4))
=> (#<FIELDS :NOTE 60 :AMP 1> #<FIELDS :NOTE 64 :AMP 1>)"
  (let ((p (to-pattern p)))
    (%make-pattern
     (lambda (start end ctx emit)
       (%query p start end ctx
               (lambda (ws we ps pe v)
                 (if (needs-expansion-p v)
                     (expand-value v (lambda (x) (funcall emit ws we ps pe x)))
                     (funcall emit ws we ps pe v)))))
     (preserve-meta p) (pattern-ordered p) (pattern-swing-mode p)
     (pattern-has-land-on-sam p))))

;;; Fields helpers

(defun as-field (key p)
  "Return P with each value v replaced by (fields KEY v). A KEY that is not
a keyword signals FIELDS-ERROR when the pattern is queried. A phrase keeps its
length.

Examples:
(mapcar #'event-value (query (as-field :note (seq 60 62)) 0 4))
=> (#<FIELDS :NOTE 60> #<FIELDS :NOTE 62>)
(phrase-length (as-field :note (phrase (seq 60 62) 4)))
=> 4"
  (pmap (lambda (v) (fields key v)) p))

(defun structure-only (p)
  "Return P with every value replaced by an empty fields map, keeping its
structure, and a phrase's length.

Examples:
(mapcar #'event-value (query (structure-only (seq 60 62)) 0 4))
=> (#<FIELDS> #<FIELDS>)"
  (let ((empty (fields)))
    (pmap (lambda (v) (declare (ignore v)) empty) p)))
