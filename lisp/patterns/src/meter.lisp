;;;; Meters, additive groupings, Carnatic talas, and nadai (gati).

(in-package #:nami-patterns)

(defstruct (meter (:constructor %make-meter (numerator denominator grouping angas name beat-unit))
                  (:copier nil))
  (numerator 4 :type (integer 1) :read-only t)
  (denominator 4 :type (integer 1) :read-only t)
  (grouping '(1 1 1 1) :type list :read-only t)
  (angas '(:group :group :group :group) :type list :read-only t)
  (name nil :read-only t)
  (beat-unit 1/4 :type rational :read-only t))

(setf (documentation 'meter 'type)
      "A musical meter (time signature, additive grouping, or Carnatic tala).

Examples:
(meter-p (make-meter 4 4))
=> T"
      (documentation 'meter-p 'function)
      "Return T when OBJECT is a METER, else NIL.

Examples:
(meter-p (make-meter 4 4))
=> T"
      (documentation 'meter-numerator 'function)
      "The numerator of METER, a positive integer.

Examples:
(meter-numerator (make-meter 7 8))
=> 7"
      (documentation 'meter-denominator 'function)
      "The denominator of METER, a positive integer.

Examples:
(meter-denominator (make-meter 7 8))
=> 8"
      (documentation 'meter-grouping 'function)
      "The additive grouping of METER as a list of positive integers summing to
its numerator.

Examples:
(meter-grouping (make-meter 7 8 :grouping '(2 2 3)))
=> (2 2 3)"
      (documentation 'meter-angas 'function)
      "The list of anga kinds (:LAGHU, :DRUTAM, :ANUDRUTAM, or :GROUP) for each
group in METER.

Examples:
(meter-angas (tala :adi))
=> (:LAGHU :DRUTAM :DRUTAM)"
      (documentation 'meter-name 'function)
      "The optional name of METER (a symbol, string, list, or NIL).

Examples:
(meter-name (tala :adi))
=> :ADI"
      (documentation 'meter-beat-unit 'function)
      "The note-value of one beat for METER as a positive rational (default 1/4,
a quarter note).

Examples:
(meter-beat-unit (make-meter 4 4))
=> 1/4")

(defun default-meter-grouping (numerator denominator)
  (if (and (> numerator 3) (>= denominator 8) (zerop (mod numerator 3)))
      (make-list (/ numerator 3) :initial-element 3)
      (make-list numerator :initial-element 1)))

(defun make-meter (numerator denominator &key grouping angas name (beat-unit 1/4))
  "Return a METER for NUMERATOR/DENOMINATOR (positive integers). GROUPING is a
list of positive integers summing to NUMERATOR (defaulting to compound threes
for compound meters like 6/8, else ones). ANGAS is a list of anga kinds
(:LAGHU, :DRUTAM, :ANUDRUTAM, :GROUP) matching GROUPING in length. NAME is an
optional name (symbol, string, or list). BEAT-UNIT is the rational note-value
of one beat (default 1/4).

Examples:
(meter-bar-length (make-meter 7 8 :grouping '(2 2 3)))
=> 7/2"
  (unless (and (integerp numerator) (plusp numerator))
    (error 'pattern-error :value numerator
                          :detail (format nil "meter numerator must be a positive integer, got ~S" numerator)))
  (unless (and (integerp denominator) (plusp denominator))
    (error 'pattern-error :value denominator
                          :detail (format nil "meter denominator must be a positive integer, got ~S" denominator)))
  (check-time beat-unit)
  (unless (plusp beat-unit)
    (error 'bad-span :value beat-unit
                     :detail (format nil "beat-unit must be positive, got ~S" beat-unit)))
  (let* ((grp (or grouping (default-meter-grouping numerator denominator)))
         (ang (or angas (make-list (length grp) :initial-element :group))))
    (unless (and (listp grp) (every (lambda (x) (and (integerp x) (plusp x))) grp))
      (error 'pattern-error :value grp
                            :detail (format nil "meter grouping must be positive integers, got ~S" grp)))
    (unless (= (reduce #'+ grp) numerator)
      (error 'pattern-error :value grp
                            :detail (format nil "meter grouping ~S must sum to numerator ~D" grp numerator)))
    (unless (and (listp ang) (= (length ang) (length grp))
                 (every (lambda (k) (member k '(:laghu :drutam :anudrutam :group) :test #'eq)) ang))
      (error 'pattern-error :value ang
                            :detail (format nil "meter angas ~S must match grouping length ~D" ang (length grp))))
    (%make-meter numerator denominator grp ang name beat-unit)))

(defun meter-bar-length (meter)
  "Return the length of one bar of METER in beats, an exact rational:
NUMERATOR * ((1 / DENOMINATOR) / BEAT-UNIT).

Examples:
(meter-bar-length (make-meter 6 8))
=> 3
(meter-bar-length (make-meter 7 8 :grouping '(2 2 3)))
=> 7/2"
  (* (meter-numerator meter)
     (/ (/ 1 (meter-denominator meter))
        (meter-beat-unit meter))))

(defun jati-value (jati)
  (case jati
    (:tisra 3)
    (:chatusra 4)
    (:khanda 5)
    (:misra 7)
    (:sankeerna 9)
    (otherwise
     (error 'pattern-error :value jati
                           :detail (format nil "unknown tala jati ~S (use :tisra, :chatusra, :khanda, :misra, or :sankeerna)" jati)))))

(defun tala (family &optional jati)
  "Return a METER for a Carnatic tala. FAMILY is one of the 7 Suladi Sapta
Talas (:DHRUVA, :MATYA, :RUPAKA, :JHAMPA, :TRIPUTA, :ATA, :EKA) paired with
JATI (:TISRA, :CHATUSRA, :KHANDA, :MISRA, :SANKEERNA; default :CHATUSRA), or a
named shortcut (:ADI, :RUPAKA, :MISRA-CHAPU, :KHANDA-CHAPU, :TISRA-CHAPU,
:SANKEERNA-CHAPU) when JATI is omitted.

Examples:
(meter-grouping (tala :adi))
=> (4 2 2)
(meter-bar-length (tala :dhruva :misra))
=> 23"
  (when (null jati)
    (case family
      (:adi
       (return-from tala
         (make-meter 8 4 :grouping '(4 2 2) :angas '(:laghu :drutam :drutam) :name :adi)))
      (:rupaka
       (return-from tala
         (make-meter 6 4 :grouping '(2 4) :angas '(:drutam :laghu) :name :rupaka)))
      (:misra-chapu
       (return-from tala
         (make-meter 7 4 :grouping '(3 2 2) :angas '(:group :group :group) :name :misra-chapu)))
      (:khanda-chapu
       (return-from tala
         (make-meter 5 4 :grouping '(2 3) :angas '(:group :group) :name :khanda-chapu)))
      (:tisra-chapu
       (return-from tala
         (make-meter 3 4 :grouping '(1 2) :angas '(:group :group) :name :tisra-chapu)))
      (:sankeerna-chapu
       (return-from tala
         (make-meter 9 4 :grouping '(2 2 2 3) :angas '(:group :group :group :group) :name :sankeerna-chapu)))))
  (let* ((j (jati-value (or jati :chatusra)))
         (angas (case family
                  (:dhruva  '(:laghu :drutam :laghu :laghu))
                  (:matya   '(:laghu :drutam :laghu))
                  (:rupaka  '(:drutam :laghu))
                  (:jhampa  '(:laghu :anudrutam :drutam))
                  (:triputa '(:laghu :drutam :drutam))
                  (:ata     '(:laghu :laghu :drutam :drutam))
                  (:eka     '(:laghu))
                  (otherwise
                   (error 'pattern-error :value family
                                         :detail (format nil "unknown tala ~S" family)))))
         (grp (mapcar (lambda (a)
                        (ecase a
                          (:laghu j)
                          (:drutam 2)
                          (:anudrutam 1)))
                      angas))
         (total (reduce #'+ grp)))
    (make-meter total 4 :grouping grp :angas angas :name (list family (or jati :chatusra)))))

(defun meter (spec &key grouping beat-unit)
  "Coerce SPEC to a METER. SPEC may be an existing METER, a (NUMERATOR
DENOMINATOR) list, or a named tala keyword (:ADI, :RUPAKA, :MISRA-CHAPU, etc.).
Optional GROUPING and BEAT-UNIT override the meter's defaults.

Examples:
(meter-bar-length (meter '(7 8) :grouping '(2 2 3)))
=> 7/2
(meter-grouping (meter :adi))
=> (4 2 2)"
  (cond
    ((meter-p spec)
     (if (or grouping beat-unit)
         (make-meter (meter-numerator spec) (meter-denominator spec)
                     :grouping (or grouping (meter-grouping spec))
                     :angas (if grouping nil (meter-angas spec))
                     :name (meter-name spec)
                     :beat-unit (or beat-unit (meter-beat-unit spec)))
         spec))
    ((and (consp spec) (= (length spec) 2))
     (apply #'make-meter (first spec) (second spec)
            (append (when grouping (list :grouping grouping))
                    (when beat-unit (list :beat-unit beat-unit)))))
    ((keywordp spec)
     (let ((m (tala spec)))
       (if (or grouping beat-unit)
           (meter m :grouping grouping :beat-unit beat-unit)
           m)))
    (t
     (error 'pattern-error :value spec
                           :detail (format nil "cannot make a meter from ~S" spec)))))

(defun meter-unit-beats (meter)
  "Duration in beats of one numerator unit of METER."
  (/ (/ 1 (meter-denominator meter)) (meter-beat-unit meter)))

(defun check-beat-in-bar (meter beat-in-bar)
  (check-time beat-in-bar)
  (let ((len (meter-bar-length meter)))
    (when (or (< beat-in-bar 1) (>= beat-in-bar (1+ len)))
      (error 'bad-span :value beat-in-bar
                       :detail (format nil "beat-in-bar ~A is outside [1, ~A)"
                                       beat-in-bar (1+ len)))))
  beat-in-bar)

(defun meter-anga-at (meter beat-in-bar)
  "Return (values ANGA-INDEX BEAT-IN-ANGA ANGA-KIND) for 1-based BEAT-IN-BAR
within METER. ANGA-INDEX is 1-based, BEAT-IN-ANGA is a 1-based rational within
that anga, and ANGA-KIND is :LAGHU, :DRUTAM, :ANUDRUTAM, or :GROUP.

Examples:
(multiple-value-list (meter-anga-at (tala :adi) 5))
=> (2 1 :DRUTAM)
(multiple-value-list (meter-anga-at (tala :adi) 11/2))
=> (2 3/2 :DRUTAM)"
  (check-beat-in-bar meter beat-in-bar)
  (let ((pos (- beat-in-bar 1))
        (unit (meter-unit-beats meter))
        (acc 0))
    (loop for g in (meter-grouping meter)
          for kind in (meter-angas meter)
          for idx from 1
          for g-beats = (* g unit)
          do (when (< pos (+ acc g-beats))
               (return-from meter-anga-at
                 (values idx (+ 1 (- pos acc)) kind)))
             (incf acc g-beats))))

(defun meter-metric-weight (meter beat-in-bar)
  "Return the default metric weight (exact rational in [0, 1]) for 1-based
BEAT-IN-BAR in METER, derived from its additive grouping: 1 on beat 1 (downbeat),
3/4 on group starts, 1/2 on other pulse beats, and 1/4 on subdivisions.

Examples:
(mapcar (lambda (b) (meter-metric-weight (tala :adi) b)) '(1 2 5 3/2))
=> (1 1/2 3/4 1/4)"
  (check-beat-in-bar meter beat-in-bar)
  (let ((pos (- beat-in-bar 1))
        (unit (meter-unit-beats meter)))
    (when (zerop pos)
      (return-from meter-metric-weight 1))
    (let ((acc 0))
      (dolist (g (meter-grouping meter))
        (incf acc (* g unit))
        (when (= pos acc)
          (return-from meter-metric-weight 3/4))))
    (if (integerp (/ pos unit)) 1/2 1/4)))

(defun nadai-subdivision (spec)
  "Return the integer beat subdivision for nadai (gati) SPEC: :TISRA (3),
:CHATUSRA (4), :KHANDA (5), :MISRA (7), :SANKEERNA (9), or a positive integer.

Examples:
(nadai-subdivision :tisra)
=> 3
(nadai-subdivision 5)
=> 5"
  (cond
    ((and (integerp spec) (plusp spec)) spec)
    ((eq spec :tisra) 3)
    ((eq spec :chatusra) 4)
    ((eq spec :khanda) 5)
    ((eq spec :misra) 7)
    ((eq spec :sankeerna) 9)
    (t (error 'pattern-error :value spec
                             :detail (format nil "nadai must be :tisra, :chatusra, :khanda, :misra, :sankeerna, or a positive integer, got ~S" spec)))))
