;;;; Modes: a subset of a scale's steps with a root, and degrees over them.

(in-package #:nami-scales)

(defstruct (mode (:constructor %make-mode (name scale root-step degrees &optional root-note))
                 (:copier nil))
  (name nil :read-only t)
  (scale nil :read-only t)
  (root-step 0 :read-only t)
  (degrees #() :type simple-vector :read-only t)
  (root-note nil :read-only t))

(defmethod print-object ((mode mode) stream)
  (print-unreadable-object (mode stream :type t)
    (format stream "~@[~S ~]root ~A" (mode-name mode)
            (or (first (step-names (mode-scale mode) (mode-root-step mode)))
                (mode-root-step mode)))))

(setf (documentation 'mode 'type)
      "A mode: a root step of a scale and the steps above it that are its
degrees, within one period. Degree 0 is the root; degrees beyond the mode's
size continue into the next period. Make one with MAKE-MODE or MODE.

Examples:
(typep (mode :major :c4) 'mode)
=> T")

(setf (documentation 'mode-p 'function)
      "Return true when X is a MODE.

Examples:
(mode-p (mode :dorian :d4))
=> T")

(setf (documentation 'mode-name 'function)
      "Return the name of the MODE, a keyword, or nil.

Examples:
(mode-name (mode :lydian :f4))
=> :LYDIAN")

(setf (documentation 'mode-scale 'function)
      "Return the SCALE of the MODE.

Examples:
(scale-name (mode-scale (mode :major :c4)))
=> :12-EDO-A440")

(setf (documentation 'mode-root-step 'function)
      "Return the step of the MODE's root, degree 0 in octave 0.

Examples:
(mode-root-step (mode :major :c4))
=> 60")

(setf (documentation 'mode-degrees 'function)
      "Return the MODE's degrees: a simple vector of steps above the root,
starting with 0, ascending, within one period.

Examples:
(mode-degrees (mode :major :c4))
=> #(0 2 4 5 7 9 11)"
      (documentation 'mode-root-note 'function)
      "Return the keyword note spelling given for MODE's root, or NIL when
constructed from an integer step or rotated.

Examples:
(mode-root-note (mode :major :g-4))
=> :G-4")

(defun mode-size (mode)
  "Return the number of degrees in one period of MODE.

Examples:
(mode-size (mode :major-pentatonic :c4))
=> 5"
  (length (mode-degrees mode)))

(defun root-step-of (scale root)
  (cond ((integerp root) root)
        ((keywordp root) (note-step scale root))
        (t (error 'scale-error :detail "a root is a note keyword or an integer step"
                               :value root))))

(defun make-mode (scale root intervals &key name)
  "Return a MODE of SCALE (a scale or a registered scale's name) whose root
is ROOT (a note keyword, or an integer step) and whose degrees are separated
by INTERVALS, a list of positive integers in steps that adds up to one period
of the scale's tuning (the last interval returns to the root). NAME is a
keyword or nil.

Examples:
(mode-degrees (make-mode :12-edo-a440 :c4 '(2 2 3 2 3)))
=> #(0 2 4 7 9)
(handler-case (make-mode :12-edo-a440 :c4 '(2 2 3)) (scale-error () :signalled))
=> :SIGNALLED"
  (let* ((scale (find-scale scale))
         (n (tuning-size (scale-tuning scale))))
    (unless (and (consp intervals) (every (lambda (i) (and (integerp i) (plusp i))) intervals))
      (error 'scale-error :detail "intervals must be a list of positive integers"
                          :value intervals))
    (unless (= n (reduce #'+ intervals))
      (error 'scale-error
             :detail (format nil "intervals must add up to the period, ~D steps" n)
             :value intervals))
    (%make-mode name scale (root-step-of scale root)
                (coerce (loop for i in (butlast intervals)
                              sum i into acc
                              collect acc into ds
                              finally (return (cons 0 ds)))
                        'simple-vector)
                (and (keywordp root) root))))

(defparameter *mode-templates*
  '((:chromatic 1 1 1 1 1 1 1 1 1 1 1 1)
    (:major 2 2 1 2 2 2 1)
    (:minor 2 1 2 2 1 2 2)
    (:harmonic-minor 2 1 2 2 1 3 1)
    (:melodic-minor 2 1 2 2 2 2 1)
    (:neapolitan-minor 1 2 2 2 1 3 1)
    (:hungarian-minor 2 1 3 1 1 3 1)
    (:ionian 2 2 1 2 2 2 1)
    (:dorian 2 1 2 2 2 1 2)
    (:phrygian 1 2 2 2 1 2 2)
    (:lydian 2 2 2 1 2 2 1)
    (:mixolydian 2 2 1 2 2 1 2)
    (:aeolian 2 1 2 2 1 2 2)
    (:locrian 1 2 2 1 2 2 2)
    (:whole-tone 2 2 2 2 2 2)
    (:altered 1 2 1 2 2 2 2)
    (:major-pentatonic 2 2 3 2 3)
    (:minor-pentatonic 3 2 2 3 2)
    (:suspended-pentatonic 2 3 2 3 2)
    (:blues-minor 3 2 3 2 2)
    (:japanese-pentatonic 1 4 2 1 4))
  "Interval templates for MODE, in 12-step tunings.")

(defun mode (name root &key (scale :12-edo-a440))
  "Return the named MODE on ROOT (a note keyword or step) of SCALE (by
default :12-EDO-A440). The names, all for 12-step tunings: :CHROMATIC, :MAJOR,
:MINOR, :HARMONIC-MINOR, :MELODIC-MINOR, :NEAPOLITAN-MINOR, :HUNGARIAN-MINOR,
the church modes :IONIAN to :LOCRIAN, :WHOLE-TONE, :ALTERED,
:MAJOR-PENTATONIC, :MINOR-PENTATONIC, :SUSPENDED-PENTATONIC, :BLUES-MINOR and
:JAPANESE-PENTATONIC. An unknown name signals SCALE-ERROR.

Examples:
(mode-degrees (mode :dorian :d4))
=> #(0 2 3 5 7 9 10)
(mode-root-step (mode :minor :a3 :scale :just-c))
=> 57"
  (let ((template (assoc name *mode-templates*)))
    (unless template
      (error 'scale-error :detail "no mode of that name" :value name))
    (make-mode scale root (rest template) :name name)))

(defun period-steps (mode)
  (tuning-size (scale-tuning (mode-scale mode))))

(defun integer-degree-step (mode degree)
  (multiple-value-bind (q r) (floor degree (mode-size mode))
    (+ (mode-root-step mode) (* q (period-steps mode)) (svref (mode-degrees mode) r))))

(declaim (inline cents-offset-in))
(defun cents-offset-in (tuning cents lo hi)
  "CENTS-TO-STEP's step as two values, typed: the integer step less LO at or
below CENTS, and the fraction (a double-float, 0d0 on a step) above it."
  (declare (type double-float cents) (type fixnum lo hi) (optimize speed))
  (loop for k of-type fixnum from lo below hi
        for a of-type double-float = (int-step-cents tuning k)
        for b of-type double-float = (int-step-cents tuning (1+ k))
        when (<= a cents b)
          do (return (values (- k lo) (/ (- cents a) (- b a))))
        finally (return (values (- hi lo) 0d0))))

(defun cents-to-step (tuning cents lo hi)
  "The real step between the integer steps LO and HI of TUNING whose cents,
interpolated, equal CENTS."
  (if (and (typep cents 'double-float) (typep lo 'fixnum) (typep hi 'fixnum))
      (multiple-value-bind (k frac) (cents-offset-in tuning cents lo hi)
        (if (zerop frac) (+ lo k) (+ (float (+ lo k) 1d0) frac)))
      (loop for k from lo below hi
            for a = (tuning-step-cents tuning k)
            for b = (tuning-step-cents tuning (1+ k))
            when (<= a cents b)
              do (let ((frac (/ (- cents a) (- b a))))
                   (return (if (zerop frac) k (+ k frac))))
            finally (return hi))))

(declaim (inline %fractional-degree-step))
(defun %fractional-degree-step (mode d shift)
  "The step of the fractional degree D of MODE plus SHIFT, as two values: the
integer step at or below it and the fraction above (0d0 on a step)."
  (declare (type (double-float -1d12 1d12) d) (type fixnum shift) (optimize speed))
  (let* ((tuning (scale-tuning (mode-scale mode)))
         (lo (floor d))
         (s1 (integer-degree-step mode lo))
         (s2 (integer-degree-step mode (1+ lo))))
    (declare (type fixnum s1 s2))
    (let* ((a (int-step-cents tuning s1))
           (b (int-step-cents tuning s2))
           (cents (+ a (* (- d (float lo 1d0)) (- b a)))))
      (multiple-value-bind (k frac) (cents-offset-in tuning cents s1 s2)
        (values (the fixnum (+ shift s1 k)) frac)))))

(defun fractional-degree-step (mode d shift)
  "The step of the fractional degree D (a double-float) of MODE, plus SHIFT
steps: interpolated in cents between its neighbouring degrees. Typed, so it
conses only its result."
  (declare (type (double-float -1d12 1d12) d) (type fixnum shift) (optimize speed))
  (multiple-value-bind (k frac) (%fractional-degree-step mode d shift)
    (if (zerop frac) k (+ (float k 1d0) frac))))

(declaim (inline fractional-degree-freq))
(defun fractional-degree-freq (mode d shift transpose)
  "STEP-FREQ of FRACTIONAL-DEGREE-STEP plus TRANSPOSE steps, computed without
boxing the step, in the same order as the general path: the degree's step,
then the transposition added."
  (declare (type (double-float -1d12 1d12) d) (type fixnum shift transpose)
           (optimize speed))
  (multiple-value-bind (k frac) (%fractional-degree-step mode d shift)
    (if (zerop frac)
        (step-freq (mode-scale mode) (+ k transpose))
        (fractional-step-freq (mode-scale mode)
                              (+ (+ (float k 1d0) frac) (float transpose 1d0))))))

(defun degree-step (mode degree &key (octave 0))
  "Return the step of degree DEGREE of MODE, OCTAVE periods up (or down).
Integer degrees count from the root, 0, and wrap across periods: degree -1 is
the top degree one period down. A fractional DEGREE lies between its
neighbouring degrees, interpolated in cents, and gives a fractional step (a
double-float). OCTAVE is an integer.

Examples:
(degree-step (mode :major :c4) 7)
=> 72
(degree-step (mode :major :c4) -1)
=> 59
(degree-step (mode :major :c4) 2 :octave -1)
=> 52
(degree-step (mode :major :c4) 11/2)
=> 70.0d0"
  (unless (realp degree)
    (error 'scale-error :detail "a degree must be a real" :value degree))
  (unless (integerp octave)
    (error 'scale-error :detail "an octave must be an integer" :value octave))
  (let ((shift (* octave (period-steps mode))))
    (if (integerp degree)
        (+ shift (integer-degree-step mode degree))
        ;; a double-float degree is passed on as it is (binding it would
        ;; unbox it and box it again for the call)
        (if (and (typep degree '(double-float -1d12 1d12)) (typep shift 'fixnum))
            (fractional-degree-step mode degree shift)
            (let ((d (float degree 1d0)))
             (if (and (typep d '(double-float -1d12 1d12)) (typep shift 'fixnum))
              (fractional-degree-step mode d shift)
              (let* ((tuning (scale-tuning (mode-scale mode)))
                     (lo (floor degree))
                     (s1 (integer-degree-step mode lo))
                     (s2 (integer-degree-step mode (1+ lo)))
                     (a (tuning-step-cents tuning s1))
                     (b (tuning-step-cents tuning s2))
                     (cents (+ a (* (float (- degree lo) 1d0) (- b a)))))
                (+ shift (cents-to-step tuning cents s1 s2)))))))))

(defun mode-subset (mode indices &key name)
  "Return a MODE made of the degrees of MODE at INDICES, a list of distinct
ascending integers from 0 below MODE's size. The new root is the first chosen
degree.

Examples:
(degree-step (mode-subset (mode :major :c4) '(0 1 2 4 5)) 3)
=> 67
(mode-degrees (mode-subset (mode :major :c4) '(1 3 5)))
=> #(0 3 7)"
  (let ((size (mode-size mode)))
    (unless (and (consp indices)
                 (every (lambda (i) (and (integerp i) (<= 0 i) (< i size))) indices)
                 (apply #'< indices))
      (error 'scale-error :detail "indices must ascend, without repeats, within the mode"
                          :value indices))
    (let ((base (svref (mode-degrees mode) (first indices))))
      (%make-mode name (mode-scale mode) (+ (mode-root-step mode) base)
                  (map 'simple-vector (lambda (i) (- (svref (mode-degrees mode) i) base))
                       indices)))))

(defun mode-rotate (mode n &key name)
  "Return the Nth mode of MODE: the same steps, with degree N (an integer)
as the new root.

Examples:
(mode-degrees (mode-rotate (mode :major :c4) 1))
=> #(0 2 3 5 7 9 10)
(mode-root-step (mode-rotate (mode :major :c4) 1))
=> 62"
  (unless (integerp n)
    (error 'scale-error :detail "a rotation must be an integer" :value n))
  (let ((root (integer-degree-step mode n)))
    (%make-mode name (mode-scale mode) root
                (coerce (loop for i from 0 below (mode-size mode)
                              collect (- (integer-degree-step mode (+ n i)) root))
                        'simple-vector))))
