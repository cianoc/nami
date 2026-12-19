(in-package #:nami)

;;;; Delay lines (spec, "Delay lines"; plan 3b D9): the ugens delay-n,
;;;; delay-l and delay-c (ugen-library.lisp), as in SuperCollider:
;;;;
;;;;   (delay-n in time &key max)   no interpolation
;;;;   (delay-l in time &key max)   linear interpolation
;;;;   (delay-c in time &key max)   cubic: 4-point Hermite (SuperCollider's
;;;;                                cubicinterp)
;;;;
;;;; TIME is in seconds. Each channel has a line of
;;;;
;;;;   ceil(max-seconds x sample-rate x k) + 1 + extra samples,
;;;;
;;;; EXTRA 0 for delay-n, 1 for delay-l and 3 for delay-c, k the oversampling
;;;; factor (+DELAY-OVERSAMPLING+, 1 until plan 4), MAX-SECONDS :MAX when
;;;; given (a literal positive number), else the upper bound of TIME's range
;;;; (range analysis, ranges.lisp; 0 when it is negative). A TIME whose range
;;;; is unbounded, without :MAX, is a compile error naming the range's source.
;;;; A line holds at most +MAX-DELAY-LINE-SAMPLES+ (2^22, 32 MB): the
;;;; compiler checks the length at +DELAY-CHECK-SAMPLE-RATE+ (192 kHz) times
;;;; k, exactly, and refuses a maximum that would exceed it; at a higher rate
;;;; the line is capped. The lines are allocated with the state, after it:
;;;; state_size(sample-rate) adds them (emit.lisp).
;;;;
;;;; Each sample, per channel: the input is written at the line's write
;;;; position p, then TIME is clamped, always, whatever its range promises
;;;; (the engine does not clamp a parameter to its range): t = TIME if TIME >
;;;; 0 else 0 (NaN gives 0), t = min(t, max-seconds), d = t x sample-rate,
;;;; d = min(d, length - 1 - extra) (the line's actual length, capped or not),
;;;; n = floor(d). Writing x[j] for the sample written j samples ago (x[0]
;;;; the input just written), the output is
;;;;
;;;;   delay-n  x[n]
;;;;   delay-l  x[n] + f (x[n+1] - x[n]), f = d - n
;;;;   delay-c  cubicinterp(f, x[max(n-1, 0)], x[n], x[n+1], x[n+2])
;;;;
;;;; so every read is within the line by construction, and a time of 0
;;;; passes the input through. Then p advances, wrapping at the length.
;;;; Lines start at 0 (PREPARE and RESET clear them).
;;;;
;;;; IR op (graph.lisp's list):
;;;;
;;;;   (id :delay kind in time max)  KIND :n, :l or :c (a literal); MAX the
;;;;                                 maximum in seconds (a double), or NIL in a
;;;;                                 template until a call gives :MAX or the
;;;;                                 synthdef's range analysis gives it
;;;;                                 (RESOLVE-DELAY-MAXIMA). State: a line and
;;;;                                 a write position per channel.

(declaim (ftype function compute-ranges ir-loop-members describe-unbounded rational-down
                         range-hi range-unbounded-source))  ; ranges.lisp, loop-ir.lisp, loops.lisp

(defconstant +max-delay-line-samples+ (expt 2 22)
  "The most samples a delay line holds: 2^22 (32 MB of f64).")

(defconstant +delay-check-sample-rate+ 192000
  "The sample rate at which the compiler checks a delay line against
+MAX-DELAY-LINE-SAMPLES+.")

(defconstant +delay-oversampling+ 1
  "The oversampling factor k in a delay line's length: 1 until plan 4.")

(defparameter *delay-ugens* '(("DELAY-N" . :n) ("DELAY-L" . :l) ("DELAY-C" . :c))
  "The delay ugens by name, and their kind.")

(defun delay-kind-of (name)
  "The kind (:n, :l or :c) of the delay ugen named NAME (a string), or NIL."
  (cdr (assoc name *delay-ugens* :test #'string=)))

(defun delay-extra (kind)
  "The samples a line of KIND holds beyond its maximum delay and the input
just written: 0, 1 or 3."
  (ecase kind (:n 0) (:l 1) (:c 3)))

(defun delay-line-length (kind max-seconds sample-rate)
  "The length in samples of a KIND line of MAX-SECONDS (a double) at
SAMPLE-RATE, computed as the emitted $delay_len computes it: x =
(max-seconds x sample-rate) x k in f64, ceil(x) + 1 + extra, at most
+MAX-DELAY-LINE-SAMPLES+."
  (let ((x (* (* max-seconds (coerce sample-rate 'double-float))
              (coerce +delay-oversampling+ 'double-float)))
        (cap +max-delay-line-samples+))
    (if (or (sb-ext:float-nan-p x) (>= x cap))
        cap
        (let ((n (if (> x 0d0) (truncate x) 0)))
          (when (< n x) (incf n))
          (min (+ n 1 (delay-extra kind)) cap)))))

(defun hermite (f y0 y1 y2 y3)
  "SuperCollider's cubicinterp: the 4-point Hermite at F in [0, 1) between
Y1 and Y2, in the emitted order."
  (declare (type double-float f y0 y1 y2 y3))
  (let ((c1 (* 0.5d0 (- y2 y0)))
        (c2 (- (+ (- y0 (* 2.5d0 y1)) (* 2d0 y2)) (* 0.5d0 y3)))
        (c3 (+ (* 0.5d0 (- y3 y0)) (* 1.5d0 (- y1 y2)))))
    (+ (* (+ (* (+ (* c3 f) c2) f) c1) f) y1)))

(defun make-delay-reference (kind max-seconds sample-rate)
  "A reference closure (see DEFUGEN) of a KIND line (:n, :l or :c) of
MAX-SECONDS at SAMPLE-RATE: (lambda ((in time))) -> y, the emitted equations
in their order (see the file comment)."
  (let* ((max (coerce max-seconds 'double-float))
         (sr (coerce sample-rate 'double-float))
         (len (delay-line-length kind max sr))
         (dmax (coerce (- len 1 (delay-extra kind)) 'double-float))
         (buf (make-array len :element-type 'double-float :initial-element 0d0))
         (p 0))
    (declare (type double-float max sr dmax) (type fixnum len p))
    (flet ((back (j)
             ;; The index of x[j], 0 <= j < len.
             (if (< p j) (+ (- p j) len) (- p j))))
      (lambda (inputs)
        (destructuring-bind (x time) inputs
          (let ((x (coerce x 'double-float))
                (time (coerce time 'double-float)))
            (setf (aref buf p) x)
            (let* ((tm (if (and (not (sb-ext:float-nan-p time)) (> time 0d0)) time 0d0))
                   (tm (if (< tm max) tm max))
                   (d (* tm sr))
                   (d (if (< d dmax) d dmax))
                   (n (truncate d))
                   (y (ecase kind
                        (:n (aref buf (back n)))
                        (:l (let ((f (- d (coerce n 'double-float)))
                                  (a (aref buf (back n))))
                              (+ a (* f (- (aref buf (back (1+ n))) a)))))
                        (:c (hermite (- d (coerce n 'double-float))
                                     (aref buf (back (if (> n 0) (1- n) 0)))
                                     (aref buf (back n))
                                     (aref buf (back (+ n 1)))
                                     (aref buf (back (+ n 2))))))))
              (setf p (if (< (1+ p) len) (1+ p) 0))
              y)))))))

;;; Compiling

(defun compile-delay-line (graph form)
  "(%delay-line kind in time), in the bodies of the delay ugens only: the
:delay node of a line of KIND (a keyword) on IN and TIME, its maximum to be
given (NIL)."
  (unless (and (equal *graph-kind* "ugen") (symbolp *graph-name*)
               (delay-kind-of (symbol-name *graph-name*)))
    (compile-error form "Unknown operator ~S." (first form)))
  (destructuring-bind (kind in time) (rest form)
    (add-node graph :delay (list kind (compile-expression graph in) (compile-expression graph time) nil)
              :intern nil)))

(defun compile-delay-call (graph form ugen)
  "The value of FORM, a call of the delay ugen UGEN: (name in time &key
max); MAX, a literal positive number of seconds, sizes its line."
  (let ((args (rest form))
        (max nil))
    (unless (proper-list-p args)
      (compile-error form "~S is not a proper list." form))
    (let ((positional (loop while (and args (not (keywordp (first args)))) collect (pop args)))
          (keys '()))
      (loop while args
            do (let ((key (pop args)))
                 (unless args
                   (compile-error form "~A: keyword ~S has no value." (symbol-name (ugen-name ugen)) key))
                 (let ((value (pop args)))
                   (cond ((eq key :max)
                          (when max
                            (compile-error form "~A: :MAX is given twice." (symbol-name (ugen-name ugen))))
                          (unless (and (realp value) (plusp value))
                            (compile-error form "~A: :MAX takes a literal positive number of seconds, not ~S."
                                           (symbol-name (ugen-name ugen)) value))
                          (setf max (literal-double value form)))
                         (t (setf keys (append keys (list key value))))))))
      (compile-ugen-call graph (list* (first form) (append positional keys)) ugen :delay-max max))))

(defun resolve-delay-maxima (graph)
  "Gives each :delay node of GRAPH (a synthdef's) its maximum in seconds:
its own, else the upper bound of its time's range; checks every line
against +MAX-DELAY-LINE-SAMPLES+ at +DELAY-CHECK-SAMPLE-RATE+, and that
none is in a runtime loop's body. Compile errors name the delay's form."
  (let* ((nodes (graph-nodes graph))
         (delays (loop for node across nodes when (eq (second node) :delay) collect node))
         (ranges nil))
    (when delays
      (let ((members (ir-loop-members nodes)))
        (dolist (node delays)
          (destructuring-bind (id op kind in time max) node
            (declare (ignore op))
            (let ((form (gethash id (graph-forms graph) node)))
              (when (aref members id)
                (compile-error form "A delay line inside a runtime LOOP's body (~S) is not supported."
                               form))
              (let ((from-range (null max)))
                (unless max
                  (unless ranges
                    (setf ranges (compute-ranges (coerce nodes 'list) nil (graph-range-notes graph))))
                  (let* ((r (aref ranges time))
                         (source (range-unbounded-source r)))
                    (when source
                      (compile-error form "The delay time of ~S has no maximum: ~A. Give the delay one ~
                                           with :MAX, as in (DELAY-N X TIME :MAX 2), or give the time a ~
                                           range (a ranged parameter type, as in (TIME :TYPE SECONDS ~
                                           :RANGE (0 2)))."
                                     form (describe-unbounded source)))
                    (setf max (max 0d0 (range-hi r)))))
                (let* ((k +delay-oversampling+)
                       (rate (* +delay-check-sample-rate+ k))
                       (extra (delay-extra kind))
                       (samples (+ (ceiling (* (rational max) rate)) 1 extra)))
                  (when (> samples +max-delay-line-samples+)
                    (compile-error form "The delay line of ~S would hold ~D samples at ~D kHz (a maximum ~
                                         of ~F seconds~:[~; by its time's range~]), above ~D (2^22, ~
                                         32 MB), the most a delay line holds. Give it a :MAX of at most ~
                                         ~F seconds."
                                   form samples (floor +delay-check-sample-rate+ 1000) max from-range
                                   +max-delay-line-samples+
                                   (rational-down (/ (- +max-delay-line-samples+ 1 extra) rate)))))
                (setf (aref nodes id) (list id :delay kind in time max))))))))))
