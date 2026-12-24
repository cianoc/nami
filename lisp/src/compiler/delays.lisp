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
max); MAX, a literal positive number of seconds (WRITTEN-NUMBER), sizes its
line."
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
                 (let* ((arg (pop args))
                        (value (if (eq key :max) (written-number graph arg) arg)))
                   (cond ((eq key :max)
                          (when max
                            (compile-error form "~A: :MAX is given twice." (symbol-name (ugen-name ugen))))
                          (unless (and (realp value) (plusp value))
                            (compile-error form "~A: :MAX takes a literal positive number of seconds, not ~S.~A"
                                           (symbol-name (ugen-name ugen)) value
                                           (written-number-advice graph value)))
                          ;; A variable's single float warned where it was bound.
                          (setf max (if (symbolp arg) (real-to-double value) (literal-double value form))))
                         (t (setf keys (append keys (list key value))))))))
      (compile-ugen-call graph (list* (first form) (append positional keys)) ugen :delay-max max))))

(defun resolve-delay-maxima (graph)
  "Gives each :delay node of GRAPH (a synthdef's) its maximum in seconds:
its own, else the upper bound of its time's range; checks every line
against +MAX-DELAY-LINE-SAMPLES+ at +DELAY-CHECK-SAMPLE-RATE+, and that
none is in a runtime loop's body. Compile errors name the delay's form."
  ;; ranges.lisp, compiled after this file, proclaims these two inline: a
  ;; call compiled here before that would make it warn.
  (declare (notinline range-hi range-unbounded-source))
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

;;;; local-feedback (spec, "Feedback"; plan 3b Task 9):
;;;;
;;;;   (local-feedback (y :delay d) body...)   d a literal positive integer
;;;;                                           of samples, or (samples d)
;;;;   (local-feedback (y :block) body...)     d the block size the synthdef
;;;;                                           is built for
;;;;
;;;; is the value of the last BODY form, in which Y names that value d
;;;; samples earlier, 0 before the node has run d samples, on each channel
;;;; (as fb's variable, with the same width rule; Y is bound only inside the
;;;; form). With d = 1 it is fb: the same IR. Otherwise Y is an :lfb-var
;;;; node of the form's width and d (graph.lisp's list) and the value an
;;;; :lfb node storing into it. Each channel keeps a line of exactly d
;;;; samples (at most +MAX-DELAY-LINE-SAMPLES+), after the state with the
;;;; delay lines, and one read and write position p per node, counted from
;;;; the node's start sample: each sample, Y is line[p], the value is
;;;; computed and stored into line[p], and p advances, wrapping at d. Lines
;;;; start at 0 (PREPARE and RESET clear them).
;;;;
;;;; Spec, compiler stage 4: the region holding the form runs in chunks of
;;;; at most min(d - p, the samples left) samples (for every local-feedback
;;;; of the region at once), so that no sample of a chunk reads a value
;;;; computed in the same chunk; within a chunk the region is vectorised
;;;; across time (four samples at a time, then a scalar tail) when nothing
;;;; else in it has state (a :chunked region, loop-ir.lisp), else computed
;;;; one sample at a time. Every sample is the same operations in the same
;;;; order either way, so the result does not depend on the chunking, the
;;;; block size (but through :block's d) or SIMD.
;;;;
;;;; Spec note: local-feedback inside a runtime loop's body is a compile
;;;; error, lifted when first needed (as for delay lines).

(defun local-feedback-delay (graph form option)
  "The delay of the local-feedback FORM from its variable's OPTION list
(the list after the variable): an integer of 1 or more (WRITTEN-NUMBER), or
:BLOCK."
  (flet ((bad (control &rest args)
           (apply #'choice-error form
                  (concatenate 'string control " Write (LOCAL-FEEDBACK (y :DELAY d) body...), d a ~
                                                literal positive integer of samples or (SAMPLES d), ~
                                                or (LOCAL-FEEDBACK (y :BLOCK) body...).")
                  args)))
    (cond ((equal option '(:block)) :block)
          ((and (member :block option) (member :delay option))
           (bad "LOCAL-FEEDBACK takes :DELAY or :BLOCK, not both."))
          ((not (and (= (length option) 2) (eq (first option) :delay)))
           (bad "LOCAL-FEEDBACK needs :DELAY d or :BLOCK after its variable, not ~S." option))
          (t
           (let* ((d (second option))
                  (samples (and (consp d) (symbolp (first d)) (string= (symbol-name (first d)) "SAMPLES")
                                (proper-list-p d) (= (length d) 2)))
                  (n (written-number graph (if samples (second d) d))))
             (unless (typep n '(integer 1))
               (bad "The delay of LOCAL-FEEDBACK must be a literal positive integer of samples, ~
                     not ~S.~A" (if samples (list (first d) n) n) (written-number-advice graph n)))
             (when (> n +max-delay-line-samples+)
               (compile-error form "The delay of LOCAL-FEEDBACK, ~D samples, is above ~D (2^22, ~
                                    32 MB), the most a line holds."
                              n +max-delay-line-samples+))
             n)))))

(defun compile-local-feedback (graph form)
  "The value of FORM, (local-feedback (y :delay d) body...) or
(local-feedback (y :block) body...): see the comment above."
  (unless (and (proper-list-p form) (>= (length form) 3)
               (consp (second form)) (proper-list-p (second form)))
    (compile-error form "LOCAL-FEEDBACK takes a variable with its delay and a body: ~
                         (LOCAL-FEEDBACK (y :DELAY d) expr) or (LOCAL-FEEDBACK (y :BLOCK) expr)."))
  (destructuring-bind (variable &rest option) (second form)
    (unless (valid-variable-p variable)
      (compile-error form "The variable of LOCAL-FEEDBACK must be a symbol, not ~S." variable))
    (let ((d (local-feedback-delay graph form option)))
      (if (eql d 1)
          ;; One sample: fb.
          (compile-feedback graph form "LOCAL-FEEDBACK" variable (cddr form) :fb
                            (lambda (graph width) (add-node graph :fb-var (list width) :intern nil)))
          (compile-feedback graph form "LOCAL-FEEDBACK" variable (cddr form) :lfb
                            (lambda (graph width) (add-node graph :lfb-var (list width d) :intern nil)))))))

(defun check-local-feedback (graph)
  "Checks that no local-feedback of GRAPH (a synthdef's) is in a runtime
loop's body (spec note). The compile error names its form."
  (let ((nodes (graph-nodes graph)))
    (when (find :lfb-var nodes :key #'second)
      (let ((members (ir-loop-members nodes)))
        (loop for node across nodes
              for id = (first node)
              when (and (eq (second node) :lfb-var) (aref members id))
                do (let ((form (gethash id (graph-forms graph) node)))
                     (compile-error form "A LOCAL-FEEDBACK inside a runtime LOOP's body (~S) is not ~
                                          supported."
                                    form)))))))

(defun ir-block-size-dependent-p (ir)
  "True when the graph IR IR depends on the block size by design: it has a
(local-feedback (y :block) ...)."
  (some (lambda (node) (and (eq (second node) :lfb-var) (eq (fourth node) :block))) ir))

(defun synthdef-block-size-dependent-p (name)
  "True when synthdef NAME's output depends on the block size it is built
for by design: it uses (local-feedback (y :block) ...), directly or
through a ugen. The contract tests' block-size check skips such a ugen."
  (and (ir-block-size-dependent-p (synthdef-ir name)) t))
