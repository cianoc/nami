(in-package #:nami)

;;;; Test wrappers: a generated synthdef around one ugen, for the harness
;;;; (nami-engine/measure) and the contract tests.
;;;;
;;;; The wrapper of ugen U has a parameter for each input of U that has a
;;;; range (in declaration order), with the input's default and its range as
;;;; the parameter's min and max. Its other inputs read audio input channels
;;;; 0, 1, ... in declaration order, and U's K output channels go to channels
;;;; 0 to K - 1 of bus 0. The parameters are not clamped, as if declared :clamp nil
;;;; (BUILD-GRAPH's :PARAM-RANGES): the ugen gets every value as it was sent,
;;;; infinities and NaN too, as a call in a synth can give it.
;;;;
;;;; An input declared :expand nil gets the channels it declares by :width,
;;;; else those :INPUT-WIDTHS gives it, else one (UGEN-INPUT-CHANNELS). With N
;;;; channels, N above 1, it reads N consecutive audio channels, or is the N
;;;; parameters NAME/0 to NAME/N-1, each with the input's default and range.
;;;;
;;;; A literal input (:one-of) is no parameter and reads no channel: the wrapper
;;;; is of one value of each, those :LITERALS gives, else the default, else the
;;;; first value (UGEN-LITERAL-VALUES).
;;;;
;;;; A wrapper of width W >= 2 (for the SIMD-vs-scalar contract) calls U on
;;;; W channels, each lane with its own parameters and inputs: the parameter
;;;; of input NAME for lane l is NAME/l (lanes in order, inputs in
;;;; declaration order), and the audio inputs read consecutive channels,
;;;; input by input and lane by lane (input j of lane l reads channel
;;;; j*W + l when every input is one channel wide). An input declared :expand
;;;; nil is not expanded: its parameters or audio channels are those of the
;;;; width-1 wrapper, shared by every lane. The outputs go to W*K channels of
;;;; bus 0, lane by lane: channel c of lane l is channel l*K + c.

(defun ugen-input-default (input)
  "INPUT's default, else 0 clamped into its range."
  (or (input-default input)
      (let ((range (input-range input)))
        (if range
            (max (first range) (min (second range) 0d0))
            0d0))))

(defun ugen-input-param-range (ugen input name)
  "The :PARAM-RANGES entry (BUILD-GRAPH) of the parameter NAME, which stands for
the ranged INPUT of UGEN and has its default."
  (append (list name) (input-range-form input)
          (let ((check (input-default-check ugen input)))
            (and check (list check)))))

(defun ugen-test-synthdef-name (ugen &optional (width 1))
  (intern (if (= width 1)
              (format nil "UGEN-TEST/~A" (symbol-name (ugen-name ugen)))
              (format nil "UGEN-TEST/~A/~D" (symbol-name (ugen-name ugen)) width))
          '#:nami))

(defun ugen-test-param-name (input lane width &optional (channel 0) (channels 1))
  "The name (a symbol) of the parameter of the ranged INPUT for LANE in a
test wrapper of WIDTH lanes: the input's name at width 1, else NAME/LANE. An
input declared :expand nil has the same names in every lane: its name when it
is one channel wide, else NAME/CHANNEL for CHANNEL of its CHANNELS."
  (let ((index (if (input-expands-p input)
                   (and (> width 1) lane)
                   (and (> channels 1) channel))))
    (if index
        (intern (format nil "~A/~D" (symbol-name (input-name input)) index) '#:nami)
        (input-name input))))

(defun input-plist-entries (ugen plist option to)
  "PLIST, the OPTION (\":literals\") of UGEN's test wrapper, from input name,
matched by name, TO something (\"value\"), as a list of (input . value), in
PLIST's order. Signals an error when it is malformed, or names no input or one
twice."
  (let ((name (symbol-name (ugen-name ugen)))
        (entries '()))
    (unless (and (proper-list-p plist) (evenp (length plist)))
      (error "The ~A ~S of ~A must be a plist from input name to ~A." option plist name to))
    (loop for (key value) on plist by #'cddr
          for input = (and (symbolp key) (find (symbol-name key) (ugen-inputs ugen)
                                               :key (lambda (i) (symbol-name (input-name i)))
                                               :test #'string=))
          do (cond ((null input)
                    (error "~A: ~A has no input ~S; its inputs are ~{~(~A~)~^ ~}."
                           option name key (mapcar #'input-name (ugen-inputs ugen))))
                   ((assoc input entries)
                    (error "~A gives input ~A of ~A twice." option (symbol-name key) name)))
             (push (cons input value) entries))
    (nreverse entries)))

(defun ugen-input-channels (ugen &optional input-widths)
  "The channels each input of the UGEN object has in one lane of its test
wrapper, in declaration order: 1 for an input that expands, NIL for an array
input (it takes an array, not channels) and a literal one, and for one
declared :expand nil its :width, else its width in the plist INPUT-WIDTHS
(input name, matched by name, to width), else 1. Signals an error when
INPUT-WIDTHS is malformed, names something other than an :expand nil input of
UGEN, or differs from a declared :width."
  (let ((name (symbol-name (ugen-name ugen)))
        (given (input-plist-entries ugen input-widths ":input-widths" "width")))
    (loop for (input . width) in given
          for input-name = (symbol-name (input-name input))
          do (cond ((or (input-expands-p input) (input-array-max input) (input-one-of input))
                    (error ":input-widths: input ~A of ~A is not declared :expand nil, so it takes no width."
                           input-name name))
                   ((not (typep width '(integer 1)))
                    (error ":input-widths gives input ~A of ~A the width ~S; expected a positive integer."
                           input-name name width))
                   ((and (input-width input) (/= width (input-width input)))
                    (error ":input-widths gives input ~A of ~A the width ~D, but it is declared :width ~D."
                           input-name name width (input-width input)))))
    (loop for input in (ugen-inputs ugen)
          collect (unless (or (input-array-max input) (input-one-of input))
                    (or (input-width input) (cdr (assoc input given)) 1)))))

(defun ugen-literal-values (ugen plist)
  "The value of each literal input of the UGEN object, in declaration order, as
its :one-of has it: the one PLIST gives (input name, matched by name, to value),
else its default, else its first value. Signals an error when PLIST is
malformed, or names another input, or one twice, or gives a value that the
input does not take."
  (let ((name (symbol-name (ugen-name ugen)))
        (given (input-plist-entries ugen plist ":literals" "value")))
    (loop for entry in given
          for (input . x) = entry
          for input-name = (symbol-name (input-name input))
          do (unless (input-one-of input)
               (error ":literals: input ~A of ~A is not literal (:one-of)." input-name name))
             (multiple-value-bind (value found) (one-of-value input x)
               (unless found
                 (error "Input ~A of ~A takes one of ~A, not ~S."
                        input-name name (literal-values-text input) x))
               (setf (cdr entry) value)))
    (loop for input in (ugen-literal-inputs ugen)
          for entry = (assoc input given)
          collect (if entry (cdr entry) (input-literal-default input)))))

(defun ugen-call-form (ugen args)
  "A call of the UGEN object on ARGS, a form per input: by position up to the
first literal input, from there by name, as a keyword cannot be given by
position."
  (let ((n (or (position-if #'input-one-of (ugen-inputs ugen)) (length args))))
    (append (list (ugen-name ugen))
            (subseq args 0 n)
            (loop for input in (nthcdr n (ugen-inputs ugen))
                  for arg in (nthcdr n args)
                  collect (input-keyword input) collect arg))))

(defun ugen-output-channels (ugen &optional input-widths literals)
  "The number of output channels of the UGEN object in one lane of its test
wrapper, its inputs as wide as UGEN-INPUT-CHANNELS gives for INPUT-WIDTHS and
its literal inputs' values those of the plist LITERALS (UGEN-LITERAL-VALUES)."
  (let ((template (ugen-template ugen
                                 (loop for input in (ugen-inputs ugen)
                                       for channels in (ugen-input-channels ugen input-widths)
                                       collect (or channels (input-array-max input)))
                                 (ugen-literal-values ugen literals))))
    (aref (template-widths template) (template-output template))))

(defun define-ugen-test-synthdef (ugen-name &key (width 1) input-widths literals)
  "Defines the test wrapper UGEN-TEST-SYNTHDEF builds, without building it,
and returns it (a SYNTHDEF object, whose name is UGEN-TEST-SYNTHDEF-NAME's)."
  (check-type width (integer 1))
  (let* ((ugen (or (find-ugen ugen-name)
                   (error "No ugen named ~S is defined." ugen-name)))
         (input-channels (ugen-input-channels ugen input-widths))
         (literal-values (ugen-literal-values ugen literals))
         (params '())
         (ranges '())
         (args '())
         (channel 0))
    (loop for input in (ugen-inputs ugen)
          for channels in input-channels
          for count = (if (input-expands-p input) width channels) ; as many values in all
          do (cond
               ((input-one-of input) (push (pop literal-values) args))
               ((input-array-max input)
                ;; An array input: an array parameter of its :max, named like it.
                (push (list (input-name input) :type (list 'array :max (input-array-max input))) params)
                (push (input-name input) args))
               ((input-range input)
                ;; Lane I of an expanding input, or channel I of an :expand nil one.
                (let ((names (loop for i below count
                                   collect (ugen-test-param-name input i width i channels))))
                  (dolist (name names)
                    (push (list name (ugen-input-default input)) params)
                    (push (ugen-input-param-range ugen input name) ranges))
                  (push (if (rest names) `(list ,@names) (first names)) args)))
               (t
                (let ((reads (loop for i below count collect `(%input ,(+ channel i)))))
                  (push (if (rest reads) `(list ,@reads) (first reads)) args)
                  (incf channel count)))))
    (let* ((name (ugen-test-synthdef-name ugen width))
           (call (ugen-call-form ugen (nreverse args)))
           ;; With no input that expands there is one lane at any WIDTH.
           (outputs (if (and (> width 1) (some #'input-expands-p (ugen-inputs ugen)))
                        (ugen-output-channels ugen input-widths literals)
                        1))
           ;; A call on W lanes with K > 1 output channels is a nested value,
           ;; which OUT does not take: its channels are listed, lane by lane.
           (value (if (= outputs 1)
                      call
                      `(let ((y ,call))
                         (list ,@(loop for lane below width
                                       append (loop for c below outputs
                                                    collect `(chan (chan y ,lane) ,c))))))))
      (bt2:with-recursive-lock-held (*definition-lock*)
        (define-synthdef name (nreverse params)
                         `((out 0 ,value))
                         :param-ranges ranges :internal t :test-wrapper t)
        (find-synthdef name)))))

(defun ugen-test-synthdef (ugen-name &key (block-size 64) (width 1) (simd *simd*)
                                     input-widths literals)
  "Defines and builds (for BLOCK-SIZE, with BUILD-SYNTHDEF's SIMD) the test
wrapper of ugen UGEN-NAME (a symbol, matched by name), of WIDTH lanes (see
the file comment). Returns (values synthdef-name library-path hash). The build
is cached by content hash like any synthdef's. The wrapper is made afresh
on each call; redefining a ugen it uses drops it from the registry (it is
not a dependent; see propagate.lisp). The wrapper has a parameter for each
ranged input, named like it, and reads each unranged input from the
harness's input channels. It writes all the ugen's output channels, lane by
lane.

An input declared :expand nil gets the channels its :width declares, else its
width in INPUT-WIDTHS, a plist from input name to width, else 1. A ranged one
N channels wide, N above 1, is the parameters NAME/0 to NAME/N-1. It is an
error for INPUT-WIDTHS to name any other input, or to give a width that
differs from the declared one.

A literal input (DEFUGEN's :ONE-OF) has the value LITERALS gives it, a plist
from input name to value, as in (:mode :x4), else its default, else the first of
its values; it is no parameter of the wrapper. Any other name or value in
LITERALS is an error.

Examples:
(multiple-value-bind (name library) (ugen-test-synthdef 'lpf)
  (list name (pathnamep library)))
=> (NAMI::UGEN-TEST/LPF T)
(synthdef-params 'nami::ugen-test/lpf)
=> ((\"freq\" 1000.0d0) (\"q\" 0.707d0))
(defugen doc-spread ((x :expand nil)) (- x (mix x)))
(synthdef-num-outputs (ugen-test-synthdef 'doc-spread :input-widths '(:x 5)))
=> 5
(defugen doc-voices ((n :one-of (1 2)) x) (if (= n 1) x (list x (- x))))
(synthdef-num-outputs (ugen-test-synthdef 'doc-voices :literals '(:n 2)))
=> 2"
  ;; Built from the object defined here: a redefinition of the ugen on
  ;; another thread may drop or replace the registered one.
  (let ((synthdef (define-ugen-test-synthdef ugen-name :width width :input-widths input-widths
                                                       :literals literals)))
    (multiple-value-bind (path hash) (build-synthdef synthdef :block-size block-size :simd simd)
      (values (%synthdef-name synthdef) path hash))))
