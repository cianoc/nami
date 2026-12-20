(in-package #:nami)

;;;; Test wrappers: a generated synthdef around one ugen, for the harness
;;;; (nami-engine/measure) and the contract tests.
;;;;
;;;; The wrapper of ugen U has a parameter for each input of U that has a
;;;; range (in declaration order), with the input's default and its range as
;;;; the parameter's min and max. Its other inputs read audio input channels
;;;; 0, 1, ... in declaration order, and U's output goes to channel 0 of bus 0.
;;;;
;;;; A wrapper of width W >= 2 (for the SIMD-vs-scalar contract) calls U on
;;;; W channels, each lane with its own parameters and inputs: the parameter
;;;; of input NAME for lane l is NAME/l (lanes in order, inputs in
;;;; declaration order), and the audio inputs read consecutive channels,
;;;; input by input and lane by lane (input j of lane l reads channel
;;;; j*W + l). An input declared :expand nil is not expanded: it stays one
;;;; parameter NAME, or one audio channel, for every lane. U's W output channels go to
;;;; channels 0 to W - 1 of bus 0.

(defun ugen-input-default (input)
  "INPUT's default, else 0 clamped into its range."
  (or (input-default input)
      (let ((range (input-range input)))
        (if range
            (max (first range) (min (second range) 0d0))
            0d0))))

(defun ugen-test-synthdef-name (ugen &optional (width 1))
  (intern (if (= width 1)
              (format nil "UGEN-TEST/~A" (symbol-name (ugen-name ugen)))
              (format nil "UGEN-TEST/~A/~D" (symbol-name (ugen-name ugen)) width))
          '#:nami))

(defun ugen-test-param-name (input lane width)
  "The name (a symbol) of the parameter of the ranged INPUT for LANE in a
test wrapper of WIDTH lanes: the input's name at width 1 and for an input
declared :expand nil, else NAME/LANE."
  (if (or (= width 1) (not (input-expands-p input)))
      (input-name input)
      (intern (format nil "~A/~D" (symbol-name (input-name input)) lane) '#:nami)))

(defun ugen-test-synthdef (ugen-name &key (block-size 64) (width 1) (simd *simd*))
  "Defines and builds (for BLOCK-SIZE, with BUILD-SYNTHDEF's SIMD) the test
wrapper of ugen UGEN-NAME (a symbol, matched by name), of WIDTH lanes (see
the file comment). Returns (values synthdef-name library-path). The build
is cached by content hash like any synthdef's. The wrapper is made afresh
on each call; redefining a ugen it uses drops it from the registry (it is
not a dependent; see propagate.lisp). The wrapper has a parameter for each
ranged input, named like it, and reads each unranged input from the
harness's input channels.

Examples:
(multiple-value-bind (name library) (ugen-test-synthdef 'lpf)
  (list name (pathnamep library)))
=> (NAMI::UGEN-TEST/LPF T)
(synthdef-params 'nami::ugen-test/lpf)
=> ((\"freq\" 1000.0d0) (\"q\" 0.707d0))"
  (check-type width (integer 1))
  (let ((ugen (or (find-ugen ugen-name)
                  (error "No ugen named ~S is defined." ugen-name)))
        (params '())
        (ranges '())
        (args '())
        (channel 0))
    (dolist (input (ugen-inputs ugen))
      (let ((lanes (if (input-expands-p input) width 1)))
        (cond
          ((input-array-max input)
           ;; An array input: an array parameter of its :max, named like it.
           (push (list (input-name input) :type (list 'array :max (input-array-max input))) params)
           (push (input-name input) args))
          ((input-range input)
            (let ((names (loop for lane below lanes
                               collect (ugen-test-param-name input lane width))))
              (dolist (name names)
                (push (list name (ugen-input-default input)) params)
                (push (cons name (input-range input)) ranges))
              (push (if (rest names) `(list ,@names) (first names)) args)))
          (t
            (let ((channels (loop for lane below lanes collect `(%input ,(+ channel lane)))))
              (push (if (rest channels) `(list ,@channels) (first channels)) args)
              (incf channel lanes))))))
    (let* ((name (ugen-test-synthdef-name ugen width))
           ;; Built from the object compiled here: a redefinition of the
           ;; ugen on another thread may drop or replace the registered one.
           (synthdef (bt2:with-recursive-lock-held (*definition-lock*)
                       (define-synthdef name (nreverse params)
                                        `((out 0 (,(ugen-name ugen) ,@(nreverse args))))
                                        :param-ranges ranges :internal t :test-wrapper t)
                       (find-synthdef name))))
      (values name (build-synthdef synthdef :block-size block-size :simd simd)))))
