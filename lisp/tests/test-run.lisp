;;;; How the test systems run their suites (see their test-op in
;;;; lisp/nami-engine.asd). Under the suites a batched build that falls back
;;;; (AC:BATCHED-BUILD-FALLBACK: the batch failed, but each of its synthdefs
;;;; built on its own) is a bug. It fails the test it happens in, through
;;;; Parachute's own results, and the run goes on; one outside any test is
;;;; recorded and fails NO-BATCHED-BUILD-FALLBACK-OUTSIDE-TESTS, run last.
;;;;
;;;; Rule: a test thread that builds synthdefs is started with
;;;; MAKE-TEST-THREAD and joined with JOIN-TEST-THREAD. Handlers and
;;;; Parachute's context are per thread, so a fallback signalled in a thread
;;;; started with BT2:MAKE-THREAD would only be printed: it would fail no test
;;;; and not be recorded. JOIN-TEST-THREAD signals the thread's fallbacks
;;;; again in the joining thread, where they fail the running test.

(defpackage #:nami-engine/test-run
  (:use #:cl #:parachute)
  (:export #:run-suites
           #:run-named-suites
           #:make-test-thread
           #:join-test-thread
           #:call-with-batched-build-fallbacks-recorded
           #:*batched-build-fallbacks*
           #:no-batched-build-fallback-outside-tests))

(in-package #:nami-engine/test-run)

(defvar *batched-build-fallbacks* '()
  "Each batched-build fallback seen by CALL-WITH-BATCHED-BUILD-FALLBACKS-RECORDED,
newest first, as (names error-text test): the batch's synthdef names, the
batch error's report, and the name of the test it happened in (NIL outside
any test).")

(defun current-test-result ()
  "The result of the Parachute test running now, or NIL outside any test."
  (and (typep *parent* 'test-result) *parent*))

(defun note-batched-build-fallback (c)
  "The handler of CALL-WITH-BATCHED-BUILD-FALLBACKS-RECORDED: records C,
fails the current test (if any) with a result naming the batch's synthdefs
and its error, and muffles C."
  (let* ((names (nami:batched-build-fallback-names c))
         (error-text (princ-to-string (nami:batched-build-fallback-error c)))
         (test (current-test-result))
         (report (princ-to-string c)))
    (push (list names error-text (and test (name (expression test))))
          *batched-build-fallbacks*)
    (when test
      ;; A failed result in the current test, as FALSE would add: its value,
      ;; the warning's report, is not NIL.
      (eval-in-context *context*
                       (make-instance 'comparison-result
                                      :expression `(no-batched-build-fallback ,names)
                                      :value-form `(batched-build-fallback ,names)
                                      :body (lambda () report)
                                      :expected 'nil
                                      :comparison 'eql
                                      :description report)))
    (muffle-warning c)))

(defun call-with-batched-build-fallbacks-recorded (thunk)
  "Calls THUNK with each AC:BATCHED-BUILD-FALLBACK it signals handled by
NOTE-BATCHED-BUILD-FALLBACK (recorded, failing the current test, muffled);
other warnings pass. *BATCHED-BUILD-FALLBACKS* starts empty for the call.
Returns THUNK's values."
  (let ((*batched-build-fallbacks* '()))
    (handler-bind ((nami:batched-build-fallback #'note-batched-build-fallback))
      (funcall thunk))))

;;; Test threads

(defstruct (test-thread (:constructor %make-test-thread (thread)))
  thread
  (fallbacks '()))                      ; collected in the thread, newest first

(defun make-test-thread (function &key (name "nami test thread"))
  "Starts a thread calling FUNCTION, for a test; join it with JOIN-TEST-THREAD.
Each AC:BATCHED-BUILD-FALLBACK signalled in the thread is collected and
muffled there, to be signalled again by JOIN-TEST-THREAD in the joining
thread. Every test thread that builds synthdefs is started this way."
  (let ((tt (%make-test-thread nil)))
    (setf (test-thread-thread tt)
          (bt2:make-thread
           (lambda ()
             (handler-bind ((nami:batched-build-fallback
                              (lambda (c)
                                (push c (test-thread-fallbacks tt))
                                (muffle-warning c))))
               (funcall function)))
           :name name))
    tt))

(defun join-test-thread (test-thread)
  "Waits for TEST-THREAD (from MAKE-TEST-THREAD) and returns its function's
value. Then, in this thread, signals again (WARN) each batched-build
fallback the thread collected, in order, so that each fails the running
test with its details; also when the join signals an error."
  (unwind-protect (bt2:join-thread (test-thread-thread test-thread))
    (dolist (c (reverse (test-thread-fallbacks test-thread)))
      (warn c))))

;;; The check run last

(define-test no-batched-build-fallback-outside-tests
  ;; Run last by RUN-SUITES. A fallback inside a test failed that test already.
  ;; "Not attributed to a test" also covers one in a form Parachute runs with
  ;; no test result as its parent (SKIP, WITH-FORCED-STATUS, a group).
  (let ((outside (remove-if #'third (reverse *batched-build-fallbacks*))))
    (is = 0 (length outside)
        "~D batched build~:P fell back with no test to fail (outside any test, or in a form ~
that Parachute runs without a test result as its parent):~
~{~%~%~{Synthdefs ~{~S~^, ~}; the batch's error:~%~A~}~}"
        (length outside) (mapcar (lambda (f) (list (first f) (second f))) outside))))

(defun run-suites (&rest suites)
  "Runs SUITES, (name thunk) lists whose thunk runs a Parachute suite and
returns its report, in order, under CALL-WITH-BATCHED-BUILD-FALLBACKS-RECORDED,
then NO-BATCHED-BUILD-FALLBACK-OUTSIDE-TESTS. Returns the names of those
that did not pass, the last one named \"no batched-build fallback outside
tests\". A suite whose thunk signals an error did not pass; the error is
printed to *ERROR-OUTPUT* and the remaining suites and the check still run."
  (call-with-batched-build-fallbacks-recorded
   (lambda ()
     (let ((failed (loop for (name thunk) in suites
                         unless (handler-case (eq :passed (status (funcall thunk)))
                                  (error (e)
                                    (format *error-output* "~&~A signalled an error: ~A~%" name e)
                                    nil))
                           collect name)))
       (if (eq :passed (status (test 'no-batched-build-fallback-outside-tests)))
           failed
           (append failed (list "no batched-build fallback outside tests")))))))

(defparameter *suites*
  (list (list "nami-engine/tests" (lambda () (test :nami-engine/tests)))
        (list "nami-engine/measure-tests" (lambda () (test :nami-engine/measure-tests)))
        (list "nami-engine/contract-tests"
              (lambda () (uiop:symbol-call :nami-engine/contract-tests :run)))
        (list "nami-engine/doc-tests" (lambda () (test :nami-engine/doc-tests))))
  "The suites by name: (name thunk), as RUN-SUITES takes them. The system
holding a suite must be loaded before it runs.")

(defun run-named-suites (&rest names)
  "RUN-SUITES on the suites of *SUITES* named NAMES, in that order. The test
systems' test-op and tools/run-tests.sh (`make test`) run their suites
through this."
  (apply #'run-suites
         (mapcar (lambda (name)
                   (or (assoc name *suites* :test #'string=)
                       (error "No suite named ~S." name)))
                 names)))
