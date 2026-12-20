(in-package #:nami)

;;;; Futures: the result of one command, resolved by the receiver thread.
;;;; A future is resolved once, with a value (FULFIL) or a condition (FAIL);
;;;; later resolutions are ignored. AWAIT blocks until it is resolved, then
;;;; returns the value or signals the condition.

(defstruct (future (:constructor make-future (&optional request-id)))
  "The pending result of a command, resolved once by FULFIL or FAIL and read
with AWAIT. MAKE-FUTURE makes one, with an optional request ID.

Examples:
(typep (make-future 7) 'future)
=> T"
  (request-id nil)
  (lock (bt2:make-lock :name "nami future"))
  (condvar (bt2:make-condition-variable :name "nami future"))
  (state :pending :type (member :pending :fulfilled :failed))
  (value nil))

(define-condition future-timeout (error)
  ((future :initarg :future :reader future-timeout-future)
   (timeout :initarg :timeout :reader future-timeout-timeout))
  (:documentation "Signalled by AWAIT when its future is not resolved within the
timeout. Its report names the timeout and the future's request ID.

Examples:
(handler-case (await (make-future 3) :timeout 0)
  (future-timeout (c) (princ-to-string c)))
=> \"No result within 0 s for request 3.\"")
  (:report (lambda (c s)
             (format s "No result within ~A s~@[ for request ~D~]."
                     (future-timeout-timeout c)
                     (future-request-id (future-timeout-future c))))))

;;; MAKE-FUTURE and FUTURE-REQUEST-ID are defined by DEFSTRUCT.
(setf (documentation 'make-future 'function)
      "Returns a new pending FUTURE for the command with REQUEST-ID (default NIL).

Examples:
(future-done-p (make-future 1))
=> NIL"
      (documentation 'future-request-id 'function)
      "Returns the request ID of FUTURE, the one given to MAKE-FUTURE, or NIL.

Examples:
(future-request-id (make-future 42))
=> 42")

(defmethod print-object ((f future) stream)
  (print-unreadable-object (f stream :type t :identity t)
    (format stream "~@[request ~D ~]~(~A~)" (future-request-id f) (future-state f))))

(defun future-done-p (future)
  "Returns true once FUTURE has been fulfilled or failed, else NIL.

Examples:
(let ((f (make-future)))
  (list (future-done-p f) (progn (fulfil f 1) (future-done-p f))))
=> (NIL T)"
  (not (eq (future-state future) :pending)))

(defun resolve (future state value)
  (bt2:with-lock-held ((future-lock future))
    (when (eq (future-state future) :pending)
      (setf (future-value future) value
            (future-state future) state)
      (bt2:condition-broadcast (future-condvar future))
      t)))

(defun fulfil (future value)
  "Resolves FUTURE with VALUE, which AWAIT then returns. Returns true if this
call resolved it, NIL if FUTURE was already resolved (it keeps its first
result).

Examples:
(let ((f (make-future)))
  (list (fulfil f :a) (fulfil f :b) (await f)))
=> (T NIL :A)"
  (resolve future :fulfilled value))

(defun fail (future condition)
  "Resolves FUTURE with CONDITION, which AWAIT then signals. Returns true if
this call resolved it, NIL if FUTURE was already resolved.

Examples:
(let ((f (make-future)))
  (fail f (make-condition 'simple-error :format-control \"refused\"))
  (handler-case (await f) (error (c) (princ-to-string c))))
=> \"refused\""
  (check-type condition condition)
  (resolve future :failed condition))

(defun await (future &key (timeout 5))
  "Waits up to TIMEOUT seconds (NIL: forever) for FUTURE. Returns its value, or
signals the condition it failed with, or FUTURE-TIMEOUT.

Examples:
(let ((f (make-future)))
  (fulfil f 42)
  (await f))
=> 42"
  (let ((deadline (and timeout
                       (+ (get-internal-real-time)
                          (round (* timeout internal-time-units-per-second))))))
    (multiple-value-bind (state value)
        (bt2:with-lock-held ((future-lock future))
          (loop while (eq (future-state future) :pending)
                do (if deadline
                       (let ((left (- deadline (get-internal-real-time))))
                         (when (<= left 0) (return))
                         (bt2:condition-wait (future-condvar future) (future-lock future)
                                             :timeout (/ left (float internal-time-units-per-second 1d0))))
                       (bt2:condition-wait (future-condvar future) (future-lock future))))
          (values (future-state future) (future-value future)))
      (ecase state
        (:fulfilled value)
        (:failed (error value))
        (:pending (error 'future-timeout :future future :timeout timeout))))))
