(in-package #:nami-sound)

;;;; Background evaluation futures with progress reporting and cancellation.
;;;; Uses AWAIT-SOUND / SOUND-FUTURE-DONE-P so it never clashes with NAMI:AWAIT
;;;; or NAMI:FUTURE-DONE-P.

(defstruct (sound-future (:constructor %make-sound-future)
                         (:predicate sound-future-p))
  "A background evaluation handle supporting progress reporting (FUTURE-PROGRESS),
cancellation (CANCEL-FUTURE), and blocking wait (AWAIT-SOUND).

Examples:
(let* ((s (make-sound-from-arrays #(0.0 0.5 1.0)))
       (f (eval-async s)))
  (prog1 (sound-future-p f)
    (await-sound f)))
=> T"
  (lock (bt2:make-lock :name "nami-sound future") :read-only t)
  (condvar (bt2:make-condition-variable :name "nami-sound future") :read-only t)
  (state :pending :type (member :pending :running :fulfilled :failed :cancelled))
  (progress 0.0d0 :type double-float)
  (cancel-requested-p nil :type boolean)
  (value nil)
  (thread nil))

(setf (documentation 'sound-future-p 'function)
      "Returns T if OBJECT is a SOUND-FUTURE, else NIL.

Examples:
(sound-future-p 42)
=> NIL")

(defmethod print-object ((f sound-future) stream)
  (print-unreadable-object (f stream :type t :identity t)
    (bt2:with-lock-held ((sound-future-lock f))
      (format stream "~(~A~) ~,0F%"
              (sound-future-state f)
              (* 100.0d0 (sound-future-progress f))))))

(defun sound-future-done-p (future)
  "Returns T if SOUND-FUTURE has finished (fulfilled, failed, or cancelled), else NIL.

Examples:
(let* ((s (make-sound-from-arrays #(0.0 0.5)))
       (f (eval-async s)))
  (await-sound f)
  (sound-future-done-p f))
=> T"
  (check-type future sound-future)
  (bt2:with-lock-held ((sound-future-lock future))
    (not (member (sound-future-state future) '(:pending :running)))))

(defun sound-future-cancelled-p (future)
  "Returns T if SOUND-FUTURE was cancelled, else NIL.

Examples:
(let* ((s (make-sound-from-arrays #(0.0 0.5)))
       (f (eval-async s)))
  (await-sound f)
  (sound-future-cancelled-p f))
=> NIL"
  (check-type future sound-future)
  (bt2:with-lock-held ((sound-future-lock future))
    (eq (sound-future-state future) :cancelled)))

(defun future-progress (future)
  "Returns the progress of SOUND-FUTURE as a double-float in [0.0d0, 1.0d0].

Examples:
(let* ((s (make-sound-from-arrays #(0.0 0.5)))
       (f (eval-async s)))
  (await-sound f)
  (future-progress f))
=> 1.0d0"
  (check-type future sound-future)
  (bt2:with-lock-held ((sound-future-lock future))
    (sound-future-progress future)))

(defun %set-future-progress (future fraction)
  (let ((clamped (max 0.0d0 (min 1.0d0 (float fraction 1.0d0)))))
    (bt2:with-lock-held ((sound-future-lock future))
      (when (member (sound-future-state future) '(:pending :running))
        (setf (sound-future-progress future) clamped)))))

(defun %future-cancel-requested-p (future)
  (bt2:with-lock-held ((sound-future-lock future))
    (sound-future-cancel-requested-p future)))

(defun cancel-future (future)
  "Requests cancellation of SOUND-FUTURE. Returns T if cancellation was
requested on an unfinished future, or NIL if FUTURE had already finished.

Examples:
(let* ((s (make-sound-from-arrays #(0.0 0.5)))
       (f (eval-async s)))
  (await-sound f)
  (cancel-future f))
=> NIL"
  (check-type future sound-future)
  (bt2:with-lock-held ((sound-future-lock future))
    (cond
      ((member (sound-future-state future) '(:fulfilled :failed :cancelled))
       nil)
      (t
       (setf (sound-future-cancel-requested-p future) t)
       (when (eq (sound-future-state future) :pending)
         (setf (sound-future-state future) :cancelled)
         (bt2:condition-broadcast (sound-future-condvar future)))
       t))))

(defun %resolve-sound-future (future state value)
  (bt2:with-lock-held ((sound-future-lock future))
    (when (member (sound-future-state future) '(:pending :running))
      (if (and (eq state :fulfilled) (sound-future-cancel-requested-p future))
          (setf (sound-future-state future) :cancelled
                (sound-future-value future) nil)
          (progn
            (setf (sound-future-state future) state
                  (sound-future-value future) value)
            (when (eq state :fulfilled)
              (setf (sound-future-progress future) 1.0d0))))
      (bt2:condition-broadcast (sound-future-condvar future))
      t)))

(defun start-sound-future (worker-fn)
  "Starts WORKER-FN on a background thread and returns a SOUND-FUTURE.
WORKER-FN is called as (FUNCALL WORKER-FN PROGRESS-FN CANCEL-CHECK-FN).
Inherits the caller's *AUDIO-CACHE*, *CACHE-BUDGET-MB*, and *CHUNK-FRAMES*."
  (let ((future (%make-sound-future))
        (cache *audio-cache*)
        (budget *cache-budget-mb*)
        (chunk-frames *chunk-frames*))
    (setf (sound-future-thread future)
          (bt2:make-thread
           (lambda ()
             (let ((*audio-cache* cache)
                   (*cache-budget-mb* budget)
                   (*chunk-frames* chunk-frames))
               (unwind-protect
                    (block run
                      (bt2:with-lock-held ((sound-future-lock future))
                        (when (or (sound-future-cancel-requested-p future)
                                  (eq (sound-future-state future) :cancelled))
                          (setf (sound-future-state future) :cancelled)
                          (bt2:condition-broadcast (sound-future-condvar future))
                          (return-from run))
                        (setf (sound-future-state future) :running))
                      (handler-case
                          (let ((res (funcall worker-fn
                                              (lambda (p) (%set-future-progress future p))
                                              (lambda () (%future-cancel-requested-p future)))))
                            (%resolve-sound-future future :fulfilled res))
                        (sound-cancelled ()
                          (%resolve-sound-future future :cancelled nil))
                        (serious-condition (c)
                          (%resolve-sound-future future :failed c))))
                 ;; Ensure abnormal unwinds (e.g., thread abort) never deadlock AWAIT-SOUND.
                 (%resolve-sound-future
                  future :failed
                  (make-condition 'sound-error
                                  :message "Sound worker thread terminated abnormally.")))))
           :name "nami-sound worker"))
    future))

(defun await-sound (future &key timeout)
  "Waits for SOUND-FUTURE to finish (up to TIMEOUT seconds, or forever when NIL).
Returns the computed value on success, signals SOUND-CANCELLED if cancelled,
signals the worker's condition on failure, or signals SOUND-ERROR on timeout.

Examples:
(let* ((s (make-sound-from-arrays #(0.25 0.5)))
       (f (eval-async s)))
  (length (aref (await-sound f) 0)))
=> 2"
  (check-type future sound-future)
  (let ((deadline (and timeout
                       (+ (get-internal-real-time)
                          (round (* timeout internal-time-units-per-second))))))
    (multiple-value-bind (state value)
        (bt2:with-lock-held ((sound-future-lock future))
          (loop while (member (sound-future-state future) '(:pending :running))
                do (if deadline
                       (let ((left (- deadline (get-internal-real-time))))
                         (when (<= left 0) (return))
                         (bt2:condition-wait (sound-future-condvar future)
                                             (sound-future-lock future)
                                             :timeout (/ left (float internal-time-units-per-second 1.0d0))))
                       (bt2:condition-wait (sound-future-condvar future)
                                           (sound-future-lock future))))
          (values (sound-future-state future) (sound-future-value future)))
      (ecase state
        (:fulfilled value)
        (:cancelled (error 'sound-cancelled))
        (:failed (error value))
        ((:pending :running)
         (error 'sound-error
                :message (format nil "Timed out after ~A s waiting for sound future." timeout)))))))
