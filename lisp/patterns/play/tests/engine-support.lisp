(in-package #:nami-play)

;;; Engine-side support for the engine tests, which cannot name the engine
;;; client themselves: only this package has the nickname.

(engine:defsynth nami-test-sine ((freq 440) (amp 1/2))
  (out 0 (* amp (sin-osc freq))))

(defvar *test-sine-built* nil)

(defun build-test-sine ()
  "Builds the test synth once per process (Odin runs once; the cache serves
the rest) and returns its library path."
  (or *test-sine-built*
      (setf *test-sine-built* (engine:build-synthdef 'nami-test-sine :block-size 64))))

(engine:defsynth nami-test-noise ((amp 1/4))
  (out 0 (* amp (white-noise))))

(defvar *test-noise-built* nil)

(defun build-test-noise ()
  "Builds the noise test synth once per process and returns its library path."
  (or *test-noise-built*
      (setf *test-noise-built* (engine:build-synthdef 'nami-test-noise :block-size 64))))

(defun call-capturing-notifications (function &key (chain t))
  "Calls FUNCTION with the engine's notification hook chained to a recorder
(unless CHAIN is nil: then the previous hook, which prints, is not called),
and returns FUNCTION's value and the notifications received, oldest first. The
hook is set globally, since the engine calls it on its own thread."
  (let* ((cell (list nil))
         (previous engine:*notification-hook*))
    (setf engine:*notification-hook*
          (lambda (n)
            (sb-ext:atomic-push n (car cell))
            (when chain (funcall previous n))))
    (unwind-protect (let ((value (funcall function)))
                      (values value (reverse (car cell))))
      (setf engine:*notification-hook* previous))))

(defun call-with-null-engine (function &rest boot-args &key (block-size 64)
                              &allow-other-keys)
  "Calls FUNCTION with the server of a freshly booted :null engine, quitting it
afterwards. BOOT-ARGS go to the engine's BOOT."
  (let ((server (apply #'engine:boot :driver :null :block-size block-size boot-args)))
    (unwind-protect (funcall function server)
      (engine:quit server))))

(defun synthdef-hash-for (instrument block-size)
  "The hash of INSTRUMENT's build for BLOCK-SIZE."
  (nth-value 1 (engine:build-synthdef instrument :block-size block-size)))

(defclass stepped-backend (engine-backend)
  ((offset :initform 0 :accessor backend-offset))
  (:documentation "An engine backend whose clock is the engine's plus a
settable OFFSET. A :null engine's clock does not move without rendering, so a
test moves this one by hand. Everything else is the engine backend's."))

(defmethod backend-now ((b stepped-backend))
  (+ (call-next-method) (backend-offset b)))

(defun render-server (server path seconds)
  "Renders SECONDS of what SERVER (a :null engine) has been sent to the WAV file
PATH, and waits for it, as the engine client's offline render does."
  (engine:await (engine:send-command server :render
                                     (round (* seconds (engine:server-sample-rate server)))
                                     (uiop:native-namestring path) :f32)
                :timeout nil))

(defun call-without-global-server (function)
  "Calls FUNCTION with the engine's *SERVER* bound to NIL."
  (let ((engine:*server* nil))
    (funcall function)))

(defun global-server ()
  "The engine client's current global server, or NIL."
  engine:*server*)
