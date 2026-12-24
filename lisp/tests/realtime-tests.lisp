;;;; Real-time smoke tests: these open the audio device and play a tone, so
;;;; they are not part of nami-engine/tests and `make test` does not run them.
;;;; Run them with `make test-realtime` and listen.

(defpackage #:nami-engine/realtime-tests
  (:use #:cl #:parachute)
  (:local-nicknames (#:bt2 #:bordeaux-threads-2)))

(in-package #:nami-engine/realtime-tests)

(defmacro with-scratch-synthdef-cache ((var) &body body)
  `(let* ((,var (merge-pathnames (format nil "build/test-realtime-synthdefs-~D/"
                                         (cffi:foreign-funcall "getpid" :int))
                                 (nami:repository-root)))
          (nami:*synthdef-cache-directory* ,var))
     (unwind-protect (progn ,@body)
       (uiop:delete-directory-tree ,var :validate t :if-does-not-exist :ignore))))

(defun define-test-tone ()
  ;; 0.707 and 0.25 are single floats here, so defsynth warns; keep the log quiet.
  (handler-bind ((nami:single-float-literal #'muffle-warning))
    (nami:defsynth test-tone ((freq 220) (cutoff 1000) (q 0.707) (amp 0.25))
      (out 0 (list (* amp (lpf (lf-saw freq) cutoff q))
                   (* amp (lpf (lf-saw freq) cutoff q)))))))

;;; Real-time scheduling needs the engine rendering before the clock is read.
(defun wait-until-rendering ()
  (sleep 0.3))

(define-test realtime-clock-advances
  (let ((ok nil))
    (unwind-protect
         (progn
           (nami:boot :driver :miniaudio)
           (wait-until-rendering)
           (let ((t0 (nami:now)))
             (sleep 1)
             (let ((dt (- (nami:now) t0)))
               (setf ok t)
               (true (<= 0.98 dt 1.02) "now advanced by ~,4F s over 1 s" dt))))
      (nami:quit))
    (true ok)))

(define-test realtime-play
  (define-test-tone)
  (with-scratch-synthdef-cache (cache)
    (let ((lock (bt2:make-lock :name "realtime test"))
          (received '())
          (old-hook nami:*notification-hook*))
      (unwind-protect
           (progn
             (nami:boot :driver :miniaudio)
             ;; The hook runs on the receiver thread: set the global value.
             (setf nami:*notification-hook*
                   (lambda (n) (bt2:with-lock-held (lock) (push n received))))
             (wait-until-rendering)
             ;; Build and load the synthdef (no node, so no sound) before
             ;; timing: the first PLAY would otherwise spend its 0.2 s lead
             ;; building, and arrive late.
             (let ((server nami::*server*))
               (bt2:with-lock-held ((nami::server-load-lock server))
                 (nami::ensure-synthdef-loaded server (nami::find-synthdef 'test-tone))))
             (let ((start (nami:now)))
               (format t "~&Playing test-tone for 1 s now...~%")
               (force-output)
               (let ((node (nami:play 'test-tone :at (+ start 0.2))))
                 (nami:free node :at (+ start 1.2)))
               ;; Wait for the free to pass, with margin for late reports.
               (loop while (< (nami:now) (+ start 1.7)) do (sleep 0.05))
               (let ((late (bt2:with-lock-held (lock)
                             (remove :late received :key #'first :test-not #'eq))))
                 (false late "late notifications: ~S" late))))
        (setf nami:*notification-hook* old-hook)
        (nami:quit)))))
