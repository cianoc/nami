(in-package #:nami-sound/tests)

(define-test time-conversion-tests
  :parent nami-sound/tests
  (is = 24000 (time->frames 1/2 48000))
  (is = 48000 (time->frames 1.0d0 48000))
  (is = 123 (time->frames (engine:samples 123) 48000))
  (is = 0 (time->frames 0 48000))
  (is = -10 (time->frames (engine:samples -10) 48000 :allow-negative t))
  (fail (time->frames -1 48000) sound-error)
  (fail (time->frames :bad 48000) sound-error)
  ;; Restart recovery via use-value
  (is = 4800
      (handler-bind ((sound-error (lambda (c)
                                    (declare (ignore c))
                                    (invoke-restart 'use-value 1/10))))
        (time->frames -1 48000)))
  (is = 1/2 (frames->seconds 24000 48000))
  (is = 0 (frames->seconds 0 44100)))

(define-test version-immutability-and-history-tests
  :parent nami-sound/tests
  (let* ((arr (make-array 4 :initial-contents '(0.0d0 0.25d0 -0.25d0 0.5d0)))
         (s0 (make-sound-from-arrays arr :sample-rate 48000 :format :f64
                                         :metadata '(:title "orig")))
         (s1 (snapshot s0 :step1))
         (s2 (snapshot s1 :step2)))
    ;; Mutating caller's array does not affect s0
    (setf (aref arr 1) 999.0d0)
    (let ((cmp (compare-sounds s0 (make-sound-from-arrays #(0.0d0 0.25d0 -0.25d0 0.5d0)
                                                          :format :f64))))
      (is = 0.0d0 (getf cmp :max-abs-diff))
      (is = 0.0d0 (getf cmp :rms-diff)))
    ;; Properties
    (true (soundp s0))
    (is = 4 (sound-frames s0))
    (is = 48000 (sound-rate s0))
    (is = 1 (sound-channels s0))
    (is = 1/12000 (sound-duration s0))
    (is eq :f64 (sound-format s0))
    (is equal '(:title "orig") (sound-metadata s0))
    ;; History & undo
    (is equal (list s0 s1 s2) (history s2))
    (is eq s1 (undo s2))
    (is eq s0 (undo s2 2))
    (fail (undo s0) sound-error)
    ;; Snapshots
    (is eq s1 (find-snapshot s2 :step1))
    (is eq s2 (find-snapshot s2 :step2))
    (is eq nil (find-snapshot s2 :missing))
    ;; Comparison of differing sounds
    (let* ((other (make-sound-from-arrays #(0.0d0 0.75d0 -0.25d0 0.5d0) :format :f64))
           (cmp (compare-sounds s0 other)))
      (true (getf cmp :same-rate-p))
      (true (getf cmp :same-channels-p))
      (true (getf cmp :same-frames-p))
      (is = 0 (getf cmp :frames-diff))
      (true (< (abs (- (getf cmp :max-abs-diff) 0.5d0)) 1d-12))
      (true (< (abs (- (getf cmp :rms-diff) 0.25d0)) 1d-12)))))

(define-test change-hook-tests
  :parent nami-sound/tests
  (let* ((events '())
         (*change-hooks* nil)
         (hook (lambda (ev sound &key detail)
                 (push (list ev (soundp sound) detail) events))))
    (add-change-hook hook)
    (let* ((s0 (make-sound-from-arrays #(0 1)))
           (s1 (snapshot s0 :snap)))
      (declare (ignore s1))
      (is = 2 (length events))
      (is eq :snapshot (first (first events)))
      (is eq :created (first (second events))))
    (true (remove-change-hook hook))
    (false (remove-change-hook hook))))

(define-test defsound-caching-tests
  :parent nami-sound/tests
  (let* ((tmp (merge-pathnames (format nil "nami-sound-defsound-~D.tmp" (get-universal-time))
                               (uiop:temporary-directory)))
         (load-count 0)
         (loader (lambda (path &key (format :f32))
                   (declare (ignore path))
                   (incf load-count)
                   (make-sound-from-arrays #(0.0 0.5) :format format))))
    (unwind-protect
         (progn
           (with-open-file (out tmp :direction :output :if-exists :supersede)
             (write-line "v1" out))
           (let ((s1 (register-sound :test-cached-snd tmp :loader loader))
                 (s2 (register-sound :test-cached-snd tmp :loader loader)))
             ;; Second call with unchanged mtime reuses cached sound
             (is = 1 load-count)
             (is eq s1 s2)
             (is eq s1 (find-sound :test-cached-snd))
             (true (member :test-cached-snd (list-sounds)))
             ;; Different format triggers reload
             (let ((s3 (register-sound :test-cached-snd tmp :format :f64 :loader loader)))
               (is = 2 load-count)
               (isnt eq s1 s3))))
      (remove-sound :test-cached-snd)
      (when (probe-file tmp) (delete-file tmp)))))
