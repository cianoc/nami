(in-package #:nami-sound/tests)

;;;; Tests for Task 4: libsndfile I/O (lazy seeking, formats, metadata,
;;;; clipping warnings, defsound integration) and TPDF dither determinism.

(defun make-temp-audio-path (name ext)
  (merge-pathnames (format nil "nami-sound-test-~A-~D.~A" name (get-universal-time) ext)
                   (uiop:temporary-directory)))

(defun %write-encoded-fixture (path major-code sub-code frames sr)
  "Writes a simple sine fixture in an encoded format (e.g., Ogg or MP3) using
libsndfile directly so read-sound can be tested on Ogg and MP3 without external tools."
  (nami-sound:load-sndfile-library)
  (let ((native (uiop:native-namestring (merge-pathnames path))))
    (cffi:with-foreign-object (info '(:struct nami-sound::sf-info))
      (setf (cffi:foreign-slot-value info '(:struct nami-sound::sf-info) 'nami-sound::frames) 0
            (cffi:foreign-slot-value info '(:struct nami-sound::sf-info) 'nami-sound::samplerate) sr
            (cffi:foreign-slot-value info '(:struct nami-sound::sf-info) 'nami-sound::channels) 1
            (cffi:foreign-slot-value info '(:struct nami-sound::sf-info) 'nami-sound::format) (logior major-code sub-code)
            (cffi:foreign-slot-value info '(:struct nami-sound::sf-info) 'nami-sound::sections) 0
            (cffi:foreign-slot-value info '(:struct nami-sound::sf-info) 'nami-sound::seekable) 0)
      (let ((h (nami-sound::%sf-open native nami-sound::+sfm-write+ info)))
        (when (cffi:null-pointer-p h)
          (error "Could not open fixture ~A: ~A" native (nami-sound::%sf-strerror h)))
        (unwind-protect
             (cffi:with-foreign-object (buf :double frames)
               (dotimes (i frames)
                 (setf (cffi:mem-aref buf :double i)
                       (* 0.5d0 (sin (/ (* 2.0d0 pi 440.0d0 i) sr)))))
               (nami-sound::%sf-writef-double h buf frames))
          (nami-sound::%sf-close h))))))

(define-test io-roundtrip-formats-tests
  :parent nami-sound/tests
  (let* ((n 1024)
         (l (make-array n :element-type 'double-float))
         (r (make-array n :element-type 'double-float)))
    (dotimes (i n)
      (setf (aref l i) (* 0.5d0 (sin (/ (* 2.0d0 pi 997.0d0 i) 48000.0d0)))
            (aref r i) (* 0.25d0 (cos (/ (* 2.0d0 pi 440.3d0 i) 48000.0d0)))))
    (let ((src (make-sound-from-arrays (list l r) :sample-rate 48000 :format :f64
                                                  :metadata '(:title "Nami Test" :artist "Nami"))))
      ;; Lossless float/double/PCM formats
      (dolist (spec '((:wav  "wav"  :f64   1d-12)
                      (:wav  "wav"  :f32   1d-6)
                      (:wav  "wav"  :pcm24 2d-6)
                      (:wav  "wav"  :pcm16 1d-4)
                      (:bwf  "bwf"  :pcm24 2d-6)
                      (:rf64 "rf64" :f32   1d-6)
                      (:aiff "aiff" :pcm24 2d-6)
                      (:flac "flac" :pcm24 2d-6)))
        (destructuring-bind (fmt ext depth tol) spec
          (let ((p (make-temp-audio-path (format nil "rt-~A-~A" fmt depth) ext)))
            (unwind-protect
                 (progn
                   (write-sound src p :format fmt :bit-depth depth)
                   (let* ((loaded (read-sound p :format :f64))
                          (cmp (compare-sounds src loaded)))
                     (is = n (sound-frames loaded))
                     (is = 48000 (sound-rate loaded))
                     (is = 2 (sound-channels loaded))
                     (true (< (getf cmp :max-abs-diff) tol)
                           "Format ~S depth ~S diff ~G >= ~G" fmt depth (getf cmp :max-abs-diff) tol)
                     (when (member fmt '(:wav :bwf :rf64 :aiff :flac))
                       (is string= "Nami Test" (getf (sound-metadata loaded) :title)))))
              (when (probe-file p) (delete-file p))))))
      ;; Unsupported write formats signal unsupported-format
      (fail (write-sound src (make-temp-audio-path "bad" "mp3") :format :mp3) unsupported-format)
      (fail (write-sound src (make-temp-audio-path "bad" "ogg") :format :ogg) unsupported-format))))

(define-test io-ogg-and-mp3-read-tests
  :parent nami-sound/tests
  (let ((ogg-path (make-temp-audio-path "fixture" "ogg"))
        (mp3-path (make-temp-audio-path "fixture" "mp3")))
    (unwind-protect
         (progn
           (%write-encoded-fixture ogg-path nami-sound::+sf-format-ogg+ nami-sound::+sf-format-vorbis+ 4800 48000)
           (let ((s (read-sound ogg-path :format :f64)))
             (is = 4800 (sound-frames s))
             (is = 48000 (sound-rate s))
             (is = 1 (sound-channels s))
             (is = 200 (length (aref (sound-samples s :start (engine:samples 100) :end (engine:samples 300)) 0))))
           (%write-encoded-fixture mp3-path nami-sound::+sf-format-mpeg+ nami-sound::+sf-format-mpeg-layer-iii+ 4800 48000)
           (let ((s (read-sound mp3-path :format :f64)))
             (true (>= (sound-frames s) 4800))
             (is = 48000 (sound-rate s))
             (is = 1 (sound-channels s))
             (is = 200 (length (aref (sound-samples s :start (engine:samples 100) :end (engine:samples 300)) 0)))))
      (when (probe-file ogg-path) (delete-file ogg-path))
      (when (probe-file mp3-path) (delete-file mp3-path)))))

(define-test io-lazy-seeking-and-clipping-and-defsound-tests
  :parent nami-sound/tests
  (let ((p (make-temp-audio-path "seek" "wav")))
    (unwind-protect
         (let* ((n 20000)
                (arr (make-array n :element-type 'double-float)))
           (dotimes (i n) (setf (aref arr i) (float (/ i n) 1.0d0)))
           (write-sound (make-sound-from-arrays arr :format :f64) p :bit-depth :f64)
           ;; Lazy read of only the last 100 frames
           (clear-cache)
           (let* ((*chunk-frames* 256)
                  (s (read-sound p :format :f64))
                  (tail (sound-samples s :start (engine:samples 19900) :end (engine:samples 20000))))
             (is = 100 (length (aref tail 0)))
             (true (< (abs (- (aref (aref tail 0) 0) (/ 19900.0d0 n))) 1d-12))
             ;; Only the 2 straddling chunks (77 and 78 of 79) cached, not the whole 20000-frame file
             (true (<= (getf (cache-stats) :entries) 2)))
           ;; defsound with real WAV file
           (let ((d1 (register-sound :io-test-kick p :format :f64))
                 (d2 (register-sound :io-test-kick p :format :f64)))
             (is eq d1 d2)
             (is = n (sound-frames d1)))
           (remove-sound :io-test-kick))
      (when (probe-file p) (delete-file p))))
  ;; Clipping warning reports exact count & peak
  (let ((p (make-temp-audio-path "clip" "wav"))
        (warned-count nil)
        (warned-peak nil))
    (unwind-protect
         (let ((hot (make-sound-from-arrays #(0.0d0 1.25d0 -1.5d0 0.5d0) :format :f64)))
           (handler-bind ((clipping-warning
                            (lambda (w)
                              (setf warned-count (clipping-warning-count w)
                                    warned-peak (clipping-warning-peak w))
                              (muffle-warning w))))
             (write-sound hot p :bit-depth :pcm16))
           (is = 2 warned-count)
           (is = 1.5d0 warned-peak))
      (when (probe-file p) (delete-file p)))))

(define-test dither-determinism-and-chunk-invariance-tests
  :parent nami-sound/tests
  (let* ((n 1000)
         (arr (make-array n :element-type 'double-float)))
    (dotimes (i n)
      (setf (aref arr i) (* 0.001d0 (sin (/ (* 2.0d0 pi 997.0d0 i) 48000.0d0)))))
    (let* ((s (make-sound-from-arrays arr :format :f64))
           (d (dither s :method :tpdf :bits 16 :seed 42))
           (whole (let ((*chunk-frames* 1000)) (clear-cache) (sound-samples d)))
           (chunked (let ((*chunk-frames* 73)) (clear-cache) (sound-samples d))))
      (is equalp (aref whole 0) (aref chunked 0)))))

(define-test dither-tpdf-measured-quality-tests
  :parent nami-sound/tests
  ;; Approved measured assertions: 16-bit TPDF on -60 dBFS (RMS relative to 1.0)
  ;; 997 Hz sine at 48 kHz, 64x8192 Hann averaged spectrum, seed 20261220.
  (let* ((sr 48000)
         (freq 997.0d0)
         (amp (* (sqrt 2.0d0) (expt 10.0d0 (/ -60.0d0 20.0d0))))
         (nfft 8192)
         (nseg 64)
         (total (* nfft nseg))
         (sig (make-array total :element-type 'double-float)))
    (dotimes (i total)
      (setf (aref sig i) (* amp (sin (/ (* 2.0d0 pi freq i) sr)))))
    (let* ((s (make-sound-from-arrays sig :sample-rate sr :format :f64))
           (d (aref (sound-samples (dither-tpdf s :bits 16 :seed 20261220)) 0))
           (sum-sq 0.0d0))
      (dotimes (i total)
        (let ((e (- (aref d i) (aref sig i))))
          (incf sum-sq (* e e))))
      (let ((noise-dbfs (* 20.0d0 (log (sqrt (/ sum-sq total)) 10.0d0))))
        (true (<= (abs (- noise-dbfs -96.33d0)) 0.25d0)
              "TPDF wideband error RMS ~,3F dBFS outside -96.33 +/- 0.25 dBFS" noise-dbfs))
      ;; Averaged Hann-windowed spectrum at harmonics 2f..10f vs inharmonic noise floor
      (let ((win (make-array nfft :element-type 'double-float))
            (win-pow 0.0d0))
        (dotimes (k nfft)
          (let ((w (* 0.5d0 (- 1.0d0 (cos (/ (* 2.0d0 pi k) nfft))))))
            (setf (aref win k) w)
            (incf win-pow (* w w))))
        (flet ((avg-bin-db (target-hz)
                 (let ((p-sum 0.0d0)
                       (omega (/ (* 2.0d0 pi target-hz) sr)))
                   (dotimes (seg nseg)
                     (let ((off (* seg nfft)) (re 0.0d0) (im 0.0d0))
                       (dotimes (k nfft)
                         (let ((x (* (aref d (+ off k)) (aref win k)))
                               (ang (* omega k)))
                           (incf re (* x (cos ang)))
                           (decf im (* x (sin ang)))))
                       (incf p-sum (+ (* re re) (* im im)))))
                   (* 10.0d0 (log (/ p-sum (* nseg win-pow)) 10.0d0)))))
          (let* ((ref-freqs '(1311.0d0 2450.0d0 3510.0d0 4620.0d0 5730.0d0 6840.0d0 7950.0d0 9110.0d0))
                 (floor-vals (mapcar #'avg-bin-db ref-freqs))
                 (floor-db (/ (reduce #'+ floor-vals) (length floor-vals)))
                 (max-excess (loop for h from 2 to 10
                                   maximize (- (avg-bin-db (* h freq)) floor-db))))
            (true (<= max-excess 2.5d0)
                  "Max harmonic excess ~,3F dB exceeded 2.5 dB" max-excess)))))))
